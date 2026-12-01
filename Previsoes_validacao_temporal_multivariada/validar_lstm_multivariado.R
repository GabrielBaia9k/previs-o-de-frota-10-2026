# VALIDACAO-LSTM-MULTIVARIADO-1
# Base: GitHub publicacao-codigo, 082d0c68c811598a97ca65ced1ce48c5527041e8.
# Executar somente no Windows/VS Code, na raiz do projeto.
# source("Previsoes_validacao_temporal_multivariada/validar_lstm_multivariado.R",
#        encoding = "UTF-8")
# Os CSVs desta validacao sao a entrada de compilar_resultados_validacao.R.

# ---- 1. Configuração e recortes ----------------------------------------------
config_lstm_multivariado <- list(
  entrada = "data/dados_mensais_multivariados_unificados.csv",
  script_recortes = "previsoes_validacao_temporal/config_validacao_temporal.r",
  script_pre_compilacao = "Previsoes_pre_compilacao/pre_compilar_LSTM.r",
  script_validacao_lstm = "previsoes_validacao_temporal/validar_lstm.r",
  script_sarimax = "Previsoes_pre_compilacao/pre_compilar_sarimax.r",
  script_sarimax_multivariado = "Previsoes_validacao_temporal_multivariada/validar_sarimax_multivariado.R",
  script_controlador = "Previsoes_validacao_temporal_multivariada/validar_lstm_multivariado.R",
  pasta_saida = "Previsoes_output/multivariada/validacao_temporal/LSTM",
  inicio_treino = as.Date("2015-01-01"),
  anos_teste = 2021:2025,
  ano_fim_teste = 2025L,
  localidades = NULL, # Todos os municípios e PARÁ (Geral).
  processos = 6L,
  python = NULL, # Opcional. Usa o mesmo interpretador em todos os processos.
  variaveis = NULL,
  atraso_publicacao_meses = NULL
)

auxiliares_lstm_multivariado <- function(config) {
  opcoes <- options(frota.sarimax_multivariado.apenas_funcoes = TRUE)
  on.exit(options(opcoes), add = TRUE)
  recortes <- new.env(parent = baseenv())
  multivariada <- new.env(parent = globalenv())
  source(config$script_recortes, local = recortes, encoding = "UTF-8")
  source(config$script_sarimax_multivariado, local = multivariada, encoding = "UTF-8")
  list(recortes = recortes, multivariada = multivariada)
}

# ---- 2. Trajetórias no corte externo e no corte interno ----------------------
lstm_trajetoria_covariavel <- function(variavel, periodos, contexto, auxiliares) {
  tryCatch(auxiliares$multivariada$smv_projetar_covariavel(
    contexto$mensais, variavel, periodos, contexto$atrasos[[variavel]]),
    error = function(e) list(erro = conditionMessage(e)))
}

lstm_trajetoria_interna <- function(variavel, preparado, contexto, auxiliares, cache) {
  fim <- preparado$preparacao$fim_ajuste
  chave <- paste(variavel, format(fim, "%Y-%m-%d"))
  if (!exists(chave, envir = cache, inherits = FALSE)) {
    depois <- preparado$datas_historico[preparado$datas_historico > fim]
    periodo_interno <- auxiliares$recortes$definir_periodos_validacao(list(
      inicio_treino = contexto$periodos$inicio_treino,
      fim_treino = depois[1L] - 1L, meses_teste = length(depois)))
    assign(chave, lstm_trajetoria_covariavel(variavel, periodo_interno, contexto, auxiliares),
      envir = cache)
  }
  get(chave, envir = cache, inherits = FALSE)
}

# ---- 3. Uma tarefa por localidade em cada origem -----------------------------
prever_variante_lstm_multivariado <- function(preparado, covariavel, localidade, contexto, produtor) {
  on.exit({
    try(keras3::clear_session(), silent = TRUE)
    invisible(gc(verbose = FALSE))
  }, add = TRUE)
  keras3::clear_session()
  produtor$inicializar_semente_lstm(localidade, contexto$configuracao)
  ajuste <- produtor$ajustar_lstm(preparado, contexto$configuracao, monitorar_gradientes = FALSE)
  produtor$prever_recursivo_lstm(ajuste$modelo, preparado, contexto$periodos$datas_teste,
    contexto$configuracao, covariavel = covariavel)
}

processar_localidade_lstm_multivariado <- function(tarefa, contexto, produtor, auxiliares, cache) {
  opcoes <- options(OutDec = ".")
  on.exit(options(opcoes), add = TRUE)
  periodos <- contexto$periodos
  localidade <- tarefa$localidade
  logar <- function(...) produtor$lstm_log_progresso(localidade, periodos, ...)

  preparado <- tryCatch(produtor$preparar_treino_lstm(tarefa$serie, periodos, contexto$configuracao),
    error = function(e) {
      logar("indisponível. ", conditionMessage(e))
      NULL
    })
  if (is.null(preparado)) return(NULL)
  logar(preparado$metadados$amostras_treino, " janelas de treino e ",
    preparado$metadados$amostras_validacao, " de validação interna. Corte em ",
    preparado$preparacao$fim_ajuste, ".")
  indices <- match(periodos$datas_teste, tarefa$serie$Data)
  if (anyNA(indices)) stop("Calendário da saída incompleto para ", localidade, ".")

  calcular <- function(variavel, externa = NULL) {
    inicio <- proc.time()[["elapsed"]]
    logar(variavel, " | iniciado")
    resultado <- tryCatch(withCallingHandlers({
      treino <- preparado
      if (!is.null(externa)) {
        interna <- lstm_trajetoria_interna(variavel, preparado, contexto, auxiliares, cache)
        if (!is.null(interna$erro)) stop(interna$erro)
        treino <- produtor$adicionar_covariavel_lstm(preparado, interna)
      }
      pred <- prever_variante_lstm_multivariado(treino, externa, localidade, contexto, produtor)
      if (length(pred) != periodos$meses_teste || any(!is.finite(pred))) {
        stop("Previsão fora da grade mensal esperada.")
      }
      if (any(pred < 0)) logar(variavel, " | ", sum(pred < 0), " previsões negativas preservadas.")
      # Real de teste entra somente depois de concluída a recursão.
      saida <- data.frame(Localidade = localidade, Data = tarefa$serie$Data,
        Real = tarefa$serie$Real, Variavel = variavel, Previsao_LSTM = NA_real_,
        stringsAsFactors = FALSE)
      saida$Previsao_LSTM[indices] <- pred
      saida
    }, warning = function(w) {
      logar(variavel, " | aviso. ", conditionMessage(w))
      invokeRestart("muffleWarning")
    }), error = function(e) {
      logar(variavel, " | indisponível. ", conditionMessage(e))
      NULL
    })
    if (!is.null(resultado)) {
      logar(variavel, " | concluído em ", round(proc.time()[["elapsed"]] - inicio, 2L), " s.")
    }
    resultado
  }
  referencia <- calcular("REFERENCIA")
  if (is.null(referencia)) return(NULL)
  variantes <- lapply(names(contexto$externas), function(variavel) {
    calcular(variavel, contexto$externas[[variavel]])
  })
  do.call(rbind, c(list(referencia), variantes))
}

# ---- 4. Fila PSOCK. O contexto e o cache duram uma rodada --------------------
mapear_localidades_lstm_multivariado <- function(tarefas, contexto, produtor, auxiliares, cluster) {
  if (is.null(cluster)) {
    cache <- new.env(parent = emptyenv())
    return(lapply(tarefas, processar_localidade_lstm_multivariado, contexto = contexto,
      produtor = produtor, auxiliares = auxiliares, cache = cache))
  }
  preparar <- function(contexto) {
    assign(".frota_lstm_multivariado_contexto", contexto, envir = globalenv())
    assign(".frota_lstm_multivariado_cache", new.env(parent = emptyenv()), envir = globalenv())
    invisible(NULL)
  }
  trabalhar <- function(tarefa) {
    estado <- get(".frota_lstm_multivariado", envir = globalenv(), inherits = FALSE)
    produtor <- get(".frota_lstm_produtor", envir = globalenv(), inherits = FALSE)
    contexto <- get(".frota_lstm_multivariado_contexto", envir = globalenv(), inherits = FALSE)
    cache <- get(".frota_lstm_multivariado_cache", envir = globalenv(), inherits = FALSE)
    estado$controlador$processar_localidade_lstm_multivariado(tarefa,
      contexto, produtor, estado$auxiliares, cache)
  }
  environment(preparar) <- environment(trabalhar) <- baseenv()
  invisible(parallel::clusterCall(cluster, preparar, contexto))
  parallel::parLapplyLB(cluster, tarefas, trabalhar, chunk.size = 1L)
}

# ---- 5. Coordenar as origens e gravar os CSVs no processo principal -----------
executar_validacao_lstm_multivariado <- function(config = config_lstm_multivariado) {
  inicio <- proc.time()[["elapsed"]]
  cluster <- NULL
  opcoes <- options(OutDec = ".", frota.sarimax.apenas_funcoes = TRUE,
    frota.validacao_lstm.apenas_funcoes = TRUE)
  nomes_ambiente <- c("KERAS_BACKEND", "KERAS_PYTHON", "RETICULATE_PYTHON", "CUDA_VISIBLE_DEVICES",
    "TF_NUM_INTRAOP_THREADS", "TF_NUM_INTEROP_THREADS", "OMP_NUM_THREADS",
    "OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS")
  ambiente_anterior <- Sys.getenv(nomes_ambiente, unset = NA_character_)
  on.exit({
    if (!is.null(cluster)) try(parallel::stopCluster(cluster), silent = TRUE)
    ausentes <- is.na(ambiente_anterior)
    if (any(ausentes)) Sys.unsetenv(nomes_ambiente[ausentes])
    if (any(!ausentes)) do.call(Sys.setenv, as.list(ambiente_anterior[!ausentes]))
    options(opcoes)
    message("Tempo total da validação multivariada LSTM ", round(proc.time()[["elapsed"]] - inicio, 2L), " s.")
  }, add = TRUE)

  config <- utils::modifyList(config_lstm_multivariado, config, keep.null = TRUE)
  for (campo in c("script_controlador", "script_recortes", "script_validacao_lstm",
      "script_sarimax", "script_sarimax_multivariado")) {
    arquivo <- config[[campo]]
    if (!is.character(arquivo) || length(arquivo) != 1L || is.na(arquivo) || !nzchar(arquivo)) {
      stop("Caminho inválido em ", campo, ".")
    }
    if (!file.exists(arquivo) || dir.exists(arquivo)) stop("Arquivo necessário ", arquivo, ".")
  }
  auxiliares <- auxiliares_lstm_multivariado(config)
  recortes <- auxiliares$recortes
  multivariada <- auxiliares$multivariada
  recortes$validar_arquivos_validacao(config)
  validacao <- new.env(parent = globalenv())
  source(config$script_validacao_lstm, local = validacao, encoding = "UTF-8")
  produtor <- validacao$vll_carregar_produtor(config$script_pre_compilacao)
  if (!is.function(produtor$adicionar_covariavel_lstm) ||
      !"covariavel" %in% names(formals(produtor$prever_recursivo_lstm)) ||
      !"monitorar_gradientes" %in% names(formals(produtor$ajustar_lstm))) {
    stop("Atualize ", config$script_pre_compilacao, " para a revisão 4 multivariada.")
  }
  configuracao <- produtor$config_lstm_local
  configuracao$salvar_historicos <- FALSE
  if (!is.null(config$python)) configuracao$python <- config$python
  config$minimo_treino <- configuracao$minimo_treino
  if (is.null(config$variaveis)) config$variaveis <- multivariada$smv_variaveis
  if (is.null(config$atraso_publicacao_meses)) {
    config$atraso_publicacao_meses <- multivariada$config_sarimax_multivariado$atraso_publicacao_meses
  }
  config <- multivariada$smv_validar_config(config)
  rodadas <- recortes$definir_rodadas_validacao(config)
  if (!requireNamespace("dplyr", quietly = TRUE)) {
    stop('Instale no R local com install.packages("dplyr", repos = "http://cran.rstudio.com/").')
  }

  sarimax <- new.env(parent = globalenv())
  source(config$script_sarimax, local = sarimax, encoding = "UTF-8")
  dados <- sarimax$ler_dados_sarimax(config$entrada)
  periodo_base <- rodadas[[1L]]
  dados <- dados[dados$Data >= periodo_base$inicio_treino & dados$Data <= periodo_base$fim_teste, , drop = FALSE]
  if (!nrow(dados) || max(dados$Data) < tail(periodo_base$datas_teste, 1L)) {
    stop("A base deve incluir registros até dezembro de 2025.")
  }
  chave <- data.frame(Localidade = sarimax$sarimax_chave_localidade(dados$LOCAL), Data = dados$Data)
  if (anyDuplicated(chave)) stop("A base deve ter uma linha por município e mês.")
  if (any(chave$Localidade == "PARA GERAL")) stop("A base deve conter somente linhas municipais.")
  mensais <- multivariada$smv_covariaveis_mensais(dados, config$variaveis)
  localidades <- sarimax$sarimax_localidades(dados, config$localidades)
  tarefas <- lapply(localidades, function(nome) list(localidade = nome,
    serie = sarimax$sarimax_serie_local(dados, nome, periodo_base)))

  configuracao$python <- produtor$resolver_python_lstm(configuracao)
  processos <- min(as.integer(config$processos), length(tarefas))
  if (processos > 1L) {
    arquivo <- normalizePath(config$script_controlador, winslash = "/", mustWork = TRUE)
    cluster <- produtor$criar_cluster_lstm(processos, config$script_pre_compilacao,
      python = configuracao$python)
    inicializar <- function(arquivo, config) {
      opcoes <- options(frota.lstm_multivariado.apenas_funcoes = TRUE)
      on.exit(options(opcoes), add = TRUE)
      controlador <- new.env(parent = globalenv())
      source(arquivo, local = controlador, encoding = "UTF-8")
      assign(".frota_lstm_multivariado", list(controlador = controlador,
        auxiliares = controlador$auxiliares_lstm_multivariado(config)), envir = globalenv())
      invisible(NULL)
    }
    environment(inicializar) <- baseenv()
    invisible(parallel::clusterCall(cluster, inicializar, arquivo, config))
  } else produtor$inicializar_backend_lstm(configuracao)
  message("Validação multivariada LSTM com ", processos, " processo(s) e ", length(tarefas), " localidade(s).")

  gravados <- character()
  for (ano in names(rodadas)) {
    periodos <- rodadas[[ano]]
    message("Janela ", ano, "–", config$ano_fim_teste, " com ", periodos$meses_teste,
      " meses. Treino até ", periodos$fim_treino, ".")
    contexto <- list(periodos = periodos, configuracao = configuracao, mensais = mensais,
      atrasos = config$atraso_publicacao_meses)
    contexto$externas <- stats::setNames(lapply(config$variaveis, function(variavel) {
      trajetoria <- lstm_trajetoria_covariavel(variavel, periodos, contexto, auxiliares)
      if (!is.null(trajetoria$erro)) {
        message(variavel, " | indisponível. ", trajetoria$erro)
        return(NULL)
      }
      message(variavel, " | dados disponíveis até ", trajetoria$ultimo_disponivel)
      trajetoria
    }), config$variaveis)
    contexto$externas <- Filter(Negate(is.null), contexto$externas)
    resultados <- Filter(Negate(is.null), mapear_localidades_lstm_multivariado(
      tarefas, contexto, produtor, auxiliares, cluster))
    if (!length(resultados)) {
      message("Janela ", ano, " sem referência válida. CSV anterior preservado.")
      next
    }
    saida <- do.call(rbind, resultados)
    if (anyDuplicated(saida[c("Localidade", "Data", "Variavel")])) {
      stop("Chave duplicada no CSV de validação.")
    }
    destino <- file.path(config$pasta_saida,
      recortes$nome_arquivo_validacao("LSTM", as.integer(ano), config$ano_fim_teste))
    produtor$gravar_csv_lstm(saida, destino)
    gravados <- c(gravados, destino)
    message("CSV gravado em ", destino, " com ", length(resultados), " localidades.")
  }
  if (!length(gravados)) stop("Nenhuma janela foi gravada. Confira o console.")
  invisible(gravados)
}

if (!isTRUE(getOption("frota.lstm_multivariado.apenas_funcoes", FALSE))) {
  executar_validacao_lstm_multivariado()
}
