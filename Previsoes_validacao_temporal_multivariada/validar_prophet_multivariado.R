# VALIDACAO-PROPHET-MULTIVARIADO-1
# Base: GitHub publicacao-codigo, 082d0c68c811598a97ca65ced1ce48c5527041e8.
# Executar no Windows/VS Code, na raiz do projeto.
# source("Previsoes_validacao_temporal_multivariada/validar_prophet_multivariado.R",
#        encoding = "UTF-8")
# Um CSV mensal por corte. Depois, compilar_resultados_validacao.R prepara o painel.

# ---- 1. Configuração e recortes da validação ---------------------------------
config_prophet_multivariado <- list(
  entrada = "data/dados_mensais_multivariados_unificados.csv",
  script_recortes = "previsoes_validacao_temporal/config_validacao_temporal.r",
  script_pre_compilacao = "Previsoes_pre_compilacao/pre_compilar_prophet.r",
  script_sarimax = "Previsoes_pre_compilacao/pre_compilar_sarimax.r",
  script_sarimax_multivariado = "Previsoes_validacao_temporal_multivariada/validar_sarimax_multivariado.R",
  script_controlador = "Previsoes_validacao_temporal_multivariada/validar_prophet_multivariado.R",
  pasta_saida = "Previsoes_output/multivariada/validacao_temporal/PROPHET",
  inicio_treino = as.Date("2015-01-01"),
  anos_teste = 2021:2025,
  ano_fim_teste = 2025L,
  localidades = NULL, # Todos os municípios e PARÁ (Geral).
  processos = 6L, # 1 executa sem cluster.
  variaveis = NULL, # Cinco covariáveis compartilhadas com SARIMAX e XGBoost.
  atraso_publicacao_meses = NULL # Reutiliza o padrão compartilhado de dois meses.
)

# ---- 2. Ajuste com uma regressora --------------------------------------------
# A referência e a variante usam as mesmas datas ds e os mesmos valores y.
# O alinhamento usa datas. A trajetória já respeita o corte de disponibilidade.
ajustar_variante_prophet_multivariado <- function(treino, periodos, covariavel,
    variavel, configuracao, produtor) {
  treino[[variavel]] <- covariavel$Valor[match(treino$ds, covariavel$Data)]
  valores_teste <- covariavel$Valor[match(periodos$datas_teste, covariavel$Data)]
  if (any(!is.finite(c(treino[[variavel]], valores_teste)))) {
    stop("Covariável sem valor em mês usado no treino ou na previsão.")
  }
  modelo <- produtor$ajustar_prophet(treino, configuracao, regressora = variavel)
  produtor$prever_mensal_prophet(modelo, periodos$datas_teste,
    regressora = variavel, valores = valores_teste)
}

# ---- 3. Tarefa de uma localidade para a referência ou uma variante ------------
processar_localidade_prophet_multivariado <- function(tarefa, variavel, periodos,
    configuracao, covariavel, produtor) {
  inicio <- proc.time()[["elapsed"]]
  logar <- function(...) produtor$prophet_log_progresso(
    tarefa$localidade, periodos, variavel, " | ", ...)
  logar("iniciado")
  referencia <- variavel == "REFERENCIA"
  resultado <- tryCatch(withCallingHandlers({
    if (referencia) {
      historico <- tarefa$serie[tarefa$serie$Data <= periodos$fim_treino, , drop = FALSE]
      tarefa$treino <- produtor$preparar_treino_prophet(historico, configuracao$minimo_treino)
      logar(nrow(tarefa$treino), " meses conhecidos no treino até ", max(tarefa$treino$ds))
      modelo <- produtor$ajustar_prophet(tarefa$treino, configuracao)
      previsao <- produtor$prever_mensal_prophet(modelo, periodos$datas_teste)
    } else {
      previsao <- ajustar_variante_prophet_multivariado(tarefa$treino, periodos,
        covariavel, variavel, configuracao, produtor)
    }
    if (length(previsao$previsao) != periodos$meses_teste || any(!is.finite(previsao$previsao))) {
      stop("Previsão fora da grade mensal esperada.")
    }
    if (previsao$negativas_corrigidas > 0L) {
      logar(previsao$negativas_corrigidas, " previsões negativas limitadas a zero na saída.")
    }

    # O Real de teste entra na saída após a previsão. As lacunas continuam NA.
    indices <- match(periodos$datas_teste, tarefa$serie$Data)
    if (anyNA(indices)) stop("Calendário da saída incompleto para o teste.")
    saida <- data.frame(Localidade = tarefa$localidade, Data = tarefa$serie$Data,
      Real = tarefa$serie$Real, Variavel = variavel, Previsao_PROPHET = NA_real_,
      stringsAsFactors = FALSE)
    saida$Previsao_PROPHET[indices] <- previsao$previsao
    list(dados = saida, tarefa = if (referencia) tarefa else NULL)
  }, warning = function(w) {
    logar("aviso. ", conditionMessage(w))
    invokeRestart("muffleWarning")
  }), error = function(e) {
    logar("indisponível. ", conditionMessage(e))
    NULL
  })
  if (!is.null(resultado)) logar("concluído em ", round(proc.time()[["elapsed"]] - inicio, 2L), " s.")
  resultado
}

# ---- 4. Fila dinâmica por localidade -----------------------------------------
mapear_localidades_prophet_multivariado <- function(tarefas, variavel, periodos,
    configuracao, covariavel, produtor, cluster) {
  if (is.null(cluster)) {
    return(lapply(tarefas, processar_localidade_prophet_multivariado, variavel = variavel,
      periodos = periodos, configuracao = configuracao, covariavel = covariavel, produtor = produtor))
  }
  trabalhar <- function(tarefa, variavel, periodos, configuracao, covariavel) {
    controlador <- get(".frota_prophet_multivariado", envir = globalenv(), inherits = FALSE)
    produtor <- get(".frota_prophet_produtor", envir = globalenv(), inherits = FALSE)
    controlador$processar_localidade_prophet_multivariado(tarefa, variavel,
      periodos, configuracao, covariavel, produtor)
  }
  environment(trabalhar) <- baseenv()
  parallel::parLapplyLB(cluster, tarefas, trabalhar, variavel = variavel,
    periodos = periodos, configuracao = configuracao, covariavel = covariavel, chunk.size = 1L)
}

# ---- 5. Executar as rodadas e gravar no processo principal --------------------
executar_validacao_prophet_multivariado <- function(config = config_prophet_multivariado) {
  inicio <- proc.time()[["elapsed"]]
  opcoes <- options(OutDec = ".", frota.prophet.apenas_funcoes = TRUE,
    frota.sarimax.apenas_funcoes = TRUE, frota.sarimax_multivariado.apenas_funcoes = TRUE)
  on.exit({
    options(opcoes)
    message("Tempo total da validação multivariada Prophet ", round(proc.time()[["elapsed"]] - inicio, 2L), " s.")
  }, add = TRUE)

  config <- utils::modifyList(config_prophet_multivariado, config, keep.null = TRUE)
  for (campo in c("script_recortes", "script_sarimax", "script_sarimax_multivariado", "script_controlador")) {
    arquivo <- config[[campo]]
    if (!is.character(arquivo) || length(arquivo) != 1L || is.na(arquivo) || !nzchar(arquivo)) {
      stop("Caminho inválido em ", campo, ".")
    }
    if (!file.exists(arquivo) || dir.exists(arquivo)) stop("Arquivo necessário ", arquivo, ".")
  }
  recortes <- new.env(parent = baseenv())
  source(config$script_recortes, local = recortes, encoding = "UTF-8")
  recortes$validar_arquivos_validacao(config)
  for (pacote in c("prophet", "dplyr")) {
    if (!requireNamespace(pacote, quietly = TRUE)) {
      stop('Instale no R local com install.packages("', pacote, '", repos = "http://cran.rstudio.com/").')
    }
  }

  # Os scripts SARIMAX fornecem a série observada e a trajetória da covariável
  # que já são usadas pelo XGBoost multivariado.
  produtor <- new.env(parent = globalenv())
  sarimax <- new.env(parent = globalenv())
  multivariada <- new.env(parent = globalenv())
  source(config$script_pre_compilacao, local = produtor, encoding = "UTF-8")
  source(config$script_sarimax, local = sarimax, encoding = "UTF-8")
  source(config$script_sarimax_multivariado, local = multivariada, encoding = "UTF-8")
  if (!is.function(produtor$preparar_treino_prophet) || !is.function(produtor$criar_cluster_prophet) ||
      !"regressora" %in% names(formals(produtor$ajustar_prophet)) ||
      !"regressora" %in% names(formals(produtor$prever_mensal_prophet))) {
    stop("Atualize ", config$script_pre_compilacao, " para a revisão 4 com regressoras.")
  }
  configuracao <- produtor$config_prophet_local
  config$minimo_treino <- configuracao$minimo_treino
  if (is.null(config$variaveis)) config$variaveis <- multivariada$smv_variaveis
  if (is.null(config$atraso_publicacao_meses)) {
    config$atraso_publicacao_meses <- multivariada$config_sarimax_multivariado$atraso_publicacao_meses
  }
  config <- multivariada$smv_validar_config(config)
  rodadas <- recortes$definir_rodadas_validacao(config)

  # Ler a base uma vez e montar o mesmo calendário para todos os cortes.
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

  # Reutilizar os mesmos processos para todas as rodadas e variantes.
  processos <- min(as.integer(config$processos), length(tarefas))
  cluster <- NULL
  if (processos > 1L) {
    arquivo <- normalizePath(config$script_controlador, winslash = "/", mustWork = TRUE)
    cluster <- produtor$criar_cluster_prophet(processos, config$script_pre_compilacao)
    on.exit(try(parallel::stopCluster(cluster), silent = TRUE), add = TRUE)
    inicializar <- function(arquivo) {
      opcoes <- options(frota.prophet_multivariado.apenas_funcoes = TRUE)
      on.exit(options(opcoes), add = TRUE)
      controlador <- new.env(parent = globalenv())
      source(arquivo, local = controlador, encoding = "UTF-8")
      assign(".frota_prophet_multivariado", controlador, envir = globalenv())
      invisible(NULL)
    }
    environment(inicializar) <- baseenv()
    invisible(parallel::clusterCall(cluster, inicializar, arquivo))
  }
  message("Validação multivariada Prophet com ", processos, " processo(s) e ", length(tarefas), " localidade(s).")

  gravados <- character()
  for (ano in names(rodadas)) {
    periodos <- rodadas[[ano]]
    message("Janela ", ano, "–", config$ano_fim_teste, " com ", periodos$meses_teste,
      " meses. Treino até ", periodos$fim_treino, ".")
    referencias <- Filter(Negate(is.null), mapear_localidades_prophet_multivariado(tarefas,
      "REFERENCIA", periodos, configuracao, NULL, produtor, cluster))
    if (!length(referencias)) {
      message("Janela ", ano, " sem referência válida. CSV anterior preservado.")
      next
    }
    partes <- lapply(referencias, `[[`, "dados")
    locais_treinados <- lapply(referencias, `[[`, "tarefa")
    for (variavel in config$variaveis) {
      covariavel <- tryCatch(multivariada$smv_projetar_covariavel(mensais, variavel,
        periodos, config$atraso_publicacao_meses[[variavel]]), error = function(e) {
          message("Janela ", ano, " | ", variavel, " indisponível. ", conditionMessage(e))
          NULL
        })
      if (is.null(covariavel)) next
      message(variavel, " | dados disponíveis até ", covariavel$ultimo_disponivel)
      resultados <- Filter(Negate(is.null), mapear_localidades_prophet_multivariado(locais_treinados,
        variavel, periodos, configuracao, covariavel, produtor, cluster))
      partes <- c(partes, lapply(resultados, `[[`, "dados"))
      message(variavel, " | ", length(resultados), " de ", length(locais_treinados), " localidades concluídas.")
    }
    saida <- do.call(rbind, partes)
    destino <- file.path(config$pasta_saida,
      recortes$nome_arquivo_validacao("PROPHET", as.integer(ano), config$ano_fim_teste))
    produtor$gravar_csv_prophet(saida, destino)
    gravados <- c(gravados, destino)
    message("CSV gravado em ", destino)
  }
  if (!length(gravados)) stop("Nenhuma janela foi gravada. Confira o console.")
  invisible(gravados)
}

if (!isTRUE(getOption("frota.prophet_multivariado.apenas_funcoes", FALSE))) {
  executar_validacao_prophet_multivariado()
}
