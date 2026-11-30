# VALIDACAO-XGBOOST-MULTIVARIADO-1
# Executar no R local, com a raiz do projeto como diretorio de trabalho.
# source("Previsoes_validacao_temporal_multivariada/validar_xgboost_multivariado.R", encoding = "UTF-8")
# Um CSV por janela, com referencia XGBoost e uma variante por covariavel.
# O Shiny calcula as metricas nos primeiros 12 meses de cada janela.

# ---- 1. CONFIGURACAO DO EXPERIMENTO ------------------------------------------
config_xgboost_multivariado <- list(
  entrada = "data/dados_mensais_multivariados_unificados.csv",
  script_recortes = "previsoes_validacao_temporal/config_validacao_temporal.r",
  script_pre_compilacao = "Previsoes_pre_compilacao/pre_compilar_xgboost.r",
  script_sarimax = "Previsoes_pre_compilacao/pre_compilar_sarimax.r",
  script_sarimax_multivariado = "Previsoes_validacao_temporal_multivariada/validar_sarimax_multivariado.R",
  script_controlador = "Previsoes_validacao_temporal_multivariada/validar_xgboost_multivariado.R",
  pasta_saida = "Previsoes_output/multivariada/validacao_temporal/XGBOOST",
  inicio_treino = as.Date("2015-01-01"),
  anos_teste = 2021:2025,
  ano_fim_teste = 2025L,
  localidades = NULL, # NULL inclui os municipios e PARA (Geral).
  processos = 6L, # 1 processa em sequencia.
  variaveis = NULL, # NULL usa as cinco covariaveis na ordem do SARIMAX.
  atraso_publicacao_meses = NULL # NULL usa o SARIMAX. Para ajustar, informe vetor nomeado.
)

# ---- 2. SEPARAR TREINO E PREPARAR O ALVO DIFERENCIADO --------------------------
# A referencia prepara uma vez o calendario, a ancora e as linhas elegiveis.
# As variantes reutilizam a mesma amostra. O Real do teste fica para o CSV.
preparar_treino_xgboost_multivariado <- function(serie, periodos, configuracao, produtor) {
  treino <- serie[serie$Data <= periodos$fim_treino, , drop = FALSE]
  historico <- treino$Real
  if (!length(historico) || !is.finite(tail(historico, 1L))) {
    stop("Ultimo mes do treino sem Real para ancorar a previsao.")
  }
  diferencas <- produtor$diferenciar_mensal_xgboost(historico)
  matriz <- produtor$variaveis_xgboost(diferencas, treino$Data, configuracao$lags)
  contexto <- max(configuracao$lags) + configuracao$diferenciacao
  elegiveis <- which(seq_along(diferencas) > contexto & is.finite(diferencas))
  if (length(elegiveis) < configuracao$minimo_treino) {
    stop(length(elegiveis), " alvos diferenciados conhecidos. Minimo de ", configuracao$minimo_treino, ".")
  }
  list(historico = historico, datas = treino$Data[elegiveis],
    matriz = matriz[elegiveis, , drop = FALSE], alvo = diferencas[elegiveis])
}

# ==============================================================================
# 3. INSERCAO DA VARIAVEL EXPLICATIVA NA MATRIZ DO XGBOOST
# TREINO: mes, lags das diferencas e uma coluna com a covariavel da mesma data.
# TESTE:  mes, lags atualizados pela recursao e a covariavel projetada para a data.
# A trajetoria da covariavel vem do corte de disponibilidade usado pelo SARIMAX.
# O XGBoost estima o efeito da coluna ao ajustar as arvores.
# ==============================================================================
ajustar_variante_xgboost_multivariado <- function(treino, periodos, covariavel,
    variavel, configuracao, produtor) {
  x_treino <- covariavel$Valor[match(treino$datas, covariavel$Data)]
  x_teste <- covariavel$Valor[match(periodos$datas_teste, covariavel$Data)]
  if (any(!is.finite(c(x_treino, x_teste)))) {
    stop("Covariavel sem valor em mes usado no treino ou no teste.")
  }
  if (length(unique(x_treino)) < 2L) stop("Covariavel constante nos alvos elegiveis do treino.")
  coluna <- function(valores) matrix(valores, ncol = 1L, dimnames = list(NULL, variavel))
  matriz_treino <- cbind(treino$matriz, coluna(x_treino))
  coluna_teste <- coluna(x_teste)
  modelo <- produtor$ajustar_xgboost(matriz_treino, treino$alvo, configuracao)

  # O produtor chama preditor uma vez por data, na ordem de datas_teste.
  # Acrescentar somente a coluna externa e reutilizar a reconstrucao existente.
  passo <- 0L
  preditor <- function(modelo, x) {
    passo <<- passo + 1L
    if (passo > nrow(coluna_teste)) stop("Passo recursivo fora da trajetoria da covariavel.")
    matriz_passo <- cbind(x, coluna_teste[passo, , drop = FALSE])
    if (!identical(colnames(matriz_passo), colnames(matriz_treino))) {
      stop("Colunas diferentes entre treino e previsao XGBoost.")
    }
    as.numeric(stats::predict(modelo, newdata = matriz_passo))
  }
  previsao <- produtor$prever_recursivo_xgboost(modelo, treino$historico,
    periodos$datas_teste, configuracao$lags, preditor = preditor)
  if (passo != nrow(coluna_teste)) stop("A recursao nao consumiu toda a trajetoria da covariavel.")
  previsao
}

# ---- 4. PROCESSAR UMA LOCALIDADE E DISTRIBUIR A FILA PSOCK ---------------------
processar_localidade_xgboost_multivariado <- function(tarefa, variavel, periodos,
    configuracao, covariavel, produtor) {
  inicio <- proc.time()[["elapsed"]]
  logar <- produtor$xgboost_log_progresso
  logar(tarefa$localidade, periodos, variavel, " iniciado")
  referencia <- variavel == "REFERENCIA"
  resultado <- tryCatch({
    if (referencia) {
      treino <- preparar_treino_xgboost_multivariado(tarefa$serie, periodos, configuracao, produtor)
      tarefa$treino <- treino
      modelo <- produtor$ajustar_xgboost(treino$matriz, treino$alvo, configuracao)
      previsao <- produtor$prever_recursivo_xgboost(modelo, treino$historico,
        periodos$datas_teste, configuracao$lags)
    } else {
      previsao <- ajustar_variante_xgboost_multivariado(tarefa$treino, periodos,
        covariavel, variavel, configuracao, produtor)
    }
    if (length(previsao$previsao) != periodos$meses_teste || any(!is.finite(previsao$previsao))) {
      stop("Tamanho ou valores invalidos na previsao.")
    }
    if (previsao$negativas_corrigidas > 0L) {
      logar(tarefa$localidade, periodos, variavel, " | ", previsao$negativas_corrigidas,
        " quantidades reconstruidas limitadas a zero na saida.")
    }
    saida <- data.frame(Localidade = tarefa$localidade, Data = tarefa$serie$Data,
      Real = tarefa$serie$Real, Variavel = variavel, Previsao_XGBOOST = NA_real_,
      stringsAsFactors = FALSE)
    indices <- match(periodos$datas_teste, saida$Data)
    if (anyNA(indices)) stop("Calendario da saida incompleto para o teste.")
    saida$Previsao_XGBOOST[indices] <- previsao$previsao
    list(dados = saida, tarefa = if (referencia) tarefa else NULL)
  }, error = function(e) {
    logar(tarefa$localidade, periodos, variavel, " indisponivel. ", conditionMessage(e))
    NULL
  })
  if (!is.null(resultado)) {
    logar(tarefa$localidade, periodos, variavel, " concluido em ",
      round(proc.time()[["elapsed"]] - inicio, 2L), " s.")
  }
  resultado
}

mapear_localidades_xgboost_multivariado <- function(tarefas, variavel, periodos,
    configuracao, covariavel, produtor, cluster) {
  if (is.null(cluster)) {
    return(lapply(tarefas, processar_localidade_xgboost_multivariado, variavel = variavel,
      periodos = periodos, configuracao = configuracao, covariavel = covariavel, produtor = produtor))
  }
  trabalhar <- function(tarefa, variavel, periodos, configuracao, covariavel) {
    controlador <- get(".frota_xgboost_multivariado", envir = globalenv(), inherits = FALSE)
    produtor <- get(".frota_xgboost_produtor", envir = globalenv(), inherits = FALSE)
    controlador$processar_localidade_xgboost_multivariado(tarefa, variavel, periodos,
      configuracao, covariavel, produtor)
  }
  # As funcoes ja estao carregadas nos workers. Enviar somente os dados da tarefa.
  environment(trabalhar) <- baseenv()
  parallel::parLapplyLB(cluster, tarefas, trabalhar, variavel = variavel, periodos = periodos,
    configuracao = configuracao, covariavel = covariavel, chunk.size = 1L)
}

# ---- 5. EXECUTAR AS RODADAS E GRAVAR NO PROCESSO PRINCIPAL ---------------------
executar_validacao_xgboost_multivariado <- function(config = config_xgboost_multivariado) {
  inicio <- proc.time()[["elapsed"]]
  opcoes <- options(OutDec = ".", frota.xgboost.apenas_funcoes = TRUE,
    frota.sarimax.apenas_funcoes = TRUE, frota.sarimax_multivariado.apenas_funcoes = TRUE)
  on.exit({
    options(opcoes)
    message("Tempo total da validacao multivariada XGBoost ", round(proc.time()[["elapsed"]] - inicio, 2L), " s.")
  }, add = TRUE)
  config <- utils::modifyList(config_xgboost_multivariado, config, keep.null = TRUE)
  for (campo in c("script_recortes", "script_sarimax", "script_sarimax_multivariado")) {
    arquivo <- config[[campo]]
    if (!is.character(arquivo) || length(arquivo) != 1L || is.na(arquivo) || !nzchar(arquivo)) {
      stop("Caminho invalido em ", campo, ".")
    }
    if (!file.exists(arquivo)) stop("Arquivo necessario ", arquivo, ".")
  }
  recortes <- new.env(parent = baseenv())
  source(config$script_recortes, local = recortes, encoding = "UTF-8")
  recortes$validar_arquivos_validacao(config)
  for (pacote in c("xgboost", "dplyr")) {
    if (!requireNamespace(pacote, quietly = TRUE)) {
      stop('Instale no R local com install.packages("', pacote, '", repos = "http://cran.rstudio.com/").')
    }
  }

  # Importar apenas as funcoes e configuracoes. As rotinas SARIMAX usadas aqui
  # preparam a serie mensal e a covariavel, com o mesmo Real das duas avaliacoes.
  produtor <- new.env(parent = globalenv())
  sarimax <- new.env(parent = globalenv())
  multivariada <- new.env(parent = globalenv())
  source(config$script_pre_compilacao, local = produtor, encoding = "UTF-8")
  source(config$script_sarimax, local = sarimax, encoding = "UTF-8")
  source(config$script_sarimax_multivariado, local = multivariada, encoding = "UTF-8")
  if (!is.function(produtor$criar_cluster_xgboost) || !is.function(produtor$prever_recursivo_xgboost) ||
      !"preditor" %in% names(formals(produtor$prever_recursivo_xgboost))) {
    stop("Use Previsoes_pre_compilacao/pre_compilar_xgboost.r revisao 6 ou compativel.")
  }
  configuracao <- produtor$config_xgboost_local
  if (!isTRUE(configuracao$diferenciacao == 1L)) stop("A validacao usa a primeira diferenca do produtor XGBoost.")
  configuracao$parametros$nthread <- 1L
  config$minimo_treino <- configuracao$minimo_treino
  if (is.null(config$variaveis)) config$variaveis <- multivariada$smv_variaveis
  if (is.null(config$atraso_publicacao_meses)) {
    config$atraso_publicacao_meses <- multivariada$config_sarimax_multivariado$atraso_publicacao_meses
  }
  config <- multivariada$smv_validar_config(config)
  rodadas <- recortes$definir_rodadas_validacao(config)

  dados <- sarimax$ler_dados_sarimax(config$entrada)
  periodo_base <- rodadas[[1L]] # Todas as rodadas compartilham inicio do treino e fim do teste.
  dados <- dados[dados$Data >= periodo_base$inicio_treino & dados$Data <= periodo_base$fim_teste, , drop = FALSE]
  if (!nrow(dados) || max(dados$Data) < tail(periodo_base$datas_teste, 1L)) {
    stop("A base deve incluir registros ate dezembro de 2025.")
  }
  chave <- data.frame(Localidade = sarimax$sarimax_chave_localidade(dados$LOCAL), Data = dados$Data)
  if (anyDuplicated(chave)) stop("A base deve ter uma linha por municipio e mes.")
  if (any(chave$Localidade == "PARA GERAL")) stop("A base deve conter somente linhas municipais.")
  mensais <- multivariada$smv_covariaveis_mensais(dados, config$variaveis)
  localidades <- sarimax$sarimax_localidades(dados, config$localidades)
  tarefas <- lapply(localidades, function(nome) list(localidade = nome,
    serie = sarimax$sarimax_serie_local(dados, nome, periodo_base)))

  # ---- INICIO DO PARALELISMO: inicializar o mesmo cluster para todas as janelas
  processos <- min(as.integer(config$processos), length(tarefas))
  cluster <- NULL
  if (processos > 1L) {
    arquivo <- normalizePath(config$script_controlador, winslash = "/", mustWork = TRUE)
    cluster <- produtor$criar_cluster_xgboost(processos, config$script_pre_compilacao)
    on.exit(try(parallel::stopCluster(cluster), silent = TRUE), add = TRUE)
    inicializar <- function(arquivo) {
      opcoes <- options(frota.xgboost_multivariado.apenas_funcoes = TRUE)
      on.exit(options(opcoes), add = TRUE)
      controlador <- new.env(parent = globalenv())
      source(arquivo, local = controlador, encoding = "UTF-8")
      assign(".frota_xgboost_multivariado", controlador, envir = globalenv())
      invisible(NULL)
    }
    environment(inicializar) <- baseenv()
    invisible(parallel::clusterCall(cluster, inicializar, arquivo))
  }
  # ---- FIM DA INICIALIZACAO. A fila por localidade roda em cada variante.
  message("Validacao multivariada XGBoost com ", processos, " processo(s) e ",
    length(tarefas), " localidade(s).")

  gravados <- character()
  for (ano in names(rodadas)) {
    periodos <- rodadas[[ano]]
    message("Janela ", ano, "–2025 com ", periodos$meses_teste, " meses. Treino ate ", periodos$fim_treino, ".")
    referencias <- Filter(Negate(is.null), mapear_localidades_xgboost_multivariado(tarefas, "REFERENCIA",
      periodos, configuracao, NULL, produtor, cluster))
    if (!length(referencias)) {
      message("Janela ", ano, " sem referencia valida. CSV anterior preservado.")
      next
    }
    partes <- lapply(referencias, `[[`, "dados")
    locais_treinados <- lapply(referencias, `[[`, "tarefa")
    for (variavel in config$variaveis) {
      # Uma trajetoria por variavel e corte, compartilhada pelas localidades.
      covariavel <- tryCatch(multivariada$smv_projetar_covariavel(mensais, variavel,
        periodos, config$atraso_publicacao_meses[[variavel]]), error = function(e) {
          message("Janela ", ano, " | ", variavel, " indisponivel. ", conditionMessage(e))
          NULL
        })
      if (is.null(covariavel)) next
      message(variavel, " | dados disponiveis ate ", covariavel$ultimo_disponivel)
      resultados <- Filter(Negate(is.null), mapear_localidades_xgboost_multivariado(locais_treinados,
        variavel, periodos, configuracao, covariavel, produtor, cluster))
      partes <- c(partes, lapply(resultados, `[[`, "dados"))
      message(variavel, " | ", length(resultados), " de ", length(locais_treinados), " localidades concluidas.")
    }
    saida <- do.call(rbind, partes)
    if (anyDuplicated(saida[c("Localidade", "Data", "Variavel")])) stop("Chave duplicada no CSV de validacao.")
    destino <- file.path(config$pasta_saida,
      recortes$nome_arquivo_validacao("XGBOOST", as.integer(ano), config$ano_fim_teste))
    produtor$gravar_csv_xgboost(saida, destino)
    gravados <- c(gravados, destino)
    message("CSV gravado em ", destino)
  }
  if (!length(gravados)) stop("Nenhuma janela foi gravada. Confira o console.")
  invisible(gravados)
}

if (!isTRUE(getOption("frota.xgboost_multivariado.apenas_funcoes", FALSE))) {
  executar_validacao_xgboost_multivariado()
}
