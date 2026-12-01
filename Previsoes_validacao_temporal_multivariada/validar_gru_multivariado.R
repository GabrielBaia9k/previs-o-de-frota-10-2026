# VALIDACAO-GRU-MULTIVARIADO-1
# Base: GitHub publicacao-codigo, 082d0c68c811598a97ca65ced1ce48c5527041e8.
# Executar somente no Windows/VS Code, na raiz do projeto.
# source("Previsoes_validacao_temporal_multivariada/validar_gru_multivariado.R",
#        encoding = "UTF-8")
# Usar o produtor GRU global 2 e o controlador validar_gru.r da mesma entrega.

# ---- 1. Configuracao e auxiliares compartilhados -----------------------------
config_gru_multivariado <- list(
  entrada = "data/dados_mensais_multivariados_unificados.csv",
  script_recortes = "previsoes_validacao_temporal/config_validacao_temporal.r",
  script_pre_compilacao = "Previsoes_pre_compilacao/pre_compilar_GRU_global.r",
  script_validacao_gru = "previsoes_validacao_temporal/validar_gru.r",
  script_sarimax = "Previsoes_pre_compilacao/pre_compilar_sarimax.r",
  script_sarimax_multivariado = "Previsoes_validacao_temporal_multivariada/validar_sarimax_multivariado.R",
  pasta_saida = "Previsoes_output/multivariada/validacao_temporal/GRU",
  inicio_treino = as.Date("2015-01-01"),
  anos_teste = 2021:2025,
  ano_fim_teste = 2025L,
  localidades = NULL, # Filtro de exportacao. O treinamento continua global.
  processos = 6L, # Teto de workers. 1L ainda usa um processo R dedicado.
  python = NULL,
  variaveis = NULL, # As cinco covariaveis do protocolo compartilhado.
  atraso_publicacao_meses = NULL # Dois meses por padrao, como nos outros modelos.
)

auxiliares_gru_multivariado <- function(config) {
  arquivos <- c(recortes = "script_recortes", validacao = "script_validacao_gru",
    sarimax = "script_sarimax", multivariada = "script_sarimax_multivariado")
  opcoes <- options(frota.validacao_gru.apenas_funcoes = TRUE,
    frota.sarimax.apenas_funcoes = TRUE, frota.sarimax_multivariado.apenas_funcoes = TRUE)
  on.exit(options(opcoes), add = TRUE)
  lapply(arquivos, function(campo) {
    arquivo <- config[[campo]]
    if (!is.character(arquivo) || length(arquivo) != 1L || is.na(arquivo) || !nzchar(arquivo)) {
      stop("Caminho invalido em ", campo, ".")
    }
    if (!file.exists(arquivo) || dir.exists(arquivo)) stop("Arquivo necessario: ", arquivo)
    ambiente <- new.env(parent = globalenv())
    source(arquivo, local = ambiente, encoding = "UTF-8")
    ambiente
  })
}

# ---- 2. Dados no pai. Mesma soma estadual e covariaveis dos demais modelos ----
ler_base_gru_multivariado <- function(config, periodos, auxiliares) {
  if (!requireNamespace("dplyr", quietly = TRUE)) {
    stop('Instale no R local: install.packages("dplyr", repos = "http://cran.rstudio.com/")')
  }
  sarimax <- auxiliares$sarimax
  dados <- sarimax$ler_dados_sarimax(config$entrada)
  dados <- dados[dados$Data >= periodos$inicio_treino & dados$Data <= periodos$fim_teste, , drop = FALSE]
  fim <- tail(periodos$datas_teste, 1L)
  if (!any(dados$Data == fim & is.finite(dados$QTD_VEICULO))) {
    stop("A base deve incluir registros conhecidos ate dezembro de 2025.")
  }
  chaves <- sarimax$sarimax_chave_localidade(dados$LOCAL)
  if (anyDuplicated(data.frame(Localidade = chaves, Data = dados$Data))) {
    stop("A base deve ter uma linha por municipio e mes.")
  }
  if (any(chaves == "PARA GERAL")) stop("A base de entrada deve conter somente linhas municipais.")
  dados$LOCAL <- dados$LOCAL[match(chaves, chaves)]
  covariaveis <- auxiliares$multivariada$smv_covariaveis_mensais(dados, config$variaveis)
  locais <- sarimax$sarimax_localidades(dados)
  mensal <- do.call(rbind, lapply(locais, function(localidade) {
    data.frame(Localidade = localidade, sarimax$sarimax_serie_local(dados, localidade, periodos))
  }))
  calendario <- seq(periodos$inicio_treino, fim, by = "month")
  cobertura <- tabulate(match(dados$Data, calendario), nbins = length(calendario))
  message("PARA (Geral): soma observada. ", min(cobertura), " a ", max(cobertura),
    " municipios com registro por mes, de ", length(unique(chaves)), " na base do recorte.")
  list(mensal = mensal, covariaveis = covariaveis)
}

# ---- 3. Uma trajetoria por covariavel em cada corte ---------------------------
preparar_trajetorias_gru_multivariado <- function(config, periodos, configuracao,
    mensais, auxiliares, produtor) {
  calendario <- seq(periodos$inicio_treino,
    as.Date(format(periodos$fim_treino, "%Y-%m-01")), by = "month")
  corte <- produtor$gru_corte_interno(calendario, configuracao)
  interno <- auxiliares$recortes$definir_periodos_validacao(list(
    inicio_treino = periodos$inicio_treino, fim_treino = corte$inicio_validacao - 1L,
    meses_teste = corte$n_validacao_teoricas))
  trajetorias <- list()
  projetar <- auxiliares$multivariada$smv_projetar_covariavel
  for (variavel in config$variaveis) {
    atraso <- config$atraso_publicacao_meses[[variavel]]
    trajetoria <- tryCatch(list(
      interna = projetar(mensais, variavel, interno, atraso),
      externa = projetar(mensais, variavel, periodos, atraso)), error = function(e) {
      produtor$gru_log(configuracao, "covariavel", variavel, ": ", conditionMessage(e))
      NULL
    })
    if (is.null(trajetoria)) next
    produtor$gru_log(configuracao, "covariavel", variavel, ": observada ate ",
      trajetoria$interna$ultimo_disponivel, " no corte interno e ",
      trajetoria$externa$ultimo_disponivel, " no corte externo.")
    trajetorias[[variavel]] <- trajetoria
  }
  trajetorias
}

# ---- 4. Preparar tarefas e distribuir origens inteiras em PSOCK --------------
executar_validacao_gru_multivariado <- function(config = config_gru_multivariado) {
  inicio <- proc.time()[["elapsed"]]; cluster <- NULL
  opcoes <- options(OutDec = ".")
  on.exit({
    if (!is.null(cluster)) try(parallel::stopCluster(cluster), silent = TRUE)
    options(opcoes)
    message("TEMPO TOTAL DA VALIDACAO MULTIVARIADA GRU: ",
      round(proc.time()[["elapsed"]] - inicio, 2L), " s.")
    flush.console()
  }, add = TRUE)

  config <- utils::modifyList(config_gru_multivariado, config, keep.null = TRUE)
  auxiliares <- auxiliares_gru_multivariado(config)
  recortes <- auxiliares$recortes
  recortes$validar_arquivos_validacao(config)
  validacao <- auxiliares$validacao
  produtor <- tryCatch(validacao$vlg_carregar_produtor(config$script_pre_compilacao),
    error = function(e) stop(conditionMessage(e), "\nCopie juntos os tres scripts desta entrega GRU.", call. = FALSE))
  if (!identical(produtor$gru_versao, "GRU-GLOBAL-2-MULTIVARIADO") ||
      !is.function(produtor$gru_corte_interno) ||
      !"trajetorias" %in% names(formals(produtor$calcular_origem_gru))) {
    stop("Atualize ", config$script_pre_compilacao, " para a revisao GRU-GLOBAL-2-MULTIVARIADO.")
  }
  configuracao <- produtor$config_gru_global
  configuracao$entrada <- config$entrada
  configuracao$script_pre_compilacao <- config$script_pre_compilacao
  configuracao$salvar_historicos <- FALSE
  configuracao$passos_futuro <- 0L
  configuracao$threads_treino <- 1L
  if (!is.null(config$python)) configuracao$python <- config$python
  config$minimo_treino <- configuracao$minimo_treino
  multivariada <- auxiliares$multivariada
  if (is.null(config$variaveis)) config$variaveis <- multivariada$smv_variaveis
  if (is.null(config$atraso_publicacao_meses)) {
    config$atraso_publicacao_meses <- multivariada$config_sarimax_multivariado$atraso_publicacao_meses
  }
  config <- multivariada$smv_validar_config(config)
  rodadas <- recortes$definir_rodadas_validacao(config)

  # 4.1. Resolver destinos no pai e proteger os CSVs univariados.
  nomes <- vapply(as.integer(names(rodadas)), function(ano) {
    recortes$nome_arquivo_validacao("GRU", ano, config$ano_fim_teste)
  }, character(1L))
  destinos <- stats::setNames(file.path(config$pasta_saida, nomes), names(rodadas))
  protegidos <- c(config$entrada, config$script_pre_compilacao,
    produtor$config_gru_global$saida, produtor$config_gru_global$historico_perdas,
    file.path(validacao$config_validacao_gru$pasta_saida, nomes))
  canonicos <- vapply(destinos, validacao$vlg_caminho_canonico, character(1L))
  if (anyDuplicated(canonicos) || any(dir.exists(destinos)) ||
      (file.exists(config$pasta_saida) && !dir.exists(config$pasta_saida)) ||
      any(canonicos %in% vapply(protegidos, validacao$vlg_caminho_canonico, character(1L)))) {
    stop("Use uma pasta de saida distinta da producao e da validacao univariada.")
  }

  # 4.2. O teste observado fica no pai. Cada tarefa recebe o treino permitido,
  # as datas do horizonte e somente as trajetorias causais das covariaveis.
  base <- ler_base_gru_multivariado(config, rodadas[[1L]], auxiliares)
  mensal <- produtor$gru_validar_mensal(base$mensal)
  configuracao$localidades <- if (!is.null(config$localidades)) {
    produtor$gru_localidades(mensal, config$localidades)
  }
  falhas <- character()
  tarefas <- lapply(names(rodadas), function(ano) {
    p <- rodadas[[ano]]
    cfg <- utils::modifyList(configuracao, list(inicio_treino = p$inicio_treino,
      fim_treino = p$fim_treino, meses_teste = p$meses_teste, saida = destinos[[ano]]))
    tryCatch({
      trajetorias <- preparar_trajetorias_gru_multivariado(config, p, cfg,
        base$covariaveis, auxiliares, produtor)
      treino <- mensal[mensal$Data >= p$inicio_treino & mensal$Data <= p$fim_treino,
        c("Localidade", "Data", "Real"), drop = FALSE]
      produtor$gru_log(cfg, "validacao", p$meses_teste, " meses de teste; referencia e ",
        length(trajetorias), " trajetorias candidatas.")
      list(ano = ano, config = cfg, treino_mensal = treino, trajetorias = trajetorias)
    }, error = function(e) {
      falhas <<- c(falhas, paste0(ano, ": ", conditionMessage(e)))
      message("Origem ", ano, " indisponivel: ", conditionMessage(e), ". CSV anterior preservado.")
      NULL
    })
  })
  tarefas <- Filter(Negate(is.null), tarefas)
  if (!length(tarefas)) stop("Nenhuma origem GRU disponivel. Consulte o console.")

  # 4.3. Um processo por origem em execucao, uma thread por processo.
  python <- produtor$resolver_python_gru(configuracao)
  for (i in seq_along(tarefas)) tarefas[[i]]$config$python <- python
  processos <- min(as.integer(config$processos), length(tarefas))
  message("GRU multivariado: ", processos, " worker(s) PSOCK para ", length(tarefas),
    " origens; variantes sequenciais em cada worker.")
  cluster <- produtor$criar_cluster_gru(processos, config$script_pre_compilacao,
    raiz = getwd(), python = python, threads = 1L)
  trabalhar <- function(tarefa) {
    inicio <- proc.time()[["elapsed"]]
    produtor <- get(".frota_gru_produtor", envir = globalenv(), inherits = FALSE)
    erro <- NULL
    resultado <- tryCatch({
      calculado <- produtor$calcular_origem_gru(tarefa$config, tarefa$treino_mensal, tarefa$trajetorias)
      calculado[c("previsoes", "localidades_treino", "avisos")]
    }, error = function(e) {
      erro <<- conditionMessage(e)
      produtor$gru_log(tarefa$config, "validacao", "origem falhou: ", erro)
      NULL
    })
    list(ano = tarefa$ano, resultado = resultado, erro = erro, pid = Sys.getpid(),
      segundos = unname(proc.time()[["elapsed"]] - inicio))
  }
  environment(trabalhar) <- baseenv()
  calculados <- parallel::parLapplyLB(cluster, tarefas, trabalhar, chunk.size = 1L)
  try(parallel::stopCluster(cluster), silent = TRUE)
  cluster <- NULL
  # ---- Fim da fila paralela --------------------------------------------------

  # ---- 5. Juntar Real e gravar os CSVs no pai ---------------------------------
  gravados <- character()
  for (i in seq_along(calculados)) {
    calculado <- calculados[[i]]
    ano <- calculado$ano
    resultado <- calculado$resultado
    destino <- destinos[[ano]]
    gravado <- tryCatch({
      if (!is.null(calculado$erro)) stop(calculado$erro)
      pred <- resultado$previsoes
      if (!"REFERENCIA" %in% pred$Variavel ||
          any(!pred$Variavel %in% c("REFERENCIA", config$variaveis))) {
        stop("Previsoes mensais sem referencia ou com variantes desconhecidas.")
      }
      for (aviso in unique(resultado$avisos)) message("[Origem ", ano, "] ", aviso)
      cobertura <- table(unique(pred[c("Localidade", "Variavel")])$Variavel)
      faltantes <- setdiff(config$variaveis, names(cobertura))
      if (length(faltantes)) {
        ausencias <- paste("Variantes indisponiveis:", paste(faltantes, collapse = ", "))
        if (file.exists(destino)) stop(ausencias)
        message("Origem ", ano, " | ", ausencias)
      }
      csv <- produtor$compor_csv_gru(mensal, pred, tarefas[[i]]$config)
      produtor$gravar_csv_gru(csv, destino)
      message("Origem ", ano, " | PID ", calculado$pid, " | ", round(calculado$segundos, 1L),
        " s | ", length(resultado$localidades_treino), " identidades no ajuste | ",
        paste(names(cobertura), as.integer(cobertura), sep = "=", collapse = ", "),
        " localidades | CSV gravado em ", destino)
      TRUE
    }, error = function(e) {
      falhas <<- c(falhas, paste0(ano, ": ", conditionMessage(e)))
      message("Origem ", ano, " nao concluida: ", conditionMessage(e), ". CSV anterior preservado.")
      FALSE
    })
    if (gravado) gravados <- c(gravados, destino)
  }
  if (!length(gravados)) stop("Nenhuma origem GRU concluida. Consulte o console.")
  if (length(falhas)) warning(paste(falhas, collapse = "\n"), call. = FALSE)
  invisible(gravados)
}

if (!isTRUE(getOption("frota.gru_multivariado.apenas_funcoes", FALSE))) {
  executar_validacao_gru_multivariado()
}
