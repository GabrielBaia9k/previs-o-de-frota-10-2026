# VALIDACAO-SARIMAX-MULTIVARIADO-1
# Windows/VS Code, na raiz do projeto:
# source("Previsoes_validacao_temporal_multivariada/validar_sarimax_multivariado.R",encoding = "UTF-8")
# Cada rodada grava previsoes mensais da referencia e de uma variavel por vez.
# O Shiny calcula os erros a partir do Real e da previsao.

# ---- 1. Configuracao do experimento -----------------------------------------
smv_variaveis <- c("GASOLINA_C_M3", "OLEO_DIESEL_M3", "ETANOL_HIDRATADO_M3",
  "JUROS_AQUISICAO_VEICULOS_PF_AM", "IBCR_PA_DIF1_MENSAL")

config_sarimax_multivariado <- list(
  entrada = "data/dados_mensais_multivariados_unificados.csv",
  script_recortes = "previsoes_validacao_temporal/config_validacao_temporal.r",
  script_pre_compilacao = "Previsoes_pre_compilacao/pre_compilar_sarimax.r",
  script_controlador = "Previsoes_validacao_temporal_multivariada/validar_sarimax_multivariado.R",
  pasta_saida = "Previsoes_output/multivariada/validacao_temporal/SARIMAX",
  inicio_treino = as.Date("2015-01-01"),
  anos_teste = 2021:2025,
  ano_fim_teste = 2025L,
  localidades = NULL, # NULL inclui municipios e PARA (Geral).
  variaveis = smv_variaveis,
  minimo_treino = 24L,
  processos = 6L, # 1 executa em sequencia, sem criar PSOCK.
  # A base nao traz datas historicas de publicacao nem versoes originais.
  # Supor disponibilidade no fim do segundo mes apos o de referencia.
  # Ex.: no corte de dezembro, usar observacoes ate outubro.
  atraso_publicacao_meses = stats::setNames(rep(2L, length(smv_variaveis)), smv_variaveis)
)

smv_validar_config <- function(config) {
  inteiro <- function(x, minimo, maximo) {
    is.numeric(x) && length(x) == 1L && is.finite(x) &&
      x == floor(x) && x >= minimo && x <= maximo
  }
  if (!inteiro(config$processos, 1L, 6L) || !inteiro(config$minimo_treino, 24L, .Machine$integer.max)) {
    stop("Use 1 a 6 processos e minimo_treino de pelo menos 24 meses.")
  }
  if (!inteiro(config$ano_fim_teste, 2025L, 2025L) ||
      !length(config$anos_teste) || any(!config$anos_teste %in% 2021:2025)) {
    stop("Selecione as janelas entre 2021 e 2025, com fim em dezembro de 2025.")
  }
  if (!is.character(config$variaveis) || !length(config$variaveis) ||
      anyDuplicated(config$variaveis) || any(!config$variaveis %in% smv_variaveis)) {
    stop("Selecione as variaveis em smv_variaveis.")
  }
  config$variaveis <- smv_variaveis[smv_variaveis %in% config$variaveis]
  atrasos <- config$atraso_publicacao_meses[config$variaveis]
  if (!is.numeric(atrasos) || length(atrasos) != length(config$variaveis) ||
      any(!is.finite(atrasos) | atrasos < 0 | atrasos != floor(atrasos) |
        atrasos > .Machine$integer.max - 2L)) {
    stop("Informe um atraso inteiro nao negativo para cada variavel selecionada.")
  }
  config
}

# ---- 2. Preparacao da base mensal -------------------------------------------
# O CSV ja tem os registros de todas as categorias em uma linha por municipio
# e mes. Para o estado, somar apenas os registros. Cada covariavel e comum aos
# municipios e tem um unico valor por mes.
smv_covariaveis_mensais <- function(dados, variaveis) {
  faltantes <- setdiff(variaveis, names(dados))
  if (length(faltantes)) stop("Colunas ausentes: ", paste(faltantes, collapse = ", "))
  por_mes <- split(seq_len(nrow(dados)), dados$Data)
  mensais <- data.frame(Data = as.Date(names(por_mes)))
  for (variavel in variaveis) {
    original <- dados[[variavel]]
    valores <- suppressWarnings(as.numeric(original))
    if (any(!is.na(original) & !is.finite(valores))) stop("Valor invalido em ", variavel)
    mensais[[variavel]] <- vapply(por_mes, function(i) {
      unicos <- unique(valores[i][is.finite(valores[i])])
      if (length(unicos) > 1L) {
        stop("Valores diferentes de ", variavel, " no mes ", dados$Data[i[1L]])
      }
      if (length(unicos)) unicos[1L] else NA_real_
    }, numeric(1))
  }
  mensais
}

# ---- 3. Trajetoria da variavel disponivel no corte --------------------------
smv_projetar_covariavel <- function(mensais, variavel, periodos, atraso) {
  if (atraso >= periodos$meses_treino) stop("O atraso de publicacao cobre toda a janela de treino.")
  ultimo_disponivel <- seq(periodos$inicio_teste, by = "-1 month",
    length.out = as.integer(atraso) + 2L)[as.integer(atraso) + 2L]
  disponiveis <- mensais$Data >= periodos$inicio_treino & mensais$Data <= ultimo_disponivel &
    is.finite(mensais[[variavel]])
  observados <- mensais[disponiveis, c("Data", variavel), drop = FALSE]
  if (!nrow(observados)) stop("Sem observacoes disponiveis no corte para ", variavel)
  observados <- observados[order(observados$Data), , drop = FALSE]

  datas_treino <- seq(periodos$inicio_treino,
    as.Date(format(periodos$fim_treino, "%Y-%m-01")), by = "month")
  datas <- c(datas_treino, periodos$datas_teste)
  valores <- observados[[variavel]][match(datas, observados$Data)]
  estimar <- datas > ultimo_disponivel
  # A estimativa tambem cobre a cauda do treino cujo regressor ainda nao
  # havia sido publicado no corte, mantendo o mesmo treino de Real da referencia.
  if (variavel == "JUROS_AQUISICAO_VEICULOS_PF_AM") {
    valores[estimar] <- tail(observados[[variavel]], 1L)
  } else {
    por_mes <- split(observados[[variavel]], format(observados$Data, "%m"))
    regra <- if (variavel == "IBCR_PA_DIF1_MENSAL") mean else function(x) tail(x, 1L)
    perfil <- vapply(por_mes, regra, numeric(1))
    valores[estimar] <- unname(perfil[format(datas[estimar], "%m")])
  }
  # Lacunas historicas e meses sem perfil aparecem como NA. O bloco de xreg
  # exige valor finito para cada data utilizada, sem compactar o calendario.
  list(Data = datas, Valor = valores, ultimo_disponivel = ultimo_disponivel)
}

# ---- 4. Busca de ordens e ajuste de referencia ------------------------------
smv_prever <- function(modelo, xreg_teste, horizonte) {
  valores <- as.numeric(forecast::forecast(modelo, xreg = xreg_teste, h = horizonte)$mean)
  if (length(valores) != horizonte || any(!is.finite(valores))) {
    stop("Previsao SARIMAX com valores nao finitos ou horizonte incorreto.")
  }
  valores
}

smv_ajustar_referencia <- function(serie, xreg_treino, xreg_teste, horizonte) {
  # Politica da referencia publicada: busca principal com log e busca
  # simplificada como fallback. A ordem e a transformacao escolhidas viajam
  # como especificacao leve para os ajustes com variavel.
  ajustar <- function(simplificado) {
    argumentos <- list(y = serie, xreg = xreg_treino, seasonal = TRUE, D = 1,
      stepwise = simplificado, approximation = simplificado)
    if (!simplificado) argumentos$lambda <- 0
    modelo <- do.call(forecast::auto.arima, argumentos)
    previsao <- smv_prever(modelo, xreg_teste, horizonte)
    ordem <- forecast::arimaorder(modelo)
    sazonal <- unname(ordem[c("P", "D", "Q")])
    sazonal[is.na(sazonal)] <- 0L
    especificacao <- list(ordem = unname(ordem[c("p", "d", "q")]),
      sazonal = sazonal, lambda = modelo$lambda,
      media = "intercept" %in% names(stats::coef(modelo)),
      deriva = "drift" %in% names(stats::coef(modelo)))
    list(previsao = previsao, especificacao = especificacao)
  }
  tryCatch(ajustar(FALSE), error = function(e) {
    message("Busca principal falhou. Usando busca simplificada: ", conditionMessage(e))
    ajustar(TRUE)
  })
}

smv_preparar_treino <- function(tarefa, periodos, minimo_treino) {
  historico <- tarefa$historico[tarefa$historico$Data <= periodos$fim_teste, , drop = FALSE]
  treino <- historico[historico$Data <= periodos$fim_treino, , drop = FALSE]
  conhecidos <- which(is.finite(treino$Real))
  if (length(conhecidos) < minimo_treino) stop("Treino com menos de ", minimo_treino, " meses conhecidos.")
  treino <- treino[seq.int(conhecidos[1L], nrow(treino)), , drop = FALSE]
  inicio <- c(as.integer(format(treino$Data[1L], "%Y")), as.integer(format(treino$Data[1L], "%m")))
  serie <- stats::ts(treino$Real, start = inicio, frequency = 12L)
  dummy <- function(datas) as.numeric(datas >= as.Date("2013-01-01") & datas <= as.Date("2017-12-31"))
  indicador <- dummy(treino$Data)
  base_treino <- base_teste <- NULL
  if (length(unique(indicador[is.finite(treino$Real)])) > 1L) {
    base_treino <- cbind(Indicador_2013_2017 = indicador)
    base_teste <- cbind(Indicador_2013_2017 = dummy(periodos$datas_teste))
  }
  list(localidade = tarefa$localidade, historico = historico, datas_treino = treino$Data,
    serie = serie, base_treino = base_treino, base_teste = base_teste)
}

# =============================================================================
# 5. INSERCAO DA VARIAVEL EXPLICATIVA NO SARIMAX (xreg)
#
#   TREINO: dados mensais alinhados ao Real, na representacao do CSV.
#   TESTE:  valores da variavel projetados usando apenas dados do corte.
#   Cada ajuste acrescenta UMA coluna a indicadora de 2013–2017, se presente.
#   Mesmos nomes e mesma ordem nas duas matrizes. O coeficiente da variavel
#   e estimado no ajuste SARIMAX. Os coeficientes de correlacao nao entram.
# =============================================================================
smv_ajustar_variante <- function(treino, periodos, covariavel, variavel) {
  x_treino <- covariavel$Valor[match(treino$datas_treino, covariavel$Data)]
  x_teste <- covariavel$Valor[match(periodos$datas_teste, covariavel$Data)]
  if (any(!is.finite(c(x_treino, x_teste)))) {
    stop("Variavel sem valor em um mes utilizado no treino ou teste.")
  }
  if (length(unique(x_treino[is.finite(treino$serie)])) < 2L) {
    stop("Variavel constante nos meses de treino conhecidos.")
  }
  somar_coluna <- function(base, valores) {
    cbind(base, matrix(valores, ncol = 1L, dimnames = list(NULL, variavel)))
  }
  xreg_treino <- somar_coluna(treino$base_treino, x_treino) # Indicadora + variavel da rodada.
  xreg_teste <- somar_coluna(treino$base_teste, x_teste)   # Indicadora + valores projetados.

  ordem <- treino$especificacao
  # Arima recebe a estrutura da referencia, mas ajusta todos os coeficientes
  # de novo. Passar model=... reaproveitaria coeficientes do modelo anterior.
  modelo <- forecast::Arima(treino$serie, xreg = xreg_treino,
    order = ordem$ordem, seasonal = list(order = ordem$sazonal, period = 12L),
    lambda = ordem$lambda, include.mean = ordem$media, include.drift = ordem$deriva)
  smv_prever(modelo, xreg_teste, periodos$meses_teste)
}

# ---- 6. Tarefas por localidade e gravacao pelo processo principal ------------
smv_processar_localidade <- function(tarefa, variavel, periodos, minimo_treino, covariavel, logar) {
  logar(tarefa$localidade, periodos, variavel, " iniciado")
  resultado <- tryCatch({
    if (variavel == "REFERENCIA") {
      tarefa <- smv_preparar_treino(tarefa, periodos, minimo_treino)
      ref <- smv_ajustar_referencia(tarefa$serie, tarefa$base_treino, tarefa$base_teste,
        periodos$meses_teste)
      tarefa$especificacao <- ref$especificacao
      previsao <- ref$previsao
    } else {
      previsao <- smv_ajustar_variante(tarefa, periodos, covariavel, variavel)
    }
    saida <- data.frame(Localidade = tarefa$localidade, Data = tarefa$historico$Data,
      Real = tarefa$historico$Real, Variavel = variavel, Previsao_SARIMAX = NA_real_,
      stringsAsFactors = FALSE)
    indices <- match(periodos$datas_teste, saida$Data)
    if (anyNA(indices)) stop("Calendario da saida nao cobre a janela de teste.")
    saida$Previsao_SARIMAX[indices] <- previsao
    list(dados = saida, tarefa = if (variavel == "REFERENCIA") tarefa else NULL)
  }, error = function(e) {
    logar(tarefa$localidade, periodos, variavel, " indisponivel: ", conditionMessage(e))
    NULL
  })
  if (!is.null(resultado)) logar(tarefa$localidade, periodos, variavel, " concluido")
  resultado
}

smv_mapear <- function(tarefas, variavel, periodos, minimo, covariavel, produtor, cluster) {
  if (is.null(cluster)) {
    return(lapply(tarefas, smv_processar_localidade, variavel = variavel, periodos = periodos,
      minimo_treino = minimo, covariavel = covariavel, logar = produtor$sarimax_log_progresso))
  }
  trabalhar <- function(tarefa, variavel, periodos, minimo, covariavel) {
    controlador <- get(".frota_smv_controlador", envir = globalenv(), inherits = FALSE)
    produtor <- get(".frota_sarimax_produtor", envir = globalenv(), inherits = FALSE)
    controlador$smv_processar_localidade(tarefa, variavel, periodos, minimo, covariavel,
      produtor$sarimax_log_progresso)
  }
  environment(trabalhar) <- baseenv()
  parallel::parLapplyLB(cluster, tarefas, trabalhar, variavel = variavel, periodos = periodos,
    minimo = minimo, covariavel = covariavel, chunk.size = 1L)
}

executar_validacao_sarimax_multivariado <- function(config = config_sarimax_multivariado) {
  inicio <- proc.time()[["elapsed"]]
  opcoes <- options(OutDec = ".", frota.sarimax.apenas_funcoes = TRUE)
  on.exit(options(opcoes), add = TRUE)
  config <- smv_validar_config(utils::modifyList(config_sarimax_multivariado, config, keep.null = TRUE))
  for (pacote in c("forecast", "dplyr")) {
    if (!requireNamespace(pacote, quietly = TRUE)) {
      stop('Instale no R local: install.packages("', pacote, '", repos = "http://cran.rstudio.com/")')
    }
  }
  recortes <- new.env(parent = baseenv())
  source(config$script_recortes, local = recortes, encoding = "UTF-8")
  recortes$validar_arquivos_validacao(config)
  rodadas <- recortes$definir_rodadas_validacao(config)
  produtor <- new.env(parent = globalenv())
  source(config$script_pre_compilacao, local = produtor, encoding = "UTF-8")

  dados <- produtor$ler_dados_sarimax(config$entrada)
  localidades <- produtor$sarimax_localidades(dados, config$localidades)
  p <- rodadas[[1L]]
  dados <- dados[dados$Data >= p$inicio_treino & dados$Data <= p$fim_teste, , drop = FALSE]
  if (!nrow(dados) || max(dados$Data) < as.Date(format(p$fim_teste, "%Y-%m-01"))) {
    stop("A base deve incluir registros ate dezembro de 2025.")
  }
  chave <- data.frame(Localidade = produtor$sarimax_chave_localidade(dados$LOCAL), Data = dados$Data)
  if (anyDuplicated(chave)) stop("A base deve ter uma linha por municipio e mes.")
  if (any(chave$Localidade == "PARA GERAL")) stop("A base de entrada deve conter somente linhas municipais.")
  mensais <- smv_covariaveis_mensais(dados, config$variaveis)
  tarefas <- lapply(localidades, function(nome) list(localidade = nome,
    historico = produtor$sarimax_serie_local(dados, nome, p)))

  cluster <- NULL
  processos <- min(as.integer(config$processos), length(tarefas))
  if (processos > 1L) {
    arquivo <- normalizePath(config$script_controlador, winslash = "/", mustWork = TRUE)
    cluster <- produtor$criar_cluster_sarimax(processos, config$script_pre_compilacao)
    on.exit(try(parallel::stopCluster(cluster), silent = TRUE), add = TRUE)
    inicializar <- function(arquivo) {
      op <- options(frota.sarimax_multivariado.apenas_funcoes = TRUE)
      on.exit(options(op), add = TRUE)
      e <- new.env(parent = globalenv())
      source(arquivo, local = e, encoding = "UTF-8")
      assign(".frota_smv_controlador", e, envir = globalenv())
      invisible(NULL)
    }
    environment(inicializar) <- baseenv()
    invisible(parallel::clusterCall(cluster, inicializar, arquivo))
  }
  message("Validacao multivariada SARIMAX, ", processos, " processo(s), ",
    length(tarefas), " localidade(s).")

  gravados <- character()
  for (ano in names(rodadas)) {
    periodos <- rodadas[[ano]]
    message("Janela ", ano, "–2025. Treino ate ", periodos$fim_treino, ".")
    referencias <- Filter(Negate(is.null), smv_mapear(tarefas, "REFERENCIA", periodos,
      config$minimo_treino, NULL, produtor, cluster))
    if (!length(referencias)) {
      message("Janela ", ano, " sem referencia valida. CSV anterior preservado.")
      next
    }
    partes <- lapply(referencias, `[[`, "dados")
    locais_treinados <- lapply(referencias, `[[`, "tarefa")
    for (variavel in config$variaveis) {
      covariavel <- tryCatch(smv_projetar_covariavel(mensais, variavel, periodos,
        config$atraso_publicacao_meses[[variavel]]), error = function(e) {
          message("Janela ", ano, " | ", variavel, ": ", conditionMessage(e))
          NULL
        })
      if (is.null(covariavel)) next
      message(variavel, " | dados disponiveis no corte ate ", covariavel$ultimo_disponivel)
      resultados <- Filter(Negate(is.null), smv_mapear(locais_treinados, variavel, periodos,
        config$minimo_treino, covariavel, produtor, cluster))
      message(variavel, " | ", length(resultados), " de ", length(locais_treinados), " localidades.")
      partes <- c(partes, lapply(resultados, `[[`, "dados"))
    }
    destino <- file.path(config$pasta_saida,
      recortes$nome_arquivo_validacao("SARIMAX", as.integer(ano), config$ano_fim_teste))
    saida <- do.call(rbind, partes)
    if (anyDuplicated(saida[c("Localidade", "Data", "Variavel")])) stop("Chave duplicada na saida.")
    produtor$gravar_csv_sarimax(saida, destino)
    gravados <- c(gravados, destino)
    message("CSV: ", destino)
  }
  if (!length(gravados)) stop("Nenhuma janela foi gravada; confira o console.")
  message("Tempo total: ", round(proc.time()[["elapsed"]] - inicio, 1L), " s.")
  invisible(gravados)
}

if (!isTRUE(getOption("frota.sarimax_multivariado.apenas_funcoes", FALSE))) {
  executar_validacao_sarimax_multivariado()
}
