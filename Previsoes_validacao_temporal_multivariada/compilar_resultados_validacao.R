# ==============================================================================
# Prepara os CSVs da validação multivariada para o painel Shiny.
# Execute na raiz do projeto, depois de gerar ou atualizar as previsões.
# Rscript --vanilla Previsoes_validacao_temporal_multivariada/compilar_resultados_validacao.R
# Também pode ser executado com source(), encoding = "UTF-8".
# ==============================================================================

source(file.path("modulos", "previsoes_dados.R"), local = TRUE, encoding = "UTF-8")

config_resultados_validacao <- list(
  previsoes_dir = file.path("Previsoes_output", "multivariada"),
  pasta_saida = file.path("Previsoes_output", "multivariada", "painel_validacao")
)

# 1. Controlar as fontes da compilação.
cv_assinaturas_fontes <- function(caminhos) {
  presentes <- file.exists(caminhos) & !dir.exists(caminhos)
  assinaturas <- rep(NA_character_, length(caminhos))
  assinaturas[presentes] <- unname(tools::md5sum(caminhos[presentes]))
  assinaturas
}

# 2. Calcular os dois modos de avaliação e materializar a localidade.
cv_preparar_localidade <- function(carregado) {
  localidade <- carregado$dados$Localidade[1L]
  chave <- pt_chave_localidade(localidade)
  modos <- c("comum", "individual")
  rodadas <- stats::setNames(lapply(modos, function(modo) {
    avaliacao <- pm_avaliar_validacao_variantes(carregado, localidade, modo)
    list(ano_teste = carregado$ano_teste, ano_fim_teste = carregado$ano_fim_teste,
      inicio_teste = carregado$inicio_teste, fim_teste = carregado$fim_teste,
      meses_teste = carregado$meses_teste, localidade = localidade, avaliacao = avaliacao)
  }), modos)
  avaliacao <- rodadas$comum$avaliacao
  tem_previsao <- nrow(avaliacao$projecoes) > 0L
  metricas <- do.call(rbind, lapply(rodadas, function(rodada) {
    a <- rodada$avaliacao
    tabela <- pt_exportar_metricas_validacao(list(rodada))
    tabela$Chave_localidade <- chave
    tabela$Tem_previsao <- tem_previsao
    tabela$Meses_pareados <- a$cobertura$Meses_pareados[match(tabela$Variavel, a$cobertura$Variavel)]
    tabela$Meses_comuns <- a$meses_validos
    tabela$Meses_avaliados_rodada <- length(unique(a$mensal$Data[a$mensal$Usado_metricas]))
    tabela$Avisos_rodada <- paste(a$avisos, collapse = "\n")
    tabela
  }))

  mensal <- pt_exportar_previsoes_validacao(list(rodadas$comum))
  mensal$Chave_localidade <- chave
  individual <- pt_exportar_previsoes_validacao(list(rodadas$individual))
  if (!identical(mensal[c("Variavel", "Data")], individual[c("Variavel", "Data")])) {
    stop("Os modos de avaliação produziram calendários diferentes para ", localidade, ".")
  }
  mensal$Usado_individual <- individual$Usado_metricas
  inicio <- mensal[mensal$Horizonte <= pm_horizonte_validacao, c(
    "Chave_localidade", "Variavel", "Data", "Horizonte", "Real", "Previsao",
    "Erro", "Erro_absoluto", "Usado_metricas", "Usado_individual"), drop = FALSE]

  # A grade de exibição conserva o histórico e as lacunas até o mês 12.
  visiveis <- unique(inicio$Variavel[is.finite(inicio$Previsao)])
  pontos <- NULL
  janela <- rep(as.Date(NA_character_), 2L)
  if (length(visiveis)) {
    projecoes <- inicio[inicio$Variavel %in% visiveis, , drop = FALSE]
    reais <- pt_reais_projecao(
      avaliacao$completos[avaliacao$completos$Data <= avaliacao$fim_avaliacao, , drop = FALSE],
      localidade)
    ordem <- c(pm_ordem_variantes, sort(setdiff(visiveis, pm_ordem_variantes)))
    grafico <- pt_preparar_grafico_projecoes(projecoes, reais, "Variavel", ordem)
    pontos <- cbind(Chave_localidade = chave, grafico$pontos)
    janela <- grafico$janela
    visiveis <- intersect(ordem, visiveis)
  }
  indice <- data.frame(Localidade = localidade, Chave_localidade = chave,
    Tem_previsao = tem_previsao, Series_grafico = paste(visiveis, collapse = "|"),
    Real_grafico = "Real" %in% names(pontos),
    Inicio_grafico = janela[1L], Fim_grafico = janela[2L],
    Inicio_avaliacao = avaliacao$inicio_avaliacao, Fim_avaliacao = avaliacao$fim_avaliacao,
    Corte_treino = avaliacao$fim_treino, Meses_avaliacao = avaliacao$meses_avaliacao)
  list(indice = indice, metricas = metricas, grafico = pontos, erros = inicio,
    previsoes = if (tem_previsao) mensal else NULL)
}

# 3. Consolidar as cinco origens de cada algoritmo e preparar os ganhos anuais.
cv_compilar_resumo <- function(metricas) {
  metricas <- metricas[metricas$Tem_previsao, , drop = FALSE]
  grupos <- split(metricas, list(metricas$Chave_localidade, metricas$Periodo_metricas), drop = TRUE)
  dplyr::bind_rows(lapply(grupos, function(dados) {
    resumo <- pm_resumir_validacao_cruzada(dados)
    cobertura <- unique(dados[c("Ano_inicio_teste", "Meses_avaliados_rodada")])
    origens <- cobertura$Ano_inicio_teste[cobertura$Meses_avaliados_rodada > 0L]
    resumo$Modelo <- dados$Modelo[1L]
    resumo$Localidade <- dados$Localidade[1L]
    resumo$Chave_localidade <- dados$Chave_localidade[1L]
    resumo$Periodo_metricas <- dados$Periodo_metricas[1L]
    resumo$N_rodadas_com_avaliacao <- length(origens)
    resumo$N_meses_com_avaliacao <- sum(cobertura$Meses_avaliados_rodada)
    resumo$Total_rodadas <- length(pm_anos_validacao)
    resumo$Total_meses <- pm_horizonte_validacao * length(pm_anos_validacao)
    resumo$Rodadas_sem_avaliacao <- paste(setdiff(pm_anos_validacao, origens), collapse = ", ")
    resumo$Janelas_exportacao <- paste(sort(cobertura$Ano_inicio_teste), collapse = ", ")
    for (ano in pm_anos_validacao) {
      parte <- dados[dados$Ano_inicio_teste == ano, , drop = FALSE]
      resumo[[paste0("Ganho_", ano)]] <- parte$Ganho_MAE_pct[match(resumo$Variavel, parte$Variavel)]
    }
    resumo
  }))
}

cv_gravar_tabela <- function(tabela, arquivo, chave) {
  if (!nrow(tabela)) return(invisible(NULL))
  if (anyDuplicated(tabela[chave])) {
    stop("Linhas duplicadas em ", basename(arquivo), ".", call. = FALSE)
  }
  utils::write.csv(tabela, arquivo, row.names = FALSE, fileEncoding = "UTF-8", na = "")
}

# 4. Ler cada rodada uma vez e publicar um lote somente após gravar as tabelas.
executar_compilacao_resultados_validacao <- function(config = config_resultados_validacao) {
  opcoes_anteriores <- options(OutDec = ".")
  on.exit(options(opcoes_anteriores), add = TRUE)
  fontes <- do.call(rbind, lapply(pm_anos_validacao, function(ano) {
    d <- pt_especificacoes_validacao(ano, max(pm_anos_validacao))
    d$Ano_inicio_teste <- ano
    d$Arquivo <- file.path("validacao_temporal", d$Arquivo)
    d
  }))
  caminhos <- file.path(config$previsoes_dir, fontes$Arquivo)
  fontes$MD5_fonte <- cv_assinaturas_fontes(caminhos)
  if (all(is.na(fontes$MD5_fonte))) {
    stop("Nenhum CSV de previsões encontrado em ",
      file.path(config$previsoes_dir, "validacao_temporal"), ".", call. = FALSE)
  }

  dir.create(config$pasta_saida, recursive = TRUE, showWarnings = FALSE)
  gerado <- Sys.time()
  data_lote <- format(gerado, "%Y%m%dT%H%M%OS6", tz = "UTC")
  preparo <- tempfile(paste0(".compilando-", data_lote, "-"), tmpdir = config$pasta_saida)
  if (!dir.create(preparo)) stop("Não foi possível criar ", preparo, ".", call. = FALSE)
  on.exit(unlink(preparo, recursive = TRUE), add = TRUE)
  destino <- file.path(config$pasta_saida, sub("^\\.compilando-", "lote-", basename(preparo)))

  indices <- list()
  metricas_por_modelo <- list()
  for (ano in pm_anos_validacao) {
    rodada <- pm_carregar_validacao_variantes(config$previsoes_dir, ano)
    for (modelo in pt_modelos) {
      dados <- pm_selecionar_modelo_validacao(rodada, modelo)
      chaves <- pt_chave_localidade(dados$dados$Localidade)
      if (modelo == "GRU" && !"PARA" %in% chaves) {
        dados$dados$Localidade[chaves == "GLOBAL"] <- "Pará"
        chaves[chaves == "GLOBAL"] <- "PARA"
      }
      locais <- split(dados$dados, chaves)
      partes <- lapply(locais, function(local) {
        dados$dados <- local
        cv_preparar_localidade(dados)
      })
      nomes_tabelas <- c("indice", "metricas", "grafico", "erros", "previsoes")
      tabelas <- stats::setNames(lapply(nomes_tabelas, function(nome) {
        dplyr::bind_rows(lapply(partes, `[[`, nome))
      }), nomes_tabelas)
      registro <- fontes[fontes$Modelo == modelo & fontes$Ano_inicio_teste == ano, , drop = FALSE]
      rownames(registro) <- NULL
      avisos <- rodada$avisos[startsWith(rodada$avisos, paste0(modelo, ":"))]
      registro$Avisos_fonte <- paste(avisos, collapse = "\n")
      registro$Fim_teste <- seq(rodada$fim_teste, by = "month", length.out = 2L)[2L] - 1L
      registro$Inicio_teste <- rodada$inicio_teste
      if (!nrow(tabelas$indice)) {
        tabelas$indice <- data.frame(Localidade = NA_character_,
          Chave_localidade = NA_character_, Tem_previsao = FALSE)
      }
      indices[[length(indices) + 1L]] <- cbind(registro, tabelas$indice)
      if (!nrow(tabelas$metricas)) next
      pasta <- file.path(preparo, modelo, ano)
      dir.create(pasta, recursive = TRUE)
      cv_gravar_tabela(tabelas$grafico, file.path(pasta, "grafico_12m.csv"),
        c("Chave_localidade", "Data"))
      cv_gravar_tabela(tabelas$erros, file.path(pasta, "erros_12m.csv"),
        c("Chave_localidade", "Data", "Variavel"))
      cv_gravar_tabela(tabelas$previsoes, file.path(pasta, "previsoes_mensais.csv"),
        c("Chave_localidade", "Data", "Variavel"))
      metricas_por_modelo[[modelo]][[as.character(ano)]] <- tabelas$metricas
      message(modelo, " / ", ano, ": ", length(locais), " localidade(s).")
    }
  }
  indice <- dplyr::bind_rows(indices)
  if (!any(indice$Tem_previsao)) {
    stop("Nenhuma previsão utilizável. Confira os CSVs em ",
      file.path(config$previsoes_dir, "validacao_temporal"), ". ",
      paste(unique(indice$Avisos_fonte[nzchar(indice$Avisos_fonte)]), collapse = " "),
      call. = FALSE)
  }
  for (modelo in names(metricas_por_modelo)) {
    metricas <- dplyr::bind_rows(metricas_por_modelo[[modelo]])
    pasta <- file.path(preparo, modelo)
    cv_gravar_tabela(metricas, file.path(pasta, "metricas_rodadas.csv"),
      c("Ano_inicio_teste", "Chave_localidade", "Periodo_metricas", "Variavel"))
    cv_gravar_tabela(cv_compilar_resumo(metricas), file.path(pasta, "validacao_cruzada.csv"),
      c("Chave_localidade", "Periodo_metricas", "Variavel"))
  }

  if (!identical(fontes$MD5_fonte, cv_assinaturas_fontes(caminhos))) {
    stop("As fontes mudaram durante a compilação. Execute novamente após concluir as previsões.",
      call. = FALSE)
  }
  indice$Esquema <- pm_esquema_validacao_compilada
  indice$Gerado_em_UTC <- format(gerado, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  cv_gravar_tabela(indice, file.path(preparo, "indice.csv"),
    c("Modelo", "Ano_inicio_teste", "Chave_localidade"))
  if (!file.rename(preparo, destino)) stop("Não foi possível disponibilizar o lote em ", destino, ".")
  message("Resultados compilados em ", destino, ". Use Recarregar arquivos no Shiny.")
  invisible(destino)
}

if (!isTRUE(getOption("frota.compilar_resultados_validacao.apenas_funcoes"))) {
  executar_compilacao_resultados_validacao()
}
