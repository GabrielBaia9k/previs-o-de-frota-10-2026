# PEARSON-SPEARMAN-4-UNIFICADA — analise exploratoria, fora do Shiny.
# Executar na raiz do projeto, no R local:
# source("Previsoes_validacao_temporal_multivariada/pearson_spearman.R",
#        encoding = "UTF-8")
# Apenas R base. Nao instala pacotes, treina modelos ou faz previsoes.

# =============================================================================
# 1. CONFIGURACAO. Janelas 2016–2020, ..., 2016–2024; 2025 fica fora do calculo.
# localidades=NULL inclui todos os municipios e Para. Exemplos de selecao:
# localidades=c("PARÁ (Geral)") ou c("ABAETETUBA", "BELEM", "PARÁ (Geral)").
# Defasagem k >= 0: correlacionar veiculos[t] com covariavel[t-k].
# minimo_pares e limite operacional, nao evidencia de independencia estatistica.
# =============================================================================
config_pearson_spearman <- list(
  entrada = "data/dados_mensais_multivariados_unificados.csv",
  saida = "Previsoes_output/multivariada/diagnosticos/correlacoes.csv",
  saida_pares = "Previsoes_output/multivariada/diagnosticos/correlacoes_pares_mensais.csv",
  saida_origem = NULL, # NULL: correlacoes_origem.csv na mesma pasta de saida.
  variaveis = NULL, # NULL: todas as 11; ou c("IBCR_PA_DIF1_MENSAL", "GASOLINA_C_M3").
  localidades = NULL,
  incluir_para = TRUE,
  inicio_treino = as.Date("2016-01-01"),
  fins_treino = as.Date(paste0(2020:2024, "-12-31")),
  defasagens = 0L,
  minimo_pares = 24L,
  municipios_esperados = 144L,
  # Opcional, afeta apenas a correlacao da POPULACAO ESTADUAL. Ja entregue no
  # Drive. A fonte municipal nao tem o total estadual; nao somar municipios de cobertura
  # incompleta. Ausencia deste auxiliar => populacao estadual NA, com aviso.
  populacao_estadual = "data/populacao_pa_interpolada_mensal.csv"
)

# Campo interno, coluna na fonte e representacao JA PRESENTE. Nenhuma nova
# diferenca, interpolacao ou normalizacao e aplicada por este script.
ps_catalogo_variaveis <- function() {
  data.frame(Campo = c("ibcr", "pop", "juros", "etanol", "gasolina", "gasolina_av",
      "glp", "querosene_av", "querosene_il", "oleo_comb", "diesel"),
    Variavel = c("IBCR_PA_DIF1_MENSAL", "população_mensal_interpolada",
      "JUROS_AQUISICAO_VEICULOS_PF_AM", "ETANOL_HIDRATADO_M3", "GASOLINA_C_M3",
      "GASOLINA_AVIACAO_M3", "GLP_M3", "QUEROSENE_AVIACAO_M3",
      "QUEROSENE_ILUMINANTE_M3", "OLEO_COMBUSTIVEL_M3", "OLEO_DIESEL_M3"),
    Transformacao = c("diferenca_mensal", "nivel_interpolado", rep("nivel", 9L)),
    Compartilhada = c(TRUE, FALSE, rep(TRUE, 9L)), stringsAsFactors = FALSE)
}

# =============================================================================
# 2. LEITURA E VALIDACOES. check.names=FALSE preserva acentos e os nomes da fonte.
# =============================================================================
ps_ler_csv <- function(caminho, colunas) {
  if (!file.exists(caminho)) stop("Arquivo necessario: ", caminho)
  x <- utils::read.csv(caminho, colClasses = "character", check.names = FALSE,
    encoding = "UTF-8", na.strings = c("", "NA", "NaN", "NULL"))
  names(x) <- trimws(sub("^\ufeff", "", names(x)))
  if (!nrow(x)) stop("CSV sem registros: ", caminho, call. = FALSE)
  if (anyDuplicated(names(x))) {
    stop("Nomes de colunas duplicados em ", caminho, ": ",
      paste(unique(names(x)[duplicated(names(x))]), collapse = ", "), call. = FALSE)
  }
  faltantes <- setdiff(colunas, names(x))
  if (length(faltantes)) {
    anterior <- all(c("IBCR_PA", "POPULACAO_ANUAL") %in% names(x)) &&
      any(c("IBCR_PA_DIF1_MENSAL", "população_mensal_interpolada") %in% faltantes)
    stop("Colunas ausentes em ", caminho, ": ", paste(faltantes, collapse = ", "),
      ".\nColunas encontradas: ", paste(names(x), collapse = ", "), ".",
      if (anterior) paste0("\nEste arquivo contem a base anterior em nivel, sem o IBCR diferenciado ",
        "e a populacao mensal interpolada. Use dados_mensais_multivariados_unificados.csv, ",
        "sem categorias. Mudar apenas o nome do arquivo nao transforma os dados."),
      call. = FALSE)
  }
  x
}

ps_numero <- function(x, nome, obrigatorio = FALSE, inteiro = FALSE) {
  x <- trimws(x)
  x[x %in% c("", "NA", "NaN", "NULL")] <- NA_character_
  v <- suppressWarnings(as.numeric(x))
  if (any(!is.na(x) & !is.finite(v)) || (obrigatorio && anyNA(v)) ||
      (inteiro && any(v != floor(v), na.rm = TRUE))) stop("Numero invalido em ", nome)
  v
}

ps_chave_local <- function(x) {
  x <- iconv(enc2utf8(x), from = "UTF-8", to = "ASCII//TRANSLIT")
  gsub("[^A-Z0-9]", "", toupper(trimws(x)))
}

ps_data <- function(x) {
  d <- as.Date(as.character(x), format = "%Y-%m-%d")
  if (anyNA(d) || any(format(d, "%Y-%m-%d") != as.character(x))) stop("Data invalida; use AAAA-MM-DD.")
  d
}

ps_unico <- function(x, descricao) {
  v <- unique(x)
  if (length(v) != 1L) stop("Valores divergentes entre repeticoes: ", descricao)
  v
}

ps_somar <- function(x) {
  if (!length(x) || anyNA(x)) return(NA_real_)
  v <- sum(x)
  if (!is.finite(v)) stop("Total mensal nao finito.")
  v
}

ps_validar_config <- function(config) {
  if (is.null(config$saida_origem)) config$saida_origem <- file.path(dirname(config$saida), "correlacoes_origem.csv")
  for (campo in c("entrada", "saida", "saida_pares", "saida_origem")) {
    if (!is.character(config[[campo]]) || length(config[[campo]]) != 1L ||
        is.na(config[[campo]]) || !nzchar(trimws(config[[campo]]))) stop("Caminho invalido em ", campo)
  }
  if (!is.null(config$populacao_estadual) && (!is.character(config$populacao_estadual) ||
      length(config$populacao_estadual) != 1L || is.na(config$populacao_estadual) ||
      !nzchar(trimws(config$populacao_estadual)))) stop("Caminho de populacao_estadual invalido.")
  if (!is.null(config$localidades) && (!is.character(config$localidades) ||
      !length(config$localidades) || anyNA(config$localidades))) stop("Lista de localidades invalida.")
  inicio <- ps_data(config$inicio_treino)
  fins <- ps_data(config$fins_treino)
  if (length(inicio) != 1L || !length(fins) || anyDuplicated(fins) ||
      any(fins < inicio) || format(inicio, "%d") != "01") stop("Janelas de treinamento invalidas.")
  ultimos <- vapply(seq_along(fins), function(i) {
    seq(as.Date(format(fins[i], "%Y-%m-01")), by = "month", length.out = 2L)[2L] - 1
  }, numeric(1))
  if (any(as.numeric(fins) != ultimos)) stop("Fim de treino deve ser o ultimo dia do mes.")
  inteiros <- c(config$defasagens, config$minimo_pares, config$municipios_esperados)
  if (!is.numeric(inteiros) || anyNA(inteiros) || any(!is.finite(inteiros)) ||
      any(inteiros < 0 | inteiros != floor(inteiros) | inteiros > .Machine$integer.max) ||
      !length(config$defasagens) || length(config$minimo_pares) != 1L || config$minimo_pares < 2L ||
      length(config$municipios_esperados) != 1L || config$municipios_esperados < 1L) {
    stop("Defasagens, minimo_pares ou municipios_esperados invalidos.")
  }
  if (!is.logical(config$incluir_para) || length(config$incluir_para) != 1L ||
      is.na(config$incluir_para)) stop("incluir_para deve ser TRUE ou FALSE.")
  config$inicio_treino <- inicio
  config$fins_treino <- sort(fins)
  config$defasagens <- sort(unique(as.integer(config$defasagens)))
  catalogo <- ps_catalogo_variaveis()
  if (is.null(config$variaveis)) config$variaveis <- catalogo$Variavel
  if (!is.character(config$variaveis) || !length(config$variaveis) ||
      anyNA(config$variaveis) || anyDuplicated(config$variaveis) ||
      any(!config$variaveis %in% catalogo$Variavel)) stop("Lista de variaveis invalida; consulte ps_catalogo_variaveis().")
  config
}

# =============================================================================
# 3. MUNICIPIO/MES. A fonte ja esta agregada. Nao somar novamente os veiculos.
#    IBCR/ANP estaduais e juros nacionais devem concordar entre municipios no
#    mesmo mes. A populacao e municipal. Preservar zeros, NA e lacunas.
# =============================================================================
ps_preparar_mensais <- function(config) {
  catalogo <- ps_catalogo_variaveis()
  catalogo <- catalogo[match(config$variaveis, catalogo$Variavel), , drop = FALSE]
  nomes <- c("LOCAL", "ANO", "MES", "QTD_VEICULO", catalogo$Variavel)
  x <- ps_ler_csv(config$entrada, nomes)
  x$Local <- trimws(x$LOCAL)
  if (anyNA(x$Local) || any(!nzchar(x$Local))) stop("Localidade sem identificacao.")
  chaves <- ps_chave_local(x$Local)
  if (anyNA(chaves) || any(!nzchar(chaves))) stop("Localidade invalida.")
  cadastro <- unique(data.frame(chave = chaves, nome = x$Local, stringsAsFactors = FALSE))
  if (anyDuplicated(cadastro$chave)) stop("Grafias diferentes para a mesma localidade; revisar a fonte.")
  if (any(cadastro$chave %in% c("PARA", "PARAGERAL"))) stop("A fonte deve conter municipios, sem total estadual duplicado.")
  ano <- ps_numero(x$ANO, "ANO", TRUE, TRUE)
  mes <- ps_numero(x$MES, "MES", TRUE, TRUE)
  if (any(ano < 1 | ano > 9999 | mes < 1 | mes > 12)) stop("Ano/mes fora do intervalo.")
  x$Data <- ps_data(sprintf("%04d-%02d-01", as.integer(ano), as.integer(mes)))
  if (anyDuplicated(data.frame(local = chaves, data = x$Data))) stop("Duplicata municipio/mes na fonte simplificada.")
  x$y <- ps_numero(x$QTD_VEICULO, "QTD_VEICULO", inteiro = TRUE)
  if (any(x$y < 0, na.rm = TRUE)) stop("Quantidade de veiculos negativa.")
  x$pop <- NA_real_
  for (j in seq_len(nrow(catalogo))) {
    x[[catalogo$Campo[j]]] <- ps_numero(x[[catalogo$Variavel[j]]], catalogo$Variavel[j])
  }
  if (any(x$pop < 0, na.rm = TRUE)) stop("Populacao municipal negativa.")
  # Apenas o intervalo necessario entra nas agregacoes e estatisticas.
  x <- x[x$Data >= config$inicio_treino & x$Data <= max(config$fins_treino), , drop = FALSE]
  if (!nrow(x)) stop("Nenhuma observacao nas janelas configuradas.")
  por_mes <- split(seq_len(nrow(x)), as.character(x$Data))
  ibcr <- data.frame(Data = as.Date(names(por_mes)))
  for (campo in catalogo$Campo[catalogo$Compartilhada]) {
    ibcr[[campo]] <- vapply(por_mes, function(i) ps_unico(x[[campo]][i],
      paste(campo, "compartilhado", x$Data[i[1L]])), numeric(1))
  }
  mensal <- data.frame(Localidade = x$Local, Data = x$Data, y = x$y, pop = x$pop)
  rownames(mensal) <- NULL
  list(municipios = mensal, ibcr = ibcr, cadastro = cadastro, catalogo = catalogo)
}

# =============================================================================
# 4. PARA. Soma observada de veiculos, com aviso da cobertura. A populacao total
#    vem da coluna estadual do auxiliar; nao somar populacoes repetidas nem
#    inferir cobertura demografica total a partir dos registros de veiculos.
# =============================================================================
ps_preparar_para <- function(dados, config) {
  grupos <- split(seq_len(nrow(dados$municipios)), as.character(dados$municipios$Data))
  para <- data.frame(Data = as.Date(names(grupos)), y = vapply(grupos,
    function(i) ps_somar(dados$municipios$y[i]), numeric(1)), pop = NA_real_)
  cobertura <- lengths(grupos)
  message("PARA: soma estadual observada; cobertura mensal ", min(cobertura), "–", max(cobertura),
    "/", config$municipios_esperados, " municipios. Mes ausente nao foi imputado como zero.")
  if (any(cobertura > config$municipios_esperados)) stop("Cobertura excede municipios_esperados.")
  arquivo <- config$populacao_estadual
  if (!"pop" %in% dados$catalogo$Campo) return(para)
  if (is.null(arquivo) || !file.exists(arquivo)) {
    message("PARA: populacao estadual NA. Para calcula-la, disponibilize data/populacao_pa_interpolada_mensal.csv.")
  } else {
    pop <- ps_ler_csv(arquivo, c("Data", "POPULACAO_PA_MENSAL_INTERPOLADA"))
    pop$Data <- ps_data(pop$Data)
    if (any(format(pop$Data, "%d") != "01")) stop("Data demografica deve iniciar no dia 01.")
    pop$valor <- ps_numero(pop$POPULACAO_PA_MENSAL_INTERPOLADA, "populacao estadual interpolada")
    pop <- pop[pop$Data >= config$inicio_treino & pop$Data <= max(config$fins_treino), , drop = FALSE]
    grupos_pop <- split(seq_len(nrow(pop)), as.character(pop$Data))
    valores <- vapply(grupos_pop, function(i) ps_unico(pop$valor[i], "populacao estadual por mes"), numeric(1))
    para$pop <- unname(valores[match(as.character(para$Data), names(valores))])
  }
  para
}

# =============================================================================
# 5. JANELA E CALENDARIO. NA permanece NA. Defasagens nunca atravessam o inicio
#    do treino e nao aproximam meses separados por lacunas. Nenhuma nova diff,
#    log ou interpolacao: usar exatamente as representacoes da entrada.
# =============================================================================
ps_janela <- function(mensal, ibcr, inicio, fim) {
  calendario <- data.frame(Data = seq(inicio, as.Date(format(fim, "%Y-%m-01")), by = "month"))
  i <- match(calendario$Data, mensal$Data)
  calendario$y <- mensal$y[i]
  calendario$pop <- mensal$pop[i]
  for (campo in setdiff(names(ibcr), "Data")) {
    calendario[[campo]] <- ibcr[[campo]][match(calendario$Data, ibcr$Data)]
  }
  calendario
}

ps_correlacao <- function(y, x, defasagem, minimo_pares) {
  n <- length(y)
  x <- if (defasagem >= n) rep(NA_real_, n) else
    if (defasagem > 0L) c(rep(NA_real_, defasagem), x[seq_len(n - defasagem)]) else x
  valido <- is.finite(y) & is.finite(x)
  indices <- which(valido)
  y <- y[valido]; x <- x[valido]
  motivo <- if (length(y) < minimo_pares) "pares insuficientes" else
    if (length(unique(x)) < 2L || length(unique(y)) < 2L) "variavel constante" else ""
  pearson <- spearman <- NA_real_
  if (!nzchar(motivo)) {
    pearson <- stats::cor(y, x, method = "pearson")
    spearman <- stats::cor(y, x, method = "spearman")
    if (!is.finite(pearson) || !is.finite(spearman)) {
      pearson <- spearman <- NA_real_; motivo <- "coeficiente numericamente indefinido"
    }
  }
  # Os scatters usam EXATAMENTE estes pares, inclusive quando o coeficiente e
  # indefinido por poucos pares/constante. Postos sao calculados aqui, offline,
  # por localidade/janela/variavel/lag; empates recebem a media dos postos.
  list(N_pares = length(y), Pearson = pearson, Spearman = spearman, motivo = motivo,
    indices = indices, y = y, x = x, posto_y = rank(y, ties.method = "average"),
    posto_x = rank(x, ties.method = "average"))
}

# =============================================================================
# 6. EXPORTACAO: correlacoes conserva o contrato de nove colunas. O segundo CSV
#    adiciona pares, datas e postos para os scatters. Preparar ambos antes de
#    substituir as saidas, com rollback se alguma copia falhar no Windows.
#    O terceiro CSV registra a fonte e os MD5 dos dois diagnosticos do conjunto.
# =============================================================================
ps_gravar <- function(resultado, pares, config) {
  arquivos <- c(config$saida, config$saida_pares, config$saida_origem)
  destinos <- vapply(arquivos, function(arquivo) {
    dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
    file.path(normalizePath(dirname(arquivo), winslash = "/"), basename(arquivo))
  }, character(1))
  if (anyDuplicated(tolower(destinos))) stop("Configure saida e saida_pares distintas.")
  if (anyDuplicated(basename(destinos))) stop("Configure nomes de saida distintos.")
  fontes <- c(config$entrada, config$populacao_estadual)
  fontes <- fontes[file.exists(fontes)]
  if (any(tolower(destinos) %in% tolower(normalizePath(fontes, winslash = "/")))) stop("Saida substituiria uma fonte.")
  temporarios <- vapply(destinos, function(a) tempfile("correlacoes_", tmpdir = dirname(a)), character(1))
  backups <- vapply(destinos, function(a) tempfile("anteriores_", tmpdir = dirname(a)), character(1))
  limpar_backups <- TRUE
  on.exit({ unlink(temporarios); if (limpar_backups) unlink(backups) }, add = TRUE)
  tabelas <- list(resultado, pares)
  for (i in seq_along(tabelas)) utils::write.table(tabelas[[i]], temporarios[i],
    sep = ",", dec = ".", quote = TRUE, row.names = FALSE, na = "NA", fileEncoding = "UTF-8")
  md5_base <- unname(tools::md5sum(config$entrada))
  if (!is.null(config$md5_entrada) && !identical(md5_base, config$md5_entrada)) {
    stop("A fonte mudou durante o calculo; nenhum diagnostico foi substituido.")
  }
  md5_aux <- if (!is.null(config$populacao_estadual) && file.exists(config$populacao_estadual) &&
      "população_mensal_interpolada" %in% config$variaveis)
    unname(tools::md5sum(config$populacao_estadual)) else NA_character_
  if (!is.null(config$md5_populacao) && !identical(md5_aux, config$md5_populacao)) {
    stop("A fonte de populacao estadual mudou durante o calculo.")
  }
  origem <- data.frame(Arquivo = basename(destinos[1:2]),
    MD5 = unname(tools::md5sum(temporarios[1:2])), Base = basename(config$entrada),
    MD5_base = md5_base, Revisao = "PEARSON-SPEARMAN-4-UNIFICADA",
    Gerado_em = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    Auxiliar_populacao = if (!is.na(md5_aux)) basename(config$populacao_estadual) else NA_character_,
    MD5_auxiliar = md5_aux, stringsAsFactors = FALSE)
  utils::write.table(origem, temporarios[3L], sep = ",", dec = ".", quote = TRUE,
    row.names = FALSE, na = "NA", fileEncoding = "UTF-8")
  existia <- file.exists(destinos)
  for (i in which(existia)) if (!file.copy(destinos[i], backups[i])) stop("Falha ao preservar CSV anterior.")
  for (i in seq_along(destinos)) {
    if (!file.copy(temporarios[i], destinos[i], overwrite = TRUE)) {
      for (j in seq_along(destinos)) {
        if (existia[j]) {
          if (!file.copy(backups[j], destinos[j], overwrite = TRUE)) limpar_backups <- FALSE
        } else if (file.exists(destinos[j])) unlink(destinos[j])
      }
      if (!limpar_backups) message("Backups preservados para recuperacao: ", paste(backups, collapse = ", "))
      stop("Falha ao gravar o conjunto de CSVs: ", destinos[i])
    }
  }
  tabelas[[3L]] <- origem
  for (i in seq_along(arquivos)) message("CSV gravado: ", arquivos[i], " (", nrow(tabelas[[i]]), " linhas).")
}

# =============================================================================
# 7. EXECUCAO. Correlacoes sao compartilhadas entre algoritmos, sem coluna Modelo.
#    Transformacao descreve a representacao JA PRESENTE nas variaveis atuais.
# =============================================================================
executar_pearson_spearman <- function(config = config_pearson_spearman) {
  op <- options(OutDec = ".")
  on.exit(options(op), add = TRUE)
  config <- ps_validar_config(config)
  if (!file.exists(config$entrada)) stop("Arquivo necessario: ", config$entrada)
  config$md5_entrada <- unname(tools::md5sum(config$entrada))
  if (!is.null(config$populacao_estadual) && file.exists(config$populacao_estadual) &&
      "população_mensal_interpolada" %in% config$variaveis) {
    config$md5_populacao <- unname(tools::md5sum(config$populacao_estadual))
  }
  dados <- ps_preparar_mensais(config)
  nomes <- sort(dados$cadastro$nome)
  if (config$incluir_para) nomes <- c("PARÁ (Geral)", nomes)
  if (!is.null(config$localidades)) {
    solicitadas <- ps_chave_local(config$localidades)
    solicitadas[solicitadas == "PARA"] <- "PARAGERAL"
    i <- match(solicitadas, ps_chave_local(nomes))
    if (!length(i) || anyNA(i)) stop("Localidade nao encontrada ou estado desativado na configuracao.")
    nomes <- unique(nomes[i])
  }
  estado <- if ("PARÁ (Geral)" %in% nomes) ps_preparar_para(dados, config) else NULL
  message("Analise retrospectiva: interpolacao populacional usa pontos anuais. Respeitar divulgacao nos backtests.")
  message("Associacao nao comprova causalidade/importancia preditiva; tendencia e dependencia temporal influenciam os indices.")
  resultado <- pares <- list(); contador <- 0L
  for (nome in nomes) {
    estadual <- nome == "PARÁ (Geral)"
    mensal <- if (estadual) estado else dados$municipios[dados$municipios$Localidade == nome, , drop = FALSE]
    catalogo <- dados$catalogo
    if (estadual) catalogo$Variavel[catalogo$Campo == "pop"] <- "POPULACAO_PA_MENSAL_INTERPOLADA"
    for (j in seq_along(config$fins_treino)) {
      fim <- config$fins_treino[j]
      janela <- ps_janela(mensal, dados$ibcr, config$inicio_treino, fim)
      for (v in seq_len(nrow(catalogo))) for (lag in config$defasagens) {
        campo <- catalogo$Campo[v]
        calculo <- ps_correlacao(janela$y, janela[[campo]], lag, config$minimo_pares)
        contador <- contador + 1L
        resultado[[contador]] <- data.frame(Localidade = nome,
          Inicio_treino = format(config$inicio_treino, "%Y-%m-%d"), Fim_treino = format(fim, "%Y-%m-%d"),
          Variavel = catalogo$Variavel[v], Defasagem = lag,
          Transformacao = catalogo$Transformacao[v],
          N_pares = calculo$N_pares, Pearson = calculo$Pearson, Spearman = calculo$Spearman, stringsAsFactors = FALSE)
        if (calculo$N_pares > 0L) {
          meta <- resultado[[contador]][rep(1L, calculo$N_pares), 1:6, drop = FALSE]
          pares[[length(pares) + 1L]] <- data.frame(meta,
            Data = format(janela$Data[calculo$indices], "%Y-%m-%d"),
            Data_Variavel = format(janela$Data[calculo$indices - lag], "%Y-%m-%d"),
            Veiculos = calculo$y, Valor_Variavel = calculo$x,
            Posto_Veiculos = calculo$posto_y, Posto_Variavel = calculo$posto_x,
            stringsAsFactors = FALSE)
        }
        if (nzchar(calculo$motivo)) message(nome, " | ate ", fim, " | ", catalogo$Variavel[v],
          " | lag ", lag, ": NA (", calculo$motivo, "; ", calculo$N_pares, " pares).")
      }
    }
    message(nome, ": concluidas ", length(config$fins_treino), " janelas.")
  }
  resultado <- do.call(rbind, resultado)
  if (anyDuplicated(resultado[1:6])) stop("Chave duplicada na saida.")
  pares <- if (length(pares)) do.call(rbind, pares) else data.frame(resultado[FALSE, 1:6],
    Data = character(), Data_Variavel = character(), Veiculos = numeric(),
    Valor_Variavel = numeric(), Posto_Veiculos = numeric(), Posto_Variavel = numeric())
  rownames(pares) <- NULL
  if (anyDuplicated(pares[c(names(resultado)[1:6], "Data")])) stop("Par mensal duplicado.")
  ps_gravar(resultado, pares, config)
  invisible(resultado)
}

# 8. Guarda para carregar apenas funcoes em verificacoes locais.
if (!isTRUE(getOption("frota.correlacoes.apenas_funcoes", FALSE))) {
  executar_pearson_spearman()
}
