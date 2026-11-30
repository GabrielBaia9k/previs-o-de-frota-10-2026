# SIDRA8880-2-BLOCOS-ROTAS — extracao local, sem modelos ou previsoes.
# source("Previsoes_validacao_temporal_multivariada/extrair_sidra_8880.R", encoding="UTF-8")
# Consulta primeiro um mes; depois somente os meses necessarios, por ano.
config_sidra_8880 <- list(
  inicio = as.Date("2015-01-01"), fim = as.Date("2026-12-31"),
  saida = "data/sidra_8880_varejo_restrito_pa_mensal_2015_2026.csv",
  rotas = c("agregados", "sidra"), timeout_segundos = 30L, tentativas = 2L,
  pausa_segundos = 1, json_bruto_dir = NULL
)

sidra8880_url <- function(periodos, rota) {
  if (rota == "agregados") {
    p <- if (identical(periodos, "ultimo")) "-1" else paste(periodos, collapse = "%7C")
    paste0("https://servicodados.ibge.gov.br/api/v3/agregados/8880/periodos/", p,
      "/variaveis/7169?localidades=N3%5B15%5D&classificacao=11046%5B56734%5D")
  } else {
    p <- if (identical(periodos, "ultimo")) "last%201" else paste(periodos, collapse = ",")
    paste0("https://apisidra.ibge.gov.br/values/t/8880/n3/15/v/7169/p/", p, "/c11046/56734")
  }
}
source("Previsoes_validacao_temporal_multivariada/extrair_sidra_8880.R",encoding = "UTF-8")
# Os dois hosts oficiais possuem formatos JSON diferentes.
sidra8880_ler <- function(texto, rota) {
  normalizar <- function(x) gsub("[^a-z0-9]", "", tolower(
    iconv(enc2utf8(as.character(x)), from = "UTF-8", to = "ASCII//TRANSLIT")))
  conferir <- function(x, msg) if (!isTRUE(x)) stop(msg, call. = FALSE)
  if (rota == "sidra") {
    r <- jsonlite::fromJSON(texto)
    conferir(is.data.frame(r) && nrow(r) >= 2L, "Resposta SIDRA vazia ou inesperada.")
    cab <- vapply(r[1L, , drop = FALSE], function(x) as.character(x[1L]), character(1))
    campo <- function(rotulo) {
      i <- which(normalizar(cab) == normalizar(rotulo))
      conferir(length(i) == 1L, paste("Cabecalho ausente/ambiguo:", rotulo))
      names(cab)[i]
    }
    rotulos <- c(uf = "Unidade da Federacao (Codigo)", local = "Unidade da Federacao",
      variavel = "Variavel (Codigo)", nome = "Variavel", mes = "Mes (Codigo)",
      tipo = "Tipos de indice (Codigo)", tipo_nome = "Tipos de indice",
      unidade = "Unidade de Medida", valor = "Valor")
    d <- as.data.frame(lapply(rotulos, function(s) as.character(r[-1L, campo(s)])),
      stringsAsFactors = FALSE)
  } else {
    r <- jsonlite::fromJSON(texto, simplifyVector = FALSE)
    conferir(is.list(r) && length(r) > 0L, "Resposta Agregados vazia ou inesperada.")
    linhas <- list()
    for (v in r) {
      conferir(is.list(v) && identical(as.character(v$id), "7169"), "Variavel diferente de 7169.")
      for (grupo in v$resultados) {
        classes <- Filter(function(c) identical(as.character(c$id), "11046"), grupo$classificacoes)
        conferir(length(classes) == 1L, "Classificacao 11046 ausente/ambigua.")
        cat <- classes[[1L]]$categoria
        conferir(identical(names(cat), "56734"), "Categoria diferente de 56734.")
        for (s in grupo$series) {
          conferir(identical(as.character(s$localidade$nivel$id), "N3"), "Nivel diferente de UF.")
          conferir(length(s$serie) > 0L && !is.null(names(s$serie)), "Serie sem meses identificados.")
          # NULL deve conservar seu mes, em vez de desaparecer em unlist().
          valores <- vapply(s$serie, function(z) {
            if (is.null(z)) NA_character_ else {
              conferir(length(z) == 1L, "Valor mensal inesperado.")
              as.character(z)
            }
          }, character(1))
          linhas[[length(linhas) + 1L]] <- data.frame(
            uf = as.character(s$localidade$id), local = s$localidade$nome,
            variavel = as.character(v$id), nome = v$variavel,
            mes = names(s$serie), tipo = "56734", tipo_nome = as.character(cat[[1L]]),
            unidade = v$unidade, valor = unname(valores), stringsAsFactors = FALSE)
        }
      }
    }
    conferir(length(linhas) > 0L, "Sem series na resposta Agregados.")
    d <- do.call(rbind, linhas)
  }
  conferir(nrow(d) > 0L && all(d$uf == "15") && all(normalizar(d$local) == "para"),
    "A resposta nao corresponde exclusivamente ao Para (UF15).")
  nome <- gsub("semajustesazonal|semajustamento|semajuste|naoajustado", "", normalizar(d$nome))
  conferir(all(d$variavel == "7169") && all(grepl("numeroindice", nome)) &&
    all(grepl("2022100", nome)) && !any(grepl("sazonal|ajust", nome)),
    "Exige numero-indice 2022=100 sem ajuste sazonal (7169).")
  conferir(all(d$tipo == "56734") && all(grepl("volume", normalizar(d$tipo_nome))) &&
    !any(grepl("nominal|ampliado", normalizar(d$tipo_nome))), "Exige volume do varejo restrito.")
  conferir(all(normalizar(d$unidade) %in% c("numeroindice", "indice")), "Unidade diferente de indice.")
  conferir(all(grepl("^[0-9]{6}$", d$mes)), "Mes invalido; esperado AAAAMM.")
  datas <- as.Date(paste0(substr(d$mes, 1L, 4L), "-", substr(d$mes, 5L, 6L), "-01"))
  conferir(!anyNA(datas) && all(format(datas, "%Y%m") == d$mes), "Data mensal invalida.")
  conferir(!anyDuplicated(datas), "Meses duplicados na resposta.")
  valor <- trimws(d$valor)
  # SIDRA: '-' e zero absoluto. Outros simbolos indicam ausencia, nunca zero.
  valor[!is.na(valor) & valor == "-"] <- "0"
  ausente <- is.na(valor) | valor %in% c("", "..", "...", "X", "NA")
  numero <- suppressWarnings(as.numeric(valor))
  conferir(!any(!ausente & !is.finite(numero)), "Valor numerico invalido.")
  numero[ausente] <- NA_real_
  data.frame(Data = datas, Valor = numero)
}

sidra8880_baixar <- function(url, timeout_segundos) {
  op <- options(timeout = timeout_segundos)
  on.exit(options(op), add = TRUE)
  arquivo <- tempfile(fileext = ".json")
  on.exit(unlink(arquivo), add = TRUE)
  avisos <- character()
  status <- tryCatch(withCallingHandlers(
    utils::download.file(url, arquivo, method = "libcurl", quiet = TRUE, mode = "wb",
      cacheOK = FALSE, headers = c(Accept = "application/json")),
    warning = function(w) { avisos <<- c(avisos, conditionMessage(w)); invokeRestart("muffleWarning") }),
    error = function(e) e)
  if (inherits(status, "error") || status != 0L || !file.exists(arquivo) || file.info(arquivo)$size == 0) {
    detalhe <- if (inherits(status, "error")) conditionMessage(status) else "Falha no download."
    stop(paste(unique(c(detalhe, avisos)), collapse = " "), call. = FALSE)
  }
  paste(readLines(arquivo, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

sidra8880_consultar <- function(periodos, config, baixar = sidra8880_baixar) {
  erros <- character(); sem_repetir <- character()
  for (tentativa in seq_len(config$tentativas)) {
    for (rota in setdiff(config$rotas, sem_repetir)) {
      url <- sidra8880_url(periodos, rota)
      message("  ", rota, " | tentativa ", tentativa, "/", config$tentativas,
        " | limite ", config$timeout_segundos, " s")
      resposta <- tryCatch({
        texto <- baixar(url, config$timeout_segundos)
        list(dados = sidra8880_ler(texto, rota), texto = texto, rota = rota, url = url)
      }, error = function(e) e)
      if (!inherits(resposta, "error")) return(resposta)
      motivo <- conditionMessage(resposta)
      message("  Falhou: ", motivo)
      erros <- c(erros, paste0(rota, ": ", motivo, "\n", url))
      transitorio <- grepl("timeout|timed out|tempor|conex|connect|cannot open|could not|resolve|408|429|5[0-9]{2}",
        motivo, ignore.case = TRUE)
      if (!transitorio || grepl("400|401|403|404", motivo)) sem_repetir <- unique(c(sem_repetir, rota))
    }
    if (tentativa < config$tentativas && length(setdiff(config$rotas, sem_repetir)) > 0L) {
      Sys.sleep(config$pausa_segundos)
    }
  }
  stop("Nao foi possivel obter dados validos dos endpoints oficiais do IBGE.\n",
    paste(unique(erros), collapse = "\n"),
    "\nSe ambos estiverem indisponiveis ou bloqueados, tente mais tarde ou verifique o acesso a esses enderecos.",
    " O CSV anterior nao foi alterado por falhas de consulta.", call. = FALSE)
}

extrair_sidra_8880 <- function(config = config_sidra_8880, consultar = sidra8880_consultar) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) stop(
    'Instale localmente: install.packages("jsonlite", repos="http://cran.rstudio.com/")', call. = FALSE)
  op <- options(OutDec = ".")
  on.exit(options(op), add = TRUE)
  inicio <- as.Date(config$inicio); fim <- as.Date(config$fim)
  if (length(inicio) != 1L || length(fim) != 1L || anyNA(c(inicio, fim)) || inicio > fim ||
      length(config$tentativas) != 1L || !is.finite(config$tentativas) ||
      config$tentativas < 1L || config$tentativas != floor(config$tentativas) ||
      length(config$timeout_segundos) != 1L || !is.finite(config$timeout_segundos) ||
      config$timeout_segundos <= 0 || !is.character(config$rotas) || !length(config$rotas) ||
      anyNA(config$rotas) || !all(config$rotas %in% c("agregados", "sidra")) ||
      length(config$pausa_segundos) != 1L || !is.finite(config$pausa_segundos) || config$pausa_segundos < 0) {
    stop("Configuracao de periodo/conexao invalida.", call. = FALSE)
  }
  inicio <- as.Date(format(inicio, "%Y-%m-01"))
  fim <- min(as.Date(format(fim, "%Y-%m-01")), as.Date(format(Sys.Date(), "%Y-%m-01")))
  config$rotas <- unique(config$rotas)
  message("IBGE 8880: verificando o ultimo mes publicado (consulta de um mes)...")
  ultimo <- consultar("ultimo", config)
  if (nrow(ultimo$dados) != 1L) stop("Consulta do ultimo periodo nao retornou um unico mes.")
  fim <- min(fim, ultimo$dados$Data)
  if (fim < inicio) stop("Sem periodo publicado dentro do intervalo configurado.")
  config$rotas <- c(ultimo$rota, setdiff(config$rotas, ultimo$rota))
  calendario <- seq(inicio, fim, by = "month")
  blocos <- split(calendario, format(calendario, "%Y"))
  resultados <- list()
  for (ano in names(blocos)) {
    meses <- format(blocos[[ano]], "%Y%m")
    message("IBGE 8880: ", ano, " | ", length(meses), " meses solicitados...")
    r <- consultar(meses, config)
    if (any(!r$dados$Data %in% blocos[[ano]])) stop("API retornou mes fora do bloco solicitado.")
    resultados[[ano]] <- r$dados
    config$rotas <- c(r$rota, setdiff(config$rotas, r$rota))
    if (!is.null(config$json_bruto_dir)) {
      dir.create(config$json_bruto_dir, recursive = TRUE, showWarnings = FALSE)
      writeLines(enc2utf8(r$texto), file.path(config$json_bruto_dir, paste0("8880_", ano, ".json")), useBytes = TRUE)
    }
    message("  Recebidos ", nrow(r$dados), " meses via ", r$rota, ".")
  }
  dados <- do.call(rbind, resultados)
  if (anyDuplicated(dados$Data)) stop("Meses duplicados entre blocos.")
  saida <- data.frame(Data = format(calendario, "%Y-%m-%d"),
    PMC_VAREJO_RESTRITO_PA_INDICE_2022_100 = dados$Valor[match(calendario, dados$Data)], check.names = FALSE)
  faltas <- sum(is.na(saida[[2L]]))
  if (faltas) warning(faltas, " meses ausentes: NA preservado, sem imputacao.", call. = FALSE)
  # Substituir a saida somente apos concluir e validar todos os blocos.
  dir.create(dirname(config$saida), recursive = TRUE, showWarnings = FALSE)
  temporario <- tempfile("sidra8880_", tmpdir = dirname(config$saida), fileext = ".csv")
  on.exit(unlink(temporario), add = TRUE)
  utils::write.table(saida, temporario, sep = ",", dec = ".", quote = TRUE,
    row.names = FALSE, na = "NA", fileEncoding = "UTF-8")
  if (!file.copy(temporario, config$saida, overwrite = TRUE)) stop("Falha ao gravar CSV final.")
  message("CSV: ", config$saida, " | ", nrow(saida), " meses | ", min(saida$Data),
    " a ", max(saida$Data), " | NA: ", faltas, " | Para, volume, 2022=100 sem ajuste sazonal.")
  invisible(saida)
}

if (!isTRUE(getOption("frota.sidra8880.apenas_funcoes", FALSE))) extrair_sidra_8880()
