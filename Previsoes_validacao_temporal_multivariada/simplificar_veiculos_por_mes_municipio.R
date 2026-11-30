# VEICULOS-MENSAIS-SIMPLIFICADO-1 — preparacao de dados, somente R base.
# Executar na raiz do projeto:
# source("Previsoes_validacao_temporal_multivariada/simplificar_veiculos_por_mes_municipio.R",
#        encoding = "UTF-8")

# 1. CONFIGURACAO. Preservar a fonte original e todo o periodo disponivel.
config_simplificacao_veiculos <- list(
  entrada = "data/veiculos_por_mes_municipio.csv",
  saida = "data/veiculos_por_mes_municipio_simplificado.csv"
)

svpm_numero <- function(x, coluna, permitir_na = FALSE) {
  x <- trimws(x)
  x[x %in% c("", "NA", "NaN", "NULL")] <- NA_character_
  valor <- suppressWarnings(as.numeric(x))
  if (any(!is.na(x) & !is.finite(valor)) ||
      (!permitir_na && anyNA(valor)) ||
      any(valor != floor(valor), na.rm = TRUE)) {
    stop("Valores invalidos em ", coluna, ": use numeros inteiros",
      if (permitir_na) " ou NA." else ".", call. = FALSE)
  }
  valor
}

executar_simplificacao_veiculos <- function(config = config_simplificacao_veiculos) {
  op <- options(OutDec = ".")
  on.exit(options(op), add = TRUE)
  for (campo in c("entrada", "saida")) {
    valor <- config[[campo]]
    if (!is.character(valor) || length(valor) != 1L || is.na(valor) || !nzchar(trimws(valor))) {
      stop("Configure um caminho valido em ", campo, ".", call. = FALSE)
    }
  }
  if (!file.exists(config$entrada) || dir.exists(config$entrada)) {
    stop("Arquivo necessario: ", config$entrada, call. = FALSE)
  }

  # 2. LEITURA. Quantidades vazias permanecem NA; nao se tornam zero.
  x <- utils::read.csv(config$entrada, colClasses = "character",
    check.names = FALSE, encoding = "UTF-8",
    na.strings = c("", "NA", "NaN", "NULL"), strip.white = TRUE)
  names(x) <- trimws(sub("^\ufeff", "", names(x)))
  colunas <- c("LOCAL", "ANO", "MES", "TIPO_VEICULO", "QTD_VEICULO")
  if (!nrow(x) || anyDuplicated(names(x)) || !all(colunas %in% names(x))) {
    stop("CSV vazio, cabecalhos duplicados ou colunas obrigatorias ausentes: ",
      paste(colunas, collapse = ", "), call. = FALSE)
  }
  x <- x[colunas]
  x$LOCAL <- trimws(x$LOCAL)
  x$TIPO_VEICULO <- trimws(x$TIPO_VEICULO)

  # 3. VALIDACAO. Duplicatas de uma categoria nao podem ser contadas duas vezes.
  if (anyNA(x$LOCAL) || any(!nzchar(x$LOCAL)) ||
      anyNA(x$TIPO_VEICULO) || any(!nzchar(x$TIPO_VEICULO))) {
    stop("Municipio ou tipo de veiculo sem identificacao.", call. = FALSE)
  }
  x$ANO <- svpm_numero(x$ANO, "ANO")
  x$MES <- svpm_numero(x$MES, "MES")
  x$QTD_VEICULO <- svpm_numero(x$QTD_VEICULO, "QTD_VEICULO", permitir_na = TRUE)
  if (any(x$ANO < 1 | x$ANO > 9999 | x$MES < 1 | x$MES > 12) ||
      any(x$QTD_VEICULO < 0, na.rm = TRUE)) {
    stop("Ano/mes fora do intervalo ou quantidade negativa.", call. = FALSE)
  }
  x$ANO <- as.integer(x$ANO)
  x$MES <- as.integer(x$MES)
  if (anyDuplicated(x[c("LOCAL", "ANO", "MES", "TIPO_VEICULO")])) {
    stop("Duplicata municipio/ano/mes/tipo; revise a fonte antes de somar.", call. = FALSE)
  }

  # 4. SIMPLIFICACAO. Somar os tipos observados antes de retirar TIPO_VEICULO.
  # Um NA informado em qualquer tipo torna desconhecido o total daquele mes.
  # Meses sem linhas continuam ausentes; nao criar zeros nem interpolar lacunas.
  # O resultado e o fluxo mensal observado de registros, nao estoque de frota.
  resultado <- stats::aggregate(x["QTD_VEICULO"],
    by = x[c("LOCAL", "ANO", "MES")], FUN = sum, na.rm = FALSE)
  resultado <- resultado[order(resultado$LOCAL, resultado$ANO, resultado$MES,
    method = "radix"), c("LOCAL", "ANO", "MES", "QTD_VEICULO")]
  rownames(resultado) <- NULL
  if (any(!is.na(resultado$QTD_VEICULO) & !is.finite(resultado$QTD_VEICULO))) {
    stop("Total mensal fora do intervalo numerico.", call. = FALSE)
  }

  # 5. EXPORTACAO. Gravar somente a tabela simplificada, em UTF-8 e ponto decimal.
  pasta <- dirname(config$saida)
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  destino <- normalizePath(file.path(pasta, basename(config$saida)),
    winslash = "/", mustWork = FALSE)
  origem <- normalizePath(config$entrada, winslash = "/", mustWork = TRUE)
  if (tolower(destino) == tolower(origem) || dir.exists(config$saida)) {
    stop("A saida deve ser um arquivo diferente da fonte original.", call. = FALSE)
  }
  temporario <- tempfile("veiculos_simplificados_", tmpdir = pasta)
  on.exit(unlink(temporario), add = TRUE)
  utils::write.table(resultado, temporario, sep = ",", dec = ".", na = "NA",
    row.names = FALSE, fileEncoding = "UTF-8", qmethod = "double")
  if (!file.copy(temporario, config$saida, overwrite = TRUE)) {
    stop("Nao foi possivel gravar: ", config$saida, call. = FALSE)
  }
  meses <- resultado$ANO * 12L + resultado$MES
  inicio <- which.min(meses)
  fim <- which.max(meses)
  message("Simplificacao concluida: ", nrow(x), " registros de entrada -> ",
    nrow(resultado), " municipios/mes; ", length(unique(resultado$LOCAL)), " municipios.")
  message(sprintf("Periodo preservado: %02d/%04d a %02d/%04d; totais NA: %d.",
    resultado$MES[inicio], resultado$ANO[inicio], resultado$MES[fim], resultado$ANO[fim],
    sum(is.na(resultado$QTD_VEICULO))))
  message("CSV gravado em: ", config$saida)
  invisible(resultado)
}

if (!isTRUE(getOption("frota.simplificacao.apenas_funcoes", FALSE))) {
  executar_simplificacao_veiculos()
}
