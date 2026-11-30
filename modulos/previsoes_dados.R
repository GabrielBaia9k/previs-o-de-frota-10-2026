# ==============================================================================
# previsoes_dados.R | Leitura e avaliacao de previsoes compartilhadas.
# Funcoes de dados para o compilador local e os modulos de previsao.
# Carregar com a raiz do projeto como diretorio de trabalho.
# ==============================================================================

# As ordens de leitura, exibição e preferência do Real são independentes.
pt_catalogo_modelos <- data.frame(
  Modelo = c("ARIMA", "ETS", "SARIMA", "SARIMAX", "LSTM", "GRU", "XGBOOST", "PROPHET", "TCN"),
  Cor = c("#0891B2", "#D97706", "#059669", "#7C3AED", "#1D44B8",
    "#C0392B", "#DB2777", "#8B5A2B", "#4D7C0F"),
  Ordem_Leitura = c(3L, 4L, 5L, 6L, 1L, 2L, 7L, 8L, 9L),
  Prioridade_Real = c(6L, 5L, 4L, 3L, 2L, 1L, 7L, 8L, 9L),
  stringsAsFactors = FALSE
)
pt_catalogo_modelos$Arquivo <- paste0("previsoes_",
  tolower(pt_catalogo_modelos$Modelo), "_pre_comp.csv")
pt_catalogo_modelos$Arquivo[pt_catalogo_modelos$Modelo == "GRU"] <-
  "previsoes_gru_global_pre_comp.csv"
pt_modelos <- pt_catalogo_modelos$Modelo
pt_cores <- stats::setNames(pt_catalogo_modelos$Cor, pt_modelos)
pt_prioridade_real <- pt_modelos[order(pt_catalogo_modelos$Prioridade_Real)]

# --- Leitura e normalização ----------------------------------------------------

pt_normalizar_localidade <- function(x) {
  x <- trimws(as.character(x))
  estado <- toupper(x) %in% c(
    "PARÁ", "PARA", "PARÁ (GERAL)", "PARA (GERAL)"
  )
  x[estado] <- "Pará"
  x
}

pt_chave_localidade <- function(x) {
  x <- toupper(trimws(as.character(x)))
  x <- chartr(
    "ÁÀÂÃÄÉÈÊËÍÌÎÏÓÒÔÕÖÚÙÛÜÇ",
    "AAAAAEEEEIIIIOOOOOUUUUC",
    x
  )
  trimws(gsub("[^A-Z0-9]+", " ", x))
}

pt_numero <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  suppressWarnings(as.numeric(sub(
    ",", ".", trimws(as.character(x)), fixed = TRUE
  )))
}

pt_ler_csv <- function(caminho) {
  if (!file.exists(caminho) || dir.exists(caminho)) {
    stop("Arquivo não encontrado: ", caminho, call. = FALSE)
  }

  primeira <- readLines(
    caminho, n = 1L, warn = FALSE, encoding = "UTF-8"
  )

  if (length(primeira) == 0L || !nzchar(primeira)) {
    stop("O arquivo está vazio: ", caminho, call. = FALSE)
  }

  separador <- if (grepl(";", primeira, fixed = TRUE)) ";" else ","

  dados <- utils::read.table(
    caminho,
    header = TRUE,
    sep = separador,
    quote = "\"",
    colClasses = "character",
    stringsAsFactors = FALSE,
    check.names = FALSE,
    comment.char = "",
    fill = FALSE,
    fileEncoding = "UTF-8-BOM",
    na.strings = c("", "NA", "NaN", "NULL")
  )

  names(dados) <- trimws(sub("^\ufeff", "", names(dados)))
  dados
}

pt_previsoes_vazias <- function() {
  data.frame(
    Modelo = character(),
    Localidade = character(),
    Data = as.Date(character()),
    Real = numeric(),
    Previsao = numeric(),
    AIC = numeric(),
    BIC = numeric(),
    stringsAsFactors = FALSE
  )
}

pt_carregar_previsoes <- function(
    data_dir = here::here("Previsoes_output"), especificacoes = NULL, por_variavel = FALSE
) {
  if (is.null(especificacoes)) especificacoes <- pt_catalogo_modelos[
    order(pt_catalogo_modelos$Ordem_Leitura), c("Modelo", "Arquivo")]

  resultados <- list()
  avisos <- character()

  for (i in seq_len(nrow(especificacoes))) {
    modelo <- especificacoes$Modelo[i]
    caminho <- file.path(data_dir, especificacoes$Arquivo[i])

    resultado <- tryCatch({
      if (!file.exists(caminho)) {
        stop("arquivo não encontrado: ", caminho, call. = FALSE)
      }

      dados <- pt_ler_csv(caminho)

      if (!nrow(dados)) {
        stop("CSV sem registros: ", caminho, call. = FALSE)
      }

      coluna <- paste0("Previsao_", modelo)

      faltantes <- setdiff(
        c("Localidade", "Data", "Real", coluna),
        names(dados)
      )

      if (length(faltantes)) {
        stop(
          "colunas ausentes: ",
          paste(faltantes, collapse = ", "),
          call. = FALSE
        )
      }

      normalizado <- data.frame(
        Modelo = rep(modelo, nrow(dados)),
        Localidade = pt_normalizar_localidade(dados$Localidade),
        Data = as.Date(dados$Data),
        Real = pt_numero(dados$Real),
        Previsao = pt_numero(dados[[coluna]]),
        AIC = if ("AIC" %in% names(dados)) {
          pt_numero(dados$AIC)
        } else {
          rep(NA_real_, nrow(dados))
        },
        BIC = if ("BIC" %in% names(dados)) {
          pt_numero(dados$BIC)
        } else {
          rep(NA_real_, nrow(dados))
        },
        stringsAsFactors = FALSE
      )
      if (por_variavel) {
        variavel <- if ("Variavel" %in% names(dados)) trimws(dados$Variavel) else rep("LEGADO", nrow(dados))
        if (anyNA(variavel) || any(!grepl("^[A-Z][A-Z0-9_]*$", variavel))) {
          stop("Identificador invalido na coluna Variavel.")
        }
        normalizado$Variavel <- variavel
      }
      normalizado
    }, error = function(e) {
      avisos <<- c(
        avisos,
        paste0(modelo, ": ", conditionMessage(e))
      )
      NULL
    })

    if (!is.null(resultado)) {
      resultados[[modelo]] <- resultado
    }
  }

  dados <- if (length(resultados)) {
    do.call(rbind, resultados)
  } else {
    pt_previsoes_vazias()
  }
  if (por_variavel && !nrow(dados)) dados$Variavel <- character()

  rotulos <- dados[
    dados$Modelo %in% c("LSTM", "SARIMAX") &
      !is.na(dados$Localidade) &
      nzchar(dados$Localidade),
    c("Modelo", "Localidade"),
    drop = FALSE
  ]

  if (nrow(rotulos)) {
    rotulos <- rotulos[
      order(match(rotulos$Modelo, c("LSTM", "SARIMAX"))),
      ,
      drop = FALSE
    ]

    chaves_rotulos <- pt_chave_localidade(rotulos$Localidade)
    rotulos <- rotulos[!duplicated(chaves_rotulos), , drop = FALSE]
    chaves_rotulos <- pt_chave_localidade(rotulos$Localidade)

    idx <- match(
      pt_chave_localidade(dados$Localidade),
      chaves_rotulos
    )
    encontrados <- which(!is.na(idx))

    dados$Localidade[encontrados] <- rotulos$Localidade[idx[encontrados]]
  }

  rownames(dados) <- NULL
  list(dados = dados, avisos = avisos)
}

pt_filtrar_previsoes_localidade <- function(dados, localidade) {
  if (!length(localidade)) {
    return(dados[FALSE, , drop = FALSE])
  }

  chave <- pt_chave_localidade(
    pt_normalizar_localidade(localidade)
  )
  chaves <- pt_chave_localidade(
    pt_normalizar_localidade(dados$Localidade)
  )

  resultado <- dados[chaves %in% chave, , drop = FALSE]

  # Compatibilidade com saídas antigas que usavam Global para o estado.
  if ("PARA" %in% chave && !any(resultado$Modelo == "GRU")) {
    global <- dados[
      dados$Modelo == "GRU" & chaves %in% "GLOBAL",
      ,
      drop = FALSE
    ]

    if (nrow(global)) {
      global$Localidade <- "Pará"
      resultado <- rbind(resultado, global)
    }
  }

  resultado
}

pt_reais_projecao <- function(dados_completos, localidade) {
  reais <- pt_filtrar_previsoes_localidade(
    dados_completos, localidade
  ) |>
    dplyr::filter(!is.na(Data), is.finite(Real)) |>
    dplyr::mutate(
      Prioridade = match(Modelo, pt_prioridade_real)
    ) |>
    dplyr::arrange(Prioridade)

  reais |>
    dplyr::group_by(Data) |>
    dplyr::summarise(
      Valores_distintos = dplyr::n_distinct(Real),
      Real = dplyr::first(Real),
      Fonte = dplyr::first(Modelo),
      .groups = "drop"
    ) |>
    dplyr::arrange(Data)
}

pt_dados_projecoes_comparacao <- function(dados, localidade, modelos = pt_modelos) {
  pt_filtrar_previsoes_localidade(dados, localidade) |>
    dplyr::filter(
      Modelo %in% modelos,
      !is.na(Data),
      is.finite(Previsao)
    ) |>
    dplyr::group_by(Data, Modelo) |>
    dplyr::summarise(
      Previsao = dplyr::first(Previsao),
      .groups = "drop"
    ) |>
    dplyr::arrange(Data, Modelo)
}

# Produção: Real de 2016 a 2024. Validação: limites do treino da rodada.
# MASE/RMSSE sazonais usam pares do mesmo mês em anos consecutivos (m = 12).
# Referências: Hewamalage et al. (2023), DOI 10.1007/s10618-022-00894-5,
# e Forecasting: Principles and Practice, seção 5.8 (escalas sazonais).
pt_escalas_sazonais <- function(
    dados_completos, localidade,
    inicio = as.Date("2016-01-01"), fim = as.Date("2024-12-01"),
    modelo_referencia = "SARIMAX"
) {
  if (!inherits(inicio, "Date") || !inherits(fim, "Date") ||
      length(inicio) != 1L || length(fim) != 1L ||
      is.na(inicio) || is.na(fim) || inicio > fim) {
    stop("Limites inválidos para a escala sazonal.", call. = FALSE)
  }
  inicio <- as.Date(format(inicio, "%Y-%m-01"))
  fim <- as.Date(format(fim, "%Y-%m-01"))
  historico <- pt_filtrar_previsoes_localidade(
    dados_completos, localidade
  ) |>
    dplyr::filter(
      !is.na(Data), Data >= inicio, Data <= fim,
      is.finite(Real)
    )

  referencia <- historico |>
    dplyr::filter(Modelo == modelo_referencia) |>
    dplyr::transmute(Data, Real, Fonte = modelo_referencia)

  # Fallback somente se não houver Real histórico SARIMAX. Uma escala zero
  # não autoriza trocar a fonte; nessa situação a métrica fica indisponível.
  if (!nrow(referencia)) {
    referencia <- pt_reais_projecao(historico, localidade)
  }

  escala <- list(
    inicio = inicio, fim = fim, periodo = 12L,
    fonte = if (nrow(referencia)) {
      paste(unique(referencia$Fonte), collapse = ", ")
    } else {
      NA_character_
    },
    pares = 0L, mae = NA_real_, mse = NA_real_
  )
  if (!nrow(referencia)) return(escala)

  # Calendário completo: meses sem Real ficam NA. Remover lacunas antes de
  # deslocar 12 linhas criaria pares que não estão separados por 12 meses.
  calendario <- seq(inicio, fim, by = "month")
  if (length(calendario) <= 12L) return(escala)
  meses <- as.Date(format(referencia$Data, "%Y-%m-01"))
  valores <- referencia$Real[match(calendario, meses)]
  atuais <- valores[seq.int(13L, length(valores))]
  anteriores <- valores[seq_len(length(valores) - 12L)]
  conhecidos <- is.finite(atuais) & is.finite(anteriores)
  escala$pares <- as.integer(sum(conhecidos))

  if (escala$pares > 0L) {
    diferencas <- atuais[conhecidos] - anteriores[conhecidos]
    d1 <- mean(abs(diferencas))
    d2 <- mean(diferencas^2)
    escala$mae <- if (is.finite(d1)) d1 else NA_real_
    escala$mse <- if (is.finite(d2)) d2 else NA_real_
  }
  escala
}

pt_razao_erro <- function(numerador, denominador) {
  if (length(numerador) != 1L || length(denominador) != 1L ||
      !is.finite(numerador) || !is.finite(denominador) || denominador <= 0) {
    return(NA_real_)
  }
  valor <- numerador / denominador
  if (is.finite(valor)) valor else NA_real_
}

# Preparação compartilhada entre o total e os anos de uma mesma origem.
pt_preparar_avaliacao <- function(
    dados_completos, localidade, modelos, inicio_escala, fim_escala, modelo_referencia = "SARIMAX"
) {
  dados_localidade <- pt_filtrar_previsoes_localidade(
    dados_completos, localidade
  )
  escala <- pt_escalas_sazonais(
    dados_completos, localidade, inicio = inicio_escala, fim = fim_escala,
    modelo_referencia = modelo_referencia
  )

  # Cada previsão é avaliada contra o Real do próprio modelo.
  reais <- dados_localidade |>
    dplyr::filter(
      Modelo %in% modelos,
      !is.na(Data),
      is.finite(Real)
    ) |>
    dplyr::group_by(Modelo, Data) |>
    dplyr::summarise(
      Real = dplyr::first(Real),
      .groups = "drop"
    )

  referencia <- dados_localidade |>
    dplyr::filter(
      Modelo == modelo_referencia, !is.na(Data), is.finite(Previsao)
    ) |>
    dplyr::group_by(Data) |>
    dplyr::summarise(
      Previsao = dplyr::first(Previsao), Real = dplyr::first(Real), .groups = "drop"
    )

  list(reais = reais, referencia = referencia, escala = escala)
}

pt_tabela_erros_projecoes <- function(
    projecoes,
    dados_completos,
    localidade,
    periodo = "comum",
    inicio_escala = as.Date("2016-01-01"),
    fim_escala = as.Date("2024-12-01"),
    preparacao = NULL,
    ordem_modelos = pt_modelos,
    modelo_referencia = "SARIMAX",
    parear_referencia = FALSE
) {
  periodo <- match.arg(periodo, c("comum", "individual"))

  modelos <- ordem_modelos[
    ordem_modelos %in% unique(projecoes$Modelo)
  ]

  if (!length(modelos)) return(data.frame())

  if (is.null(preparacao)) {
    preparacao <- pt_preparar_avaliacao(
      dados_completos, localidade, modelos, inicio_escala, fim_escala, modelo_referencia
    )
  }
  reais <- preparacao$reais
  referencia <- preparacao$referencia
  escala <- preparacao$escala

  avaliacao <- projecoes |>
    dplyr::inner_join(reais, by = c("Modelo", "Data")) |>
    dplyr::filter(
      is.finite(Real),
      is.finite(Previsao)
    )

  # Modelos somente futuros ficam com métricas indisponíveis.
  # Eles não eliminam a avaliação dos modelos com observações.
  if (periodo == "comum" && nrow(avaliacao)) {
    datas_modelos <- split(
      as.numeric(avaliacao$Data),
      avaliacao$Modelo
    )

    datas_comuns <- Reduce(intersect, datas_modelos)

    avaliacao <- avaliacao[
      as.numeric(avaliacao$Data) %in% datas_comuns,
      ,
      drop = FALSE
    ]
  }

  resultados <- lapply(modelos, function(modelo) {
    parte <- avaliacao[
      avaliacao$Modelo == modelo,
      ,
      drop = FALSE
    ]

    n <- nrow(parte)
    erro <- parte$Previsao - parte$Real
    sem_zero <- parte$Real != 0
    mae <- if (n) mean(abs(erro)) else NA_real_
    rmse <- if (n) sqrt(mean(erro^2)) else NA_real_
    me <- if (n) mean(parte$Real - parte$Previsao) else NA_real_
    if (!is.finite(me)) me <- NA_real_

    # Avaliar a referência nos mesmos meses e valores reais da comparação.
    # Em validação por variável, o ganho usa a interseção com a referência
    # mesmo se as métricas próprias da variante usarem um período mais amplo.
    indices_ref <- match(parte$Data, referencia$Data)
    tem_ref <- !is.na(indices_ref)
    if (parear_referencia) {
      real_ref <- referencia$Real[indices_ref]
      tem_ref <- tem_ref & is.finite(real_ref) & real_ref == parte$Real
    } else if (!all(tem_ref)) {
      tem_ref[] <- FALSE
    }
    pares_ref <- which(tem_ref)
    mae_ref <- if (length(pares_ref)) {
      mean(abs(parte$Real[pares_ref] - referencia$Previsao[indices_ref[pares_ref]]))
    } else {
      NA_real_
    }
    mae_pareado <- if (length(pares_ref)) mean(abs(erro[pares_ref])) else NA_real_
    relmae <- pt_razao_erro(mae_pareado, mae_ref)
    fonte_ref <- if (parear_referencia) "da referência" else "do SARIMAX"
    motivo_relmae <- if (!n) {
      "Sem meses observados com previsão."
    } else if (!length(pares_ref)) {
      if (parear_referencia) "Sem meses pareados com a referência." else
        "SARIMAX sem previsão em todos os meses avaliados."
    } else if (!is.finite(mae_ref)) {
      paste("MAE", fonte_ref, "indisponível.")
    } else if (mae_ref == 0) {
      paste("MAE", fonte_ref, "igual a zero nos meses avaliados.")
    } else if (!is.finite(relmae)) {
      "Razão de erros indisponível."
    } else {
      ""
    }

    sst <- if (n) {
      sum((parte$Real - mean(parte$Real))^2)
    } else {
      NA_real_
    }

    linha <- data.frame(
      Modelo = modelo,
      Inicio = if (n) min(parte$Data) else as.Date(NA_character_),
      Fim = if (n) max(parte$Data) else as.Date(NA_character_),
      Periodos_validos = n,
      Periodos_MAPE = sum(sem_zero),

      MAPE = if (any(sem_zero)) {
        mean(abs(
          erro[sem_zero] / parte$Real[sem_zero]
        )) * 100
      } else {
        NA_real_
      },

      MAE = mae,
      RMSE = rmse,

      R2 = if (n >= 2L && is.finite(sst) && sst > 0) {
        1 - sum(erro^2) / sst
      } else {
        NA_real_
      },

      ME = me,
      MASE = pt_razao_erro(mae, escala$mae),
      RMSSE = pt_razao_erro(rmse, sqrt(escala$mse)),
      RelMAE = relmae,
      MAE_SARIMAX_ref = mae_ref,
      Motivo_RelMAE = motivo_relmae,

      stringsAsFactors = FALSE
    )
    if (parear_referencia) {
      linha$N_pares_referencia <- length(pares_ref)
      linha$MAE_pareado <- mae_pareado
      linha$Ganho_MAE_pct <- 100 * (1 - relmae)
    }
    linha
  })

  tabela <- do.call(rbind, resultados)
  attr(tabela, "escala_sazonal") <- escala
  tabela
}

# --- Validação temporal: CSVs independentes produzidos na máquina local --------

pt_localidades_validacao <- function(dados, abrangencia = c("geral", "municipio")) {
  abrangencia <- match.arg(abrangencia)
  if (!"Localidade" %in% names(dados)) return(character())
  locais <- unique(pt_normalizar_localidade(dados$Localidade))
  locais <- locais[!is.na(locais) & nzchar(locais)]
  estado <- pt_chave_localidade(locais) == "PARA"
  sort(locais[if (abrangencia == "geral") estado else !estado])
}

pt_especificacoes_validacao <- function(ano, fim, modelos = pt_modelos) {
  modelos <- pt_modelos[pt_modelos %in% modelos]
  sufixo <- if (ano == fim) sprintf("%04d", ano) else sprintf("%04d_%04d", ano, fim)
  data.frame(Modelo = modelos, Arquivo = file.path(modelos, paste0("previsoes_", tolower(modelos),
    "_teste_", sufixo, ".csv")), stringsAsFactors = FALSE)
}

pt_carregar_validacao <- function(
    previsoes_dir, ano_teste, ano_fim_teste = ano_teste, modelos = pt_modelos, por_variavel = FALSE
) {
  ano <- pt_numero(ano_teste)
  fim <- pt_numero(ano_fim_teste)
  if (length(ano) != 1L || !is.finite(ano) || ano != floor(ano) ||
      ano < 1900 || ano > 9998) stop("Ano de teste inválido.", call. = FALSE)
  if (length(fim) != 1L || !is.finite(fim) || fim != floor(fim) ||
      fim < ano || fim > 9998) stop("Ano final do teste inválido.", call. = FALSE)
  ano <- as.integer(ano)
  fim <- as.integer(fim)
  inicio_teste <- as.Date(sprintf("%04d-01-01", ano))
  fim_teste <- as.Date(sprintf("%04d-12-01", fim))
  especificacoes <- pt_especificacoes_validacao(ano, fim, modelos)
  modelos <- especificacoes$Modelo
  pasta <- file.path(previsoes_dir, "validacao_temporal")
  presentes <- file.exists(file.path(pasta, especificacoes$Arquivo)) &
    !dir.exists(file.path(pasta, especificacoes$Arquivo))
  # Um único leitor para todos os modelos. Ausências são esperadas enquanto
  # os outros controladores não tiverem gerado os CSVs da mesma janela.
  carregado <- pt_carregar_previsoes(
    pasta, especificacoes = especificacoes[presentes, , drop = FALSE], por_variavel = por_variavel
  )
  carregado$modelos_ausentes <- modelos[!presentes]
  if (length(carregado$modelos_ausentes)) carregado$avisos <- c(carregado$avisos,
    paste0("Sem arquivo desta janela: ", paste(carregado$modelos_ausentes, collapse = ", "), "."))
  # A chave da validacao por variavel permite mais de uma serie por modelo.
  chave <- c("Modelo", "Localidade", "Data", if (por_variavel) "Variavel")
  for (modelo in unique(carregado$dados$Modelo)) {
    dados <- carregado$dados[carregado$dados$Modelo == modelo, , drop = FALSE]
    reais <- if (por_variavel) unique(dados[is.finite(dados$Real), c("Localidade", "Data", "Real")])
    erro <- if (anyNA(dados$Data) || anyNA(dados$Localidade) ||
        any(!nzchar(dados$Localidade)) || any(format(dados$Data, "%d") != "01")) {
      "Há datas ou localidades inválidas no CSV da rodada."
    } else if (anyDuplicated(dados[chave])) {
      if (por_variavel) "Há meses duplicados por localidade e variável no CSV da rodada." else
        "Há meses duplicados por localidade no CSV da rodada."
    } else if (por_variavel && anyDuplicated(reais[c("Localidade", "Data")])) {
      "Há valores reais diferentes entre variantes da mesma localidade e mês."
    } else if (any(dados$Data > fim_teste) || any(is.finite(dados$Previsao) &
        (dados$Data < inicio_teste | dados$Data > fim_teste))) {
      "O CSV contém datas ou previsões fora da janela de teste solicitada."
    } else NULL
    if (!is.null(erro)) {
      carregado$dados <- carregado$dados[carregado$dados$Modelo != modelo, , drop = FALSE]
      carregado$avisos <- c(carregado$avisos, paste0(modelo, ": ", erro))
    }
  }
  rownames(carregado$dados) <- NULL
  carregado$modelos_disponiveis <- modelos[modelos %in% unique(carregado$dados$Modelo)]
  carregado$ano_teste <- ano
  carregado$ano_fim_teste <- fim
  carregado$meses_teste <- as.integer(12L * (fim - ano + 1L))
  carregado$inicio_teste <- inicio_teste
  carregado$fim_teste <- fim_teste
  carregado
}

pt_avaliar_validacao <- function(carregado, localidade, periodo = c("comum", "individual"),
    ordem_modelos = pt_modelos, modelo_referencia = "SARIMAX", parear_referencia = FALSE,
    horizonte_avaliacao = NULL) {
  periodo <- match.arg(periodo)
  limitar_avaliacao <- !is.null(horizonte_avaliacao)
  if (limitar_avaliacao && (!is.numeric(horizonte_avaliacao) || length(horizonte_avaliacao) != 1L ||
      !is.finite(horizonte_avaliacao) || horizonte_avaliacao < 1 ||
      horizonte_avaliacao != floor(horizonte_avaliacao))) {
    stop("O horizonte da avaliação deve ser um número inteiro positivo.", call. = FALSE)
  }
  dados <- pt_filtrar_previsoes_localidade(carregado$dados, localidade)
  if (!nrow(dados)) stop("Não há resultados da rodada para esta localidade.", call. = FALSE)
  datas_treino <- dados$Data[dados$Data < carregado$inicio_teste]
  fim_treino <- carregado$inicio_teste - 1L
  fim_escala <- as.Date(format(fim_treino, "%Y-%m-01"))
  # Uma escala por localidade/origem, compartilhada por total e anos. Quando
  # SARIMAX está presente, preservar seu histórico de referência, mesmo se
  # outro modelo trouxer um início diferente. Nunca incluir Real do teste.
  datas_referencia <- dados$Data[dados$Modelo == modelo_referencia & dados$Data < carregado$inicio_teste]
  inicio_escala <- if (length(datas_referencia)) min(datas_referencia) else
    if (length(datas_treino)) min(datas_treino) else fim_escala
  projecoes <- pt_dados_projecoes_comparacao(dados, localidade, ordem_modelos)
  modelos_locais <- ordem_modelos[ordem_modelos %in% unique(dados$Modelo)]
  datas <- seq(carregado$inicio_teste, carregado$fim_teste, by = "month")
  meses_avaliacao <- if (limitar_avaliacao) as.integer(min(horizonte_avaliacao, length(datas))) else length(datas)
  # Calendário completo por modelo: match nunca cruza dados de algoritmos.
  mensal <- do.call(rbind, lapply(modelos_locais, function(modelo) {
    parte <- dados[dados$Modelo == modelo, , drop = FALSE]
    idx <- match(datas, parte$Data)
    data.frame(Modelo = modelo, Data = datas, Real = parte$Real[idx],
      Previsao = parte$Previsao[idx], Horizonte = seq_along(datas))
  }))
  mensal$Real[!is.finite(mensal$Real)] <- NA_real_
  mensal$Previsao[!is.finite(mensal$Previsao)] <- NA_real_
  mensal$Erro <- mensal$Real - mensal$Previsao
  mensal$Erro_absoluto <- abs(mensal$Erro)
  mensal$Erro[!is.finite(mensal$Erro)] <- NA_real_
  mensal$Erro_absoluto[!is.finite(mensal$Erro_absoluto)] <- NA_real_
  # Aplicar o limite aos meses do calendário antes de parear ou cruzar séries.
  # O mensal completo continua disponível para o gráfico e o download.
  no_horizonte <- mensal$Horizonte <= meses_avaliacao
  pareados <- no_horizonte & is.finite(mensal$Real) & is.finite(mensal$Previsao)
  datas_modelos <- split(as.numeric(mensal$Data[pareados]), mensal$Modelo[pareados])
  datas_comuns <- if (length(datas_modelos)) Reduce(intersect, datas_modelos) else numeric()
  mensal$Usado_metricas <- pareados &
    (periodo == "individual" | as.numeric(mensal$Data) %in% datas_comuns)
  projecoes_metricas <- if (limitar_avaliacao) {
    mensal[no_horizonte, c("Modelo", "Data", "Previsao"), drop = FALSE]
  } else projecoes
  modelos <- ordem_modelos[ordem_modelos %in% unique(projecoes_metricas$Modelo)]
  preparacao <- if (length(modelos)) pt_preparar_avaliacao(
    dados, localidade, modelos, inicio_escala, fim_escala, modelo_referencia) else NULL
  # Aplicar a mesma amostra comum no total e em cada bloco anual. Modelos
  # sem qualquer par observado não eliminam a avaliação dos demais.
  if (periodo == "comum" && !is.null(preparacao)) preparacao$reais <-
    preparacao$reais[as.numeric(preparacao$reais$Data) %in% datas_comuns, , drop = FALSE]
  tabela <- pt_tabela_erros_projecoes(projecoes_metricas, dados, localidade,
    periodo = periodo, inicio_escala = inicio_escala,
    fim_escala = fim_escala, preparacao = preparacao, ordem_modelos = ordem_modelos,
    modelo_referencia = modelo_referencia, parear_referencia = parear_referencia)
  # Mesmo treino/escala em todos os blocos anuais desta origem. Permite ler
  # o comportamento em 2025 separadamente do erro de todo o horizonte.
  anos <- if (limitar_avaliacao) integer() else seq.int(carregado$ano_teste, carregado$ano_fim_teste)
  anuais <- lapply(anos, function(ano) {
    parte <- projecoes[format(projecoes$Data, "%Y") == as.character(ano), , drop = FALSE]
    erros <- pt_tabela_erros_projecoes(parte, dados, localidade,
      periodo = periodo, inicio_escala = inicio_escala,
      fim_escala = fim_escala, preparacao = preparacao, ordem_modelos = ordem_modelos,
      modelo_referencia = modelo_referencia, parear_referencia = parear_referencia)
    if (!nrow(erros)) return(NULL)
    erros$Ano <- as.integer(ano)
    erros
  })
  anuais <- Filter(Negate(is.null), anuais)
  anuais <- if (length(anuais)) do.call(rbind, anuais) else data.frame()
  cobertura <- do.call(rbind, lapply(modelos_locais, function(modelo) {
    parte <- mensal[no_horizonte & mensal$Modelo == modelo, , drop = FALSE]
    treino <- dados$Data[dados$Modelo == modelo & dados$Data < carregado$inicio_teste]
    data.frame(Modelo = modelo,
      Inicio_treino = if (length(treino)) min(treino) else as.Date(NA_character_),
      Fim_treino = if (length(treino)) max(treino) else as.Date(NA_character_),
      Meses_Real = sum(is.finite(parte$Real)),
      Meses_Previsao = sum(is.finite(parte$Previsao)),
      Meses_pareados = sum(is.finite(parte$Real) & is.finite(parte$Previsao)),
      Meses_avaliados = sum(parte$Usado_metricas))
  }))
  avisos <- character()
  ausentes_local <- setdiff(carregado$modelos_disponiveis, modelos_locais)
  if (length(ausentes_local)) avisos <- c(avisos, paste0(
    "Sem dados desta localidade: ", paste(ausentes_local, collapse = ", "), "."))
  reais <- pt_reais_projecao(dados, localidade)
  divergentes <- reais$Valores_distintos > 1L
  if (any(divergentes)) avisos <- c(avisos, paste0(
    "Valores reais divergentes entre modelos em ", sum(divergentes), " mês(es), sendo ",
    sum(divergentes & reais$Data >= carregado$inicio_teste),
    " no teste. Cada métrica usa o Real do próprio CSV; confira a comparação."))
  if (nrow(tabela)) {
    sem_referencia <- nzchar(tabela$Motivo_RelMAE)
    if (any(sem_referencia)) avisos <- c(avisos, paste0(
      tabela$Modelo[sem_referencia], ": RelMAE indisponível. ", tabela$Motivo_RelMAE[sem_referencia]))
  }
  resultado <- list(completos = dados, projecoes = projecoes, metricas = tabela,
    metricas_anuais = anuais, mensal = mensal, meses_teste = carregado$meses_teste,
    inicio_treino = if (length(datas_treino)) min(datas_treino) else as.Date(NA_character_),
    fim_treino = fim_treino,
    meses_validos = length(datas_comuns), cobertura = cobertura, avisos = avisos,
    periodo = periodo)
  if (limitar_avaliacao) {
    resultado$meses_avaliacao <- meses_avaliacao
    resultado$inicio_avaliacao <- datas[1L]
    resultado$fim_avaliacao <- seq(datas[meses_avaliacao], by = "month", length.out = 2L)[2L] - 1L
  }
  resultado
}

# Compatibilidade com chamadas anteriores; o painel usa as funções genéricas.
pt_carregar_validacao_sarimax <- function(previsoes_dir, ano_teste, ano_fim_teste = ano_teste) {
  pt_carregar_validacao(previsoes_dir, ano_teste, ano_fim_teste, modelos = "SARIMAX")
}

pt_avaliar_validacao_sarimax <- function(carregado, localidade) {
  resultado <- pt_avaliar_validacao(carregado, localidade, periodo = "individual")
  resultado$mensal <- resultado$mensal[c("Data", "Real", "Previsao", "Horizonte", "Erro", "Erro_absoluto")]
  resultado[c("completos", "projecoes", "metricas", "metricas_anuais", "mensal",
    "meses_teste", "inicio_treino", "fim_treino", "meses_validos")]
}

# --- Preparacao compartilhada e escrita dos downloads --------------------------
# Recebe os arquivos ja lidos no cache. Avaliar uma vez por origem preserva a
# amostra comum e a escala usadas no total e nos respectivos blocos anuais.
pt_preparar_exportacao_validacao <- function(arquivos, localidade, periodo = "comum",
    avaliar = pt_avaliar_validacao) {
  periodo <- match.arg(periodo, c("comum", "individual"))
  if (length(localidade) != 1L || is.na(localidade) || !nzchar(localidade)) {
    stop("Selecione uma localidade para exportar a validacao.", call. = FALSE)
  }
  rodadas <- list()
  avisos <- character()
  for (carregado in arquivos) {
    origem <- paste0(carregado$ano_teste, "–", carregado$ano_fim_teste)
    if (length(carregado$avisos)) avisos <- c(avisos, paste0(origem, ": ", carregado$avisos))
    locais <- pt_filtrar_previsoes_localidade(carregado$dados, localidade)
    if (!nrow(locais)) {
      avisos <- c(avisos, paste0(origem, ": sem resultados para ", localidade, "."))
      next
    }
    avaliacao <- tryCatch(avaliar(carregado, localidade, periodo),
      error = function(e) {
        avisos <<- c(avisos, paste0(origem, ": ", conditionMessage(e)))
        NULL
      })
    if (is.null(avaliacao)) next
    if (length(avaliacao$avisos)) avisos <- c(avisos, paste0(origem, ": ", avaliacao$avisos))
    if (!nrow(avaliacao$projecoes)) {
      avisos <- c(avisos, paste0(origem, ": sem previsoes validas para ", localidade, "."))
      next
    }
    rodadas[[as.character(carregado$ano_teste)]] <- list(
      ano_teste = carregado$ano_teste, ano_fim_teste = carregado$ano_fim_teste,
      inicio_teste = carregado$inicio_teste, fim_teste = carregado$fim_teste,
      meses_teste = carregado$meses_teste, localidade = localidade,
      avaliacao = avaliacao)
  }
  list(rodadas = rodadas, avisos = unique(avisos))
}

# CSV para Excel/R: UTF-8 com BOM, separador ';', decimal ',', NA explicito,
# datas ISO e valores originais, sem aplicar o arredondamento visual do DT.
pt_gravar_csv_validacao <- function(tabela, arquivo) {
  if (!is.data.frame(tabela) || !nrow(tabela)) stop("Nao ha resultados para exportar.", call. = FALSE)
  for (nome in names(tabela)) {
    if (inherits(tabela[[nome]], "Date")) tabela[[nome]] <- format(tabela[[nome]], "%Y-%m-%d")
    if (is.character(tabela[[nome]])) tabela[[nome]] <- enc2utf8(tabela[[nome]])
    if (is.numeric(tabela[[nome]])) tabela[[nome]][!is.finite(tabela[[nome]])] <- NA_real_
  }
  utils::write.csv2(tabela, arquivo, row.names = FALSE, na = "NA", fileEncoding = "UTF-8")
  bytes <- readBin(arquivo, what = "raw", n = file.info(arquivo)$size)
  writeBin(c(as.raw(c(239L, 187L, 191L)), bytes), arquivo)
  invisible(arquivo)
}

# --- Exportacao da validacao: transformar resultados ja avaliados --------------
# rodadas: lista de registros com ano_teste, ano_fim_teste, inicio_teste,
# fim_teste (primeiro dia do ultimo mes), meses_teste, localidade e avaliacao.
# avaliacao e o retorno existente de pt_avaliar_validacao(); estas funcoes
# nao leem CSVs, nao ajustam modelos e nao recalculam nenhuma metrica.

pt_metadados_exportacao_validacao <- function(rodada, modelos, variaveis = NULL) {
  avaliacao <- rodada$avaliacao
  cobertura <- avaliacao$cobertura
  n <- length(modelos)
  idx <- if (is.null(variaveis)) match(as.character(modelos), cobertura$Modelo) else
    match(paste(modelos, variaveis), paste(cobertura$Modelo, cobertura$Variavel))
  ultimo_mes <- as.Date(format(as.Date(rodada$fim_teste), "%Y-%m-01"))
  # A grade mensal do leitor usa o primeiro dia; no CSV o fim da janela
  # identifica o ultimo dia do mes. Data/Horizonte continuam na grade original.
  fim_teste <- seq(ultimo_mes, by = "month", length.out = 2L)[2L] - 1L
  dados <- data.frame(
    Localidade = rep(as.character(rodada$localidade), n),
    Modelo = as.character(modelos),
    Ano_inicio_teste = rep(as.integer(rodada$ano_teste), n),
    Ano_fim_teste = rep(as.integer(rodada$ano_fim_teste), n),
    Inicio_treino_modelo = as.Date(cobertura$Inicio_treino[idx]),
    Ultimo_mes_historico_treino = as.Date(cobertura$Fim_treino[idx]),
    Corte_treino = rep(as.Date(avaliacao$fim_treino), n),
    Inicio_teste = rep(as.Date(rodada$inicio_teste), n),
    Fim_teste = rep(fim_teste, n),
    Meses_teste = rep(as.integer(rodada$meses_teste), n),
    Periodo_metricas = rep(as.character(avaliacao$periodo), n),
    stringsAsFactors = FALSE
  )
  if (!is.null(variaveis)) dados$Variavel <- as.character(variaveis)
  if (!is.null(avaliacao$meses_avaliacao)) {
    dados$Inicio_avaliacao <- rep(avaliacao$inicio_avaliacao, n)
    dados$Fim_avaliacao <- rep(avaliacao$fim_avaliacao, n)
    dados$Meses_avaliacao <- rep(avaliacao$meses_avaliacao, n)
  }
  dados
}

# Uma linha por origem/modelo/mes da localidade selecionada. Inclui lacunas
# mensais e flag Usado_metricas; nao aplica filtro de legenda ou paginacao DT.
pt_exportar_previsoes_validacao <- function(rodadas) {
  partes <- lapply(rodadas, function(rodada) {
    tabela <- rodada$avaliacao$mensal
    if (is.null(tabela) || !nrow(tabela)) return(NULL)
    campos <- c("Data", "Horizonte", "Real", "Previsao", "Erro", "Erro_absoluto", "Usado_metricas")
    valores <- tabela[campos]
    valores$Data <- as.Date(valores$Data)
    valores$Horizonte <- as.integer(valores$Horizonte)
    valores$Usado_metricas <- as.logical(valores$Usado_metricas)
    for (nome in c("Real", "Previsao", "Erro", "Erro_absoluto")) {
      valores[[nome]][!is.finite(valores[[nome]])] <- NA_real_
    }
    cbind(pt_metadados_exportacao_validacao(rodada, tabela$Modelo, tabela$Variavel), valores)
  })
  partes <- Filter(Negate(is.null), partes)
  if (!length(partes)) return(data.frame())
  resultado <- do.call(rbind, partes)
  ordem <- if ("Variavel" %in% names(resultado)) order(resultado$Ano_inicio_teste,
    resultado$Modelo, match(resultado$Variavel, unique(resultado$Variavel)), resultado$Data) else
      order(resultado$Ano_inicio_teste, resultado$Modelo, resultado$Data)
  resultado <- resultado[ordem, , drop = FALSE]
  rownames(resultado) <- NULL
  resultado
}

# Uma linha por origem/modelo/escopo. Com limite de avaliação, o total
# identifica os meses do recorte e é a única linha por variante e origem.
pt_exportar_metricas_validacao <- function(rodadas) {
  partes <- lapply(rodadas, function(rodada) {
    avaliacao <- rodada$avaliacao
    # Copiar o atributo antes de consolidar tabelas. Os blocos anuais usam a
    # mesma escala do total desta origem; nao estimar outra escala por ano.
    escala <- attr(avaliacao$metricas, "escala_sazonal")
    campos <- c("Inicio", "Fim", "Periodos_validos", "Periodos_MAPE", "MAPE", "MAE", "RMSE", "R2",
      "ME", "MASE", "RMSSE", "RelMAE", "MAE_SARIMAX_ref", "Motivo_RelMAE")
    calendario <- seq(as.Date(rodada$inicio_teste), as.Date(rodada$fim_teste), by = "month")
    limitado <- !is.null(avaliacao$meses_avaliacao)
    if (limitado) calendario <- head(calendario, avaliacao$meses_avaliacao)
    anos_calendario <- as.integer(format(calendario, "%Y"))
    ano_total <- if (limitado && length(unique(anos_calendario)) == 1L) anos_calendario[1L] else NA_integer_
    escopos <- if (limitado) "total" else c("total", "anual")
    blocos <- lapply(escopos, function(escopo) {
      tabela <- if (escopo == "total") avaliacao$metricas else avaliacao$metricas_anuais
      if (is.null(tabela) || !nrow(tabela)) return(NULL)
      n <- nrow(tabela)
      anos <- if (escopo == "total") rep(ano_total, n) else as.integer(tabela$Ano)
      limites <- lapply(seq_len(n), function(i) {
        # Limites NOMINAIS na grade mensal. Inicio/Fim da tabela original
        # identificam os meses efetivamente avaliados, com suas contagens.
        indices <- if (escopo == "total") seq_along(calendario) else which(anos_calendario == anos[i])
        if (length(indices)) as.integer(range(indices)) else c(NA_integer_, NA_integer_)
      })
      extras <- intersect(c("N_pares_referencia", "MAE_pareado", "Ganho_MAE_pct"), names(tabela))
      valores <- tabela[c(campos, extras)]
      attr(valores, "escala_sazonal") <- NULL
      valores$Inicio <- as.Date(valores$Inicio)
      valores$Fim <- as.Date(valores$Fim)
      for (nome in c("MAPE", "MAE", "RMSE", "R2", "ME", "MASE", "RMSSE", "RelMAE", "MAE_SARIMAX_ref")) {
        valores[[nome]][!is.finite(valores[[nome]])] <- NA_real_
      }
      if (!is.null(tabela$Variavel)) names(valores)[names(valores) == "MAE_SARIMAX_ref"] <- "MAE_referencia"
      escala_colunas <- data.frame(
        Fonte_escala = rep(if (is.null(escala$fonte)) NA_character_ else as.character(escala$fonte), n),
        Inicio_escala = rep(if (is.null(escala$inicio)) as.Date(NA_character_) else as.Date(escala$inicio), n),
        Fim_escala = rep(if (is.null(escala$fim)) as.Date(NA_character_) else as.Date(escala$fim), n),
        Periodo_escala = rep(if (is.null(escala$periodo)) NA_integer_ else as.integer(escala$periodo), n),
        Pares_escala = rep(if (is.null(escala$pares)) NA_integer_ else as.integer(escala$pares), n),
        MAE_escala = rep(if (is.null(escala$mae)) NA_real_ else as.numeric(escala$mae), n),
        MSE_escala = rep(if (is.null(escala$mse)) NA_real_ else as.numeric(escala$mse), n),
        stringsAsFactors = FALSE
      )
      for (nome in c("MAE_escala", "MSE_escala")) escala_colunas[[nome]][!is.finite(escala_colunas[[nome]])] <- NA_real_
      cbind(pt_metadados_exportacao_validacao(rodada, tabela$Modelo, tabela$Variavel),
        data.frame(Escopo = rep(escopo, n), Ano_avaliado = anos,
          Horizonte_inicial = vapply(limites, function(x) x[1L], integer(1L)),
          Horizonte_final = vapply(limites, function(x) x[2L], integer(1L)),
          stringsAsFactors = FALSE), valores, escala_colunas)
    })
    blocos <- Filter(Negate(is.null), blocos)
    if (length(blocos)) do.call(rbind, blocos) else NULL
  })
  partes <- Filter(Negate(is.null), partes)
  if (!length(partes)) return(data.frame())
  resultado <- do.call(rbind, partes)
  resultado <- resultado[order(resultado$Ano_inicio_teste, resultado$Modelo,
    match(resultado$Escopo, c("total", "anual")), resultado$Ano_avaliado, na.last = TRUE), , drop = FALSE]
  rownames(resultado) <- NULL
  resultado
}

pt_preparar_grafico_projecoes <- function(projecoes, reais, coluna_serie, ordem_series) {
  datas <- sort(unique(c(
    reais$Data,
    projecoes$Data
  )))
  datas <- datas[!is.na(datas)]

  valores <- c(reais$Real, projecoes$Previsao)
  valores <- valores[is.finite(valores)]

  if (!length(datas) || !length(valores)) {
    stop(
      "Não há projeções ou valores reais para desenhar.",
      call. = FALSE
    )
  }

  janela <- range(datas)

  if (diff(as.numeric(janela)) == 0) {
    janela <- janela + c(-15, 15)
  }

  presentes <- ordem_series[ordem_series %in% unique(projecoes[[coluna_serie]])]

  # Regularizar apenas a visualizacao: lacunas continuam NA, sem interpolacao.
  datas <- sort(unique(c(datas, seq(min(datas), max(datas), by = "month"))))
  dados_grafico <- data.frame(Data = datas)
  if (nrow(reais)) {
    dados_grafico$Real <- reais$Real[match(datas, reais$Data)]
  }
  for (serie in presentes) {
    parte <- projecoes[projecoes[[coluna_serie]] == serie, , drop = FALSE]
    dados_grafico[[serie]] <- parte$Previsao[match(datas, parte$Data)]
  }

  list(pontos = dados_grafico, janela = janela)
}

# --- Protocolo multivariado -------------------------------------------------

pm_anos_validacao <- 2021:2025
pm_horizonte_validacao <- 12L
pm_esquema_validacao_compilada <- 1L
pm_colunas_auxiliares_metricas <- c("Chave_localidade", "Tem_previsao", "Meses_pareados",
  "Meses_comuns", "Meses_avaliados_rodada", "Avisos_rodada")

# Ordem das variantes na avaliacao e nas tabelas.
pm_ordem_variantes <- c("REFERENCIA", "GASOLINA_C_M3", "OLEO_DIESEL_M3",
  "ETANOL_HIDRATADO_M3", "JUROS_AQUISICAO_VEICULOS_PF_AM", "IBCR_PA_DIF1_MENSAL", "LEGADO")

# Aplicar o escopo atual tambem ao ler diagnosticos de versoes anteriores.
pm_variavel_ativa <- function(variavel) {
  !(trimws(variavel) %in% c("QUEROSENE_AVIACAO_M3", "QUEROSENE_ILUMINANTE_M3",
    "GLP_M3", "GASOLINA_AVIACAO_M3", "OLEO_COMBUSTIVEL_M3"))
}

pm_carregar_validacao_variantes <- function(pasta, ano) {
  carregado <- pt_carregar_validacao(pasta, ano, ano_fim_teste = max(pm_anos_validacao), por_variavel = TRUE)
  dados <- carregado$dados
  carregado$dados <- dados[pm_variavel_ativa(dados$Variavel), , drop = FALSE]
  carregado
}

pm_selecionar_modelo_validacao <- function(carregado, modelo) {
  dados <- carregado$dados
  carregado$dados <- dados[dados$Modelo %in% modelo, , drop = FALSE]
  carregado$modelos_disponiveis <- intersect(carregado$modelos_disponiveis, modelo)
  carregado
}

pm_avaliar_validacao_variantes <- function(carregado, localidade, periodo) {
  # O filtro compartilhado tambem resolve formatos antigos de localidade.
  dados <- pt_filtrar_previsoes_localidade(carregado$dados, localidade)
  modelo <- unique(dados$Modelo)
  if (length(modelo) != 1L) stop("Selecione uma localidade com resultados do algoritmo.")
  ordem <- c(pm_ordem_variantes, sort(setdiff(dados$Variavel, pm_ordem_variantes)))
  # O avaliador comum agrupa por serie. Nesta chamada, a chave da serie e
  # Variavel; devolver Modelo e Variavel em campos distintos ao painel/CSV.
  dados$Modelo <- dados$Variavel
  carregado$dados <- dados
  carregado$modelos_disponiveis <- unique(dados$Variavel)
  avaliacao <- pt_avaliar_validacao(carregado, localidade, periodo,
    ordem_modelos = ordem, modelo_referencia = "REFERENCIA", parear_referencia = TRUE,
    horizonte_avaliacao = pm_horizonte_validacao)
  for (nome in c("completos", "projecoes", "metricas", "metricas_anuais", "mensal", "cobertura")) {
    d <- avaliacao[[nome]]
    if ("Modelo" %in% names(d)) {
      d$Variavel <- d$Modelo
      d$Modelo <- rep(modelo, nrow(d))
      avaliacao[[nome]] <- d
    }
  }
  avaliacao
}

# A tabela de exportação traz uma linha por variante e origem no horizonte fixado.
# Ponderar pelos meses reproduz a consolidação dos erros mensais. O ganho usa
# exclusivamente os MAEs no pareamento com a referência de cada rodada.
pm_resumir_validacao_cruzada <- function(metricas) {
  if (!nrow(metricas)) return(data.frame())
  media <- function(valores, pesos) {
    usar <- is.finite(valores) & pesos > 0L
    if (any(usar)) stats::weighted.mean(valores[usar], pesos[usar]) else NA_real_
  }
  variaveis <- unique(metricas$Variavel)
  ordem <- c(intersect(pm_ordem_variantes, variaveis), setdiff(variaveis, pm_ordem_variantes))
  linhas <- lapply(ordem, function(variavel) {
    parte <- metricas[metricas$Variavel == variavel, , drop = FALSE]
    meses <- parte$Periodos_validos
    pares <- ifelse(is.finite(parte$MAE_pareado) & is.finite(parte$MAE_referencia),
      parte$N_pares_referencia, 0L)
    ganho <- 100 * (1 - pt_razao_erro(media(parte$MAE_pareado, pares), media(parte$MAE_referencia, pares)))
    ganhos_anuais <- parte$Ganho_MAE_pct[is.finite(parte$Ganho_MAE_pct)]
    data.frame(Variavel = variavel, MAE = media(parte$MAE, meses),
      RMSE = sqrt(media(parte$RMSE^2, meses)), Ganho_MAE_pct = ganho,
      Rodadas_avaliadas = sum(meses > 0L), Rodadas_com_ganho = sum(ganhos_anuais > 0),
      Rodadas_com_comparacao = length(ganhos_anuais), Meses_avaliados = sum(meses),
      N_pares_referencia = sum(pares), stringsAsFactors = FALSE)
  })
  do.call(rbind, linhas)
}

