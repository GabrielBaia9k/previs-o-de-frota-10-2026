# ==============================================================================
# previsoes_multivariada.R | MULTIVARIADA-FRONTEND-17-VALIDACAO-COMPILADA
# Template: secoes de projecoes/validacao de modulos/previsoes_todos.R.
# Carregar depois desse modulo: leitores, metricas, graficos e exportadores pt_*
# sao compartilhados. Este arquivo define somente UI/servidor Shiny.
#
# Fonte exploratoria: data/dados_mensais_multivariados_unificados.csv.
# pearson_spearman.R prepara os diagnosticos; Shiny nao le a fonte bruta.
# Scripts locais: Previsoes_validacao_temporal_multivariada/ (P maiusculo).
# Resultados: Previsoes_output/multivariada/previsoes_<modelo>_pre_comp.csv;
# GRU conserva previsoes_gru_global_pre_comp.csv.
# A validação usa os lotes CSV de multivariada/painel_validacao/.
# compilar_resultados_validacao.R prepara gráficos, métricas, erros e cobertura.
# O histórico e os primeiros 12 meses aparecem no gráfico. Os downloads
# incluem as trajetórias completas e as métricas de cada rodada.
#
# DIAGNOSTICOS opcionais, calculados pelos scripts locais:
# Previsoes_output/multivariada/diagnosticos/correlacoes.csv
#   Localidade,Inicio_treino,Fim_treino,Variavel,Defasagem,Transformacao,N_pares,
#   Pearson,Spearman
# Previsoes_output/multivariada/diagnosticos/correlacoes_pares_mensais.csv
#   Localidade,Inicio_treino,Fim_treino,Variavel,Defasagem,Transformacao,Data,
#   Data_Variavel,Veiculos,Valor_Variavel,Posto_Veiculos,Posto_Variavel
# O produtor local conserva as janelas originais. No subperiodo escolhido na UI,
# Shiny recalcula somente cor()/rank() sobre os pares CSV, sem executar modelos.
# Pearson: valores originais; Spearman: postos refeitos no recorte, empates medios.
# IBCR, juros e combustiveis: p-valores convencionais bicaudais via cor.test, Spearman
# assintotico (exact=FALSE). Sem ajuste temporal ou por multiplas consultas.
# correlacoes_origem.csv: identifica fonte/revisao e verifica o MD5 dos dois
# diagnosticos na recarga. Sem esse auxiliar, origem anterior nao identificada.
# O filtro tambem mostra atributos previstos ainda sem diagnostico, identificados
# como indisponiveis. Coeficientes/pontos nunca sao inventados para essas opcoes.
# Datas ISO AAAA-MM-DD; Defasagem em meses: comparar x[t-lag] com y[t].
# Transformacao descreve a representacao usada (nivel, diferencas etc.).
# N_pares informa os pares mensais usados; nao presume observacoes independentes.
# Pearson/Spearman sao compartilhados entre modelos com a mesma base/recorte.
# ==============================================================================

pm_indicadores_vazios <- function(tipo) {
  dados <- data.frame(Localidade = character(), Inicio_treino = as.Date(character()),
    Fim_treino = as.Date(character()), Variavel = character(), Defasagem = integer(),
    Transformacao = character(), N_pares = integer(), stringsAsFactors = FALSE)
  if (tipo == "correlacoes") {
    dados$Pearson <- numeric()
    dados$Spearman <- numeric()
  } else {
    dados$Modelo <- character()
    dados$Inicio_teste <- as.Date(character())
    dados$Fim_teste <- as.Date(character())
    dados$MAE_completo <- numeric()
    dados$MAE_sem_variavel <- numeric()
    dados$Importancia_pct <- numeric()
  }
  dados
}

# Apenas leitura/validacao estrutural. Nenhuma correlacao, importancia ou ajuste
# e calculado aqui. Um arquivo invalido nao impede a leitura do outro.
pm_ler_indicadores <- function(caminho, tipo = c("correlacoes", "importancia")) {
  tipo <- match.arg(tipo)
  vazio <- pm_indicadores_vazios(tipo)
  tryCatch({
    dados <- pt_ler_csv(caminho)
    faltantes <- setdiff(names(vazio), names(dados))
    if (length(faltantes)) stop("Colunas ausentes: ", paste(faltantes, collapse = ", "))
    if (!nrow(dados)) stop("CSV sem registros.")
    dados <- dados[pm_variavel_ativa(dados$Variavel), names(vazio), drop = FALSE]
    if (!nrow(dados)) return(list(dados = vazio, avisos = character()))
    textos <- c("Localidade", "Variavel", "Transformacao", if (tipo == "importancia") "Modelo")
    for (nome in textos) {
      dados[[nome]] <- trimws(dados[[nome]])
      if (anyNA(dados[[nome]]) || any(!nzchar(dados[[nome]]))) stop("Identificacao ausente em ", nome, ".")
    }
    dados$Localidade <- pt_normalizar_localidade(dados$Localidade)
    datas <- c("Inicio_treino", "Fim_treino", if (tipo == "importancia") c("Inicio_teste", "Fim_teste"))
    for (nome in datas) {
      valor <- as.Date(dados[[nome]], format = "%Y-%m-%d")
      if (anyNA(valor) || any(format(valor, "%Y-%m-%d") != dados[[nome]])) {
        stop("Data invalida em ", nome, "; use AAAA-MM-DD.")
      }
      dados[[nome]] <- valor
    }
    if (any(dados$Inicio_treino > dados$Fim_treino)) stop("Periodo de treinamento invertido.")
    numeros <- c("Defasagem", "N_pares", if (tipo == "correlacoes") c("Pearson", "Spearman") else
      c("MAE_completo", "MAE_sem_variavel", "Importancia_pct"))
    for (nome in numeros) {
      texto <- trimws(dados[[nome]])
      ausente <- is.na(texto) | toupper(texto) %in% c("", "NA", "NAN", "NULL")
      valor <- pt_numero(texto)
      if (any(!ausente & !is.finite(valor))) stop("Valor numerico invalido em ", nome, ".")
      valor[ausente] <- NA_real_
      dados[[nome]] <- valor
    }
    for (nome in c("Defasagem", "N_pares")) {
      valor <- dados[[nome]]
      if (anyNA(valor) || any(valor < 0 | valor != floor(valor) | valor > .Machine$integer.max)) {
        stop(nome, " deve conter inteiros nao negativos.")
      }
      dados[[nome]] <- as.integer(valor)
    }
    if (tipo == "correlacoes") {
      if (any(abs(dados$Pearson) > 1 + 1e-12, na.rm = TRUE) ||
          any(abs(dados$Spearman) > 1 + 1e-12, na.rm = TRUE)) stop("Correlacao fora de [-1,1].")
      if (any(dados$N_pares < 2L & (is.finite(dados$Pearson) | is.finite(dados$Spearman)))) {
        stop("Correlacao numerica exige ao menos dois pares mensais.")
      }
    } else {
      dados$Modelo <- toupper(dados$Modelo)
      if (any(!dados$Modelo %in% pt_modelos)) stop("Modelo nao cadastrado no catalogo compartilhado.")
      if (any(dados$Inicio_teste <= dados$Fim_treino | dados$Fim_teste < dados$Inicio_teste)) {
        stop("O teste da importancia deve ocorrer depois do treinamento.")
      }
      if (any(dados$MAE_completo < 0 | dados$MAE_sem_variavel < 0, na.rm = TRUE)) stop("MAE negativo.")
      finita <- is.finite(dados$Importancia_pct)
      if (any(finita & (!is.finite(dados$MAE_completo) | dados$MAE_completo <= 0 |
          !is.finite(dados$MAE_sem_variavel) | dados$N_pares < 1L))) {
        stop("Importancia numerica exige MAEs conhecidos, MAE completo positivo e pares avaliados.")
      }
    }
    chave <- dados[c("Inicio_treino", "Fim_treino", "Variavel", "Defasagem", "Transformacao",
      if (tipo == "importancia") c("Modelo", "Inicio_teste", "Fim_teste"))]
    chave$Localidade <- pt_chave_localidade(dados$Localidade)
    if (anyDuplicated(chave)) stop("Indicadores duplicados para a mesma localidade/recorte/variavel.")
    list(dados = dados, avisos = character())
  }, error = function(e) {
    list(dados = vazio, avisos = paste0(basename(caminho), ": ", conditionMessage(e)))
  })
}

# Verificar o conjunto gerado junto. Nao reabrir a tabela bruta no frontend.
# O auxiliar ausente permite consultar diagnosticos anteriores, com aviso.
pm_ler_origem_correlacoes <- function(pasta) {
  caminho <- file.path(pasta, "correlacoes_origem.csv")
  if (!file.exists(caminho)) return(list(valida = TRUE, identificada = FALSE,
    rotulo = "Origem dos diagnósticos não registrada.",
    avisos = "Gere novamente os diagnósticos com pearson_spearman.R para identificar a fonte."))
  tryCatch({
    registro <- pt_ler_csv(caminho)
    campos <- c("Arquivo", "MD5", "Base", "MD5_base", "Revisao", "Gerado_em")
    if (!all(campos %in% names(registro)) || nrow(registro) != 2L) stop("Registro de origem incompleto.")
    x <- registro[campos]
    if (anyNA(x) || any(!nzchar(trimws(as.matrix(x))))) stop("Registro de origem com campos vazios.")
    esperados <- c("correlacoes.csv", "correlacoes_pares_mensais.csv")
    if (anyDuplicated(x$Arquivo) || !setequal(x$Arquivo, esperados) ||
        nrow(unique(x[c("Base", "MD5_base", "Revisao", "Gerado_em")])) != 1L ||
        any(!grepl("^[[:xdigit:]]{32}$", c(x$MD5, x$MD5_base)))) stop("Origem ou identificadores inconsistentes.")
    arquivos <- file.path(pasta, x$Arquivo)
    if (!all(file.exists(arquivos))) stop("Um dos diagnósticos do conjunto está ausente.")
    if (any(tolower(unname(tools::md5sum(arquivos))) != tolower(x$MD5))) {
      stop("Os CSVs não correspondem à mesma geração registrada; gere e copie os três arquivos juntos.")
    }
    variaveis <- defasagens <- NULL
    escopo <- c("Variaveis", "Defasagens")
    if (any(escopo %in% names(registro))) {
      if (!all(escopo %in% names(registro)) || anyNA(registro[escopo]) ||
          nrow(unique(registro[escopo])) != 1L) stop("Catalogo de origem inconsistente.")
      variaveis <- trimws(strsplit(registro$Variaveis[1L], ";", fixed = TRUE)[[1L]])
      defasagens <- suppressWarnings(as.numeric(strsplit(registro$Defasagens[1L], ";", fixed = TRUE)[[1L]]))
      if (!length(variaveis) || any(!nzchar(variaveis)) || anyDuplicated(variaveis) ||
          !length(defasagens) || anyDuplicated(defasagens) ||
          any(!is.finite(defasagens) | defasagens < 0 | defasagens != floor(defasagens) |
            defasagens > .Machine$integer.max)) stop("Variaveis/defasagens invalidas no registro de origem.")
      variaveis <- variaveis[pm_variavel_ativa(variaveis)]
      defasagens <- as.integer(defasagens)
    }
    list(valida = TRUE, identificada = TRUE,
      rotulo = paste0("Fonte dos diagnósticos: ", basename(x$Base[1L]),
        "; geração: ", x$Gerado_em[1L], " (UTC)."), avisos = character(),
      variaveis = variaveis, defasagens = defasagens)
  }, error = function(e) list(valida = FALSE, identificada = FALSE,
    rotulo = "Origem dos diagnósticos inconsistente.", avisos = conditionMessage(e)))
}

# --- Pares mensais dos scatters: leitor independente dos coeficientes -----------
pm_pares_vazios <- function() {
  data.frame(Localidade = character(), Inicio_treino = as.Date(character()),
    Fim_treino = as.Date(character()), Variavel = character(), Defasagem = integer(),
    Transformacao = character(), Data = as.Date(character()), Data_Variavel = as.Date(character()),
    Veiculos = numeric(), Valor_Variavel = numeric(), Posto_Veiculos = numeric(),
    Posto_Variavel = numeric(), stringsAsFactors = FALSE)
}

pm_chave_par <- function(dados) {
  if (!nrow(dados)) return(character())
  # Chave imprimivel para selectInput; prefixos de tamanho evitam ambiguidades.
  paste0(nchar(dados$Variavel), ":", dados$Variavel, "|", dados$Defasagem, "|",
    nchar(dados$Transformacao), ":", dados$Transformacao)
}

pm_ler_pares <- function(caminho) {
  vazio <- pm_pares_vazios()
  tryCatch({
    dados <- pt_ler_csv(caminho)
    if (!all(names(vazio) %in% names(dados))) stop("Colunas ausentes no CSV de pares mensais.")
    dados <- dados[pm_variavel_ativa(dados$Variavel), names(vazio), drop = FALSE]
    if (!nrow(dados)) return(list(dados = vazio, avisos = character()))
    for (campo in c("Localidade", "Variavel", "Transformacao")) {
      dados[[campo]] <- trimws(dados[[campo]])
      if (anyNA(dados[[campo]]) || any(!nzchar(dados[[campo]]))) stop("Identificacao ausente em ", campo)
    }
    dados$Localidade <- pt_normalizar_localidade(dados$Localidade)
    for (campo in c("Inicio_treino", "Fim_treino", "Data", "Data_Variavel")) {
      d <- as.Date(dados[[campo]], format = "%Y-%m-%d")
      if (anyNA(d) || any(format(d, "%Y-%m-%d") != dados[[campo]])) stop("Data invalida em ", campo)
      dados[[campo]] <- d
    }
    if (any(dados$Inicio_treino > dados$Fim_treino | dados$Data < dados$Inicio_treino |
        dados$Data > dados$Fim_treino | dados$Data_Variavel < dados$Inicio_treino |
        dados$Data_Variavel > dados$Fim_treino) ||
        any(format(dados$Data, "%d") != "01" | format(dados$Data_Variavel, "%d") != "01")) {
      stop("Par fora do calendario/treinamento declarado.")
    }
    for (campo in c("Defasagem", "Veiculos", "Valor_Variavel", "Posto_Veiculos", "Posto_Variavel")) {
      valor <- pt_numero(dados[[campo]])
      if (any(!is.finite(valor))) stop("Valor ausente/invalido no par: ", campo)
      dados[[campo]] <- valor
    }
    lag <- dados$Defasagem
    if (any(lag < 0 | lag != floor(lag) | lag > .Machine$integer.max)) stop("Defasagem invalida.")
    dados$Defasagem <- as.integer(lag)
    mes <- function(d) as.integer(format(d, "%Y"))*12L + as.integer(format(d, "%m"))
    if (any(mes(dados$Data) - mes(dados$Data_Variavel) != lag)) stop("Datas nao correspondem a defasagem.")
    chave <- paste(pt_chave_localidade(dados$Localidade), dados$Inicio_treino,
      dados$Fim_treino, pm_chave_par(dados), sep = "|")
    if (anyDuplicated(data.frame(chave, Data = dados$Data))) stop("Par mensal duplicado.")
    grupo <- match(chave, unique(chave))
    n <- tabulate(grupo)[grupo]
    if (any(dados$Posto_Veiculos < 1 | dados$Posto_Variavel < 1 |
        dados$Posto_Veiculos > n | dados$Posto_Variavel > n)) stop("Postos fora do numero de pares.")
    list(dados = dados, avisos = character())
  }, error = function(e) list(dados = vazio, avisos = paste0(
    "Dispersao indisponivel: ", conditionMessage(e),
    " Gere novamente os CSVs com pearson_spearman.R atualizado.")))
}

pm_selecionar_pares <- function(pares, coeficiente) {
  if (nrow(coeficiente) != 1L) return(list(dados = pm_pares_vazios(), avisos = character()))
  c <- coeficiente[1L, ]
  i <- pt_chave_localidade(pares$Localidade) == pt_chave_localidade(c$Localidade) &
    pares$Inicio_treino == c$Inicio_treino & pares$Fim_treino == c$Fim_treino &
    pm_chave_par(pares) == pm_chave_par(c)
  dados <- pares[i, , drop = FALSE]
  if (nrow(dados) != c$N_pares) return(list(dados = pm_pares_vazios(), avisos = paste0(
    "Pares da dispersao (", nrow(dados), ") diferem de N_pares (", c$N_pares,
    "). Gere novamente os dois CSVs de correlacao juntos.")))
  list(dados = dados[order(dados$Data), , drop = FALSE], avisos = character())
}

# O teste recebe exatamente os pares finitos da correlacao, sem remover meses
# adicionais. Sua falha fica isolada: nao invalida o coeficiente ou a dispersao.
pm_testar_correlacao <- function(x, y, metodo = c("Pearson", "Spearman"), minimo_pares = 24L) {
  metodo <- match.arg(metodo)
  tryCatch({
    if (length(x) != length(y) || any(!is.finite(x)) || any(!is.finite(y))) {
      stop("O teste requer os mesmos pares finitos usados no coeficiente.")
    }
    if (length(x) < max(3L, minimo_pares)) stop("Pares insuficientes para o teste de correlacao.")
    if (length(unique(x)) < 2L || length(unique(y)) < 2L) stop("Variavel constante no periodo selecionado.")
    teste <- if (metodo == "Pearson") {
      stats::cor.test(x, y, method = "pearson", alternative = "two.sided")
    } else {
      stats::cor.test(x, y, method = "spearman", alternative = "two.sided", exact = FALSE)
    }
    p <- unname(teste$p.value)
    if (length(p) != 1L || !is.finite(p) || p < 0 || p > 1) stop("P-valor numericamente indefinido.")
    list(p_valor = p, motivo = "")
  }, error = function(e) list(p_valor = NA_real_, motivo = conditionMessage(e)))
}

# Calculo exploratorio leve sobre os pares ja preparados pelo produtor local.
# Inicio_treino/Fim_treino conservam a origem; Inicio_periodo/Fim_periodo indicam
# o recorte da UI. Nunca concatenar janelas sobrepostas nem reaplicar lags/diff.
pm_correlacoes_periodo <- function(pares, coeficientes, periodo, minimo_pares = 24L) {
  if (length(minimo_pares) != 1L || !is.finite(minimo_pares) ||
      minimo_pares < 2L || minimo_pares != floor(minimo_pares)) {
    stop("minimo_pares deve ser um inteiro maior ou igual a dois.")
  }
  periodo <- as.Date(periodo)
  if (length(periodo) != 2L || anyNA(periodo) || periodo[1L] > periodo[2L]) {
    stop("Selecione um periodo inicial e final valido.")
  }
  periodo <- as.Date(format(periodo, "%Y-%m-01"))
  periodo[2L] <- seq(periodo[2L], by = "month", length.out = 2L)[2L] - 1
  resultado <- coeficientes
  resultado$Inicio_periodo <- rep(periodo[1L], nrow(resultado))
  resultado$Fim_periodo <- rep(periodo[2L], nrow(resultado))
  resultado$Motivo <- rep("", nrow(resultado))
  resultado$Pares_conferidos <- rep(TRUE, nrow(resultado))
  testavel <- pm_pvalor_habilitado(resultado$Variavel)
  for (metodo in c("Pearson", "Spearman")) {
    resultado[[paste0("P_", metodo)]] <- rep(NA_real_, nrow(resultado))
    resultado[[paste0("Motivo_p_", metodo)]] <- ifelse(testavel,
      "Sem pares validos para o teste.", "Nao calculado para esta variavel.")
  }
  pontos <- list()
  for (i in seq_len(nrow(resultado))) {
    origem <- coeficientes[i, , drop = FALSE]
    limites <- as.Date(format(c(origem$Inicio_treino, origem$Fim_treino), "%Y-%m-01"))
    if (periodo[1L] < limites[1L] || as.Date(format(periodo[2L], "%Y-%m-01")) > limites[2L]) {
      stop("O periodo das correlacoes deve pertencer ao treinamento selecionado.")
    }
    selecionado <- pm_selecionar_pares(pares, origem)
    resultado$Pearson[i] <- resultado$Spearman[i] <- NA_real_
    if (length(selecionado$avisos)) {
      resultado$N_pares[i] <- NA_integer_
      resultado$Pares_conferidos[i] <- FALSE
      resultado$Motivo[i] <- paste(selecionado$avisos, collapse = " ")
      if (testavel[i]) for (metodo in c("Pearson", "Spearman")) {
        resultado[[paste0("Motivo_p_", metodo)]][i] <- resultado$Motivo[i]
      }
      next
    }
    d <- selecionado$dados
    usar <- d$Data >= periodo[1L] & d$Data <= periodo[2L] &
      d$Data_Variavel >= periodo[1L] & d$Data_Variavel <= periodo[2L] &
      is.finite(d$Veiculos) & is.finite(d$Valor_Variavel)
    d <- d[usar, , drop = FALSE]
    # Os postos da janela original nao sao os postos deste subperiodo.
    d$Posto_Veiculos <- rank(d$Veiculos, ties.method = "average")
    d$Posto_Variavel <- rank(d$Valor_Variavel, ties.method = "average")
    pontos[[length(pontos) + 1L]] <- d
    resultado$N_pares[i] <- nrow(d)
    if (nrow(d) < minimo_pares) {
      resultado$Motivo[i] <- paste0("Pares insuficientes: ", nrow(d), "; minimo: ", minimo_pares, ".")
    } else if (length(unique(d$Veiculos)) < 2L || length(unique(d$Valor_Variavel)) < 2L) {
      resultado$Motivo[i] <- "Variavel constante no periodo selecionado."
    } else {
      resultado$Pearson[i] <- stats::cor(d$Veiculos, d$Valor_Variavel, method = "pearson")
      resultado$Spearman[i] <- stats::cor(d$Veiculos, d$Valor_Variavel, method = "spearman")
      if (!is.finite(resultado$Pearson[i]) || !is.finite(resultado$Spearman[i])) {
        resultado$Pearson[i] <- resultado$Spearman[i] <- NA_real_
        resultado$Motivo[i] <- "Coeficiente numericamente indefinido."
      }
    }
    if (testavel[i]) for (metodo in c("Pearson", "Spearman")) {
      teste <- if (nzchar(resultado$Motivo[i])) {
        list(p_valor = NA_real_, motivo = resultado$Motivo[i])
      } else pm_testar_correlacao(d$Veiculos, d$Valor_Variavel, metodo, minimo_pares)
      resultado[[paste0("P_", metodo)]][i] <- teste$p_valor
      resultado[[paste0("Motivo_p_", metodo)]][i] <- teste$motivo
    }
  }
  list(coeficientes = resultado,
    pares = if (length(pontos)) do.call(rbind, pontos) else pm_pares_vazios(), avisos = character())
}

pm_catalogo_variaveis <- function() {
  c(IBCR_PA_DIF1_MENSAL = "Diferença mensal do IBCR-PA (pontos do índice)",
    "população_mensal_interpolada" = "População municipal interpolada (habitantes)",
    POPULACAO_MENSAL_INTERPOLADA = "População municipal interpolada (habitantes)",
    POPULACAO_PA_MENSAL_INTERPOLADA = "População estadual interpolada (habitantes)",
    JUROS_AQUISICAO_VEICULOS_PF_AM = "Juros para aquisição de veículos — PF, Brasil (% a.m.)",
    ETANOL_HIDRATADO_M3 = "Vendas de etanol hidratado — Pará (m³/mês)",
    GASOLINA_C_M3 = "Vendas de gasolina C — Pará (m³/mês)",
    OLEO_DIESEL_M3 = "Vendas de óleo diesel — Pará (m³/mês)")
}

pm_pvalor_habilitado <- function(x) {
  catalogo <- names(pm_catalogo_variaveis())
  x %in% c("IBCR_PA_DIF1_MENSAL", "JUROS_AQUISICAO_VEICULOS_PF_AM",
    catalogo[grepl("_M3$", catalogo)])
}

pm_ordem_variavel <- function(x) {
  i <- match(x, names(pm_catalogo_variaveis()))
  i[is.na(i)] <- length(pm_catalogo_variaveis()) + 1L
  i
}

pm_rotulo_variavel <- function(x) {
  if (!length(x)) return(character())
  rotulos <- pm_catalogo_variaveis()
  i <- match(x, names(rotulos))
  ifelse(is.na(i), x, unname(rotulos[i]))
}

pm_rotulo_par <- function(dados) {
  if (!nrow(dados)) return(character())
  paste0(pm_rotulo_variavel(dados$Variavel), " | lag ", dados$Defasagem, " | ", dados$Transformacao)
}

# O mesmo filtro atende todos os atributos. O catalogo esperado pode vir do
# produtor (inclusive quando ele seleciona um subset); registros anteriores
# usam o catalogo atual. Manter tambem opcoes legadas ja carregadas.
pm_opcoes_correlacao <- function(dados, localidade, variaveis = NULL, defasagens = NULL) {
  populacoes <- c("população_mensal_interpolada", "POPULACAO_MENSAL_INTERPOLADA",
    "POPULACAO_PA_MENSAL_INTERPOLADA")
  estadual <- isTRUE(pt_chave_localidade(localidade) %in% c("PARA", "PARAGERAL"))
  populacao <- if (estadual) "POPULACAO_PA_MENSAL_INTERPOLADA" else "população_mensal_interpolada"
  referencia <- names(pm_catalogo_variaveis())
  referencia <- append(setdiff(referencia, populacoes), populacao, after = 1L)
  if (is.null(variaveis)) variaveis <- referencia
  variaveis[variaveis %in% populacoes] <- populacao
  variaveis <- unique(variaveis)
  if (is.null(defasagens)) defasagens <- if (nrow(dados)) sort(unique(dados$Defasagem)) else 0L
  previstos <- expand.grid(Variavel = variaveis, Defasagem = defasagens, stringsAsFactors = FALSE)
  previstos$Transformacao <- ifelse(previstos$Variavel == "IBCR_PA_DIF1_MENSAL", "diferenca_mensal",
    ifelse(previstos$Variavel %in% populacoes, "nivel_interpolado", "nivel"))
  campos <- c("Variavel", "Defasagem", "Transformacao")
  lidos <- unique(dados[campos])
  opcoes <- unique(rbind(previstos[campos], lidos))
  opcoes$Disponivel <- pm_chave_par(opcoes) %in% pm_chave_par(lidos)
  opcoes$Esperada <- pm_chave_par(opcoes) %in% pm_chave_par(previstos)
  opcoes[order(pm_ordem_variavel(opcoes$Variavel), opcoes$Variavel,
    opcoes$Defasagem, opcoes$Transformacao), , drop = FALSE]
}

pm_aviso_sem_diagnostico <- function(opcao) {
  if (nrow(opcao) != 1L) return("Selecione uma variável e um treinamento para consultar os testes.")
  paste0("Sem diagnóstico para ", pm_rotulo_par(opcao), " nesta localidade e treinamento. ",
    "Execute pearson_spearman.R com a tabela unificada e recarregue os arquivos.")
}

# Ordem da tabela de Pearson adotada para o experimento de validacao.
pm_cores_variantes <- c(REFERENCIA = "#6B7280", GASOLINA_C_M3 = "#0072B2",
  OLEO_DIESEL_M3 = "#D55E00", ETANOL_HIDRATADO_M3 = "#009E73",
  JUROS_AQUISICAO_VEICULOS_PF_AM = "#AA4499", IBCR_PA_DIF1_MENSAL = "#AD6E00",
  LEGADO = "#4B5563")

pm_rotulos_variantes <- function(variaveis) {
  variaveis <- as.character(variaveis)
  rotulos <- c(REFERENCIA = "Referência", GASOLINA_C_M3 = "Gasolina C",
    OLEO_DIESEL_M3 = "Óleo diesel", ETANOL_HIDRATADO_M3 = "Etanol hidratado",
    JUROS_AQUISICAO_VEICULOS_PF_AM = "Juros para aquisição de veículos",
    IBCR_PA_DIF1_MENSAL = "Variação mensal do IBCR-PA", LEGADO = "Resultado anterior")
  rotular <- function(ids) ifelse(ids %in% names(rotulos), unname(rotulos[ids]), pm_rotulo_variavel(ids))
  nomes <- rotular(variaveis)
  for (i in which(startsWith(variaveis, "COMBINACAO_"))) {
    ids <- strsplit(sub("^COMBINACAO_", "", variaveis[i]), "__", fixed = TRUE)[[1L]]
    if (length(ids) > 1L && all(nzchar(ids))) nomes[i] <- paste(rotular(ids), collapse = " + ")
  }
  nomes
}

pm_widget_validacao_cruzada <- function(tabela, colunas_decimais) {
  DT::datatable(tabela, rownames = FALSE,
    options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE,
      columnDefs = list(list(targets = "_all", defaultContent = "N/A")))) |>
    DT::formatRound(columns = colunas_decimais, digits = 2)
}

pm_widget_resumo_validacao_cruzada <- function(resumo) {
  if (!nrow(resumo)) return(NULL)
  tabela <- data.frame(Variante = pm_rotulos_variantes(resumo$Variavel),
    `MAE (veículos)` = resumo$MAE, `RMSE (veículos)` = resumo$RMSE,
    `Ganho de MAE (%)` = resumo$Ganho_MAE_pct,
    `Rodadas com ganho` = ifelse(resumo$Rodadas_com_comparacao > 0L,
      paste0(resumo$Rodadas_com_ganho, "/", resumo$Rodadas_com_comparacao), "N/A"),
    `Rodadas avaliadas` = paste0(resumo$Rodadas_avaliadas, "/", resumo$Total_rodadas),
    `Meses avaliados` = paste0(resumo$Meses_avaliados, "/", resumo$Total_meses),
    `Meses pareados` = resumo$N_pares_referencia, check.names = FALSE)
  pm_widget_validacao_cruzada(tabela, c("MAE (veículos)", "RMSE (veículos)", "Ganho de MAE (%)"))
}

pm_periodo_avaliacao <- function(registro) {
  paste(format(registro$Inicio_avaliacao, "%m/%Y"), "a", format(registro$Fim_avaliacao, "%m/%Y"))
}

pm_desenhar_validacao_variantes <- function(pontos, registro, localidade) {
  visiveis <- strsplit(registro$Series_grafico, "|", fixed = TRUE)[[1L]]
  campos <- c("Data", if (isTRUE(registro$Real_grafico)) "Real", visiveis)
  shiny::validate(shiny::need(nrow(pontos) && all(campos %in% names(pontos)),
    "A série compilada do gráfico está incompleta. Gere novamente o lote."))
  extras <- sort(setdiff(visiveis, names(pm_cores_variantes)))
  cores <- pm_cores_variantes
  if (length(extras)) cores <- c(cores, stats::setNames(grDevices::hcl.colors(length(extras), "Dark 3"), extras))
  grafico <- pt_renderizar_projecoes(pontos[campos],
    c(registro$Inicio_grafico, registro$Fim_grafico), localidade,
    data_corte = registro$Corte_treino, cores_series = cores,
    rotulos_series = stats::setNames(pm_rotulos_variantes(names(cores)), names(cores)),
    series_tracejadas = "REFERENCIA")
  # e_title() e e_grid() guardam cada componente dentro de uma lista.
  grafico$x$opts$title[[1L]]$subtext <- paste(grafico$x$opts$title[[1L]]$subtext,
    paste0("Métricas de ", pm_periodo_avaliacao(registro)), sep = "\n")
  grafico$x$opts$grid[[1L]]$top <- 94L
  grafico
}

pm_ler_csv_compilado <- function(arquivo, colunas) {
  tryCatch({
    if (!file.exists(arquivo)) stop("Arquivo ausente.", call. = FALSE)
    dados <- utils::read.csv(arquivo, fileEncoding = "UTF-8", stringsAsFactors = FALSE,
      check.names = FALSE, na.strings = "")
    if (!nrow(dados) || anyDuplicated(names(dados)) || !all(colunas %in% names(dados))) {
      stop("Formato inválido.", call. = FALSE)
    }
    datas <- grep("^(Data|Inicio|Fim|Corte_treino|Ultimo_mes_historico_treino)$|^(Inicio|Fim)_",
      names(dados), value = TRUE)
    for (nome in datas) dados[[nome]] <- as.Date(as.character(dados[[nome]]), format = "%Y-%m-%d")
    list(dados = dados, erro = NULL)
  }, error = function(e) {
    list(dados = data.frame(), erro = paste(arquivo, "—", conditionMessage(e)))
  })
}

pm_ler_lote_validacao <- function(pasta) {
  lotes <- list.dirs(pasta, full.names = TRUE, recursive = FALSE)
  lotes <- sort(lotes[startsWith(basename(lotes), "lote-")], decreasing = TRUE)
  erro <- "Nenhum lote de validação compilado."
  colunas <- c("Esquema", "Modelo", "Ano_inicio_teste", "Localidade", "Chave_localidade",
    "Tem_previsao", "Series_grafico", "Real_grafico", "Inicio_grafico", "Fim_grafico",
    "Inicio_teste", "Fim_teste", "Inicio_avaliacao", "Fim_avaliacao", "Corte_treino",
    "Meses_avaliacao", "Avisos_fonte")
  for (lote in lotes) {
    indice <- pm_ler_csv_compilado(file.path(lote, "indice.csv"), colunas)
    if (!is.null(indice$erro)) {
      erro <- indice$erro
      next
    }
    d <- indice$dados
    if (isTRUE(all(d$Esquema == pm_esquema_validacao_compilada)) &&
        all(d$Modelo %in% pt_modelos) && all(d$Ano_inicio_teste %in% pm_anos_validacao) &&
        !anyNA(d$Tem_previsao) &&
        !anyDuplicated(d[c("Modelo", "Ano_inicio_teste", "Chave_localidade")])) {
      return(list(pasta = lote, indice = d, erro = NULL))
    }
    erro <- paste(lote, "— índice incompatível com esta versão do painel.")
  }
  list(pasta = NULL, indice = data.frame(), erro = erro)
}

pm_numero_grafico <- function(x, casas = 3L) {
  ifelse(is.finite(x), formatC(x, format = "f", digits = casas,
    decimal.mark = ",", big.mark = "."), "N/A")
}

pm_formatar_pvalor <- function(p) {
  texto <- rep("N/A", length(p))
  valido <- is.finite(p) & p >= 0 & p <= 1
  texto[valido & p < 0.001] <- "< 0,001"
  texto[valido & p >= 0.001] <- pm_numero_grafico(p[valido & p >= 0.001])
  texto
}

# Opcoes explicitas das series ECharts preservam datas/valores no tooltip sem
# depender da posicao de campos extras nos arrays internos de e_scatter().
pm_widget_correlacao <- function(opcoes, altura = NULL) {
  grafico <- echarts4r::e_charts() |>
    echarts4r::e_list(opcoes)
  htmlwidgets::onRender(grafico, "function(el, x, data) {
    if (data && data.altura) {
      el.style.height = data.altura + 'px';
      var chart = window.echarts && window.echarts.getInstanceByDom(el);
      if (chart) chart.resize();
    }
    var card = el.closest('.card');
    if (!card || !window.jQuery) return;
    var ns = '.corr' + el.id.replace(/[^a-zA-Z0-9]/g, '');
    var resize = function() { setTimeout(function() {
      var chart = window.echarts && window.echarts.getInstanceByDom(el);
      if (chart) chart.resize();
    }, 250); };
    window.jQuery(card).off(ns).on('maximized.lte.cardwidget' + ns +
      ' minimized.lte.cardwidget' + ns + ' expanded.lte.cardwidget' + ns, resize);
  }", data = list(altura = altura))
}

pm_grafico_scatter <- function(pares, coeficiente, metodo = c("Pearson", "Spearman")) {
  metodo <- match.arg(metodo)
  shiny::validate(shiny::need(nrow(coeficiente) == 1L, "Selecione a variável e o treinamento da dispersão."),
    shiny::need(nrow(pares) > 0L, "Sem pares mensais válidos neste recorte. Verifique os avisos acima."))
  postos <- metodo == "Spearman"
  periodo <- if (all(c("Inicio_periodo", "Fim_periodo") %in% names(coeficiente)))
    c(coeficiente$Inicio_periodo, coeficiente$Fim_periodo) else
      c(coeficiente$Inicio_treino, coeficiente$Fim_treino)
  titulo_x <- paste(strwrap(pm_rotulo_variavel(coeficiente$Variavel), width = 45L), collapse = "\n")
  titulo_y <- "Registros de veículos/mês"
  if (postos) { titulo_x <- "Posto da variável explicativa"; titulo_y <- "Posto dos veículos" }
  xx <- if (postos) pares$Posto_Variavel else pares$Valor_Variavel
  yy <- if (postos) pares$Posto_Veiculos else pares$Veiculos
  anos <- format(pares$Data, "%Y")
  grupos <- split(seq_len(nrow(pares)), anos)
  escapar <- function(x) as.character(htmltools::htmlEscape(x))
  campo_p <- paste0("P_", metodo)
  exibir_p <- pm_pvalor_habilitado(coeficiente$Variavel) && campo_p %in% names(coeficiente)
  rotulo_p <- if (exibir_p) paste0("p convencional = ", pm_formatar_pvalor(coeficiente[[campo_p]])) else ""
  motivo_p <- if (exibir_p) coeficiente[[paste0("Motivo_p_", metodo)]] else ""
  series <- lapply(names(grupos), function(ano) list(name = ano, type = "scatter",
    symbolSize = 7, itemStyle = list(opacity = 0.8), data = lapply(grupos[[ano]], function(i) list(
      value = list(xx[i], yy[i]), tooltip = paste0(
        "<strong>", escapar(format(pares$Data[i], "%m/%Y")), "</strong><br>",
        escapar(pm_rotulo_variavel(pares$Variavel[i])), ": ", pm_numero_grafico(pares$Valor_Variavel[i]),
        "<br>Veículos: ", pm_numero_grafico(pares$Veiculos[i]),
        "<br>Mês da variável: ", format(pares$Data_Variavel[i], "%m/%Y"),
        if (postos) paste0("<br>Postos: variável ", pm_numero_grafico(xx[i], 1L),
          "; veículos ", pm_numero_grafico(yy[i], 1L)) else "",
        "<br>", metodo, ": ", pm_numero_grafico(coeficiente[[metodo]]),
        " | pares: ", coeficiente$N_pares,
        if (exibir_p) paste0("<br>", escapar(rotulo_p), " (bicaudal)") else "",
        if (length(motivo_p) && nzchar(motivo_p)) paste0("<br>", escapar(motivo_p)) else "")))))
  pm_widget_correlacao(list(animation = FALSE,
    color = c("#0072B2", "#E69F00", "#009E73", "#CC79A7", "#56B4E9", "#D55E00", "#332288", "#88CCEE", "#AA4499"),
    title = list(text = paste0(metodo, if (postos) " — dispersão dos postos" else " — dispersão mensal"),
      subtext = paste0(format(periodo[1L], "%m/%Y"), "–", format(periodo[2L], "%m/%Y"),
        " | ", metodo, " = ", pm_numero_grafico(coeficiente[[metodo]]), " | N = ", coeficiente$N_pares,
        if (exibir_p) paste0("\n", rotulo_p) else ""),
      textStyle = list(fontSize = 14)),
    legend = list(type = "scroll", top = if (exibir_p) 75 else 55, selectedMode = "multiple", data = names(grupos)),
    grid = list(top = if (exibir_p) 120 else 100, bottom = 85, left = 20, right = 20, containLabel = TRUE),
    xAxis = list(type = "value", name = titulo_x, nameLocation = "middle", nameGap = 38, scale = TRUE),
    yAxis = list(type = "value", name = titulo_y, nameLocation = "end", scale = TRUE),
    tooltip = list(trigger = "item", confine = TRUE,
      formatter = htmlwidgets::JS("function(p){return p.data.tooltip || ''; }")), series = series))
}

pm_grafico_heatmap <- function(dados, metodo = c("Pearson", "Spearman"), selecionado = NULL, opcoes = NULL) {
  metodo <- match.arg(metodo)
  shiny::validate(shiny::need(nrow(dados) > 0L, "Sem coeficientes para esta localidade."))
  # As colunas historicas continuam sendo lidas do CSV. A coluna adicional tem
  # chave propria, mesmo quando a selecao coincide com uma janela completa.
  colunas <- c("Variavel", "Defasagem", "Transformacao", "N_pares", "Pearson", "Spearman")
  historico <- dados[colunas]
  historico$Inicio_periodo <- dados$Inicio_treino
  historico$Fim_periodo <- dados$Fim_treino
  historico$Selecionado <- FALSE
  historico$Motivo <- ""
  historico$P_convencional <- NA_real_
  historico$Motivo_p <- ""
  historico$Exibir_p <- FALSE
  tem_selecao <- !is.null(selecionado) && nrow(selecionado) > 0L
  if (tem_selecao) {
    adicional <- selecionado[c(colunas, "Inicio_periodo", "Fim_periodo")]
    adicional$Selecionado <- TRUE
    adicional$Motivo <- selecionado$Motivo
    campo_p <- paste0("P_", metodo)
    adicional$Exibir_p <- pm_pvalor_habilitado(selecionado$Variavel) & campo_p %in% names(selecionado)
    adicional$P_convencional <- if (campo_p %in% names(selecionado)) selecionado[[campo_p]] else NA_real_
    adicional$Motivo_p <- if (paste0("Motivo_p_", metodo) %in% names(selecionado))
      selecionado[[paste0("Motivo_p_", metodo)]] else ""
    historico <- rbind(historico, adicional)
  }
  dados <- historico
  periodos <- unique(dados[c("Inicio_periodo", "Fim_periodo", "Selecionado")])
  periodos <- periodos[order(periodos$Selecionado, periodos$Inicio_periodo, periodos$Fim_periodo), , drop = FALSE]
  periodos$chave <- paste(periodos$Inicio_periodo, periodos$Fim_periodo, periodos$Selecionado, sep = "|")
  rotulos <- paste(format(periodos$Inicio_periodo, "%Y"), format(periodos$Fim_periodo, "%Y"), sep = "–")
  originais <- !periodos$Selecionado
  if (anyDuplicated(rotulos[originais])) rotulos[originais] <- paste(
    format(periodos$Inicio_periodo[originais], "%m/%Y"), format(periodos$Fim_periodo[originais], "%m/%Y"), sep = "–")
  rotulos[!originais] <- paste0("Selecionado\n", format(periodos$Inicio_periodo[!originais], "%m/%Y"),
    "–", format(periodos$Fim_periodo[!originais], "%m/%Y"))
  variaveis <- unique(dados[c("Variavel", "Defasagem", "Transformacao")])
  if (!is.null(opcoes)) variaveis <- unique(rbind(opcoes[c("Variavel", "Defasagem", "Transformacao")], variaveis))
  variaveis <- variaveis[order(pm_ordem_variavel(variaveis$Variavel), variaveis$Variavel,
    variaveis$Defasagem, variaveis$Transformacao), , drop = FALSE]
  ids <- pm_chave_par(variaveis)
  etiquetas <- paste0(pm_rotulo_variavel(variaveis$Variavel), "\nlag ", variaveis$Defasagem,
    " | ", variaveis$Transformacao)
  celulas <- expand.grid(periodo = seq_len(nrow(periodos)), variavel = seq_len(nrow(variaveis)))
  chave <- paste(pm_chave_par(dados), dados$Inicio_periodo, dados$Fim_periodo, dados$Selecionado, sep = "|")
  procuradas <- paste(ids[celulas$variavel], periodos$Inicio_periodo[celulas$periodo],
    periodos$Fim_periodo[celulas$periodo], periodos$Selecionado[celulas$periodo], sep = "|")
  i <- match(procuradas, chave)
  valores <- dados[[metodo]][i]
  pontos <- lapply(seq_len(nrow(celulas)), function(j) {
    p <- celulas$periodo[j]; v <- celulas$variavel[j]
    list(value = if (is.finite(valores[j])) list(p - 1L, v - 1L, valores[j]) else list(p - 1L, v - 1L),
      rotulo = pm_numero_grafico(valores[j]), tooltip = paste0(
        as.character(htmltools::htmlEscape(pm_rotulo_par(variaveis[v, ]))),
        if (periodos$Selecionado[p]) "<br>Período selecionado: " else "<br>Treinamento: ",
        format(periodos$Inicio_periodo[p], "%m/%Y"), "–", format(periodos$Fim_periodo[p], "%m/%Y"),
        "<br>", metodo, ": ", pm_numero_grafico(valores[j]), "<br>Pares: ",
        if (is.na(i[j])) "registro ausente" else pm_numero_grafico(dados$N_pares[i[j]], 0L),
        if (!is.na(i[j]) && nzchar(dados$Motivo[i[j]])) paste0("<br>",
          as.character(htmltools::htmlEscape(dados$Motivo[i[j]]))) else "",
        if (!is.na(i[j]) && dados$Exibir_p[i[j]]) paste0("<br>p convencional = ",
          as.character(htmltools::htmlEscape(pm_formatar_pvalor(dados$P_convencional[i[j]]))), " (bicaudal)",
          if (nzchar(dados$Motivo_p[i[j]]) && dados$Motivo_p[i[j]] != dados$Motivo[i[j]]) paste0("<br>",
            as.character(htmltools::htmlEscape(dados$Motivo_p[i[j]]))) else "") else ""))
  })
  # NA recebe geometria cinza propria, sem inventar coeficiente zero ou um.
  ausentes <- !is.finite(valores)
  sem_dados <- list(type = "custom", name = "N/A", coordinateSystem = "cartesian2d",
    encode = list(x = 0, y = 1), data = pontos[ausentes], renderItem = htmlwidgets::JS(
      "function(params, api) {
        var c = api.coord([api.value(0), api.value(1)]), s = api.size([1, 1]);
        var w = Math.abs(s[0]), h = Math.abs(s[1]);
        return {type:'group',children:[
          {type:'rect',shape:{x:c[0]-w/2,y:c[1]-h/2,width:w,height:h},
            style:{fill:'#eeeeee',stroke:'#ffffff',lineWidth:1}},
          {type:'text',style:{x:c[0],y:c[1],text:'N/A',fill:'#666666',align:'center',verticalAlign:'middle'}}
        ]};
      }"))
  pm_widget_correlacao(list(animation = FALSE,
    title = list(text = paste0(metodo, " — janelas de treinamento"),
      subtext = if (tem_selecao) "Janelas originais e período selecionado" else
        "Todas as janelas da localidade selecionada", textStyle = list(fontSize = 14)),
    grid = list(top = 72, bottom = if (tem_selecao) 95 else 75, left = 12, right = 20, containLabel = TRUE),
    xAxis = list(type = "category", data = rotulos, splitArea = list(show = TRUE), axisLabel = list(rotate = 20)),
    yAxis = list(type = "category", data = etiquetas,
      axisLabel = list(fontSize = 10, width = 235, overflow = "truncate", lineHeight = 15), inverse = TRUE),
    visualMap = list(min = -1, max = 1, dimension = 2, seriesIndex = 0, calculable = FALSE,
      orient = "horizontal", left = "center", bottom = 0,
      inRange = list(color = c("#b2182b", "#f7f7f7", "#2166ac"))),
    tooltip = list(trigger = "item", confine = TRUE,
      formatter = htmlwidgets::JS("function(p){return p.data.tooltip || ''; }")),
    series = list(list(type = "heatmap", name = metodo, data = pontos[!ausentes],
      label = list(show = TRUE, formatter = htmlwidgets::JS("function(p){return p.data.rotulo;}")),
      itemStyle = list(borderColor = "#ffffff", borderWidth = 1)), sem_dados)),
    altura = max(390L, 190L + 48L * nrow(variaveis)))
}

previsoes_multivariada_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::fluidPage(
    shiny::fluidRow(
      bs4Dash::box(
        title = "Análise Multivariada",
        width = 12, status = "primary", solidHeader = FALSE,
        shiny::tags$p(
          "Resultados das previsões com variáveis explicativas, gerados pelos scripts locais. ",
          "Selecione a localidade e recarregue os arquivos após uma nova execução."
        ),
        shiny::fluidRow(
          shiny::column(8, shiny::selectInput(ns("select_local"),
            "MUNICÍPIO OU ESTADO", choices = character())),
          shiny::column(4, shiny::tags$br(),
            shiny::actionButton(ns("recarregar"), "Recarregar arquivos"))
        )
      )
    ),

    shiny::fluidRow(
      bs4Dash::box(
        title = "Correlações das variáveis explicativas — Pearson e Spearman",
        width = 12, status = "primary", solidHeader = FALSE, maximizable = TRUE,
        shiny::tags$p(
          "Pearson e Spearman descrevem os dados do treinamento e são compartilhados ",
          "entre algoritmos que usam o mesmo recorte e representação. Selecione a ",
          "localidade e o treinamento para examinar as associações antes dos resultados."
        ),
        shiny::tags$style(shiny::HTML("
          .pm-filtros-correlacao {
            display: grid;
            grid-template-columns: minmax(0, 2fr) minmax(0, 2fr) minmax(0, 3fr) minmax(240px, 2.8fr) auto;
            gap: 10px; align-items: end; margin-bottom: 12px;
          }
          .pm-filtros-correlacao > div { min-width: 0; }
          .pm-filtros-correlacao .shiny-input-container { width: 100% !important; margin-bottom: 0; }
          .pm-filtros-correlacao label {
            display: block; white-space: nowrap; overflow: hidden; text-overflow: ellipsis;
          }
          .pm-filtros-correlacao .selectize-control { margin-bottom: 0; }
          .pm-filtros-correlacao .selectize-input > .item {
            max-width: 100%; white-space: nowrap; overflow: hidden; text-overflow: ellipsis;
          }
          .pm-filtros-correlacao .input-daterange { display: flex; width: 100%; }
          .pm-filtros-correlacao .input-daterange input { min-width: 0; width: 0; flex: 1 1 0; }
          .pm-filtros-correlacao .input-daterange .input-group-addon { width: auto; flex: 0 0 auto; }
          .pm-filtros-correlacao .pm-filtro-acao .btn { white-space: nowrap; margin-bottom: 0; }
          @media (max-width: 1100px) {
            .pm-filtros-correlacao { grid-template-columns: minmax(0, 1fr) minmax(0, 1fr); }
            .pm-filtros-correlacao .pm-filtro-variavel { grid-column: 1 / -1; }
          }
          @media (max-width: 600px) {
            .pm-filtros-correlacao { grid-template-columns: minmax(0, 1fr); }
            .pm-filtros-correlacao .pm-filtro-variavel { grid-column: auto; }
          }
        ")),
        shiny::tags$div(class = "pm-filtros-correlacao",
          shiny::tags$div(title = "Localidade das correlações",
            shiny::selectInput(ns("local_indicadores"), "LOCALIDADE", choices = character(), width = "100%")),
          shiny::tags$div(title = "Período de treinamento",
            shiny::selectInput(ns("treino_indicadores"), "TREINAMENTO", choices = character(), width = "100%")),
          shiny::tags$div(class = "pm-filtro-variavel", title = "Variável e defasagem dos testes e gráficos de dispersão",
            shiny::selectInput(ns("par_correlacao"), "VARIÁVEL E DEFASAGEM", choices = character(), width = "100%")),
          shiny::tags$div(shiny::dateRangeInput(ns("periodo_correlacao"),
            "PERÍODO DAS CORRELAÇÕES", start = "2016-01-01", end = "2024-12-31",
            format = "mm/yyyy", startview = "year", language = "pt-BR", separator = " a ", width = "100%")),
          shiny::tags$div(class = "pm-filtro-acao", shiny::actionButton(ns("restaurar_periodo_correlacao"),
            "Período completo", class = "btn-sm"))
        ),
        shiny::uiOutput(ns("status_indicadores")),
        shiny::uiOutput(ns("resumo_testes_correlacao")),
        shiny::tags$h4("Pearson"),
        shiny::fluidRow(
          shiny::column(6, echarts4r::echarts4rOutput(ns("scatter_pearson"), width = "100%", height = "390px")),
          shiny::column(6, shiny::tags$div(style = "max-height:740px; overflow-y:auto;",
            echarts4r::echarts4rOutput(ns("heatmap_pearson"), width = "100%", height = "390px")))
        ),
        shiny::tags$h4("Spearman"),
        shiny::fluidRow(
          shiny::column(6, echarts4r::echarts4rOutput(ns("scatter_spearman"), width = "100%", height = "390px")),
          shiny::column(6, shiny::tags$div(style = "max-height:740px; overflow-y:auto;",
            echarts4r::echarts4rOutput(ns("heatmap_spearman"), width = "100%", height = "390px")))
        ),
        shiny::tags$p(shiny::tags$small(
          "Dispersões: treinamento e variável selecionados; cada ponto é um mês, com cor por ano. ",
          "Spearman usa postos recalculados no período (empates pela média). Os mapas de calor ",
          "mantêm as janelas originais e acrescentam o período selecionado, com escala de −1 a 1 e N/A cinza. ",
          "A legenda oculta apenas pontos; use as datas para recalcular os coeficientes."
        )),
        shiny::tags$details(
          shiny::tags$summary("Valores numéricos das correlações — período selecionado"),
          shiny::fluidRow(
            shiny::column(6, shiny::tags$h4("Correlação de Pearson"), DT::dataTableOutput(ns("tabela_pearson"))),
            shiny::column(6, shiny::tags$h4("Correlação de Spearman"), DT::dataTableOutput(ns("tabela_spearman")))
          )
        ),
        shiny::tags$p(shiny::tags$small(
          "Correlações variam de −1 a 1. N/A indica coeficiente não informado ou indefinido. ",
          "Defasagem é medida em meses; confira a transformação e o número de pares usados. ",
          "Correlação não demonstra causalidade nem garante ganho na previsão."
        )),
        shiny::tags$p(shiny::tags$small(
          "P-valores de IBCR, juros e combustíveis: convencionais e exploratórios, sem ajuste para dependência temporal ",
          "ou múltiplas consultas. Testes bicaudais; Spearman usa aproximação assintótica."
        ))
      )
    ),

    shiny::fluidRow(
      bs4Dash::box(
        title = "Comparação das previsões multivariadas por algoritmo",
        width = 12, status = "success", solidHeader = FALSE, maximizable = TRUE,
        shiny::uiOutput(ns("status_projecoes")),
        echarts4r::echarts4rOutput(ns("grafico_projecoes"),
          width = "100%", height = "520px"),
        shiny::tags$p(
          "Clique nos nomes da legenda para ocultar ou mostrar as curvas. ",
          "A seleção da legenda afeta somente este gráfico."
        ),
        shiny::tags$p(
          "As métricas usam pares de Real e Previsão disponíveis no CSV de cada modelo. ",
          "Projeções futuras sem observação não entram nos erros. MAPE exclui Real igual a zero; ",
          "as demais métricas mantêm esses meses. R² pode ser negativo ou indefinido."
        ),
        shiny::tags$p(
          "ME = Real − Previsão: positivo indica subestimação. MASE e RMSSE usam ",
          "escala sazonal de 12 meses do histórico de 2016–2024. RelMAE usa o SARIMAX ",
          "multivariado nos mesmos meses e valores reais. Escalas ou referências ",
          "indisponíveis aparecem como N/A."
        ),
        shiny::selectInput(ns("periodo_metricas"), "PERÍODO PARA AS MÉTRICAS",
          choices = c("Meses em comum entre modelos com observações" = "comum",
            "Meses disponíveis de cada modelo" = "individual"),
          selected = "comum", width = "100%"),
        shiny::uiOutput(ns("status_metricas")),
        DT::dataTableOutput(ns("tabela_erros_projecoes")),
        shiny::tags$details(
          shiny::tags$summary("Ver valores mensais das projeções"),
          DT::dataTableOutput(ns("tabela_resultados"))
        )
      )
    ),

    shiny::fluidRow(
      bs4Dash::box(
        title = "Validação temporal — modelos multivariados",
        width = 12, status = "info", solidHeader = FALSE, maximizable = TRUE,
        shiny::tags$p(
          "O gráfico mostra o histórico de treino e os primeiros 12 meses de previsão usados na avaliação."
        ),
        shiny::fluidRow(
          shiny::column(3, shiny::selectInput(ns("modelo_validacao"), "ALGORITMO", choices = character())),
          shiny::column(3, shiny::selectInput(ns("ano_validacao"), "JANELA DE PREVISÃO",
            choices = c("2021–2025 (60 meses)" = "2021", "2022–2025 (48 meses)" = "2022",
              "2023–2025 (36 meses)" = "2023", "2024–2025 (24 meses)" = "2024",
              "Últimos 12 meses (2025)" = "2025"), selected = "2024")),
          shiny::column(3, shiny::selectInput(ns("tipo_local_validacao"), "ABRANGÊNCIA",
            choices = c("Pará (Geral)" = "geral", "Município" = "municipio"), selected = "geral")),
          shiny::column(3, shiny::selectInput(ns("local_validacao"),
            "LOCALIDADE DA VALIDAÇÃO", choices = character()))
        ),
        shiny::selectInput(ns("periodo_metricas_validacao"),
          "MESES USADOS NAS MÉTRICAS",
          choices = c("Meses comuns às variantes com dados observados" = "comum",
            "Meses disponíveis de cada variante" = "individual"), selected = "comum"),
        shiny::tags$div(
          style = "display:flex;align-items:center;flex-wrap:wrap;gap:6px;margin:4px 0 8px;",
          shiny::downloadButton(ns("baixar_previsoes_validacao_csv"), "Previsões CSV",
            class = "btn-sm", style = "padding:3px 8px;font-size:12px;",
            title = "Baixar previsões do algoritmo e localidade selecionados"),
          shiny::downloadButton(ns("baixar_metricas_validacao_csv"), "Métricas CSV",
            class = "btn-sm", style = "padding:3px 8px;font-size:12px;",
            title = "Baixar as métricas dos primeiros 12 meses de cada rodada"),
          shiny::tags$small(class = "text-muted", "Todas as janelas do algoritmo e localidade selecionados.")
        ),
        shiny::uiOutput(ns("status_exportacao_validacao")),
        shiny::uiOutput(ns("status_validacao")),
        echarts4r::echarts4rOutput(ns("grafico_validacao"), width = "100%", height = "460px"),
        shiny::tags$p(
          "A linha tracejada marca o fim do treino. MASE e RMSSE usam a escala sazonal do treino desta rodada. ",
          "O ganho de MAE usa os mesmos meses da variante e da referência. ",
          "Um ganho positivo indica redução do erro. ",
          "A legenda filtra somente as curvas."
        ),
        shiny::tags$h4("Métricas dos primeiros 12 meses"),
        DT::dataTableOutput(ns("metricas_validacao")),
        shiny::tags$details(
          shiny::tags$summary("Ver valores mensais e erros do período avaliado"),
          DT::dataTableOutput(ns("mensal_validacao"))
        )
      )
    ),

    shiny::fluidRow(
      bs4Dash::box(
        title = "Validação Temporal Cruzada",
        width = 12, status = "info", solidHeader = FALSE, maximizable = TRUE,
        shiny::uiOutput(ns("status_validacao_cruzada")),
        DT::dataTableOutput(ns("resumo_validacao_cruzada")),
        shiny::tags$details(
          shiny::tags$summary("Ganho de MAE por rodada (%)"),
          DT::dataTableOutput(ns("ganhos_validacao_cruzada"))
        ),
        shiny::tags$details(
          shiny::tags$summary("Combinações de covariáveis"),
          shiny::textOutput(ns("status_combinacoes_validacao")),
          DT::dataTableOutput(ns("combinacoes_validacao_cruzada"))
        )
      )
    )
  )
}

previsoes_multivariada_server <- function(
    id, previsoes_dir = NULL, minimo_pares_correlacao = 24L
) {
  if (is.null(previsoes_dir)) {
    # O Shiny define o diretorio de trabalho do app. O here pode ter sido
    # inicializado em outro projeto na mesma sessao do R.
    raiz <- if (file.exists("app.R")) getwd() else here::here()
    previsoes_dir <- file.path(raiz, "Previsoes_output", "multivariada")
  }
  if (length(minimo_pares_correlacao) != 1L || !is.finite(minimo_pares_correlacao) ||
      minimo_pares_correlacao < 2L || minimo_pares_correlacao != floor(minimo_pares_correlacao)) {
    stop("minimo_pares_correlacao deve ser um inteiro maior ou igual a dois.")
  }
  shiny::moduleServer(id, function(input, output, session) {

    # 1. Leitura compartilhada em cache proprio. Recarregar invalida os CSVs.
    # Nenhum objeto global ou diretorio de resultados antigos e usado como fallback.
    arquivos <- shiny::reactive({
      input$recarregar
      pt_carregar_previsoes(previsoes_dir)
    })
    listar_avisos <- function(avisos, titulo = "Avisos dos arquivos") {
      avisos <- unique(avisos)
      if (!length(avisos)) return(NULL)
      shiny::tags$details(shiny::tags$summary(titulo),
        shiny::tags$ul(lapply(avisos, shiny::tags$li)))
    }

    # 2. Localidade resolvida tambem no servidor, antes da atualizacao do navegador.
    localidades_projecoes <- shiny::reactive({
      locais <- unique(arquivos()$dados$Localidade)
      locais <- sort(locais[!is.na(locais) & nzchar(locais)])
      c(intersect("Pará", locais), setdiff(locais, "Pará"))
    })
    localidade_projecoes <- shiny::reactive({
      locais <- localidades_projecoes()
      atual <- input$select_local
      indice <- if (length(atual) == 1L) match(pt_chave_localidade(atual),
        pt_chave_localidade(locais)) else NA_integer_
      if (length(indice) == 1L && !is.na(indice)) locais[indice] else head(locais, 1L)
    })
    shiny::observe({
      locais <- localidades_projecoes()
      shiny::updateSelectInput(session, "select_local", choices = locais,
        selected = shiny::isolate(localidade_projecoes()))
    })
    projecoes_comparacao <- shiny::reactive({
      carregado <- arquivos()
      shiny::validate(shiny::need(nrow(carregado$dados) > 0L,
        "Os CSVs das janelas são exibidos na seção Validação temporal."))
      localidade <- localidade_projecoes()
      shiny::req(length(localidade) == 1L)
      projecoes <- pt_dados_projecoes_comparacao(carregado$dados, localidade)
      shiny::validate(shiny::need(nrow(projecoes) > 0L,
        "Não há previsões disponíveis para esta localidade."))
      list(projecoes = projecoes, completos = carregado$dados)
    })
    output$status_projecoes <- shiny::renderUI({
      carregado <- arquivos()
      if (!nrow(carregado$dados)) return(shiny::tagList(
        shiny::tags$p("Ainda não há previsões multivariadas de produção."),
        listar_avisos(carregado$avisos)))
      localidade <- localidade_projecoes()
      shiny::req(length(localidade) == 1L)
      dados <- pt_dados_projecoes_comparacao(carregado$dados, localidade)
      modelos <- pt_modelos[pt_modelos %in% unique(dados$Modelo)]
      reais <- pt_reais_projecao(carregado$dados, localidade)
      divergencias <- sum(reais$Valores_distintos > 1L)
      shiny::tagList(
        shiny::tags$p("Localidade: ", localidade, ". Modelos multivariados: ",
          if (length(modelos)) paste(modelos, collapse = ", ") else "nenhum", "."),
        if (divergencias > 0L) shiny::tags$p(style = "color:#9a3412;",
          "Os modelos apresentam valores reais diferentes em ", divergencias,
          " meses. A linha real segue a prioridade do leitor compartilhado; ",
          "cada métrica usa o Real do próprio CSV."),
        listar_avisos(carregado$avisos)
      )
    })
    output$grafico_projecoes <- echarts4r::renderEcharts4r({
      dados <- projecoes_comparacao()
      pt_desenhar_projecoes(dados$projecoes, dados$completos, localidade_projecoes())
    })

    # 3. Metricas em runtime: mesmas formulas, escalas, cores e tabelas do painel.
    metricas_projecoes <- shiny::reactive({
      dados <- projecoes_comparacao()
      periodo <- if (isTRUE(input$periodo_metricas == "individual")) "individual" else "comum"
      pt_tabela_erros_projecoes(dados$projecoes, dados$completos,
        localidade_projecoes(), periodo = periodo)
    })
    output$status_metricas <- shiny::renderUI({
      tabela <- metricas_projecoes()
      shiny::req(nrow(tabela) > 0L)
      escala <- attr(tabela, "escala_sazonal")
      sem_referencia <- tabela$Periodos_validos > 0L & !is.finite(tabela$RelMAE)
      shiny::tagList(
        shiny::tags$p(shiny::tags$small("Escala sazonal 2016–2024: Real de ",
          if (is.na(escala$fonte)) "indisponível" else escala$fonte,
          "; ", escala$pares, " pares anuais conhecidos.")),
        if (!is.finite(escala$mae) || escala$mae <= 0 ||
            !is.finite(escala$mse) || escala$mse <= 0) shiny::tags$p(
          shiny::tags$small("MASE/RMSSE indisponíveis por escala histórica sem pares válidos ou nula.")),
        if (any(sem_referencia)) listar_avisos(paste0(tabela$Modelo[sem_referencia], ": ",
          tabela$Motivo_RelMAE[sem_referencia]), "Referência RelMAE")
      )
    })
    output$tabela_erros_projecoes <- DT::renderDataTable({
      tabela <- metricas_projecoes()
      shiny::validate(shiny::need(nrow(tabela) > 0L && any(tabela$Periodos_validos > 0L),
        "Não há meses observados com previsão para calcular as métricas neste período."))
      pt_widget_erros(tabela)
    })
    output$tabela_resultados <- DT::renderDataTable({
      dados <- projecoes_comparacao()
      tabela <- pt_tabela_previsoes(pt_filtrar_previsoes_localidade(
        dados$completos, localidade_projecoes()))
      tabela$Data <- format(tabela$Data, "%m/%Y")
      DT::datatable(tabela, rownames = FALSE,
        options = list(pageLength = 12, scrollX = TRUE, ordering = FALSE,
          columnDefs = list(list(targets = "_all", defaultContent = "N/A")))) |>
        DT::formatRound(columns = setdiff(names(tabela), "Data"), digits = 2)
    })

    # 4. Validação temporal: a avaliação e a grade do gráfico vêm do lote CSV.
    pasta_validacao <- file.path(previsoes_dir, "painel_validacao")
    lote_validacao <- shiny::reactive({
      input$recarregar
      pm_ler_lote_validacao(pasta_validacao)
    })
    ano_validacao <- shiny::reactive({
      ano <- input$ano_validacao
      if (length(ano) == 1L && ano %in% pm_anos_validacao) as.integer(ano) else 2024L
    })
    periodo_validacao <- shiny::reactive({
      if (isTRUE(input$periodo_metricas_validacao == "individual")) "individual" else "comum"
    })
    indice_rodada <- shiny::reactive({
      dados <- lote_validacao()$indice
      dados[dados$Ano_inicio_teste %in% ano_validacao(), , drop = FALSE]
    })
    modelos_validacao <- shiny::reactive({
      dados <- indice_rodada()
      disponiveis <- pt_modelos[pt_modelos %in% dados$Modelo[dados$Tem_previsao]]
      c(intersect("SARIMAX", disponiveis), setdiff(disponiveis, "SARIMAX"))
    })
    modelo_validacao <- shiny::reactive({
      modelos <- modelos_validacao()
      atual <- input$modelo_validacao
      if (length(atual) == 1L && atual %in% modelos) atual else head(modelos, 1L)
    })
    shiny::observe({
      shiny::updateSelectInput(session, "modelo_validacao", choices = modelos_validacao(),
        selected = shiny::isolate(modelo_validacao()))
    })
    localidades_validacao <- shiny::reactive({
      tipo <- if (isTRUE(input$tipo_local_validacao == "municipio")) "municipio" else "geral"
      pt_localidades_validacao(indice_rodada(), tipo)
    })
    localidade_validacao <- shiny::reactive({
      locais <- localidades_validacao()
      atual <- pt_chave_localidade(input$local_validacao)
      idx <- match(atual, pt_chave_localidade(locais))
      if (length(idx) == 1L && !is.na(idx)) locais[idx] else head(locais, 1L)
    })
    shiny::observe({
      locais <- localidades_validacao()
      rotulos <- ifelse(pt_chave_localidade(locais) == "PARA", "Pará (Geral)", locais)
      shiny::updateSelectInput(session, "local_validacao",
        choices = stats::setNames(locais, rotulos), selected = shiny::isolate(localidade_validacao()))
    })
    chave_validacao <- shiny::reactive(pt_chave_localidade(localidade_validacao()))
    registro_validacao <- shiny::reactive({
      indice <- indice_rodada()
      indice[indice$Modelo %in% modelo_validacao() &
        indice$Chave_localidade %in% chave_validacao(), , drop = FALSE]
    })

    ler_resultado_validacao <- function(nome, colunas, ano = NULL) {
      modelo <- modelo_validacao()
      shiny::req(length(modelo) == 1L)
      pasta <- file.path(lote_validacao()$pasta, modelo)
      if (!is.null(ano)) pasta <- file.path(pasta, ano)
      pm_ler_csv_compilado(file.path(pasta, nome), colunas)
    }
    dados_do_csv <- function(lido) {
      shiny::validate(shiny::need(is.null(lido$erro), paste(
        "Resultado compilado indisponível. Gere novamente o lote de validação.", lido$erro)))
      lido$dados
    }
    metricas_modelo <- shiny::reactive({
      ler_resultado_validacao("metricas_rodadas.csv",
        c("Ano_inicio_teste", "Periodo_metricas", "Variavel", "MAE", pm_colunas_auxiliares_metricas))
    }) |> shiny::bindCache(lote_validacao()$pasta, modelo_validacao(), input$recarregar, cache = "session")
    resumo_modelo <- shiny::reactive({
      ler_resultado_validacao("validacao_cruzada.csv",
        c("Chave_localidade", "Periodo_metricas", "Variavel", "MAE", "Janelas_exportacao",
          paste0("Ganho_", pm_anos_validacao)))
    }) |> shiny::bindCache(lote_validacao()$pasta, modelo_validacao(), input$recarregar, cache = "session")
    grafico_rodada <- shiny::reactive({
      ler_resultado_validacao("grafico_12m.csv", c("Chave_localidade", "Data"), ano_validacao())
    }) |> shiny::bindCache(lote_validacao()$pasta, modelo_validacao(), ano_validacao(),
      input$recarregar, cache = "session")
    erros_rodada <- shiny::reactive({
      ler_resultado_validacao("erros_12m.csv", c("Chave_localidade", "Variavel", "Data", "Horizonte",
        "Real", "Previsao", "Erro", "Erro_absoluto", "Usado_metricas", "Usado_individual"), ano_validacao())
    }) |> shiny::bindCache(lote_validacao()$pasta, modelo_validacao(), ano_validacao(),
      input$recarregar, cache = "session")

    metricas_selecao <- shiny::reactive({
      if (!length(modelo_validacao()) || !length(localidade_validacao())) return(data.frame())
      tabela <- dados_do_csv(metricas_modelo())
      tabela[tabela$Chave_localidade %in% chave_validacao() &
        tabela$Periodo_metricas %in% periodo_validacao(), , drop = FALSE]
    })
    dados_validacao <- shiny::reactive({
      tabela <- metricas_selecao()
      tabela[tabela$Ano_inicio_teste %in% ano_validacao(), , drop = FALSE]
    })
    avisos_fonte <- function(tabela) {
      linhas <- !is.na(tabela$Avisos_fonte) & nzchar(tabela$Avisos_fonte)
      if (!any(linhas)) return(character())
      unique(paste0("Rodada ", tabela$Ano_inicio_teste[linhas], ". ", tabela$Avisos_fonte[linhas]))
    }
    output$status_validacao <- shiny::renderUI({
      lote <- lote_validacao()
      registro <- registro_validacao()
      avisos <- avisos_fonte(indice_rodada())
      if (is.null(lote$pasta)) return(shiny::tagList(
        shiny::tags$p(lote$erro, "Execute compilar_resultados_validacao.R e use Recarregar arquivos."),
        shiny::tags$p("Pasta dos resultados ", shiny::tags$code(pasta_validacao))))
      if (!length(modelo_validacao())) return(shiny::tagList(
        shiny::tags$p(paste0("Não há previsões compiladas para a rodada de ", ano_validacao(), ".")),
        listar_avisos(avisos, "Avisos da rodada")))
      if (!length(localidade_validacao())) return(shiny::tagList(
        shiny::tags$p("Não há resultados para a abrangência selecionada nesta rodada."),
        listar_avisos(avisos, "Avisos da rodada")))
      if (!nrow(registro)) return(shiny::tagList(
        shiny::tags$p("O algoritmo escolhido não tem resultados para esta localidade na janela."),
        listar_avisos(avisos, "Avisos da rodada")))

      metricas <- dados_validacao()
      primeira <- metricas[1L, , drop = FALSE]
      shiny::tagList(
        shiny::tags$p(shiny::tags$strong("Algoritmo: "), modelo_validacao(), ". ",
          shiny::tags$strong("Localidade: "), localidade_validacao(), ". ",
          shiny::tags$strong("Rodada de "), format(registro$Inicio_teste, "%m/%Y"), " a ",
          format(registro$Fim_teste, "%m/%Y"), ". ",
          shiny::tags$strong("Avaliação de "), pm_periodo_avaliacao(registro),
          " (horizontes 1 a ", registro$Meses_avaliacao, ")."),
        shiny::tags$ul(lapply(seq_len(nrow(metricas)), function(i) {
          linha <- metricas[i, , drop = FALSE]
          shiny::tags$li(shiny::tags$strong(paste0(pm_rotulos_variantes(linha$Variavel), ": ")),
            linha$Meses_pareados, " de ", registro$Meses_avaliacao,
            " meses com Real e Previsão. ", linha$Periodos_validos, " avaliados. ",
            "Histórico de treino no CSV: ", if (is.na(linha$Inicio_treino_modelo)) "não informado" else
              paste(format(linha$Inicio_treino_modelo, "%m/%Y"), "a",
                format(linha$Ultimo_mes_historico_treino, "%m/%Y")), ".")
        })),
        if (nrow(metricas)) shiny::tags$p(shiny::tags$small(if (periodo_validacao() == "comum") paste0(
          "Métricas nos meses comuns: ", primeira$Meses_comuns,
          ". Variantes sem pares observados não restringem a amostra das demais.") else
            "Métricas no período disponível de cada variante. O ganho usa os meses pareados com a referência.")),
        if (nrow(metricas)) shiny::tags$p(shiny::tags$small(
          "Escala sazonal do treino: ", format(primeira$Inicio_escala, "%m/%Y"), " a ",
          format(primeira$Fim_escala, "%m/%Y"), "; fonte: ",
          if (is.na(primeira$Fonte_escala)) "indisponível" else pm_rotulos_variantes(primeira$Fonte_escala),
          "; ", primeira$Pares_escala, " pares anuais conhecidos.")),
        listar_avisos(c(avisos, stats::na.omit(metricas$Avisos_rodada)), "Avisos da rodada")
      )
    })
    pontos_validacao <- shiny::reactive({
      registro <- registro_validacao()
      shiny::validate(shiny::need(nrow(registro) == 1L,
        "Nenhum resultado compilado para a seleção."))
      shiny::validate(shiny::need(!is.na(registro$Series_grafico) && nzchar(registro$Series_grafico),
        "Não há previsões válidas nos primeiros 12 meses desta rodada."))
      dados <- dados_do_csv(grafico_rodada())
      dados[dados$Chave_localidade %in% chave_validacao(), , drop = FALSE]
    })
    output$grafico_validacao <- echarts4r::renderEcharts4r({
      pm_desenhar_validacao_variantes(pontos_validacao(), registro_validacao(), localidade_validacao())
    })
    output$metricas_validacao <- DT::renderDataTable({
      tabela <- dados_validacao()
      shiny::validate(shiny::need(nrow(tabela) > 0L && any(tabela$Periodos_validos > 0L),
        "Não há meses com Real e Previsão nos primeiros 12 meses desta rodada."))
      pt_widget_erros(tabela, rotulos_variaveis = pm_rotulos_variantes(tabela$Variavel))
    })
    mensal_validacao <- shiny::reactive({
      shiny::validate(shiny::need(nrow(registro_validacao()) == 1L,
        "Nenhum resultado compilado para a seleção."))
      tabela <- dados_do_csv(erros_rodada())
      tabela <- tabela[tabela$Chave_localidade %in% chave_validacao(), , drop = FALSE]
      if (periodo_validacao() == "individual") tabela$Usado_metricas <- tabela$Usado_individual
      tabela
    })
    output$mensal_validacao <- DT::renderDataTable({
      tabela <- mensal_validacao()[c("Variavel", "Data", "Horizonte", "Real", "Previsao",
        "Erro", "Erro_absoluto", "Usado_metricas")]
      tabela$Variavel <- pm_rotulos_variantes(tabela$Variavel)
      tabela$Data <- format(tabela$Data, "%m/%Y")
      tabela$Usado_metricas <- ifelse(tabela$Usado_metricas, "Sim", "Não")
      names(tabela) <- c("Variante", "Mês", "Horizonte (meses)", "Real", "Previsão",
        "Erro (Real − Previsão)", "Erro absoluto", "Usado nas métricas")
      DT::datatable(tabela, rownames = FALSE,
        options = list(pageLength = 12, lengthChange = FALSE, scrollX = TRUE,
          dom = "tip", ordering = FALSE,
          columnDefs = list(list(targets = "_all", defaultContent = "N/A")))) |>
        DT::formatRound(columns = c("Real", "Previsão", "Erro (Real − Previsão)", "Erro absoluto"), digits = 2)
    })

    # 5. Consolidado e exportações usam as cinco origens do algoritmo selecionado.
    resumo_validacao_cruzada <- shiny::reactive({
      if (!length(modelo_validacao()) || !length(localidade_validacao())) return(data.frame())
      resumo <- dados_do_csv(resumo_modelo())
      resumo[resumo$Chave_localidade %in% chave_validacao() &
        resumo$Periodo_metricas %in% periodo_validacao(), , drop = FALSE]
    })
    avisos_validacao_cruzada <- shiny::reactive({
      indice <- lote_validacao()$indice
      avisos_fonte(indice[indice$Modelo %in% modelo_validacao(), , drop = FALSE])
    })
    output$status_validacao_cruzada <- shiny::renderUI({
      resumo <- resumo_validacao_cruzada()
      if (!nrow(resumo)) return(shiny::tagList(
        shiny::tags$p("Sem validação cruzada compilada para a seleção."),
        listar_avisos(avisos_validacao_cruzada(), "Avisos das rodadas")))
      rota <- resumo[1L, , drop = FALSE]
      shiny::tagList(
        shiny::tags$p(paste0(modelo_validacao(), " · ", localidade_validacao(), " · 2021–2025. ",
          rota$N_rodadas_com_avaliacao, "/", rota$Total_rodadas, " rodadas e ",
          rota$N_meses_com_avaliacao, "/", rota$Total_meses, " meses com avaliação.")),
        if (!is.na(rota$Rodadas_sem_avaliacao)) shiny::tags$p(
          "Rodadas sem meses avaliados ", rota$Rodadas_sem_avaliacao, "."),
        listar_avisos(avisos_validacao_cruzada(), "Avisos das rodadas")
      )
    })
    output$resumo_validacao_cruzada <- DT::renderDataTable({
      resumo <- resumo_validacao_cruzada()
      pm_widget_resumo_validacao_cruzada(resumo[!startsWith(as.character(resumo$Variavel), "COMBINACAO_"), , drop = FALSE])
    })
    combinacoes_validacao <- shiny::reactive({
      resumo <- resumo_validacao_cruzada()
      resumo[startsWith(as.character(resumo$Variavel), "COMBINACAO_"), , drop = FALSE]
    })
    output$status_combinacoes_validacao <- shiny::renderText({
      if (!nrow(combinacoes_validacao())) "Aguardando resultados de combinações para esta seleção."
    })
    output$combinacoes_validacao_cruzada <- DT::renderDataTable({
      pm_widget_resumo_validacao_cruzada(combinacoes_validacao())
    })
    output$ganhos_validacao_cruzada <- DT::renderDataTable({
      resumo <- resumo_validacao_cruzada()
      if (!nrow(resumo)) return(NULL)
      ganhos <- resumo[paste0("Ganho_", pm_anos_validacao)]
      names(ganhos) <- as.character(pm_anos_validacao)
      pm_widget_validacao_cruzada(cbind(Variante = pm_rotulos_variantes(resumo$Variavel), ganhos),
        names(ganhos))
    })

    metricas_exportacao_validacao <- shiny::reactive({
      tabela <- metricas_selecao()
      tabela[tabela$Tem_previsao %in% TRUE, setdiff(names(tabela), pm_colunas_auxiliares_metricas),
        drop = FALSE]
    })
    previsoes_exportacao_validacao <- function() {
      resumo <- resumo_validacao_cruzada()
      if (!nrow(resumo)) return(data.frame())
      origens <- strsplit(as.character(resumo$Janelas_exportacao[1L]), ", ", fixed = TRUE)[[1L]]
      do.call(rbind, lapply(origens, function(ano) {
        tabela <- dados_do_csv(ler_resultado_validacao("previsoes_mensais.csv",
          c("Chave_localidade", "Horizonte", "Usado_metricas", "Usado_individual"), ano))
        tabela <- tabela[tabela$Chave_localidade %in% chave_validacao(), , drop = FALSE]
        if (periodo_validacao() == "individual") tabela$Usado_metricas <- tabela$Usado_individual
        tabela$Periodo_metricas <- periodo_validacao()
        tabela[setdiff(names(tabela), c("Chave_localidade", "Usado_individual"))]
      }))
    }

    ultimo_download_validacao <- shiny::reactiveVal(NULL)
    shiny::observeEvent(list(input$recarregar, localidade_validacao(),
        modelo_validacao(), input$periodo_metricas_validacao), {
      ultimo_download_validacao(NULL)
    }, ignoreInit = TRUE)
    nome_download_validacao <- function(tipo) {
      shiny::req(length(modelo_validacao()) == 1L, length(localidade_validacao()) == 1L)
      nome <- tolower(gsub(" ", "_", chave_validacao(), fixed = TRUE))
      paste0("validacao_multivariada_", tipo, "_", tolower(modelo_validacao()), "_", nome,
        "_2021_2025_", periodo_validacao(), ".csv")
    }
    concluir_download_validacao <- function(tabela, arquivo) {
      avisos <- c(avisos_validacao_cruzada(), stats::na.omit(metricas_selecao()$Avisos_rodada))
      if (!nrow(tabela)) {
        ultimo_download_validacao(list(anos = integer(), avisos = avisos))
        shiny::showNotification("Sem resultados disponíveis para exportar nesta localidade.", type = "warning")
        shiny::validate(shiny::need(FALSE, "Sem resultados disponíveis para exportar."))
      }
      pt_gravar_csv_validacao(tabela, arquivo)
      ultimo_download_validacao(list(anos = sort(unique(tabela$Ano_inicio_teste)), avisos = avisos))
    }
    output$baixar_previsoes_validacao_csv <- shiny::downloadHandler(
      filename = function() nome_download_validacao("previsoes"),
      contentType = "text/csv; charset=utf-8",
      content = function(arquivo) concluir_download_validacao(previsoes_exportacao_validacao(), arquivo)
    )
    output$baixar_metricas_validacao_csv <- shiny::downloadHandler(
      filename = function() nome_download_validacao("metricas"),
      contentType = "text/csv; charset=utf-8",
      content = function(arquivo) concluir_download_validacao(metricas_exportacao_validacao(), arquivo)
    )
    output$status_exportacao_validacao <- shiny::renderUI({
      estado <- ultimo_download_validacao()
      if (is.null(estado)) return(NULL)
      texto <- if (length(estado$anos)) paste0("Janelas incluídas no CSV: ",
        paste(estado$anos, collapse = ", "), ".") else "Nenhuma janela disponível para esta localidade."
      shiny::tagList(shiny::tags$small(class = "text-muted", texto),
        listar_avisos(estado$avisos, "Avisos de cobertura da exportação"))
    })

    # 6. Indicadores: CSVs originais em cache, independentes das previsoes.
    # Somente o recorte exploratorio de correlacoes recalcula cor()/rank().
    origem_correlacoes <- shiny::reactive({
      input$recarregar
      pm_ler_origem_correlacoes(file.path(previsoes_dir, "diagnosticos"))
    })
    arquivos_indicadores <- shiny::reactive({
      input$recarregar
      pasta <- file.path(previsoes_dir, "diagnosticos")
      list(correlacoes = if (origem_correlacoes()$valida)
          pm_ler_indicadores(file.path(pasta, "correlacoes.csv"), "correlacoes") else
          list(dados = pm_indicadores_vazios("correlacoes"), avisos = character()))
    })
    pares_carregados <- shiny::reactive({
      input$recarregar
      if (origem_correlacoes()$valida)
        pm_ler_pares(file.path(previsoes_dir, "diagnosticos", "correlacoes_pares_mensais.csv")) else
        list(dados = pm_pares_vazios(), avisos = character())
    })
    localidades_indicadores <- shiny::reactive({
      carregado <- arquivos_indicadores()
      locais <- unique(carregado$correlacoes$dados$Localidade)
      locais <- locais[!duplicated(pt_chave_localidade(locais))]
      locais <- sort(locais)
      c(intersect("Pará", locais), setdiff(locais, "Pará"))
    })
    localidade_indicadores <- shiny::reactive({
      locais <- localidades_indicadores()
      atual <- input$local_indicadores
      i <- if (length(atual) == 1L) match(pt_chave_localidade(atual), pt_chave_localidade(locais)) else NA_integer_
      if (length(i) == 1L && !is.na(i)) locais[i] else head(locais, 1L)
    })
    shiny::observe({
      shiny::updateSelectInput(session, "local_indicadores", choices = localidades_indicadores(),
        selected = shiny::isolate(localidade_indicadores()))
    })
    indicadores_localidade <- shiny::reactive({
      local <- localidade_indicadores()
      lapply(arquivos_indicadores(), function(x) {
        x$dados[pt_chave_localidade(x$dados$Localidade) %in% pt_chave_localidade(local), , drop = FALSE]
      })
    })
    periodos_indicadores <- shiny::reactive({
      partes <- lapply(indicadores_localidade(), function(x) x[c("Inicio_treino", "Fim_treino")])
      dados <- unique(do.call(rbind, partes))
      dados <- dados[order(dados$Fim_treino, dados$Inicio_treino, decreasing = TRUE), , drop = FALSE]
      dados$Chave <- if (nrow(dados)) paste(dados$Inicio_treino, dados$Fim_treino, sep = "|") else character()
      dados
    })
    periodo_indicadores <- shiny::reactive({
      chaves <- periodos_indicadores()$Chave
      atual <- input$treino_indicadores
      if (length(atual) == 1L && !is.na(atual) && atual %in% chaves) atual else head(chaves, 1L)
    })
    shiny::observe({
      dados <- periodos_indicadores()
      rotulos <- if (nrow(dados)) paste(format(dados$Inicio_treino, "%d/%m/%Y"),
        format(dados$Fim_treino, "%d/%m/%Y"), sep = " a ") else character()
      shiny::updateSelectInput(session, "treino_indicadores",
        choices = stats::setNames(dados$Chave, rotulos), selected = shiny::isolate(periodo_indicadores()))
    })
    indicadores_recorte <- shiny::reactive({
      periodo <- periodo_indicadores()
      lapply(indicadores_localidade(), function(x) {
        if (!nrow(x)) return(x)
        chaves <- paste(x$Inicio_treino, x$Fim_treino, sep = "|")
        x[chaves %in% periodo, , drop = FALSE]
      })
    })
    opcoes_dispersao <- shiny::reactive({
      origem <- origem_correlacoes()
      opcoes <- pm_opcoes_correlacao(indicadores_recorte()$correlacoes,
        localidade_indicadores(), origem$variaveis, origem$defasagens)
      if (length(localidade_indicadores()) != 1L || !length(periodo_indicadores()))
        opcoes <- opcoes[FALSE, , drop = FALSE]
      opcoes
    })
    par_dispersao <- shiny::reactive({
      opcoes <- opcoes_dispersao()
      chaves <- pm_chave_par(opcoes)
      atual <- input$par_correlacao
      if (length(atual) == 1L && !is.na(atual) && atual %in% chaves) return(atual)
      disponiveis <- chaves[opcoes$Disponivel]
      head(if (length(disponiveis)) disponiveis else chaves, 1L)
    })
    shiny::observe({
      opcoes <- opcoes_dispersao()
      rotulos <- paste0(pm_rotulo_par(opcoes), ifelse(opcoes$Disponivel, "", " — sem diagnóstico"))
      shiny::updateSelectInput(session, "par_correlacao",
        choices = stats::setNames(pm_chave_par(opcoes), rotulos),
        selected = shiny::isolate(par_dispersao()))
    })
    opcao_dispersao <- shiny::reactive({
      opcoes <- opcoes_dispersao()
      opcoes[pm_chave_par(opcoes) %in% par_dispersao(), , drop = FALSE]
    })
    coeficiente_dispersao <- shiny::reactive({
      dados <- indicadores_recorte()$correlacoes
      dados[pm_chave_par(dados) %in% par_dispersao(), , drop = FALSE]
    })
    limites_correlacao <- shiny::reactive({
      dados <- indicadores_recorte()$correlacoes
      if (!nrow(dados)) return(as.Date(character()))
      c(dados$Inicio_treino[1L], dados$Fim_treino[1L])
    })
    # Datas livres sao mensais e pertencem ao treinamento escolhido. Mudar
    # variavel/legenda nao muda a faixa; trocar localidade/treino a reinicia.
    contexto_periodo <- shiny::reactiveVal(NULL)
    shiny::observe({
      limites <- limites_correlacao()
      if (length(limites) != 2L) return()
      chave <- paste(localidade_indicadores(), periodo_indicadores(), sep = "|")
      if (!identical(shiny::isolate(contexto_periodo()), chave)) {
        contexto_periodo(chave)
        shiny::updateDateRangeInput(session, "periodo_correlacao", start = limites[1L],
          end = limites[2L], min = limites[1L], max = limites[2L])
      }
    })
    shiny::observeEvent(input$restaurar_periodo_correlacao, {
      limites <- limites_correlacao()
      if (length(limites) == 2L) shiny::updateDateRangeInput(session, "periodo_correlacao",
        start = limites[1L], end = limites[2L], min = limites[1L], max = limites[2L])
    })
    periodo_correlacao <- shiny::reactive({
      limites <- limites_correlacao()
      if (length(limites) != 2L) return(as.Date(character()))
      escolhido <- as.Date(input$periodo_correlacao)
      if (length(escolhido) != 2L || anyNA(escolhido)) escolhido <- limites
      escolhido <- as.Date(format(escolhido, "%Y-%m-01"))
      meses_limite <- as.Date(format(limites, "%Y-%m-01"))
      escolhido[1L] <- max(escolhido[1L], meses_limite[1L])
      escolhido[2L] <- min(escolhido[2L], meses_limite[2L])
      escolhido[2L] <- seq(escolhido[2L], by = "month", length.out = 2L)[2L] - 1
      escolhido
    })
    # Reduzir o CSV de pares uma vez por localidade/treinamento. Alterar datas
    # ou a variavel do scatter reutiliza este recorte, sem varrer toda a base.
    pares_treinamento <- shiny::reactive({
      carregado <- pares_carregados()
      originais <- indicadores_recorte()$correlacoes
      if (length(carregado$avisos) || !nrow(originais)) return(list(
        dados = pm_pares_vazios(), avisos = carregado$avisos))
      d <- carregado$dados
      usar <- pt_chave_localidade(d$Localidade) %in% pt_chave_localidade(originais$Localidade[1L]) &
        d$Inicio_treino == originais$Inicio_treino[1L] & d$Fim_treino == originais$Fim_treino[1L]
      list(dados = d[usar, , drop = FALSE], avisos = carregado$avisos)
    })
    correlacoes_periodo <- shiny::reactive({
      originais <- indicadores_recorte()$correlacoes
      carregado <- pares_treinamento()
      vazio <- list(coeficientes = originais[FALSE, , drop = FALSE],
        pares = pm_pares_vazios(), avisos = carregado$avisos)
      if (!nrow(originais) || length(carregado$avisos)) return(vazio)
      tryCatch(pm_correlacoes_periodo(carregado$dados, originais, periodo_correlacao(),
        minimo_pares_correlacao), error = function(e) {
          vazio$avisos <- conditionMessage(e)
          vazio
        })
    })
    coeficiente_periodo <- shiny::reactive({
      dados <- correlacoes_periodo()$coeficientes
      dados[pm_chave_par(dados) %in% par_dispersao(), , drop = FALSE]
    })
    estado_dispersao <- shiny::reactive({
      calculado <- correlacoes_periodo()
      dados <- calculado$pares
      dados <- dados[pm_chave_par(dados) %in% par_dispersao(), , drop = FALSE]
      coeficiente <- coeficiente_periodo()
      avisos <- calculado$avisos
      opcao <- opcao_dispersao()
      if (nrow(opcao) == 1L && !opcao$Disponivel) avisos <- c(avisos, pm_aviso_sem_diagnostico(opcao))
      if (nrow(coeficiente) == 1L && !isTRUE(coeficiente$Pares_conferidos)) avisos <- c(avisos, coeficiente$Motivo)
      list(dados = dados, avisos = avisos)
    })
    output$status_indicadores <- shiny::renderUI({
      carregado <- arquivos_indicadores()
      partes <- indicadores_recorte()
      calculado <- correlacoes_periodo()
      periodo <- periodo_correlacao()
      motivos <- calculado$coeficientes
      if (nrow(motivos)) motivos <- motivos[nzchar(motivos$Motivo), , drop = FALSE]
      opcoes <- opcoes_dispersao()
      esperadas <- opcoes[opcoes$Esperada, , drop = FALSE]
      ausentes <- esperadas[!esperadas$Disponivel, , drop = FALSE]
      shiny::tagList(
        shiny::tags$p(shiny::tags$small(origem_correlacoes()$rotulo)),
        listar_avisos(origem_correlacoes()$avisos, "Origem dos diagnósticos"),
        shiny::tags$p(if (!nrow(partes$correlacoes)) "Sem correlações disponíveis neste recorte." else
          paste0(nrow(partes$correlacoes), " registros de correlação neste recorte.")),
        if (nrow(esperadas)) shiny::tags$p(shiny::tags$small(
          sum(esperadas$Disponivel), " de ", nrow(esperadas),
          " combinações de variável e defasagem com diagnóstico. ",
          "As opções sem diagnóstico estão identificadas no filtro.")),
        if (nrow(ausentes)) shiny::tags$details(
          shiny::tags$summary("Variáveis sem diagnóstico neste treinamento"),
          shiny::tags$ul(lapply(pm_rotulo_par(ausentes), shiny::tags$li)),
          shiny::tags$p("Execute pearson_spearman.R com a tabela unificada e recarregue os arquivos.")),
        shiny::tags$p(shiny::tags$small(
          if (length(periodo) == 2L) paste0("Período das correlações: ",
            format(periodo[1L], "%m/%Y"), " a ", format(periodo[2L], "%m/%Y"), ". ") else "",
          "Pearson e Spearman são recalculados sobre os pares CSV, com mínimo de ", minimo_pares_correlacao,
          " pares válidos. O recorte é exploratório e não altera o treinamento dos modelos."
        )),
        listar_avisos(carregado$correlacoes$avisos, "Avisos das correlações"),
        listar_avisos(calculado$avisos, "Avisos do período selecionado"),
        if (nrow(motivos)) listar_avisos(paste0(pm_rotulo_par(motivos), ": ", motivos$Motivo),
          "Coeficientes indisponíveis no período")
      )
    })
    # Um unico filtro seleciona os dois testes e suas dispersoes. Os mapas e
    # tabelas mantem todas as variaveis para comparacao; ausencias nao viram zero.
    output$resumo_testes_correlacao <- shiny::renderUI({
      opcao <- opcao_dispersao()
      if (nrow(opcao) != 1L || !opcao$Disponivel) return(
        shiny::tags$p(class = "text-muted", pm_aviso_sem_diagnostico(opcao)))
      dados <- coeficiente_periodo()
      if (nrow(dados) != 1L) return(shiny::tags$p(class = "text-muted",
        "Sem pares CSV disponíveis para calcular os testes da variável selecionada. Confira os avisos acima."))
      teste <- function(metodo) {
        habilitado <- pm_pvalor_habilitado(dados$Variavel)
        motivo_p <- if (habilitado) dados[[paste0("Motivo_p_", metodo)]] else ""
        shiny::column(6,
          shiny::tags$strong(metodo, ": "), pm_numero_grafico(dados[[metodo]]),
          if (habilitado) shiny::tagList(" | p-valor convencional: ",
            pm_formatar_pvalor(dados[[paste0("P_", metodo)]])),
          if (nzchar(motivo_p) && motivo_p != dados$Motivo)
            shiny::tags$div(shiny::tags$small(motivo_p)))
      }
      shiny::tagList(
        shiny::tags$p(shiny::tags$strong(pm_rotulo_par(opcao)),
          " | ", dados$N_pares, " pares | ",
          format(dados$Inicio_periodo, "%m/%Y"), " a ", format(dados$Fim_periodo, "%m/%Y")),
        shiny::fluidRow(teste("Pearson"), teste("Spearman")),
        if (nzchar(dados$Motivo)) shiny::tags$p(shiny::tags$small(dados$Motivo)),
        if (!pm_pvalor_habilitado(dados$Variavel)) shiny::tags$p(shiny::tags$small(
          "Para esta variável, são apresentados somente os coeficientes, sem teste de p-valor."))
      )
    })
    tabela_correlacao <- function(indicador) {
      dados <- correlacoes_periodo()$coeficientes
      shiny::validate(shiny::need(nrow(dados) > 0L,
        "Sem pares CSV disponíveis para calcular as correlações neste período. Confira os avisos acima."))
      tabela <- dados[c("Variavel", "Defasagem", "Transformacao", "N_pares", indicador, "Motivo")]
      tabela$Variavel <- pm_rotulo_variavel(tabela$Variavel)
      names(tabela) <- c("Variável", "Defasagem (meses)", "Transformação", "Pares mensais", indicador, "Observação")
      testavel <- pm_pvalor_habilitado(dados$Variavel)
      if (any(testavel)) {
        tabela[["p-valor convencional"]] <- "—"
        tabela[["p-valor convencional"]][testavel] <- pm_formatar_pvalor(dados[[paste0("P_", indicador)]][testavel])
        motivo_p <- dados[[paste0("Motivo_p_", indicador)]]
        for (i in which(testavel & nzchar(motivo_p) & motivo_p != dados$Motivo)) {
          tabela$Observação[i] <- paste(c(dados$Motivo[i][nzchar(dados$Motivo[i])],
            paste0("p-valor: ", motivo_p[i])), collapse = " ")
        }
        tabela <- tabela[c("Variável", "Defasagem (meses)", "Transformação", "Pares mensais",
          indicador, "p-valor convencional", "Observação")]
      }
      DT::datatable(tabela, rownames = FALSE,
        options = list(pageLength = 10, scrollX = TRUE,
          columnDefs = list(list(targets = "_all", defaultContent = "N/A")))) |>
        DT::formatRound(columns = indicador, digits = 3)
    }
    output$tabela_pearson <- DT::renderDataTable({ tabela_correlacao("Pearson") })
    output$tabela_spearman <- DT::renderDataTable({ tabela_correlacao("Spearman") })
    output$scatter_pearson <- echarts4r::renderEcharts4r({
      estado <- estado_dispersao()
      shiny::validate(shiny::need(!length(estado$avisos), paste(estado$avisos, collapse = " ")))
      pm_grafico_scatter(estado$dados, coeficiente_periodo(), "Pearson")
    })
    output$heatmap_pearson <- echarts4r::renderEcharts4r({
      pm_grafico_heatmap(indicadores_localidade()$correlacoes, "Pearson",
        correlacoes_periodo()$coeficientes, opcoes_dispersao())
    })
    output$scatter_spearman <- echarts4r::renderEcharts4r({
      estado <- estado_dispersao()
      shiny::validate(shiny::need(!length(estado$avisos), paste(estado$avisos, collapse = " ")))
      pm_grafico_scatter(estado$dados, coeficiente_periodo(), "Spearman")
    })
    output$heatmap_spearman <- echarts4r::renderEcharts4r({
      pm_grafico_heatmap(indicadores_localidade()$correlacoes, "Spearman",
        correlacoes_periodo()$coeficientes, opcoes_dispersao())
    })
    invisible(list(arquivos = arquivos, projecoes = projecoes_comparacao,
      validacao = dados_validacao, indicadores = indicadores_recorte))
  })
}
