# ==============================================================================
# previsoes_multivariada.R | MULTIVARIADA-FRONTEND-4-SCATTER-HEATMAP
# Template: secoes de projecoes/validacao de modulos/previsoes_todos.R.
# Carregar depois desse modulo: leitores, metricas, graficos e exportadores pt_*
# sao compartilhados. Este arquivo define somente UI/servidor Shiny.
#
# Entrada dos produtores: data/dados_mensais_multivariados.csv.
# Scripts locais: Previsoes_validacao_temporal_multivariada/ (P maiusculo).
# Resultados: Previsoes_output/multivariada/previsoes_<modelo>_pre_comp.csv;
# GRU conserva previsoes_gru_global_pre_comp.csv. Validacoes ficam em
# multivariada/validacao_temporal/MODELO/previsoes_<modelo>_teste_<inicio>_2025.csv;
# na janela anual: previsoes_<modelo>_teste_2025.csv.
# CSV: Localidade,Data,Real,Previsao_MODELO; incluir Real do historico de treino.
# Os produtores sao executados somente na maquina local, fora do Shiny.
#
# DIAGNOSTICOS opcionais, calculados pelos scripts locais:
# Previsoes_output/multivariada/diagnosticos/correlacoes.csv
#   Localidade,Inicio_treino,Fim_treino,Variavel,Defasagem,Transformacao,N_pares,
#   Pearson,Spearman
# Previsoes_output/multivariada/diagnosticos/correlacoes_pares_mensais.csv
#   Localidade,Inicio_treino,Fim_treino,Variavel,Defasagem,Transformacao,Data,
#   Data_Variavel,Veiculos,Valor_Variavel,Posto_Veiculos,Posto_Variavel
# Pares e postos calculados pelo produtor local. Pearson: valores originais;
# Spearman: postos medios nos empates. Shiny apenas le, valida, filtra e desenha.
# Previsoes_output/multivariada/diagnosticos/importancia_preditiva.csv
#   Localidade,Inicio_treino,Fim_treino,Variavel,Defasagem,Transformacao,N_pares,
#   Modelo,Inicio_teste,Fim_teste,MAE_completo,MAE_sem_variavel,Importancia_pct
# Datas ISO AAAA-MM-DD; Defasagem em meses: comparar x[t-lag] com y[t].
# Transformacao descreve a representacao usada (nivel, diferencas etc.).
# N_pares informa os pares mensais usados; nao presume observacoes independentes.
# Pearson/Spearman sao compartilhados entre modelos com a mesma base/recorte.
# Importancia_pct = 100*(MAE_sem_variavel-MAE_completo)/MAE_completo,
# calculada FORA do Shiny em avaliacao temporal pareada. Pode ser negativa.
# MAE_completo zero ou desconhecido implica Importancia_pct NA.
# Cada linha de importancia identifica o modelo e a janela de teste.
# Estes campos nao sao Gain/SHAP nem coeficientes do SARIMAX.
# Ordem da aba: correlacoes -> projecoes/validacoes -> importancia por algoritmo.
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
    dados <- dados[names(vazio)]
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
    dados <- dados[names(vazio)]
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

pm_rotulo_variavel <- function(x) {
  if (!length(x)) return(character())
  rotulos <- c(IBCR_PA_DIF1_MENSAL = "Variação mensal do IBCR-PA",
    "população_mensal_interpolada" = "População municipal interpolada",
    POPULACAO_MENSAL_INTERPOLADA = "População municipal interpolada",
    POPULACAO_PA_MENSAL_INTERPOLADA = "População estadual interpolada")
  i <- match(x, names(rotulos))
  ifelse(is.na(i), x, unname(rotulos[i]))
}

pm_rotulo_par <- function(dados) {
  if (!nrow(dados)) return(character())
  paste0(pm_rotulo_variavel(dados$Variavel), " | lag ", dados$Defasagem, " | ", dados$Transformacao)
}

pm_numero_grafico <- function(x, casas = 3L) {
  ifelse(is.finite(x), formatC(x, format = "f", digits = casas,
    decimal.mark = ",", big.mark = "."), "N/A")
}

# Opcoes explicitas das series ECharts preservam datas/valores no tooltip sem
# depender da posicao de campos extras nos arrays internos de e_scatter().
pm_widget_correlacao <- function(opcoes) {
  grafico <- echarts4r::e_charts() |>
    echarts4r::e_list(opcoes)
  htmlwidgets::onRender(grafico, "function(el, x) {
    var card = el.closest('.card');
    if (!card || !window.jQuery) return;
    var ns = '.corr' + el.id.replace(/[^a-zA-Z0-9]/g, '');
    var resize = function() { setTimeout(function() {
      var chart = window.echarts && window.echarts.getInstanceByDom(el);
      if (chart) chart.resize();
    }, 250); };
    window.jQuery(card).off(ns).on('maximized.lte.cardwidget' + ns +
      ' minimized.lte.cardwidget' + ns + ' expanded.lte.cardwidget' + ns, resize);
  }")
}

pm_grafico_scatter <- function(pares, coeficiente, metodo = c("Pearson", "Spearman")) {
  metodo <- match.arg(metodo)
  shiny::validate(shiny::need(nrow(coeficiente) == 1L, "Selecione a variável e o treinamento da dispersão."),
    shiny::need(nrow(pares) > 0L, "Sem pares mensais válidos neste recorte. Verifique os avisos acima."))
  postos <- metodo == "Spearman"
  titulo_x <- pm_rotulo_variavel(coeficiente$Variavel)
  titulo_y <- "Veículos por mês"
  if (postos) { titulo_x <- "Posto da variável explicativa"; titulo_y <- "Posto dos veículos" }
  xx <- if (postos) pares$Posto_Variavel else pares$Valor_Variavel
  yy <- if (postos) pares$Posto_Veiculos else pares$Veiculos
  anos <- format(pares$Data, "%Y")
  grupos <- split(seq_len(nrow(pares)), anos)
  escapar <- function(x) as.character(htmltools::htmlEscape(x))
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
        " | pares: ", coeficiente$N_pares)))))
  pm_widget_correlacao(list(animation = FALSE,
    color = c("#0072B2", "#E69F00", "#009E73", "#CC79A7", "#56B4E9", "#D55E00", "#332288", "#88CCEE", "#AA4499"),
    title = list(text = paste0(metodo, if (postos) " — dispersão dos postos" else " — dispersão mensal"),
      subtext = paste0(format(coeficiente$Inicio_treino, "%m/%Y"), "–", format(coeficiente$Fim_treino, "%m/%Y"),
        " | ", metodo, " = ", pm_numero_grafico(coeficiente[[metodo]]), " | N = ", coeficiente$N_pares),
      textStyle = list(fontSize = 14)),
    legend = list(type = "scroll", top = 55, selectedMode = "multiple", data = names(grupos)),
    grid = list(top = 100, bottom = 62, left = 20, right = 20, containLabel = TRUE),
    xAxis = list(type = "value", name = titulo_x, nameLocation = "middle", nameGap = 38, scale = TRUE),
    yAxis = list(type = "value", name = titulo_y, nameLocation = "end", scale = TRUE),
    tooltip = list(trigger = "item", confine = TRUE,
      formatter = htmlwidgets::JS("function(p){return p.data.tooltip || ''; }")), series = series))
}

pm_grafico_heatmap <- function(dados, metodo = c("Pearson", "Spearman")) {
  metodo <- match.arg(metodo)
  shiny::validate(shiny::need(nrow(dados) > 0L, "Sem coeficientes para esta localidade."))
  periodos <- unique(dados[c("Inicio_treino", "Fim_treino")])
  periodos <- periodos[order(periodos$Inicio_treino, periodos$Fim_treino), , drop = FALSE]
  periodos$chave <- paste(periodos$Inicio_treino, periodos$Fim_treino, sep = "|")
  rotulos <- paste(format(periodos$Inicio_treino, "%Y"), format(periodos$Fim_treino, "%Y"), sep = "–")
  if (anyDuplicated(rotulos)) rotulos <- paste(format(periodos$Inicio_treino, "%m/%Y"),
    format(periodos$Fim_treino, "%m/%Y"), sep = "–")
  variaveis <- unique(dados[c("Variavel", "Defasagem", "Transformacao")])
  variaveis <- variaveis[order(variaveis$Variavel, variaveis$Defasagem, variaveis$Transformacao), , drop = FALSE]
  ids <- pm_chave_par(variaveis)
  etiquetas <- paste0(pm_rotulo_variavel(variaveis$Variavel), "\nlag ", variaveis$Defasagem,
    " | ", variaveis$Transformacao)
  celulas <- expand.grid(periodo = seq_len(nrow(periodos)), variavel = seq_len(nrow(variaveis)))
  chave <- paste(pm_chave_par(dados), dados$Inicio_treino, dados$Fim_treino, sep = "|")
  procuradas <- paste(ids[celulas$variavel], periodos$Inicio_treino[celulas$periodo],
    periodos$Fim_treino[celulas$periodo], sep = "|")
  i <- match(procuradas, chave)
  valores <- dados[[metodo]][i]
  pontos <- lapply(seq_len(nrow(celulas)), function(j) {
    p <- celulas$periodo[j]; v <- celulas$variavel[j]
    list(value = if (is.finite(valores[j])) list(p - 1L, v - 1L, valores[j]) else list(p - 1L, v - 1L),
      rotulo = pm_numero_grafico(valores[j]), tooltip = paste0(
        as.character(htmltools::htmlEscape(pm_rotulo_par(variaveis[v, ]))),
        "<br>Treinamento: ", format(periodos$Inicio_treino[p], "%m/%Y"), "–", format(periodos$Fim_treino[p], "%m/%Y"),
        "<br>", metodo, ": ", pm_numero_grafico(valores[j]), "<br>Pares: ",
        if (is.na(i[j])) "registro ausente" else dados$N_pares[i[j]]))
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
      subtext = "Todas as janelas da localidade selecionada", textStyle = list(fontSize = 14)),
    grid = list(top = 72, bottom = 75, left = 12, right = 20, containLabel = TRUE),
    xAxis = list(type = "category", data = rotulos, splitArea = list(show = TRUE), axisLabel = list(rotate = 20)),
    yAxis = list(type = "category", data = etiquetas, axisLabel = list(fontSize = 10), inverse = TRUE),
    visualMap = list(min = -1, max = 1, dimension = 2, seriesIndex = 0, calculable = FALSE,
      orient = "horizontal", left = "center", bottom = 0,
      inRange = list(color = c("#b2182b", "#f7f7f7", "#2166ac"))),
    tooltip = list(trigger = "item", confine = TRUE,
      formatter = htmlwidgets::JS("function(p){return p.data.tooltip || ''; }")),
    series = list(list(type = "heatmap", name = metodo, data = pontos[!ausentes],
      label = list(show = TRUE, formatter = htmlwidgets::JS("function(p){return p.data.rotulo;}")),
      itemStyle = list(borderColor = "#ffffff", borderWidth = 1)), sem_dados)))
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
        shiny::fluidRow(
          shiny::column(6, shiny::selectInput(ns("local_indicadores"),
            "LOCALIDADE — CORRELAÇÕES E IMPORTÂNCIA", choices = character())),
          shiny::column(6, shiny::selectInput(ns("treino_indicadores"),
            "PERÍODO DE TREINAMENTO", choices = character()))
        ),
        shiny::uiOutput(ns("status_indicadores")),
        shiny::selectInput(ns("par_correlacao"),
          "VARIÁVEL E DEFASAGEM — GRÁFICOS DE DISPERSÃO", choices = character()),
        shiny::tags$h4("Pearson"),
        shiny::fluidRow(
          shiny::column(6, echarts4r::echarts4rOutput(ns("scatter_pearson"), width = "100%", height = "390px")),
          shiny::column(6, echarts4r::echarts4rOutput(ns("heatmap_pearson"), width = "100%", height = "390px"))
        ),
        shiny::tags$h4("Spearman"),
        shiny::fluidRow(
          shiny::column(6, echarts4r::echarts4rOutput(ns("scatter_spearman"), width = "100%", height = "390px")),
          shiny::column(6, echarts4r::echarts4rOutput(ns("heatmap_spearman"), width = "100%", height = "390px"))
        ),
        shiny::tags$p(shiny::tags$small(
          "Dispersões: treinamento e variável selecionados; cada ponto é um mês, com cor por ano. ",
          "Spearman usa postos (empates pela média). Os mapas de calor comparam todas as janelas ",
          "da localidade, com escala fixa de −1 a 1; cinza indica N/A. ",
          "A legenda oculta apenas pontos; os coeficientes continuam referentes à janela completa."
        )),
        shiny::tags$details(
          shiny::tags$summary("Valores numéricos das correlações — treinamento selecionado"),
          shiny::fluidRow(
            shiny::column(6, shiny::tags$h4("Correlação de Pearson"), DT::dataTableOutput(ns("tabela_pearson"))),
            shiny::column(6, shiny::tags$h4("Correlação de Spearman"), DT::dataTableOutput(ns("tabela_spearman")))
          )
        ),
        shiny::tags$p(shiny::tags$small(
          "Correlações variam de −1 a 1. N/A indica coeficiente não informado ou indefinido. ",
          "Defasagem é medida em meses; confira a transformação e o número de pares usados. ",
          "Correlação não demonstra causalidade nem garante ganho na previsão."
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
          "Cada rodada corresponde a um corte de treinamento e prevê até dezembro de 2025. ",
          "Escolha a janela e a localidade para comparar os arquivos disponíveis. ",
          "Os erros são calculados ao abrir esta seção."
        ),
        shiny::fluidRow(
          shiny::column(4, shiny::selectInput(ns("ano_validacao"), "JANELA DE TESTE",
            choices = c("2021–2025 (60 meses)" = "2021", "2022–2025 (48 meses)" = "2022",
              "2023–2025 (36 meses)" = "2023", "2024–2025 (24 meses)" = "2024",
              "Últimos 12 meses (2025)" = "2025"), selected = "2024")),
          shiny::column(3, shiny::selectInput(ns("tipo_local_validacao"), "ABRANGÊNCIA",
            choices = c("Pará (Geral)" = "geral", "Município" = "municipio"), selected = "geral")),
          shiny::column(5, shiny::selectInput(ns("local_validacao"),
            "LOCALIDADE DA VALIDAÇÃO", choices = character()))
        ),
        shiny::selectInput(ns("periodo_metricas_validacao"),
          "PERÍODO DAS MÉTRICAS DA VALIDAÇÃO",
          choices = c("Meses comuns aos modelos com dados observados" = "comum",
            "Período disponível de cada modelo" = "individual"), selected = "comum"),
        shiny::tags$div(
          style = "display:flex;align-items:center;flex-wrap:wrap;gap:6px;margin:4px 0 8px;",
          shiny::downloadButton(ns("baixar_previsoes_validacao_csv"), "Previsões CSV",
            class = "btn-sm", style = "padding:3px 8px;font-size:12px;",
            title = "Baixar previsões de todas as janelas e modelos multivariados da localidade selecionada"),
          shiny::downloadButton(ns("baixar_metricas_validacao_csv"), "Métricas CSV",
            class = "btn-sm", style = "padding:3px 8px;font-size:12px;",
            title = "Baixar métricas totais e anuais de todas as janelas da localidade selecionada"),
          shiny::tags$small(class = "text-muted", "Todas as janelas da localidade selecionada.")
        ),
        shiny::uiOutput(ns("status_exportacao_validacao")),
        shiny::uiOutput(ns("status_validacao")),
        echarts4r::echarts4rOutput(ns("grafico_validacao"), width = "100%", height = "460px"),
        shiny::tags$p(
          "A linha tracejada marca o fim do treino. Somente os meses da janela de teste ",
          "entram nos erros. MASE e RMSSE usam a escala sazonal do treino desta rodada. ",
          "RelMAE usa o SARIMAX multivariado da mesma janela; sem referência válida, N/A. ",
          "A legenda filtra somente as curvas; as tabelas seguem o período escolhido acima."
        ),
        shiny::tags$h4("Erros do período completo"),
        DT::dataTableOutput(ns("metricas_validacao")),
        shiny::tags$h4("Erros por ano previsto"),
        shiny::tags$p(
          "As janelas têm durações diferentes. Compare um mesmo ano observado entre ",
          "as origens, considerando a distância de cada corte."
        ),
        DT::dataTableOutput(ns("anuais_validacao")),
        shiny::tags$details(
          shiny::tags$summary("Ver valores mensais e erros do teste"),
          DT::dataTableOutput(ns("mensal_validacao"))
        )
      )
    ),

    shiny::fluidRow(
      bs4Dash::box(
        title = "Importância preditiva por algoritmo",
        width = 12, status = "primary", solidHeader = FALSE, maximizable = TRUE,
        shiny::tags$p(
          "Após avaliar as previsões, examine a contribuição das variáveis no modelo. ",
          "Esta seção usa a localidade e o treinamento selecionados nas correlações."
        ),
        shiny::selectInput(ns("modelo_importancia"), "ALGORITMO DA IMPORTÂNCIA PREDITIVA",
          choices = character(), width = "100%"),
        shiny::uiOutput(ns("status_importancia")),
        DT::dataTableOutput(ns("tabela_importancia")),
        shiny::tags$p(shiny::tags$small(
          "A importância informa o aumento percentual do MAE ao retirar a variável, ",
          "em relação ao modelo completo. Positivo: a retirada piorou a previsão; ",
          "negativo: a retirada melhorou a previsão. N/A quando o MAE completo é zero ",
          "ou os dados são insuficientes. Esses valores são calculados pelos scripts locais."
        ))
      )
    )
  )
}

previsoes_multivariada_server <- function(
    id, previsoes_dir = here::here("Previsoes_output", "multivariada")
) {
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
        "Ainda não há previsões multivariadas disponíveis. Gere os resultados localmente e recarregue os arquivos."))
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
        shiny::tags$p("Ainda não há previsões multivariadas disponíveis. ",
          "Após gerar os resultados na máquina local, clique em Recarregar arquivos."),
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

    # 4. Validacao: janela, abrangencia e localidade independentes das projecoes.
    arquivos_validacao <- shiny::reactive({
      input$recarregar
      ano <- if (length(input$ano_validacao)) input$ano_validacao else 2024L
      pt_carregar_validacao(previsoes_dir, ano, ano_fim_teste = 2025L)
    })
    tipo_validacao <- shiny::reactive({
      if (isTRUE(input$tipo_local_validacao == "municipio")) "municipio" else "geral"
    })
    localidades_validacao <- shiny::reactive({
      pt_localidades_validacao(arquivos_validacao()$dados, tipo_validacao())
    })
    localidade_validacao <- shiny::reactive({
      locais <- localidades_validacao()
      atual <- input$local_validacao
      if (length(atual) == 1L && !is.na(atual) && atual %in% locais) atual else head(locais, 1L)
    })
    shiny::observe({
      locais <- localidades_validacao()
      rotulos <- ifelse(pt_chave_localidade(locais) == "PARA", "Pará (Geral)", locais)
      shiny::updateSelectInput(session, "local_validacao",
        choices = stats::setNames(locais, rotulos),
        selected = shiny::isolate(localidade_validacao()))
    })
    dados_validacao <- shiny::reactive({
      carregado <- arquivos_validacao()
      shiny::validate(shiny::need(nrow(carregado$dados) > 0L,
        "Ainda não há validações multivariadas desta janela. Gere os resultados localmente e recarregue os arquivos."))
      shiny::validate(shiny::need(length(localidades_validacao()) > 0L,
        if (tipo_validacao() == "municipio") "Não há resultados municipais nesta janela." else
          "Não há resultado de Pará (Geral) nesta janela."))
      localidade <- localidade_validacao()
      shiny::req(length(localidade) == 1L)
      periodo <- if (isTRUE(input$periodo_metricas_validacao == "individual")) "individual" else "comum"
      pt_avaliar_validacao(carregado, localidade, periodo = periodo)
    })
    output$status_validacao <- shiny::renderUI({
      carregado <- arquivos_validacao()
      if (!nrow(carregado$dados)) return(shiny::tagList(
        shiny::tags$p("Ainda não há validações multivariadas para ", carregado$ano_teste,
          "–", carregado$ano_fim_teste, ". Gere os resultados na máquina local e recarregue os arquivos."),
        listar_avisos(carregado$avisos, "Avisos da rodada")))
      if (!length(localidades_validacao())) return(shiny::tagList(
        shiny::tags$p(if (tipo_validacao() == "municipio")
          "Não há resultados municipais nesta janela." else "Não há resultado de Pará (Geral) nesta janela."),
        listar_avisos(carregado$avisos, "Avisos da rodada")))
      dados <- dados_validacao()
      escala <- attr(dados$metricas, "escala_sazonal")
      shiny::tagList(
        shiny::tags$p(shiny::tags$strong("Localidade: "), localidade_validacao(), ". ",
          shiny::tags$strong("Teste: "), format(carregado$inicio_teste, "%m/%Y"), " a ",
          format(carregado$fim_teste, "%m/%Y"), ". Fim do treino: ",
          format(dados$fim_treino, "%m/%Y"), "."),
        shiny::tags$ul(lapply(seq_len(nrow(dados$cobertura)), function(i) {
          linha <- dados$cobertura[i, ]
          shiny::tags$li(shiny::tags$strong(paste0(linha$Modelo, ": ")),
            linha$Meses_pareados, " de ", carregado$meses_teste,
            " meses com Real e Previsão; ", linha$Meses_avaliados, " avaliados. ",
            "Histórico de treino no CSV: ", if (is.na(linha$Inicio_treino)) "não informado" else
              paste0(format(linha$Inicio_treino, "%m/%Y"), " a ", format(linha$Fim_treino, "%m/%Y")), ".")
        })),
        shiny::tags$p(shiny::tags$small(if (dados$periodo == "comum") paste0(
          "Métricas nos meses comuns: ", dados$meses_validos,
          ". Modelos sem pares observados não restringem a amostra dos demais.") else
            "Métricas no período disponível de cada modelo; as amostras podem ser diferentes.")),
        if (!is.null(escala)) shiny::tags$p(shiny::tags$small(
          "Escala sazonal do treino: ", format(escala$inicio, "%m/%Y"), " a ",
          format(escala$fim, "%m/%Y"), "; fonte: ",
          if (is.na(escala$fonte)) "indisponível" else escala$fonte,
          "; ", escala$pares, " pares anuais conhecidos.")),
        listar_avisos(c(carregado$avisos, dados$avisos), "Avisos da rodada")
      )
    })
    output$grafico_validacao <- echarts4r::renderEcharts4r({
      dados <- dados_validacao()
      shiny::validate(shiny::need(nrow(dados$projecoes) > 0L,
        "Não há previsões válidas para desenhar nesta rodada."))
      pt_desenhar_projecoes(dados$projecoes, dados$completos,
        localidade_validacao(), data_corte = dados$fim_treino)
    })
    output$metricas_validacao <- DT::renderDataTable({
      tabela <- dados_validacao()$metricas
      shiny::validate(shiny::need(nrow(tabela) > 0L && any(tabela$Periodos_validos > 0L),
        "Não há meses de teste com Real e Previsão para calcular os erros."))
      pt_widget_erros(tabela)
    })
    output$anuais_validacao <- DT::renderDataTable({
      tabela <- dados_validacao()$metricas_anuais
      shiny::validate(shiny::need(nrow(tabela) > 0L,
        "Não há meses observados para calcular os erros anuais."))
      pt_widget_erros(tabela, ano = tabela$Ano)
    })
    output$mensal_validacao <- DT::renderDataTable({
      tabela <- dados_validacao()$mensal
      tabela <- tabela[c("Modelo", "Data", "Horizonte", "Real", "Previsao",
        "Erro", "Erro_absoluto", "Usado_metricas")]
      tabela$Data <- format(tabela$Data, "%m/%Y")
      tabela$Usado_metricas <- ifelse(tabela$Usado_metricas, "Sim", "Não")
      names(tabela) <- c("Modelo", "Mês", "Horizonte (meses)", "Real", "Previsão",
        "Erro (Real − Previsão)", "Erro absoluto", "Usado nas métricas")
      DT::datatable(tabela, rownames = FALSE,
        options = list(pageLength = 12, lengthChange = FALSE, scrollX = TRUE,
          dom = "tip", ordering = FALSE,
          columnDefs = list(list(targets = "_all", defaultContent = "N/A")))) |>
        DT::formatRound(columns = c("Real", "Previsão", "Erro (Real − Previsão)", "Erro absoluto"), digits = 2)
    })

    # 5. Downloads: caches de todas as origens avaliados somente sob demanda.
    # As duas funcoes de exportacao recebem a mesma preparacao e a mesma amostra.
    arquivos_exportacao_validacao <- shiny::reactive({
      input$recarregar
      stats::setNames(lapply(2021:2025, function(ano) {
        pt_carregar_validacao(previsoes_dir, ano, ano_fim_teste = 2025L)
      }), as.character(2021:2025))
    })
    rodadas_exportacao_validacao <- shiny::reactive({
      localidade <- localidade_validacao()
      shiny::req(length(localidade) == 1L)
      periodo <- if (isTRUE(input$periodo_metricas_validacao == "individual")) "individual" else "comum"
      pt_preparar_exportacao_validacao(arquivos_exportacao_validacao(), localidade, periodo)
    })
    ultimo_download_validacao <- shiny::reactiveVal(NULL)
    shiny::observeEvent(list(input$recarregar, localidade_validacao(), input$periodo_metricas_validacao), {
      ultimo_download_validacao(NULL)
    }, ignoreInit = TRUE)
    nome_download_validacao <- function(tipo) {
      localidade <- localidade_validacao()
      shiny::req(length(localidade) == 1L)
      nome <- tolower(gsub(" ", "_", pt_chave_localidade(localidade), fixed = TRUE))
      periodo <- if (isTRUE(input$periodo_metricas_validacao == "individual")) "individual" else "comum"
      paste0("validacao_multivariada_", tipo, "_", nome, "_2021_2025_", periodo, ".csv")
    }
    concluir_download_validacao <- function(tabela, arquivo, preparado) {
      if (!nrow(tabela)) {
        ultimo_download_validacao(list(anos = character(), avisos = preparado$avisos))
        shiny::showNotification("Sem resultados disponíveis para exportar nesta localidade.", type = "warning")
        shiny::validate(shiny::need(FALSE, "Sem resultados disponíveis para exportar."))
      }
      ultimo_download_validacao(NULL)
      pt_gravar_csv_validacao(tabela, arquivo)
      ultimo_download_validacao(list(anos = names(preparado$rodadas), avisos = preparado$avisos))
    }
    output$baixar_previsoes_validacao_csv <- shiny::downloadHandler(
      filename = function() nome_download_validacao("previsoes"),
      contentType = "text/csv; charset=utf-8",
      content = function(arquivo) {
        preparado <- rodadas_exportacao_validacao()
        concluir_download_validacao(pt_exportar_previsoes_validacao(preparado$rodadas), arquivo, preparado)
      }
    )
    output$baixar_metricas_validacao_csv <- shiny::downloadHandler(
      filename = function() nome_download_validacao("metricas"),
      contentType = "text/csv; charset=utf-8",
      content = function(arquivo) {
        preparado <- rodadas_exportacao_validacao()
        concluir_download_validacao(pt_exportar_metricas_validacao(preparado$rodadas), arquivo, preparado)
      }
    )
    output$status_exportacao_validacao <- shiny::renderUI({
      estado <- ultimo_download_validacao()
      if (is.null(estado)) return(NULL)
      texto <- if (length(estado$anos)) paste0("Janelas incluídas no CSV: ",
        paste(estado$anos, collapse = ", "), ".") else "Nenhuma janela disponível para esta localidade."
      shiny::tagList(shiny::tags$small(class = "text-muted", texto),
        listar_avisos(estado$avisos, "Avisos de cobertura da exportação"))
    })

    # 6. Indicadores pre-calculados: leitura independente dos CSVs de previsao.
    # Recarregar renova o cache; filtros so selecionam linhas, sem cor()/ajustes.
    arquivos_indicadores <- shiny::reactive({
      input$recarregar
      pasta <- file.path(previsoes_dir, "diagnosticos")
      list(correlacoes = pm_ler_indicadores(file.path(pasta, "correlacoes.csv"), "correlacoes"),
        importancia = pm_ler_indicadores(file.path(pasta, "importancia_preditiva.csv"), "importancia"))
    })
    pares_carregados <- shiny::reactive({
      input$recarregar
      pm_ler_pares(file.path(previsoes_dir, "diagnosticos", "correlacoes_pares_mensais.csv"))
    })
    localidades_indicadores <- shiny::reactive({
      carregado <- arquivos_indicadores()
      locais <- unique(c(carregado$correlacoes$dados$Localidade, carregado$importancia$dados$Localidade))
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
      unique(indicadores_recorte()$correlacoes[c("Variavel", "Defasagem", "Transformacao")])
    })
    par_dispersao <- shiny::reactive({
      chaves <- pm_chave_par(opcoes_dispersao())
      atual <- input$par_correlacao
      if (length(atual) == 1L && !is.na(atual) && atual %in% chaves) atual else head(chaves, 1L)
    })
    shiny::observe({
      opcoes <- opcoes_dispersao()
      shiny::updateSelectInput(session, "par_correlacao",
        choices = stats::setNames(pm_chave_par(opcoes), pm_rotulo_par(opcoes)),
        selected = shiny::isolate(par_dispersao()))
    })
    coeficiente_dispersao <- shiny::reactive({
      dados <- indicadores_recorte()$correlacoes
      dados[pm_chave_par(dados) %in% par_dispersao(), , drop = FALSE]
    })
    estado_dispersao <- shiny::reactive({
      carregado <- pares_carregados()
      if (length(carregado$avisos)) return(carregado)
      pm_selecionar_pares(carregado$dados, coeficiente_dispersao())
    })
    modelos_importancia <- shiny::reactive({
      pt_modelos[pt_modelos %in% indicadores_recorte()$importancia$Modelo]
    })
    modelo_indicadores <- shiny::reactive({
      modelos <- modelos_importancia()
      atual <- input$modelo_importancia
      if (length(atual) == 1L && !is.na(atual) && atual %in% modelos) atual else head(modelos, 1L)
    })
    shiny::observe({
      shiny::updateSelectInput(session, "modelo_importancia", choices = modelos_importancia(),
        selected = shiny::isolate(modelo_indicadores()))
    })
    importancia_selecionada <- shiny::reactive({
      dados <- indicadores_recorte()$importancia
      dados[dados$Modelo %in% modelo_indicadores(), , drop = FALSE]
    })
    output$status_indicadores <- shiny::renderUI({
      carregado <- arquivos_indicadores()
      partes <- indicadores_recorte()
      shiny::tagList(
        shiny::tags$p(if (!nrow(partes$correlacoes)) "Sem correlações disponíveis neste recorte." else
          paste0(nrow(partes$correlacoes), " registros de correlação neste recorte.")),
        shiny::tags$p(shiny::tags$small(
          "Pearson e Spearman são lidos do arquivo de correlações. Os valores são ",
          "compartilhados entre os algoritmos deste mesmo recorte e representação."
        )),
        listar_avisos(carregado$correlacoes$avisos, "Avisos das correlações"),
        listar_avisos(estado_dispersao()$avisos, "Avisos das dispersões")
      )
    })
    output$status_importancia <- shiny::renderUI({
      carregado <- arquivos_indicadores()$importancia
      periodo <- periodos_indicadores()
      periodo <- periodo[periodo$Chave %in% periodo_indicadores(), , drop = FALSE]
      dados <- importancia_selecionada()
      shiny::tagList(
        if (nrow(periodo)) shiny::tags$p(
          shiny::tags$strong("Localidade: "), localidade_indicadores(), ". ",
          shiny::tags$strong("Treinamento: "), format(periodo$Inicio_treino, "%d/%m/%Y"),
          " a ", format(periodo$Fim_treino, "%d/%m/%Y"), "."),
        shiny::tags$p(if (nrow(dados)) paste0("Modelo: ", modelo_indicadores(),
          ". Variáveis e períodos de teste apresentados conforme o CSV.") else
          "Sem importância preditiva disponível para este algoritmo e recorte."),
        listar_avisos(carregado$avisos, "Avisos da importância preditiva")
      )
    })
    tabela_correlacao <- function(indicador) {
      dados <- indicadores_recorte()$correlacoes
      shiny::validate(shiny::need(nrow(dados) > 0L,
        "Ainda não há correlações para esta localidade e período de treinamento."))
      tabela <- dados[c("Variavel", "Defasagem", "Transformacao", "N_pares", indicador)]
      names(tabela) <- c("Variável", "Defasagem (meses)", "Transformação", "Pares mensais", indicador)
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
      pm_grafico_scatter(estado$dados, coeficiente_dispersao(), "Pearson")
    })
    output$heatmap_pearson <- echarts4r::renderEcharts4r({
      pm_grafico_heatmap(indicadores_localidade()$correlacoes, "Pearson")
    })
    output$scatter_spearman <- echarts4r::renderEcharts4r({
      estado <- estado_dispersao()
      shiny::validate(shiny::need(!length(estado$avisos), paste(estado$avisos, collapse = " ")))
      pm_grafico_scatter(estado$dados, coeficiente_dispersao(), "Spearman")
    })
    output$heatmap_spearman <- echarts4r::renderEcharts4r({
      pm_grafico_heatmap(indicadores_localidade()$correlacoes, "Spearman")
    })
    output$tabela_importancia <- DT::renderDataTable({
      dados <- importancia_selecionada()
      shiny::validate(shiny::need(nrow(dados) > 0L,
        "Ainda não há importância preditiva para este modelo, localidade e treinamento."))
      tabela <- dados[c("Modelo", "Variavel", "Defasagem", "Transformacao", "Inicio_teste", "Fim_teste",
        "N_pares", "MAE_completo", "MAE_sem_variavel", "Importancia_pct")]
      tabela$Inicio_teste <- format(tabela$Inicio_teste, "%m/%Y")
      tabela$Fim_teste <- format(tabela$Fim_teste, "%m/%Y")
      names(tabela) <- c("Modelo", "Variável", "Defasagem (meses)", "Transformação", "Início do teste",
        "Fim do teste", "Pares mensais", "MAE completo", "MAE sem variável", "Importância (%)")
      DT::datatable(tabela, rownames = FALSE,
        options = list(pageLength = 10, scrollX = TRUE,
          columnDefs = list(list(targets = "_all", defaultContent = "N/A")))) |>
        DT::formatRound(columns = c("MAE completo", "MAE sem variável", "Importância (%)"), digits = 2)
    })

    invisible(list(arquivos = arquivos, projecoes = projecoes_comparacao,
      validacao = dados_validacao, indicadores = indicadores_recorte))
  })
}
