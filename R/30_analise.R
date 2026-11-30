# =====================================================================
# PÁGINA ANÁLISE
# =====================================================================

# =====================================================================

# ---- DADOS ----
ler_guerra_analise <- function(arquivo) {
  read_csv(file.path("analise", "dados", arquivo), show_col_types = FALSE) |>
    pivot_longer(-Year, names_to = "produto", values_to = "producao") |>
    mutate(
      setor = case_when(
        produto %in% names(food_beverages) ~ "Alimentos",
        produto %in% names(textiles)       ~ "Têxteis",
        TRUE                               ~ "Transporte"
      ),
      nome = case_when(
        produto == "Total_yarn"     ~ "Fios (total)",
        produto == "Total_textiles" ~ "Tecidos (total)",
        TRUE                        ~ nome_pt(produto)
      )
    )
}

guerras_analise <- list(
  g1 = list(titulo = "1ª Guerra Mundial (1914–1919)",
            arquivo = "guerra_1914_1919.csv", italia = c(1915, 1918)),
  g2 = list(titulo = "2ª Guerra Mundial (1938–1948)",
            arquivo = "guerra_1938_1948.csv", italia = c(1940, 1945))
)
for (g in names(guerras_analise)) {
  guerras_analise[[g]]$dados <- ler_guerra_analise(guerras_analise[[g]]$arquivo)
}

# índice: primeiro ano com dado de cada produto = 100
indexar_analise <- function(d) {
  d |>
    filter(!is.na(producao)) |>
    arrange(Year) |>
    group_by(setor, nome) |>
    filter(n() >= 2, first(producao) > 0) |>
    mutate(indice = producao / first(producao) * 100) |>
    ungroup()
}

limpar_analise <- function(p) config(p, displayModeBar = FALSE)


# ---- 1ª GUERRA: mapa de calor, teia de aranha e halteres ----

# mapa de calor: produto x ano
g1_calor_analise <- function() {
  d <- indexar_analise(guerras_analise$g1$dados)
  ordem <- d |> group_by(nome) |> slice_max(Year, n = 1) |> arrange(indice) |> pull(nome)
  anos <- sort(unique(d$Year))
  m <- d |> select(nome, Year, indice) |>
    pivot_wider(names_from = Year, values_from = indice) |>
    slice(match(ordem, nome))
  z <- as.matrix(m[as.character(anos)])
  plot_ly(x = as.character(anos), y = ordem, z = z, type = "heatmap",
          zmin = 0, zmax = 200, xgap = 3, ygap = 3,
          colorscale = list(c(0, "#992028"), c(0.25, "#DDA29C"), c(0.5, "#F4F5F0"),
                            c(0.75, "#8FC3A4"), c(1, "#14603B")),
          colorbar = list(title = "Índice"),
          hovertemplate = "<b>%{y}</b><br>%{x}: %{z:.0f}<extra></extra>") |>
    layout(xaxis = list(title = ""), yaxis = list(title = "")) |>
    limpar_analise()
}

# radar: durante x depois da guerra
g1_radar_analise <- function() {
  itens <- c("Açúcar", "Cerveja", "Glicose", "Seda crua", "Fios (total)",
             "Tonelagem dos navios")
  d <- indexar_analise(guerras_analise$g1$dados) |> filter(nome %in% itens)
  p <- plot_ly(type = "scatterpolar", mode = "lines+markers", fill = "toself")
  series <- list(list(1914, "1914", "#9AA9A0", "rgba(154,169,160,0.10)"),
                 list(1917, "1917", "#992028", "rgba(153,32,40,0.22)"),
                 list(1919, "1919", "#1F8A55", "rgba(31,138,85,0.20)"))
  for (s in series) {
    v <- d |> filter(Year == s[[1]])
    v <- v[match(itens, v$nome), ]
    p <- add_trace(p, r = c(v$indice, v$indice[1]), theta = c(itens, itens[1]),
                   name = s[[2]], line = list(color = s[[3]]),
                   marker = list(color = s[[3]]), fillcolor = s[[4]],
                   hovertemplate = "%{theta}: %{r:.0f}")
  }
  p |>
    layout(polar = list(radialaxis = list(rangemode = "tozero")),
           legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.12),
           margin = list(l = 70, r = 70)) |>
    limpar_analise()
}

# halteres: do pior ao melhor ano, com o ano final
g1_halteres_analise <- function() {
  d <- indexar_analise(guerras_analise$g1$dados) |>
    group_by(nome) |>
    summarise(pior = min(indice), melhor = max(indice), fim = last(indice),
              .groups = "drop") |>
    arrange(fim) |>
    mutate(nome = factor(nome, levels = nome))
  plot_ly(d, y = ~nome) |>
    add_segments(x = ~pior, xend = ~melhor, yend = ~nome, showlegend = FALSE,
                 line = list(color = "#D9DDD8", width = 6), hoverinfo = "none") |>
    add_markers(x = ~pior, name = "Pior ano", marker = list(color = "#992028", size = 11),
                hovertemplate = "%{y}: %{x:.0f}") |>
    add_markers(x = ~melhor, name = "Melhor ano", marker = list(color = "#1F8A55", size = 11),
                hovertemplate = "%{y}: %{x:.0f}") |>
    add_markers(x = ~fim, name = "1919",
                marker = list(color = "#D99A1C", size = 12, symbol = "diamond",
                              line = list(color = "#1F2A24", width = 1)),
                hovertemplate = "%{y}: %{x:.0f}") |>
    layout(xaxis = list(title = "Índice (escala logarítmica)", type = "log",
                        tickvals = c(5, 10, 25, 50, 100, 200, 500, 1000)),
           yaxis = list(title = ""),
           legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.14)) |>
    limpar_analise()
}



# ---- 2ª GUERRA: colunas e área ----

legenda_analise <- list(orientation = "h", x = 0.5, xanchor = "center", y = -0.15)

# antes, durante e depois (1938 = 100)
g2_colunas_analise <- function() {
  itens <- c("Açúcar", "Cerveja", "Fios (total)", "Tonelagem dos navios",
             "Automóveis de passeio")
  d <- guerras_analise$g2$dados |>
    filter(nome %in% itens) |>
    group_by(nome) |>
    mutate(indice = producao / producao[Year == 1938] * 100) |>
    ungroup() |>
    filter(Year %in% c(1938, 1944, 1948)) |>
    mutate(ano = as.character(Year))
  plot_ly(d, x = ~nome, y = ~indice, color = ~ano,
          colors = c("#9AA9A0", "#992028", "#1F8A55"), type = "bar",
          hovertemplate = "%{x}: %{y:.0f}") |>
    layout(barmode = "group",
           xaxis = list(title = "", categoryorder = "array", categoryarray = itens),
           yaxis = list(title = "1938 = 100"), legend = legenda_analise) |>
    config(displayModeBar = FALSE)
}

# produção de fios por tipo
g2_area_analise <- function() {
  d <- guerras_analise$g2$dados |>
    filter(produto %in% c("Cotton_yarn", "Flock_yarn", "Other_yarn"))
  plot_ly(d, x = ~Year, y = ~producao, color = ~nome,
          colors = c("#1F8A55", "#D99A1C", "#992028"),
          type = "scatter", mode = "lines", stackgroup = "fios",
          hovertemplate = "%{x}: %{y:,.0f} t") |>
    layout(xaxis = list(title = "", dtick = 1), yaxis = list(title = "Toneladas"),
           separators = ",.", legend = legenda_analise) |>
    config(displayModeBar = FALSE)
}


# ---- TABELAS INTERATIVAS ----
# ordenar pelo título da coluna, buscar (produto ou setor) e baixar em CSV
tabela_guerra_analise <- function(d, anos) {
  ini <- as.character(anos[1])
  fim <- as.character(anos[length(anos)])
  t <- d |>
    filter(Year %in% anos) |>
    select(setor, nome, Year, producao) |>
    pivot_wider(names_from = Year, values_from = producao) |>
    filter(!is.na(.data[[ini]]), .data[[ini]] > 0, !is.na(.data[[fim]])) |>
    mutate(var = round((.data[[fim]] / .data[[ini]] - 1) * 100, 1)) |>
    arrange(setor, desc(var)) |>
    select(Setor = setor, Produto = nome, all_of(as.character(anos)), `Variação (%)` = var)
  
  datatable(
    t, rownames = FALSE, extensions = "Buttons",
    options = list(
      dom = "Blfrtip", pageLength = 10, scrollX = TRUE,
      buttons = list(list(extend = "csv", text = "Baixar CSV", bom = TRUE)),
      language = list(
        search = "Buscar:", lengthMenu = "Mostrar _MENU_ linhas",
        info = "_START_–_END_ de _TOTAL_", infoEmpty = "Nenhum resultado",
        infoFiltered = "(de _MAX_)", zeroRecords = "Nenhum resultado",
        paginate = list(previous = "Anterior", `next` = "Próximo")
      )
    )
  ) |>
    formatRound(as.character(anos), 0, mark = ".", dec.mark = ",") |>
    formatRound("Variação (%)", 1, mark = ".", dec.mark = ",") |>
    formatStyle("Variação (%)", fontWeight = "bold",
                color = styleInterval(0, c("#992028", "#1F8A55")))
}


# ---- TELA ----
cartao_analise <- function(titulo, id, altura = "420px") {
  card(fill = FALSE, card_header(titulo), plotlyOutput(id, height = altura))
}

cartao_tabela_analise <- function(titulo, id) {
  card(fill = FALSE, card_header(titulo), DTOutput(id, fill = FALSE))
}

ui_analise <- function() {
  pagina("analise", "Análise", "A indústria italiana nas duas guerras mundiais",
         navset_tab(
           nav_panel(guerras_analise$g1$titulo,
                     cartao_analise("Navios lançados desabaram; a tonelagem terminou em alta (1914 = 100)", "g1_calor", "480px"),
                     cartao_analise("Em 1917 tudo estava abaixo de 1914; em 1919 vários reagiram", "g1_radar", "480px"),
                     cartao_analise("Navios lançados foram os que mais caíram", "g1_halteres", "480px"),
                     cartao_tabela_analise("Produção em 1914 e 1919", "g1_tabela")
           ),
           nav_panel(guerras_analise$g2$titulo,
                     cartao_analise("Em 1944 tudo desabou; em 1948 quase tudo tinha voltado", "g2_colunas"),
                     cartao_analise("O fio de algodão quase sumiu na guerra e voltou depois", "g2_area"),
                     cartao_tabela_analise("Produção em 1938, 1944 e 1948", "g2_tabela")
           )
         )
  )
}

# ---- SERVER ----
server_analise <- function(input, output, session) {
  output$g1_calor    <- renderPlotly(g1_calor_analise())
  output$g1_radar    <- renderPlotly(g1_radar_analise())
  output$g1_halteres <- renderPlotly(g1_halteres_analise())
  output$g2_colunas  <- renderPlotly(g2_colunas_analise())
  output$g2_area     <- renderPlotly(g2_area_analise())
  
  # server = FALSE: o botão "Baixar CSV" leva todas as linhas
  output$g1_tabela <- renderDT(
    tabela_guerra_analise(guerras_analise$g1$dados, c(1914, 1919)), server = FALSE)
  output$g2_tabela <- renderDT(
    tabela_guerra_analise(guerras_analise$g2$dados, c(1938, 1944, 1948)), server = FALSE)
}
