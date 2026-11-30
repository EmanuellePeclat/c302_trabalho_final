
# ---------------------------------------------------------------------
# Graficos:
# ---------------------------------------------------------------------
volume_acum_ate <- function(ano) {
  volume_setor |>
    filter(Year <= ano, setor %in% todos_setores) |>
    group_by(setor) |>
    summarise(t = sum(t), .groups = "drop") |>
    mutate(pct = t / sum(t))
}

# O índice começa em 100 no primeiro ano com dado de cada setor.
indice_encadeado <- function(df) {
  df |>
    filter(producao > 0) |>
    arrange(produto, Year) |>
    group_by(produto) |>
    mutate(dlog = log(producao) - log(lag(producao))) |>
    ungroup() |>
    filter(!is.na(dlog)) |>
    group_by(setor, Year) |>
    summarise(passo = median(pmax(pmin(dlog, 0.7), -0.7)), .groups = "drop") |>
    group_by(setor) |>
    group_modify(~ {
      base <- tibble(Year = min(.x$Year) - 1, passo = 0)      # ano-base = 100
      bind_rows(base, .x) |>
        complete(Year = full_seq(Year, 1), fill = list(passo = 0))
    }) |>
    arrange(setor, Year) |>
    mutate(indice = 100 * exp(cumsum(passo))) |>
    ungroup()
}

# a tabela pronta (3 setores, período inteiro)
indice_setores <- dados |>
  filter(setor %in% todos_setores, Year >= periodo_total[1], Year <= periodo_total[2]) |>
  indice_encadeado()


calcular_correlacao <- function() {
  w <- dados |>
    filter(setor %in% todos_setores, producao > 0,
           Year >= periodo_total[1], Year <= periodo_total[2]) |>
    arrange(produto, Year) |>
    group_by(produto) |>
    mutate(d = log(producao) - log(lag(producao))) |>
    ungroup() |>
    filter(!is.na(d)) |>
    select(Year, produto, d) |>
    pivot_wider(names_from = produto, values_from = d)
  x <- as.matrix(w[-1])
  m <- suppressWarnings(cor(x, use = "pairwise.complete.obs"))
  m[crossprod(!is.na(x)) < 10] <- NA                       # poucos anos em comum
  diag(m) <- NA                                            # não comparar com ele mesmo
  m
}

# para cada produto: o outro produto que mais sobe e desce junto com ele
parceiros <- calcular_correlacao() |>
  as_tibble(rownames = "produto") |>
  pivot_longer(-produto, names_to = "parceiro", values_to = "r") |>
  filter(!is.na(r)) |>
  group_by(produto) |>
  slice_max(r, n = 1, with_ties = FALSE) |>
  ungroup()


# =====================================================================
# PARTE 2 — GRÁFICOS DO DASHBOARD 1 (Visão geral)
# =====================================================================
# Cada gráfico é uma FUNÇÃO. Teste no console, ex.: grafico_rosca(1950)

# ---------------------------------------------------------------------
# VISUAL COMUM dos gráficos interativos (plotly)
# ---------------------------------------------------------------------
estilo_panorama <- function(p) {
  p |>
    layout(font = list(family = "Inter, Segoe UI, sans-serif", color = "#1F2A24", size = 12),
           paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
           separators = ",.",
           hoverlabel = list(bgcolor = "#FFFFFF", bordercolor = "#D9DDD8", align = "left",
                             font = list(color = "#1F2A24"))) |>
    config(displayModeBar = FALSE)
}

# cor com transparência, no formato que o plotly entende
transparente <- function(cor, alfa) {
  v <- grDevices::col2rgb(cor)
  unname(sprintf("rgba(%d,%d,%d,%.2f)", v[1, ], v[2, ], v[3, ], alfa))
}

# ---------------------------------------------------------------------
# STREAMGRAPH: produção de cada setor ao longo do tempo
# ---------------------------------------------------------------------
# Largura da faixa = produção do setor naquele ano (toneladas aprox.).
# As faixas ficam empilhadas ao redor de um eixo central (por isso o formato de "rio").
# modo "pct": largura = parte de cada setor no total do ano (sempre soma 100%).
grafico_stream <- function(setores_sel, anos, ano_sel, modo = "ton") {
  d <- volume_setor |>
    filter(setor %in% setores_sel, Year >= anos[1], Year <= anos[2])
  validate(need(nrow(d) > 5, "Período curto demais para o streamgraph."))

  # suaviza (média de 5 anos) e interpola em passos de 1/4 de ano, para curvas macias
  suav <- d |>
    group_by(setor) |>
    filter(n() >= 6) |>
    group_modify(~ {
      y  <- as.numeric(stats::filter(.x$t, rep(1 / 5, 5), sides = 2))
      y[is.na(y)] <- .x$t[is.na(y)]
      f  <- stats::splinefun(.x$Year, y, method = "monoH.FC")
      xs <- seq(min(.x$Year), max(.x$Year), by = 0.25)
      tibble(Year = xs, t = pmax(f(xs), 0))
    }) |>
    ungroup()
  validate(need(nrow(suav) > 0, "Poucos dados neste período."))

  # setores que não existem em certos anos ficam com largura zero
  grade <- seq(min(suav$Year), max(suav$Year), by = 0.25)
  suav <- suav |> complete(setor, Year = grade, fill = list(t = 0))

  # ordem de empilhamento: o maior setor fica no meio do rio
  ordem <- c("Transporte", "Alimentos", "Têxteis")
  ordem <- ordem[ordem %in% unique(suav$setor)]
  suav <- suav |>
    mutate(setor = factor(setor, ordem)) |>
    arrange(Year, setor) |>
    group_by(Year) |>
    mutate(total = sum(t),
           larg = if (modo == "pct") ifelse(total > 0, t / total * 100, 0) else t,
           topo = cumsum(larg),
           tot2 = sum(larg),
           ymax = if (modo == "pct") topo else topo - tot2 / 2,
           ymin = ymax - larg) |>
    ungroup()

  # o que aparece ao passar o mouse: o valor REAL de cada ano (sem suavizar)
  real <- d |>
    group_by(Year) |>
    mutate(parte = t / sum(t)) |>
    ungroup()

  p <- plot_ly(source = "pan_stream")
  for (st in ordem) {
    faixa <- suav |> filter(setor == st)
    p <- add_trace(p, type = "scatter", mode = "lines",
                   x = c(faixa$Year, rev(faixa$Year)), y = c(faixa$ymax, rev(faixa$ymin)),
                   fill = "toself", fillcolor = cores[[st]],
                   line = list(color = "#FFFFFF", width = 0.6),
                   name = st, legendgroup = st, hoverinfo = "skip")
  }
  # linhas invisíveis no meio de cada faixa: servem para o mouse e o clique
  for (st in rev(ordem)) {
    pontos <- suav |>
      filter(setor == st, Year == round(Year)) |>
      inner_join(filter(real, setor == st) |> select(Year, valor = t, parte), by = "Year") |>
      mutate(meio = (ymin + ymax) / 2,
             texto = paste0(st, ": <b>", curto(valor), " t</b> (",
                            fmt_num(parte * 100, 1), "%)"))
    p <- add_trace(p, data = pontos, type = "scatter", mode = "markers",
                   x = ~Year, y = ~meio, text = ~texto,
                   marker = list(color = cores[[st]], size = 0.1),
                   name = st, legendgroup = st, showlegend = FALSE,
                   hovertemplate = "%{text}<extra></extra>", inherit = FALSE)
  }

  p |>
    layout(
      hovermode = "x unified",
      xaxis = list(title = "", dtick = 20, tick0 = 1860, showgrid = FALSE, zeroline = FALSE,
                   hoverformat = "d"),
      yaxis = list(visible = FALSE),
      shapes = list(
        list(type = "line", x0 = ano_sel, x1 = ano_sel, y0 = 0, y1 = 1,
             yref = "paper", line = list(color = "#1F2A24", width = 1.5)),
        # de 1982 em diante várias séries de alimentos já terminaram
        list(type = "rect", x0 = 1981.5, x1 = anos[2], y0 = 0, y1 = 1, yref = "paper",
             fillcolor = "rgba(255,255,255,0.55)",
             line = list(color = "#5C6B62", width = 1, dash = "dot"))),
      annotations = list(
        list(x = ano_sel, y = 1, yref = "paper", yanchor = "bottom",
             text = paste0("<b>", ano_sel, "</b>"), showarrow = FALSE,
             font = list(color = "#FFFFFF"), bgcolor = "#1F2A24", borderpad = 3),
        list(x = anos[2], y = 0.02, yref = "paper", xanchor = "right", yanchor = "bottom",
             text = "1982–85: faltam dados", showarrow = FALSE,
             font = list(size = 11, color = "#5C6B62"), bgcolor = "rgba(255,255,255,0.9)")),
      legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.12),
      margin = list(l = 10, r = 10, t = 30, b = 10)
    ) |>
    estilo_panorama() |>
    event_register("plotly_click")
}

# ---------------------------------------------------------------------
# ROSCA: quanto cada setor já produziu (acumulado)
# ---------------------------------------------------------------------
# Anel de fora = acumulado até o ano escolhido.
# Anel de dentro (mais claro) = acumulado até 10 anos antes.
grafico_rosca <- function(ano) {
  niveis <- c("Alimentos", "Têxteis", "Transporte")
  preparar <- function(a) {
    volume_acum_ate(a) |>
      arrange(match(setor, niveis)) |>
      mutate(valor = paste0(curto(t), " t"),
             cor_txt = ifelse(setor == "Têxteis", "#1F2A24", "#FFFFFF"))
  }
  agora <- preparar(ano)
  validate(need(nrow(agora) > 0, "Ainda sem dados neste período."))
  antes <- preparar(ano - 10)

  anel <- function(p, d, ate, furo, faixa, opacidade) {
    add_trace(p, type = "pie", labels = d$setor, values = d$t, text = d$valor,
              hole = furo, domain = list(x = faixa, y = faixa), opacity = opacidade,
              sort = FALSE, direction = "clockwise",
              marker = list(colors = unname(cores[d$setor]), line = list(color = "#FFFFFF", width = 2)),
              textinfo = "percent", texttemplate = "%{percent:.0%}", textposition = "inside",
              insidetextfont = list(color = d$cor_txt),
              hovertemplate = paste0("<b>%{label}</b><br>%{text} (%{percent})<br>de 1861 a ", ate,
                                     "<extra></extra>"))
  }

  plot_ly() |>
    anel(agora, ano, 0.70, c(0, 1), 1) |>
    anel(antes, ano - 10, 0.66, c(0.17, 0.83), 0.6) |>
    layout(
      annotations = list(list(x = 0.5, y = 0.5, xref = "paper", yref = "paper", showarrow = FALSE,
                              text = paste0("<b>1861–", ano, "<br>", curto(sum(agora$t)), " t</b>"),
                              font = list(size = 15))),
      legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.08),
      margin = list(l = 10, r = 10, t = 10, b = 10)
    ) |>
    estilo_panorama()
}

# texto embaixo da rosca
legenda_rosca <- function(ano) {
  agora <- volume_acum_ate(ano); antes <- volume_acum_ate(ano - 10)
  if (nrow(agora) == 0) return("")
  cres <- agora |> left_join(select(antes, setor, t_antes = t), by = "setor") |>
    mutate(t_antes = coalesce(t_antes, 0), ganho = t - t_antes)
  paste0("Anel de fora: acumulado até ", ano, "  ·  anel de dentro: até ", ano - 10, ".  Nos últimos 10 anos: ",
         paste0(cres$setor, " +", curto(cres$ganho), " t", collapse = "   ·   "), ".")
}

# ---------------------------------------------------------------------
# LINHA DO TEMPO: desde quando cada produto é registrado?
# ---------------------------------------------------------------------
# Cada barra vai do primeiro ao último ano com dado daquele produto.
grafico_linha_tempo <- function() {
  d <- resumo_produtos |>
    mutate(nome = nome_pt(produto),
           texto = paste0("<b>", nome, "</b><br>", setor, "<br>de ", inicio, " a ", fim,
                          " (", fim - inicio + 1, " anos)")) |>
    arrange(desc(inicio))

  p <- plot_ly()
  for (st in todos_setores) {
    s <- d |> filter(setor == st)
    p <- add_trace(p, type = "bar", orientation = "h", y = s$nome, x = s$fim - s$inicio,
                   base = s$inicio, name = st, marker = list(color = cores[[st]]),
                   text = s$texto, textposition = "none",
                   hovertemplate = "%{text}<extra></extra>")
  }
  p |>
    layout(
      barmode = "overlay", bargap = 0.35,
      xaxis = list(title = "", range = c(1856, 1990), dtick = 20, tick0 = 1860, gridcolor = "#D9DDD8"),
      yaxis = list(title = "", categoryorder = "array", categoryarray = d$nome),
      legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.08),
      margin = list(l = 10, r = 10, t = 10, b = 10)
    ) |>
    estilo_panorama()
}

# ---------------------------------------------------------------------
# TABELA: quanto cada produto cresceu e com quem ele sobe e desce junto
# ---------------------------------------------------------------------
# Uma linha por produto, do que mais cresceu para o que menos cresceu.
# Dá para ordenar pela coluna, buscar e baixar em CSV.
tabela_produtos <- function() {
  t <- resumo_produtos |>
    left_join(parceiros, by = "produto") |>
    arrange(desc(crescimento)) |>
    mutate(Produto = nome_pt(produto),
           junto = ifelse(is.na(parceiro), "—", nome_pt(parceiro))) |>
    select(Produto, Setor = setor, `Primeiro ano` = inicio, `Último ano` = fim,
           `Crescimento (×)` = crescimento,
           `Sobe e desce mais junto com` = junto, `Correlação` = r)

  datatable(
    t, rownames = FALSE, extensions = "Buttons", class = "compact stripe",
    options = list(
      dom = "Blfrtip", pageLength = 10, scrollX = TRUE,
      order = list(),                      # mantém a ordem que vem do R
      buttons = list(list(extend = "csv", text = "Baixar CSV", bom = TRUE)),
      language = list(
        search = "Buscar:", lengthMenu = "Mostrar _MENU_ linhas",
        info = "_START_–_END_ de _TOTAL_", infoEmpty = "Nenhum resultado",
        infoFiltered = "(de _MAX_)", zeroRecords = "Nenhum resultado",
        paginate = list(previous = "Anterior", `next` = "Próximo")
      )
    )
  ) |>
    formatRound(c("Crescimento (×)", "Correlação"), 2, mark = ".", dec.mark = ",") |>
    formatStyle("Crescimento (×)", fontWeight = "bold",
                color = styleInterval(1, c("#992028", "#1F8A55")))
}


# =====================================================================
# PARTE 3 — GRÁFICOS DO DASHBOARD 2 (Perguntas)
# =====================================================================
# Cada gráfico é uma FUNÇÃO. Teste no console, ex.: grafico_sankey(fluxo_ano(1950))

# ---------------------------------------------------------------------
# FLUXO (Sankey): para onde foi a produção num ano
# ---------------------------------------------------------------------
# fluxo setor -> produtos em um ano: top 3 produtos de cada setor + "Outros" (toneladas aprox.)
fluxo_ano <- function(ano) {
  d <- dados |>
    filter(Year == ano, produto %in% names(fator_t)) |>
    mutate(t = producao * fator_t[produto]) |>
    group_by(setor) |>
    arrange(desc(t), .by_group = TRUE) |>
    mutate(rank = row_number(),
           grupo = ifelse(rank <= 3, produto, "Outros")) |>
    group_by(setor, grupo) |>
    summarise(t = sum(t), n = n(), .groups = "drop") |>
    mutate(outros = grupo == "Outros",
           rotulo = ifelse(outros, paste0("Outros (", n, ")"), nome_pt(grupo)))
  ordem_setor <- d |> group_by(setor) |> summarise(tt = sum(t)) |> arrange(desc(tt)) |> pull(setor)
  d |> mutate(setor = factor(setor, ordem_setor)) |>
    arrange(setor, outros, desc(t))
}

# diagrama de fluxo (Sankey): dá para passar o mouse e arrastar os blocos
grafico_sankey <- function(fl) {
  validate(need(nrow(fl) > 0, "Sem dados neste ano."))
  setores <- as.character(unique(fl$setor))
  tot_setor <- vapply(setores, function(s) sum(fl$t[fl$setor == s]), numeric(1))
  de <- as.character(fl$setor)

  # nós: primeiro os setores (esquerda), depois os produtos (direita)
  rotulos <- c(paste0(setores, " · ", curto(tot_setor), " t"),
               paste0(fl$rotulo, " · ", curto(fl$t), " t"))
  cor_nos <- unname(cores[c(setores, de)])

  plot_ly(
    type = "sankey", arrangement = "snap",
    node = list(label = rotulos, color = cor_nos, pad = 14, thickness = 14,
                line = list(width = 0), customdata = rotulos,
                hovertemplate = "%{customdata}<extra></extra>"),
    link = list(source = match(de, setores) - 1,
                target = length(setores) + seq_len(nrow(fl)) - 1,
                value = fl$t,
                color = transparente(cores[de], 0.4),
                customdata = paste0(de, " → ", fl$rotulo, "<br><b>", curto(fl$t), " t</b> (",
                                    fmt_num(fl$t / tot_setor[de] * 100, 1), "% do setor)"),
                hovertemplate = "%{customdata}<extra></extra>")
  ) |>
    layout(margin = list(l = 10, r = 10, t = 10, b = 10)) |>
    estilo_panorama()
}

# ---------------------------------------------------------------------
# TOP 3: os 3 produtos que mais produziram em cada setor num ano
# ---------------------------------------------------------------------
# top 3 produtos de cada setor num ano (ranking por volume; barra = valor / maior valor da história)
picos_tab <- dados |> group_by(produto) |> summarise(pico = max(producao), ano_pico = Year[which.max(producao)], .groups = "drop")
top_produtos <- function(ano) {
  picos <- picos_tab
  dados |>
    filter(Year == ano) |>
    filter(!(setor == "Transporte" & produto == "Ships_weight")) |>   # tonelagem não se compara com "nº de unidades"
    mutate(rank_val = ifelse(produto %in% names(fator_t), producao * fator_t[produto], producao)) |>
    group_by(setor) |>
    slice_max(rank_val, n = 3, with_ties = FALSE) |>
    ungroup() |>
    left_join(picos, by = "produto") |>
    mutate(pct = producao / pico,
           unidade = ifelse(produto %in% names(unidade_nativa), unidade_nativa[produto], "un."))
}

# ---------------------------------------------------------------------
# 1. QUE SETOR CRESCEU MAIS RÁPIDO? (índice base 100)
# ---------------------------------------------------------------------
# Linhas = índice de cada setor (todos começam em 100). Pontilhado = ano escolhido.
grafico_indice <- function(ano) {
  ic  <- indice_setores
  fim <- ic |> group_by(setor) |> slice_max(Year, n = 1, with_ties = FALSE) |> ungroup()

  p <- plot_ly(source = "pan_indice")
  for (st in todos_setores) {
    s <- ic |> filter(setor == st)
    p <- add_trace(p, data = s, type = "scatter", mode = "lines", x = ~Year, y = ~indice,
                   name = st, line = list(color = cores[[st]], width = 2.5),
                   hovertemplate = "%{y:,.0f}", inherit = FALSE)
  }
  linha <- function(...) list(type = "line", line = list(...))
  marcas <- c(50, 100, 200, 500, 1000, 2000, 5000, 10000, 20000, 50000)
  p |>
    layout(
      hovermode = "x unified",
      xaxis = list(title = "", showgrid = FALSE, hoverformat = "d", range = c(1857, 1996)),
      yaxis = list(title = "Índice (base 100, escala log)", type = "log", gridcolor = "#D9DDD8",
                   tickvals = marcas, ticktext = unname(curto(marcas))),
      shapes = list(
        c(linha(color = "#A9B5AD", dash = "dash"), list(x0 = 0, x1 = 1, xref = "paper", y0 = 100, y1 = 100)),
        c(linha(color = "#1F2A24", dash = "dot"), list(x0 = ano, x1 = ano, y0 = 0, y1 = 1, yref = "paper"))
      ),
      # "×N" no fim de cada linha (no eixo log, a posição também é em log)
      annotations = lapply(seq_len(nrow(fim)), function(i) {
        list(x = fim$Year[i], y = log10(fim$indice[i]), xanchor = "left", showarrow = FALSE,
             text = paste0("<b>×", fmt_num(fim$indice[i] / 100, 1), "</b>"),
             font = list(color = cores[[fim$setor[i]]], size = 13))
      }),
      legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.12),
      margin = list(l = 10, r = 10, t = 10, b = 10)
    ) |>
    estilo_panorama() |>
    event_register("plotly_click")
}

# frase embaixo do gráfico
texto_indice <- function() {
  r <- indice_setores |>
    group_by(setor) |>
    summarise(anos = max(Year) - min(Year), mult = last(indice) / 100, .groups = "drop") |>
    filter(anos > 0) |>
    mutate(cagr = mult^(1 / anos) - 1) |>
    arrange(desc(cagr))
  paste0("O setor que mais cresceu foi ", r$setor[1], ": ficou ", fmt_num(r$mult[1], 1),
         " vezes maior em ", r$anos[1], " anos.")
}

# =====================================================================
# PARTE 4 — HTML DO PANORAMA (as caixas div)
# =====================================================================
# Aqui só se MONTA a estrutura (div, span). O visual de cada class
# está em www/panorama.css.   Ex.: class = "bud-bar"  ->  .bud-bar { }

# ---------------------------------------------------------------------
# CARTÕES DE NÚMEROS (topo do Dashboard 1 e do Dashboard 2)
# ---------------------------------------------------------------------
# mini gráfico de linha (sparkline) em SVG para os cartões
spark_svg <- function(v, cor) {
  v <- v[!is.na(v)]
  if (length(v) < 2) return(NULL)
  w <- 120; h <- 36
  x <- seq(2, w - 2, length.out = length(v))
  r <- range(v)
  y <- if (diff(r) == 0) rep(h / 2, length(v)) else (h - 4) - (v - r[1]) / diff(r) * (h - 10)
  linha <- paste0(ifelse(seq_along(v) == 1, "M", "L"), round(x, 1), " ", round(y, 1), collapse = " ")
  area  <- paste0(linha, " L", round(tail(x, 1), 1), " ", h, " L", round(x[1], 1), " ", h, " Z")
  tag("svg", list(viewBox = paste(0, 0, w, h), width = w, height = h,
                  tag("path", list(d = area, fill = cor, `fill-opacity` = 0.16)),
                  tag("path", list(d = linha, fill = "none", stroke = cor, `stroke-width` = 2,
                                   `stroke-linejoin` = "round", `stroke-linecap` = "round")),
                  tag("circle", list(cx = round(tail(x, 1), 1), cy = round(tail(y, 1), 1), r = 3.4,
                                     fill = "#FFFFFF", stroke = cor, `stroke-width` = 2))))
}

todos_kpi <- bind_rows(
  volume_setor |> group_by(Year) |> summarise(t = sum(t), .groups = "drop") |> mutate(setor = "Total"),
  volume_setor)
montar_kpis <- function(ano, d1 = FALSE) {
  todos <- todos_kpi
  mk <- function(nome, titulo, cor, sub) {
    d <- todos |> filter(setor == nome) |> arrange(Year)
    atual <- d$t[d$Year == ano]; ant <- d$t[d$Year == ano - 1]
    hist  <- d |> filter(Year <= ano, Year > ano - 25) |> pull(t)
    chip <- NULL
    if (length(atual) && length(ant) && ant > 0) {
      v <- atual / ant - 1
      chip <- span(class = paste("chip", if (v >= 0) "chip-up" else "chip-down"),
                   paste0(if (v >= 0) "▲ " else "▼ ", fmt_num(abs(v) * 100, 1), "%"))
    }
    div(class = "kpi",
        div(class = "kpi-top", span(class = "kpi-dot", style = paste0("background:", cor)), paste0(titulo, " · ", ano)),
        div(class = "kpi-val", if (length(atual)) paste0(curto(atual), " t") else "—"),
        div(class = "kpi-row",
            tags$small(sub),
            spark_svg(hist, cor)))
  }
  np <- function(st) length(unique(dados$produto[dados$setor == st]))
  div(class = "d2-kpis",
      mk("Total",      "Volume total",  "#1F2A24",             paste(np("Alimentos") + np("Têxteis") + np("Transporte"), "produtos")),
      mk("Alimentos",  "Alimentos",     cores[["Alimentos"]],  paste(np("Alimentos"),  "produtos")),
      mk("Têxteis",    "Têxteis",       cores[["Têxteis"]],    paste(np("Têxteis"),    "produtos")),
      mk("Transporte", "Transporte",    cores[["Transporte"]], paste(np("Transporte"), "produtos")))
}

# ---------------------------------------------------------------------
# TOP 3 de cada setor (Dashboard 2). tp = tabela do top_produtos(ano)
# ---------------------------------------------------------------------
html_top3 <- function(tp) {
  if (nrow(tp) == 0) return(p(class = "por-que", "Sem dados neste ano."))
  blocos <- lapply(c("Alimentos", "Têxteis", "Transporte"), function(st) {
    d <- tp |> filter(setor == st)
    if (nrow(d) == 0) return(NULL)
    cor <- cores[[st]]
    tagList(
      div(class = "bud-sec", span(class = "kpi-dot", style = paste0("background:", cor)), st),
      lapply(seq_len(nrow(d)), function(i) {
        r <- d[i, ]
        record <- r$pct >= 0.97
        fundo <- if (record) {
          paste0("repeating-linear-gradient(135deg,", cor, ",", cor, " 6px, rgba(255,255,255,.28) 6px, rgba(255,255,255,.28) 10px)")
        } else cor
        div(class = "bud-row",
            div(class = "bud-line",
                span(class = "bud-name", nome_pt(r$produto),
                     if (record) span(class = "bud-badge", "RECORDE")),
                span(class = "bud-val",
                     paste0(curto(r$producao), " de ", curto(r$pico), " ", r$unidade))),
            div(class = "bud-bar",
                div(class = "bud-fill", style = paste0("width:", round(min(r$pct, 1) * 100), "%;background:", fundo))))
      }))
  })
  div(blocos)
}


# =====================================================================
# PARTE 5 — TELA (UI): onde cada gráfico aparece
# =====================================================================
# plotlyOutput("xxx") = espaço para o gráfico que o server manda em output$xxx

# ---------------------------------------------------------------------
# Página Panorama: o menu com os 2 dashboards + o Dashboard 1
# ---------------------------------------------------------------------
ui_panorama <- function() {
  pagina("home", "Panorama", "Indústria italiana, 1861–1985",
         navset_tab(                          # menu padrão (visual em www/geral.css)
           nav_panel("Dashboard 1 · Visão geral",
                          uiOutput("d1_kpis"),
                          layout_columns(
                            col_widths = c(8, 4),
                            card(card_header("A produção cresceu muito e caiu na 2ª Guerra"),
                                 radioButtons("stream_modo", NULL, inline = TRUE, selected = "ton",
                                              choices = c("Toneladas" = "ton", "Participação de cada setor (%)" = "pct")),
                                 plotlyOutput("stream_home", height = "400px"),
                                 sliderInput("ano_home", NULL, min = 1871, max = 1985, value = 1950,
                                             step = 1, sep = "", width = "100%",
                                             animate = animationOptions(interval = 1500))),
                            card(card_header("No acumulado, os alimentos passaram à frente"),
                                 plotlyOutput("pizza_home", height = "400px"),
                                 textOutput("leg_pizza"))
                          ),
                          card(card_header("Os registros de cada produto começam em épocas diferentes"),
                               plotlyOutput("grafico_linha_tempo", height = "520px")),
                          card(fill = FALSE,
                               card_header("Tabela dos produtos"),
                               p(class = "por-que", "Crescimento = último ano ÷ primeiro ano. Correlação perto de 1: os dois produtos sobem e descem juntos; perto de 0: pouca relação."),
                               DTOutput("tab_produtos", fill = FALSE))
           ),
           nav_panel("Dashboard 2 · Perguntas", ui_dash2())   # <- logo abaixo
         )
  )
}

# ---------------------------------------------------------------------
# Dashboard 2 (aparece quando clica no botão Dashboard 2)
# ---------------------------------------------------------------------
ui_dash2 <- function() {
  por_que <- function(...) p(class = "por-que", ...)
  div(class = "d2",
      # ---- topo: título + linha do tempo (slider com play) ----
      div(class = "d2-top",
          div(h3("Fluxo da produção"),
              p("Indústria italiana · por setor e produto · arraste o ano")),
          div(class = "d2-slider",
              sliderInput("ano_d2", NULL, min = 1862, max = 1985, value = 1950, step = 1,
                          sep = "", width = "100%", animate = animationOptions(interval = 1500)))),
      # ---- cartões: total + 3 setores ----
      uiOutput("d2_kpis"),
      # ---- fluxo (Sankey) + top 3 de cada setor ----
      layout_columns(
        col_widths = c(8, 4),
        card(card_header("Para onde foi a produção"),
             por_que("De onde veio a produção no ano escolhido. Cada setor se divide nos seus produtos principais; quanto mais larga a faixa, mais foi produzido. Passe o mouse para ver os valores; dá para arrastar os blocos."),
             plotlyOutput("d2_sankey", height = "430px")),
        card(card_header("Top 3 de cada setor"),
             por_que("Os 3 produtos que mais produziram em cada setor. A barra mostra quanto falta para o recorde do próprio produto."),
             uiOutput("d2_top"))
      ),
      # ---- perguntas ----
      card(card_header("1. Que setor cresceu mais rápido?"),
           por_que("Todos os setores começam em 100, para poder comparar. Quanto mais alta a linha, mais o setor cresceu. A linha pontilhada é o ano escolhido. Passe o mouse para ver os valores e clique para mudar o ano."),
           plotlyOutput("d2_crescimento", height = "380px"),
           textOutput("d2_crescimento_txt"))
  )
}


# =====================================================================
# PARTE 6 — SERVER: liga a tela aos gráficos
# =====================================================================
# Só CHAMA as funções das PARTES 2, 3 e 4. Cada output = 1 gráfico.
# bindCache(...) = guarda o gráfico pronto; se o ano repetir, não desenha de novo.
server_panorama <- function(input, output, session) {

  # ---- clicar num gráfico muda o ano do slider ----
  ano_no_clique <- function(origem, slider, minimo) {
    observeEvent(suppressWarnings(event_data("plotly_click", source = origem)), {
      clique <- event_data("plotly_click", source = origem)
      ano <- round(as.numeric(clique$x[1]))
      updateSliderInput(session, slider, value = min(max(ano, minimo), periodo_total[2]))
    })
  }
  ano_no_clique("pan_stream", "ano_home", 1871)
  ano_no_clique("pan_indice", "ano_d2",   1862)

  # ---- Dashboard 1 (usa o slider input$ano_home) ----
  output$d1_kpis             <- renderUI(montar_kpis(input$ano_home))

  output$stream_home         <- renderPlotly(
    grafico_stream(todos_setores, periodo_total, input$ano_home, input$stream_modo))

  output$pizza_home          <- renderPlotly(grafico_rosca(input$ano_home)) |> bindCache(input$ano_home)
  output$leg_pizza           <- renderText(legenda_rosca(input$ano_home))

  output$grafico_linha_tempo <- renderPlotly(grafico_linha_tempo()) |> bindCache("v1")
  # server = FALSE: o botão "Baixar CSV" leva todas as linhas
  output$tab_produtos        <- renderDT(tabela_produtos(), server = FALSE)

  # ---- Dashboard 2 (usa o slider input$ano_d2) ----
  output$d2_kpis             <- renderUI(montar_kpis(input$ano_d2))

  output$d2_sankey           <- renderPlotly(grafico_sankey(fluxo_ano(input$ano_d2))) |> bindCache(input$ano_d2)
  output$d2_top              <- renderUI(html_top3(top_produtos(input$ano_d2)))

  output$d2_crescimento      <- renderPlotly(grafico_indice(input$ano_d2))
  output$d2_crescimento_txt  <- renderText(texto_indice())
  # desenha o gráfico mesmo com a aba fechada, para o clique já estar registrado
  outputOptions(output, "d2_crescimento", suspendWhenHidden = FALSE)

}
