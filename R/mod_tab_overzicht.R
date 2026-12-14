library(here)

source(here("R", "components", "mod_trend.R"))   # .maand_nl()
source(here("R", "components", "mod_kpi.R"))     # kpi_tile(), korten()

# Minimaal aantal meldingen in de vorige maand om een procentuele verandering
# mee te laten tellen (voorkomt "+200%" bij 1 -> 3 meldingen).
.OVERZICHT_MIN_BASIS <- 5

# Doelgroepen zonder (gekoppelde) data: komen terug zodra hun tab data heeft.
.OVERZICHT_NOG_GEEN_DATA <- c("Ziekenhuizen", "Huisartsen", "Verpleeghuizen")

# =========================
# UI — zelfde raster als de andere tabbladen:
#   rij 1: trend (7) + KPI's (5)    rij 2: tabel (7) + kaart/lijst (5)
# =========================
mod_tab_overzicht_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    fluidRow(
      class = "amr-row1",
      box(
        width = 7,
        class = "amr-trend-box",
        title = textOutput(ns("trend_titel"), inline = TRUE),
        textOutput(ns("trend_subtitel"), inline = FALSE) |>
          tagAppendAttributes(class = "amr-subtitle"),
        uiOutput(ns("pathogeen_kiezer")),
        tags$div(
          class = "trend-inner",
          tags$div(class = "trend-plot-area",
                   plotlyOutput(ns("trend_plot"), width = "100%", height = "100%"))
        )
      ),
      box(
        width = 5,
        class = "amr-kpi-box",
        tags$div(class = "amr-kpi-heading", textOutput(ns("kpi_titel"), inline = TRUE)),
        uiOutput(ns("kpi_grid"))
      )
    ),
    fluidRow(
      class = "amr-row2",
      box(
        width = 7,
        class = "amr-ranking-box",
        title = "Grootste stijgers en dalers",
        textOutput(ns("rank_subtitel"), inline = FALSE) |>
          tagAppendAttributes(class = "amr-subtitle"),
        uiOutput(ns("ranking"))
      ),
      box(
        width = 5,
        class = "amr-signaal-box",
        title = "Signalen",
        textOutput(ns("signaal_subtitel"), inline = FALSE) |>
          tagAppendAttributes(class = "amr-subtitle"),
        uiOutput(ns("signalen"))
      )
    )
  )
}

# =========================
# SERVER
# =========================
mod_tab_overzicht_server <- function(id, data, cfg,
                                     weergave   = reactive({ "absoluut" }),
                                     dataset    = reactive({ "brmo" }),
                                     pathogenen = reactive({ c("esbl","mrsa","vre","cpe") }),
                                     regios     = NULL,
                                     gebied     = reactive({ "Noord-Nederland" })) {
  moduleServer(id, function(input, output, session) {
    
    if (is.null(regios)) regios <- reactive({ cfg$geo$noord_nuts3 })
    
    BRMO_COLS   <- c("esbl","mrsa","vre","cpe","mrpa","facre","cre","fara","cpa","ca")
    BRMO_LABELS <- c(esbl="ESBL", mrsa="MRSA", vre="VRE", cpe="CPE",
                     mrpa="MRPA", facre="FACRE", cre="CRE",
                     fara="FARA", cpa="CPA", ca="CA")
    
    pad_label <- function(col) {
      if (col %in% names(BRMO_LABELS)) unname(BRMO_LABELS[col]) else korten(col)
    }
    
    kol_alle <- reactive({
      if (dataset() == "respiratoir") cfg$respiratoir$alle_virussen else BRMO_COLS
    })
    
    # ------------------------------------------------------------------
    # Bronnen met echte data. BRMO: GGD (regio-data) en Laboratoria (Certe)
    # hebben elk hun eigen bron. Respiratoir komt voor beide uit hetzelfde
    # Certe-bestand, dus daar tonen we één reeks i.p.v. twee identieke.
    # ------------------------------------------------------------------
    bronnen <- reactive({
      if (dataset() == "respiratoir") {
        list(list(id = "resp", label = "Respiratoir (Certe)", kort = "RESP",
                  kleur = "#2F6FA3", df = data$respiratoir,
                  prov = cfg$geo$noord_provincies))
      } else {
        list(
          list(id = "ggd", label = "GGD-regio", kort = "GGD",
               kleur = "#2F6FA3", df = data$regio, prov = NULL),
          list(id = "lab", label = "Laboratoria", kort = "LAB",
               kleur = "#2EAD65", df = data$certe,
               prov = cfg$geo$noord_provincies)
        )
      }
    })
    
    inwoners <- reactive({
      n <- tryCatch(
        sum(sf::st_drop_geometry(data$shape) |>
              dplyr::filter(nuts3 %in% regios()) |>
              dplyr::pull(inwoners), na.rm = TRUE),
        error = function(e) NA_real_)
      if (is.na(n) || n <= 0) NA_real_ else n
    })
    
    schaal <- function(x) {
      if (weergave() == "per100k" && !is.na(inwoners()))
        round(x / inwoners() * 100000, 1) else x
    }
    
    # Maandtotalen per bron over de geselecteerde regio's (alle kolommen)
    reeksen <- reactive({
      req(length(regios()) > 0)
      kol <- kol_alle()
      out <- lapply(bronnen(), function(b) {
        df <- b$df()
        if (is.null(df)) return(NULL)
        k <- intersect(kol, names(df))
        if (length(k) == 0L) return(NULL)
        if (!is.null(b$prov) && "provincie" %in% names(df))
          df <- dplyr::filter(df, provincie %in% b$prov)
        tot <- df |>
          dplyr::filter(nuts3 %in% regios()) |>
          dplyr::mutate(datum = as.Date(paste(as.integer(jaar), as.integer(maand),
                                              "01", sep = "-")),
                        dplyr::across(dplyr::all_of(k), as.numeric)) |>
          dplyr::group_by(datum) |>
          dplyr::summarise(dplyr::across(dplyr::all_of(k), ~ sum(.x, na.rm = TRUE)),
                           .groups = "drop") |>
          dplyr::arrange(datum)
        if (nrow(tot) == 0L) return(NULL)
        b$tot <- tot
        b
      })
      Filter(Negate(is.null), out)
    })
    
    laatste_datum <- reactive({
      d <- unlist(lapply(reeksen(), function(b) max(b$tot$datum)))
      if (length(d) == 0L) NULL else as.Date(max(d), origin = "1970-01-01")
    })
    
    # ------------------------------------------------------------------
    # Verandering laatste maand t.o.v. de maand ervoor, per bron en pathogeen
    # ------------------------------------------------------------------
    wijzigingen <- reactive({
      rijen <- list()
      for (b in reeksen()) {
        t     <- b$tot
        dmax  <- max(t$datum)
        dprev <- seq(dmax, by = "-1 month", length.out = 2)[2]
        nu    <- t[t$datum == dmax, , drop = FALSE]
        voor  <- t[t$datum == dprev, , drop = FALSE]
        if (nrow(voor) == 0L) next
        for (col in setdiff(names(t), "datum")) {
          a <- nu[[col]]; o <- voor[[col]]
          rijen[[length(rijen) + 1L]] <- data.frame(
            bron = b$kort, kleur = b$kleur, col = col, pad = pad_label(col),
            nu = a, voor = o,
            pct = if (!is.na(o) && o >= .OVERZICHT_MIN_BASIS)
              round((a - o) / o * 100, 1) else NA_real_,
            stringsAsFactors = FALSE)
        }
      }
      if (length(rijen) == 0L) return(NULL)
      do.call(rbind, rijen)
    })
    
    # ------------------------------------------------------------------
    # Pathogeen-kiezer: de pathogenen die in de zijbalk zijn aangevinkt
    # ------------------------------------------------------------------
    opties <- reactive({
      intersect(pathogenen(), kol_alle())
    })
    
    gekozen <- reactive({
      o <- opties()
      if (length(o) == 0L) return(NULL)
      s <- input$pathogeen
      if (!is.null(s) && s %in% o) s else o[1]
    })
    
    output$pathogeen_kiezer <- renderUI({
      o <- opties(); huidig <- gekozen()
      if (length(o) == 0L) return(NULL)
      tags$div(
        class = "amr-pathogeen-kiezer",
        lapply(o, function(col) {
          tags$a(
            href = "#",
            class = paste("amr-pathogeen-btn", if (identical(col, huidig)) "active"),
            onclick = sprintf(
              "Shiny.setInputValue('%s', '%s', {priority:'event'}); return false;",
              session$ns("pathogeen"), col),
            pad_label(col))
        })
      )
    })
    
    # ------------------------------------------------------------------
    # Rij 1 links: trendvergelijking
    # ------------------------------------------------------------------
    output$trend_titel <- renderText({
      if (dataset() == "respiratoir") "Trend respiratoire virussen per bron"
      else "Trendvergelijking per doelgroep"
    })
    
    output$trend_subtitel <- renderText({
      eenheid <- if (weergave() == "per100k") "per 100.000 inwoners" else "meldingen per maand"
      p <- gekozen()
      basis <- paste0(if (!is.null(p)) pad_label(p) else "Geen selectie",
                      ", ", gebied(), " (", eenheid, ")")
      rs <- tryCatch(reeksen(), error = function(e) list())
      eind <- vapply(rs, function(b) format(max(b$tot$datum)), character(1))
      if (length(unique(eind)) > 1L) {
        per_bron <- paste0(vapply(rs, function(b) b$label, character(1)), ": ",
                           vapply(rs, function(b) .maand_nl(max(b$tot$datum), TRUE), character(1)),
                           collapse = ", ")
        paste0(basis, " \u2014 uitgelijnd op laatste maand per bron (", per_bron, ")")
      } else basis
    })
    
    output$trend_plot <- renderPlotly({
      p <- gekozen()
      validate(need(!is.null(p), "Geen pathogeen geselecteerd"))
      validate(need(length(regios()) > 0, "Geen regio geselecteerd"))
      
      # Eén grafiek, één lijn per doelgroep. Eindigen de bronnen in dezelfde
      # maand, dan is de x-as de kalender. Anders leggen we de reeksen op
      # elkaar door ze uit te lijnen op hun laatste maand (zie subtitel).
      rs <- reeksen()
      uitgelijnd <- length(unique(vapply(rs, function(b) format(max(b$tot$datum)),
                                         character(1)))) > 1L
      plt <- plotly::plot_ly()
      heeft <- FALSE
      for (b in rs) {
        t <- b$tot
        if (!p %in% names(t)) next
        cutoff <- seq(max(t$datum), by = "-23 months", length.out = 2)[2]
        t <- t[t$datum >= cutoff, , drop = FALSE]
        y <- schaal(t[[p]])
        if (uitgelijnd) {
          # maanden voor de laatste maand van deze bron (-23 ... 0)
          mnd <- function(d) as.integer(format(d, "%Y")) * 12L + as.integer(format(d, "%m"))
          x <- mnd(t$datum) - mnd(max(t$datum))
          plt <- plotly::add_trace(
            plt, x = x, y = y, text = .maand_nl(t$datum, afkorting = TRUE),
            type = "scatter", mode = "lines", name = b$label,
            line = list(color = b$kleur, width = 2.5),
            hovertemplate = paste0(b$label, " (%{text}): %{y}<extra></extra>"))
        } else {
          plt <- plotly::add_trace(
            plt, x = t$datum, y = y,
            type = "scatter", mode = "lines", name = b$label,
            line = list(color = b$kleur, width = 2.5),
            hovertemplate = paste0(b$label, ": %{y}<extra></extra>"))
        }
        heeft <- TRUE
      }
      validate(need(heeft, "Geen data"))
      
      xas <- list(title = "", showgrid = FALSE,
                  tickfont = list(family = "Inter", size = 11, color = "#6B7C93"))
      if (uitgelijnd)
        xas <- c(xas, list(tickvals = c(-23, -18, -12, -6, 0),
                           ticktext = c("-23 mnd", "-18", "-12", "-6", "laatste mnd")))
      
      plt |>
        plotly::layout(
          xaxis = xas,
          yaxis = list(title = "", gridcolor = "#E9EEF5", zeroline = FALSE,
                       tickfont = list(family = "Inter", size = 11, color = "#6B7C93")),
          legend = list(orientation = "h", x = 0, y = -0.18,
                        font = list(family = "Inter", size = 11),
                        bgcolor = "rgba(0,0,0,0)"),
          hovermode = "x unified",
          margin = list(t = 5, r = 10, b = 30, l = 35),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
          font = list(family = "Inter")) |>
        plotly::config(displayModeBar = FALSE)
    })
    
    # ------------------------------------------------------------------
    # Rij 1 rechts: één KPI-tegel per doelgroep (hoogste pathogeen)
    # ------------------------------------------------------------------
    output$kpi_titel <- renderText({
      d <- laatste_datum()
      if (is.null(d)) "Hoogste pathogeen per doelgroep"
      else paste0("Hoogste pathogeen per doelgroep (", .maand_nl(d), ")")
    })
    
    output$kpi_grid <- renderUI({
      if (length(regios()) == 0L)
        return(tags$div(class = "amr-kpi-grid",
                        tags$div(class = "amr-kpi-leeg", "Geen selectie")))
      
      tiles <- lapply(reeksen(), function(b) {
        t <- b$tot
        if (nrow(t) < 2L) return(NULL)
        kol   <- setdiff(names(t), "datum")
        dmax  <- max(t$datum)
        laatst <- as.numeric(t[t$datum == dmax, kol, drop = FALSE])
        names(laatst) <- kol
        top   <- names(which.max(laatst))
        vals  <- t[[top]]
        latest <- tail(vals, 1)
        prev   <- tail(vals, 2)[1]
        change <- if (!is.na(prev) && prev > 0)
          round((latest - prev) / prev * 100, 1) else NA
        dir    <- if (!is.na(change) && change >= 0) "up" else "down"
        accent <- if (!is.na(change) && change >= 0) "red" else "green"
        titel  <- tagList(
          tags$span(class = "kpi-dot", style = paste0("background:", b$kleur)),
          paste0(b$label, " · ", pad_label(top)))
        kpi_tile(titel, round(schaal(latest), 1),
                 if (is.na(change)) "–" else paste0(abs(change), "%"),
                 dir = dir, accent = accent, spark_vals = schaal(tail(vals, 12)))
      })
      
      leeg <- NULL
      if (dataset() != "respiratoir") {
        leeg <- tags$div(
          class = "amr-kpi leeg",
          tags$div(class = "kpi-title",
                   paste(.OVERZICHT_NOG_GEEN_DATA, collapse = " · ")),
          tags$div(class = "kpi-leeg-tekst", "Nog geen data gekoppeld"))
      }
      
      tags$div(class = "amr-kpi-grid", !!!c(Filter(Negate(is.null), tiles), list(leeg)))
    })
    
    # ------------------------------------------------------------------
    # Rij 2 links: stijgers en dalers
    # ------------------------------------------------------------------
    output$rank_subtitel <- renderText({
      d <- laatste_datum()
      paste0("Verandering laatste maand", if (!is.null(d)) paste0(" (", .maand_nl(d), ")"),
             " t.o.v. de maand ervoor; vanaf ", .OVERZICHT_MIN_BASIS, " meldingen")
    })
    
    rank_rij <- function(i, r) {
      pijl <- if (r$pct >= 0) "▲" else "▼"
      tags$div(
        class = "amr-ranking-item",
        tags$span(class = "rank", i),
        tags$span(class = "naam", r$pad),
        tags$span(class = "doelgroep-badge",
                  style = paste0("background:", r$kleur), r$bron),
        tags$span(class = paste("pct", if (r$pct >= 0) "up" else "down"),
                  paste0(pijl, " ", abs(r$pct), "%")))
    }
    
    rank_lijst <- function(df, kop) {
      tags$div(
        tags$div(class = "amr-ranking-kop", kop),
        if (nrow(df) == 0L) tags$div(class = "amr-ranking-leeg", "Geen") else
          lapply(seq_len(nrow(df)), function(i) rank_rij(i, df[i, ])))
    }
    
    output$ranking <- renderUI({
      w <- wijzigingen()
      if (is.null(w) || length(regios()) == 0L)
        return(tags$div(class = "amr-ranking-leeg", "Geen data voor selectie"))
      w <- w[!is.na(w$pct), , drop = FALSE]
      op   <- head(w[w$pct > 0, , drop = FALSE][order(-w$pct[w$pct > 0]), , drop = FALSE], 5)
      neer <- head(w[w$pct < 0, , drop = FALSE][order(w$pct[w$pct < 0]), , drop = FALSE], 5)
      tags$div(class = "amr-ranking-grid",
               rank_lijst(op,   "▲ Stijgers"),
               rank_lijst(neer, "▼ Dalers"))
    })
    
    # ------------------------------------------------------------------
    # Rij 2 rechts: signalen (incl. welke doelgroepen van elkaar afwijken)
    # ------------------------------------------------------------------
    output$signaal_subtitel <- renderText({
      paste0("Opvallend in ", gebied())
    })
    
    chip <- function(klasse, pijl, tekst) {
      tags$div(class = paste("amr-signaal-chip", klasse),
               tags$span(class = "pijl", pijl), tekst)
    }
    fmt_pct <- function(x) paste0(if (x >= 0) "+" else "−", abs(x), "%")
    
    output$signalen <- renderUI({
      w <- wijzigingen()
      if (is.null(w) || length(regios()) == 0L)
        return(tags$div(class = "amr-ranking-leeg", "Geen data voor selectie"))
      w <- w[!is.na(w$pct), , drop = FALSE]
      chips <- list()
      
      op <- head(w[w$pct >= 10, , drop = FALSE][order(-w$pct[w$pct >= 10]), , drop = FALSE], 3)
      for (i in seq_len(nrow(op)))
        chips[[length(chips) + 1L]] <- chip(
          if (op$pct[i] >= 25) "rood" else "oranje", "▲",
          paste0(op$pad[i], " stijgt bij ", op$bron[i], " (", fmt_pct(op$pct[i]), ")"))
      
      neer <- head(w[w$pct <= -10, , drop = FALSE][order(w$pct[w$pct <= -10]), , drop = FALSE], 1)
      for (i in seq_len(nrow(neer)))
        chips[[length(chips) + 1L]] <- chip(
          "groen", "▼",
          paste0(neer$pad[i], " daalt bij ", neer$bron[i], " (", fmt_pct(neer$pct[i]), ")"))
      
      # Afwijking tussen doelgroepen: zelfde pathogeen, ver uiteenlopende trend
      if (length(unique(w$bron)) >= 2L) {
        per_pad <- split(w, w$pad)
        verschil <- vapply(per_pad, function(d) {
          if (length(unique(d$bron)) < 2L) 0 else diff(range(d$pct))
        }, numeric(1))
        if (length(verschil) > 0L && max(verschil) >= 15) {
          d <- per_pad[[names(which.max(verschil))]]
          d <- d[order(d$bron), ]
          chips[[length(chips) + 1L]] <- chip(
            "blauw", "⇄",
            paste0(d$pad[1], " wijkt af: ",
                   paste0(d$bron, " ", vapply(d$pct, fmt_pct, character(1)),
                          collapse = " vs ")))
        }
      }
      
      if (length(chips) == 0L)
        chips <- list(chip("groen", "✓", "Geen opvallende veranderingen"))
      tags$div(class = "amr-signalen-lijst", !!!chips)
    })
  })
}