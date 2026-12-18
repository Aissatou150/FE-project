# =====================================================================
# Dashboard Shiny : Finance empirique, actifs bruns / verts et
# risque de transition climatique (support de soutenance, hors ZIP)
# ---------------------------------------------------------------------
# Lit donnees.csv et resultats.rds dans le dossier de l'application
# (copiés par preparer.R), à défaut dans ../RENDU/.
# Tous les tableaux sont ceux de resultats.rds, produit par analyse.R :
# les chiffres sont donc identiques à ceux du rapport. Rien n'est
# ré-estimé ici, sauf le stress test personnalisé (même formule que
# analyse.R, section 8, avec des chocs choisis par l'utilisateur).
# Illustration www/hero.svg : dessin original créé pour ce projet.
# =====================================================================

library(shiny)
library(bslib)
library(ggplot2)
library(DT)

source(file.path("R", "calculs.R"), local = TRUE, encoding = "UTF-8")

# ---------- Chargement -----------------------------------------------

trouver <- function(...) {
  for (p in c(...)) if (file.exists(p)) return(p)
  NA_character_
}
f_csv <- trouver("donnees.csv", file.path("..", "RENDU", "donnees.csv"))
f_rds <- trouver("resultats.rds", file.path("..", "RENDU", "output", "resultats.rds"))
if (is.na(f_rds) || is.na(f_csv))
  stop("donnees.csv ou resultats.rds introuvable : exécuter analyse.R puis preparer.R.")

D   <- read.csv(f_csv, check.names = FALSE)
RES <- readRDS(f_rds)

META   <- RES$meta
ACTIFS <- META$actifs
BENCH  <- META$benchmark
BRUN   <- META$brun
VERT   <- META$vert
TOUS   <- c(ACTIFS, BENCH)
R      <- RES$R
RF     <- RES$rf$rf
SPLIT  <- as.Date(RES$split_date)
PERIODES <- names(RES$desc)                     # "2010-2025", "2010-2019", "2020-2025"
DECOUP   <- names(RES$portefeuilles)            # "principal", "robustesse"
EVT      <- RES$evenements
EVT$num  <- seq_len(nrow(EVT))

couleurs <- c(XLE = "#8C5A2B", ICLN = "#1F8A5B", XLK = "#2F6DB5", XLV = "#8A5FB0", SPY = "#3B3F3D")
autres <- setdiff(TOUS, names(couleurs))
couleurs <- c(couleurs[intersect(names(couleurs), TOUS)],
              setNames(c("#D98A2B", "#C0392B", "#2A9D8F")[seq_along(autres)], autres))
coul_ptf <- c(EW = "#A3ABA6", MinVar = "#2F6DB5", MaxSR = "#C0392B",
              `MinVar climat` = "#1F8A5B", SPY = "#3B3F3D")

# ---------- Style des graphiques et des tableaux ---------------------

theme_dash <- theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = "#ECEEEA"),
        plot.background = element_rect(fill = "white", colour = NA),
        axis.title = element_text(colour = "#6B7570", size = 11),
        axis.text = element_text(colour = "#4A544F"),
        plot.subtitle = element_text(colour = "#6B7570", size = 11),
        plot.caption = element_text(colour = "#6B7570", size = 10, hjust = 0),
        legend.position = "top", legend.justification = "left",
        legend.title = element_blank(), legend.text = element_text(size = 11),
        plot.margin = margin(6, 12, 6, 6))
theme_set(theme_dash)
ligne_split <- geom_vline(xintercept = SPLIT, linetype = "22", colour = "#6B7570", linewidth = .5)

tab_dt <- function(m, digits = 2) {
  df <- if (is.matrix(m)) data.frame(` ` = rownames(m), m, check.names = FALSE) else m
  num <- names(df)[vapply(df, is.numeric, logical(1))]
  dt <- datatable(df, rownames = FALSE, class = "compact hover",
                  options = list(dom = "t", pageLength = 100, ordering = FALSE, scrollX = TRUE))
  entiers <- num[vapply(df[num], function(x) all(is.na(x) | abs(x - round(x)) < 1e-9) && any(abs(x) >= 1, na.rm = TRUE), logical(1))]
  dec <- setdiff(num, entiers)
  if (length(dec)) dt <- formatRound(dt, dec, digits, mark = " ", dec.mark = ",")
  if (length(entiers)) dt <- formatRound(dt, entiers, 0, mark = " ")
  dt
}

note <- function(...) tags$p(class = "note", ...)
carte <- function(titre, ..., full = TRUE) card(full_screen = full, card_header(titre), card_body(..., fillable = FALSE))
titre_onglet <- function(titre, sous_titre)
  div(class = "titre-onglet", div(class = "vignette"), div(h2(titre), p(sous_titre)))
kpi <- function(lab, val, sub, cl = "") div(class = paste("kpi", cl),
  div(class = "k-lab", lab), div(class = "k-val", title = val, val), div(class = "k-sub", sub))
DTOutput <- function(id) DT::DTOutput(id, height = "auto")
choix <- function(id, ch, sel) selectInput(id, NULL, ch, sel, width = "180px")

# ---------- Interface ------------------------------------------------

ui <- page_navbar(
  title = tags$span(tags$span(class = "pastille"), "Projet de finance empirique"),
  window_title = "Projet de finance empirique",
  theme = bs_theme(version = 5, primary = "#1F6F4A",
                   base_font = font_collection("Inter", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"),
                   "navbar-bg" = "#ffffff"),
  fillable = FALSE,
  header = tags$head(tags$link(rel = "stylesheet", href = "style.css")),
  sidebar = sidebar(
    width = 275, open = "desktop",
    radioButtons("periode", "Période des tableaux", PERIODES, PERIODES[2]),
    checkboxGroupInput("actifs", "Séries des graphiques", TOUS, TOUS, inline = TRUE),
    dateRangeInput("dates", "Fenêtre des graphiques", min(R$Date), max(R$Date),
                   min(R$Date), max(R$Date), format = "dd/mm/yyyy", language = "fr", separator = "à"),
    checkboxInput("evts", "Événements clés", TRUE),
    hr(),
    div(class = "note-src",
        p(sprintf("Estimation %s, test hors échantillon %s.", PERIODES[2], PERIODES[3])),
        p("Les tableaux sont ceux produits par analyse.R (resultats.rds)."))
  ),

  # ---- 1. Données
  nav_panel("Données",
    div(class = "hero",
      div(class = "hero-texte",
        h1("Projet de finance empirique"),
        p(sprintf("%s, %s, %s et %s, benchmark %s, données quotidiennes %s-%s",
                  ACTIFS[1], ACTIFS[2], ACTIFS[3], ACTIFS[4], BENCH, format(min(R$Date), "%Y"), format(max(R$Date), "%Y"))),
        div(class = "tags",
            span(class = "tag tag-brun", paste("Actif brun :", BRUN)),
            span(class = "tag tag-vert", paste("Actif vert :", VERT))))),
    div(class = "kpis",
      kpi("Actifs", paste(ACTIFS, collapse = ", "), "ETF sectoriels (Yahoo Finance)", "brun"),
      kpi("Benchmark", BENCH, paste("Taux sans risque :", META$rf, "(FRED)"), "gris"),
      kpi("Période", paste(format(min(R$Date), "%Y"), "-", format(max(R$Date), "%Y")),
          paste(format(nrow(R), big.mark = " "), "observations")),
      kpi("Test hors échantillon", format(SPLIT, "%Y"),
          paste(format(sum(R$Date >= SPLIT), big.mark = " "), "observations"))
    ),
    carte("Valeur de 1 $ investi (échelle logarithmique)", plotOutput("g_cumul", height = 430)),
    layout_columns(col_widths = c(7, 5),
      carte("Rendement annuel (%)", plotOutput("g_annuel", height = 470)),
      carte("donnees.csv", DTOutput("t_brut"),
            note("Sources : Yahoo Finance (prix ajustés), FRED (DGS3MO, en %), Kenneth French (facteurs, en décimales)."))
    )
  ),

  # ---- 2. Rendements et risque
  nav_panel("Rendements et risque",
    titre_onglet("Rendements et risque", "Statistiques descriptives, VaR, ES et drawdowns"),
    carte(textOutput("h_desc", inline = TRUE), DTOutput("t_desc"),
          note("Rendements simples quotidiens. Moyenne x 252, volatilité x racine de 252. Kurtosis non centrée (3 pour une loi normale).")),
    layout_columns(col_widths = c(7, 5),
      carte("Distribution des rendements quotidiens",
            choix("a_hist", TOUS, BRUN), plotOutput("g_hist", height = 340)),
      carte("Autocorrélation (Ljung-Box, 10 retards, 2010-2025)", DTOutput("t_lb"),
            note("Les Q(R²) sont très élevés : la volatilité est persistante (effets ARCH)."))
    ),
    carte(textOutput("h_risque", inline = TRUE), DTOutput("t_risque"),
          note("VaR et ES quotidiennes, en % de perte. MDD calculé sur la richesse cumulée.")),
    layout_columns(col_widths = c(7, 5),
      carte("Drawdowns", plotOutput("g_dd", height = 380)),
      carte("Drawdowns maximaux (2010-2025)", DTOutput("t_dd"))
    ),
    layout_columns(col_widths = c(7, 5),
      carte("VaR historique 95 % sur 250 jours glissants",
            choix("a_var", TOUS, BRUN), plotOutput("g_var", height = 340)),
      carte(textOutput("h_kupiec", inline = TRUE), DTOutput("t_kupiec"),
            note("POF : test de Kupiec. IND : test d'indépendance de Christoffersen."))
    ),
    carte("VaR estimée sur 2010-2019, testée sur 2020-2025", DTOutput("t_varfig")),
    carte(textOutput("h_cor", inline = TRUE), plotOutput("g_cor", height = 360))
  ),

  # ---- 3. CAPM et performance
  nav_panel("CAPM et performance",
    titre_onglet("CAPM et performance", paste("Benchmark :", BENCH)),
    carte(textOutput("h_capm", inline = TRUE), DTOutput("t_capm"),
          note("Rendements excédentaires de chaque ETF régressés sur ceux de ", BENCH, ". Écarts-types de Newey-West.")),
    carte(textOutput("h_ff3", inline = TRUE), DTOutput("t_ff3"),
          note("Facteurs quotidiens de Kenneth French. Écarts-types de Newey-West.")),
    carte(textOutput("h_ratios", inline = TRUE), DTOutput("t_ratios")),
    layout_columns(col_widths = c(5, 7),
      carte("Droite caractéristique", choix("a_capm", ACTIFS, BRUN), plotOutput("g_capm", height = 340)),
      carte("Bêta glissant sur 252 jours", plotOutput("g_beta", height = 400))
    ),
    layout_columns(col_widths = c(5, 7),
      carte("Test de rupture en 2020 (2010-2025)", DTOutput("t_rupt")),
      carte("Ratio de Sharpe annuel", plotOutput("g_sharpe_an", height = 340))
    )
  ),

  # ---- 4. Portefeuilles
  nav_panel("Portefeuilles",
    titre_onglet("Portefeuilles", "Poids estimés sur la première période, testés sur la seconde"),
    carte("Découpage estimation / test",
      layout_columns(col_widths = c(4, 8),
        radioButtons("decoup", NULL, DECOUP, DECOUP[1], inline = TRUE),
        uiOutput("txt_decoup")), full = FALSE),
    layout_columns(col_widths = c(5, 7),
      carte("Poids (%)",
            DTOutput("t_poids"), plotOutput("g_poids", height = 230),
            note("MinVar climat : variance minimale sans ", BRUN, ", avec au moins ",
                 100 * META$plancher_vert, " % de ", VERT, ".")),
      carte("Valeur de 1 $ investi sur la période de test",
            checkboxInput("brut", "Afficher aussi les rendements avant coûts (pointillés)", FALSE),
            plotOutput("g_oos", height = 430))
    ),
    carte("Performance sur la période de test (après coûts)", DTOutput("t_perf")),
    carte("Risque sur la période de test", DTOutput("t_prisque")),
    layout_columns(col_widths = c(6, 6),
      carte("Sharpe en estimation et en test", plotOutput("g_sharpe_in", height = 320)),
      carte("Sharpe en test selon le niveau de coûts (pb)", DTOutput("t_couts"))
    ),
    carte("Écarts de Sharpe (bootstrap par blocs)", DTOutput("t_boot"),
          note("Si l'intervalle contient 0, l'écart n'est pas significatif à 5 %."))
  ),

  # ---- 5. Stress test climat
  nav_panel("Stress test climatique",
    titre_onglet("Stress test climatique",
                 "Scénarios à 1 an de Vermeulen et al. (2018)"),
    layout_columns(col_widths = c(7, 5),
      carte("Effet des scénarios sur les portefeuilles", plotOutput("g_stress", height = 360)),
      carte("Rendement à 1 an sous le choc (%)", DTOutput("t_stress"))
    ),
    layout_columns(col_widths = c(6, 6),
      carte("Chocs par industrie (%)", DTOutput("t_chocs_ind"),
            note("B : extraction ; C19 : raffinage ; C27 : équipement électrique ; C26 : électronique ; ",
                 "J62 : services informatiques ; C21 : pharmacie ; Q86 : santé.")),
      carte("Chocs retenus par actif (%)", DTOutput("t_chocs_act"),
            note("XLE = moyenne B et C19 ; ICLN = C27 ; XLK = moyenne C26 et J62 ; XLV = moyenne C21 et Q86 ; SPY = indice. ",
                 "Le choc retenu pour ICLN ne tient pas compte d'une éventuelle hausse des renouvelables."))
    ),
    carte("Scénario modifiable",
      layout_columns(col_widths = c(4, 8),
        div(selectInput("scen", "Scénario de départ", colnames(RES$stress$chocs_actifs), "Double"),
            uiOutput("sliders"),
            note("Poids du découpage principal, même calcul que dans analyse.R.")),
        div(plotOutput("g_perso", height = 320), DTOutput("t_perso"))
      )),
    carte("Écart de rendement XLE moins ICLN sur 21 jours : valeurs extrêmes", DTOutput("t_episodes"))
  )
)

# ---------- Serveur ---------------------------------------------------

server <- function(input, output, session) {

  Rw <- reactive({
    req(input$actifs, input$dates)
    R[R$Date >= input$dates[1] & R$Date <= input$dates[2], c("Date", input$actifs), drop = FALSE]
  })
  evt_vis <- function(lim = NULL) {
    lim <- if (is.null(lim)) input$dates else c(max(lim[1], input$dates[1]), min(lim[2], input$dates[2]))
    EVT[EVT$date >= lim[1] & EVT$date <= lim[2], ]
  }
  evts <- function(lim = NULL) {
    e <- evt_vis(lim)
    if (!isTRUE(input$evts) || !nrow(e)) return(NULL)
    list(geom_vline(data = e, aes(xintercept = date), colour = "#C9CEC9", linewidth = .5),
         geom_label(data = e, aes(x = date, y = Inf, label = num), inherit.aes = FALSE,
                    vjust = 1.1, size = 3.2, label.size = 0, fill = "#EEF1EC", colour = "#3E4A44"))
  }
  legende_evts <- function(lim = NULL) {
    e <- evt_vis(lim)
    if (!isTRUE(input$evts) || !nrow(e)) return(NULL)
    txt <- sprintf("%d. %s (%s)", e$num, e$label, format(e$date, "%m/%Y"))
    lignes <- split(txt, ceiling(seq_along(txt) / 3))
    labs(caption = paste(vapply(lignes, paste, "", collapse = "     "), collapse = "\n"))
  }
  per <- reactive(input$periode)
  titre <- function(t) renderText(paste0(t, " (", per(), ")"))

  # ---- Données
  output$g_cumul <- renderPlot(res = 96, {
    df <- Rw(); df[-1] <- lapply(df[-1], richesse)
    ggplot(en_long(df), aes(Date, Valeur, colour = Serie)) + evts() + ligne_split +
      geom_line(linewidth = .6) + scale_y_log10(labels = function(x) paste(x, "$")) +
      scale_colour_manual(values = couleurs) + labs(x = NULL, y = NULL) + legende_evts()
  })
  output$g_annuel <- renderPlot(res = 96, {
    m <- RES$rend_annuel
    df <- expand.grid(Annee = rownames(m), Actif = colnames(m)); df$r <- as.vector(m)
    df$Actif <- factor(df$Actif, colnames(m))
    ggplot(df, aes(Actif, Annee, fill = r)) + geom_tile(colour = "white", linewidth = 1) +
      geom_text(aes(label = sprintf("%.0f", r)), size = 3.5, colour = "#1E2A24") +
      scale_fill_gradient2(low = "#C0392B", mid = "#F7F7F2", high = "#1F8A5B", midpoint = 0,
                           limits = c(-60, 60), oob = scales::squish) +
      scale_y_discrete(limits = rev) + scale_x_discrete(position = "top") +
      labs(x = NULL, y = NULL) + theme(legend.position = "none", panel.grid = element_blank())
  })
  output$t_brut <- renderDT(datatable(D, rownames = FALSE, class = "compact hover",
                                      options = list(pageLength = 10, scrollX = TRUE, dom = "tp")) |>
                              formatRound(names(D)[-1], 4))

  # ---- Rendements et risque
  output$h_desc   <- titre("Statistiques descriptives")
  output$h_risque <- titre("VaR, ES et maximum drawdown")
  output$h_kupiec <- titre("Backtest de la VaR 95 %")
  output$h_cor    <- titre("Corrélations des rendements quotidiens")
  output$t_desc <- renderDT(tab_dt(en_pourcent(RES$desc[[per()]],
                    c("Moy. ann.", "Rend. géo. ann.", "Vol. ann.", "Min", "Max")), 3))
  output$t_lb <- renderDT(tab_dt(RES$ljungbox, 3))
  output$t_risque <- renderDT(tab_dt(en_pourcent(RES$risque[[per()]], colnames(RES$risque[[1]])), 2))
  output$t_dd <- renderDT(tab_dt(RES$drawdowns))
  output$t_kupiec <- renderDT(tab_dt(RES$kupiec[[per()]], 3))
  output$t_varfig <- renderDT(tab_dt(RES$var_figee, 3))
  output$g_hist <- renderPlot(res = 96, {
    x <- R[[input$a_hist]]
    x <- x[R$Date >= input$dates[1] & R$Date <= input$dates[2]]
    v <- var_hist(x)
    ggplot(data.frame(x = 100 * x), aes(x)) +
      geom_histogram(aes(y = after_stat(density)), bins = 150, fill = couleurs[input$a_hist], alpha = .55) +
      stat_function(fun = dnorm, args = list(mean = 100 * mean(x), sd = 100 * sd(x)),
                    linewidth = .8, colour = "#1E2A24") +
      geom_vline(xintercept = -100 * v, colour = "#C0392B", linetype = "22") +
      annotate("label", x = -100 * v, y = Inf, vjust = 1.3, hjust = 1.05, size = 3.5, label.size = 0,
               fill = "#FBEDEB", colour = "#C0392B", label = sprintf("VaR 95 %% = %.2f %%", 100 * v)) +
      coord_cartesian(xlim = 100 * quantile(x, c(.001, .999))) +
      labs(x = "Rendement quotidien (%), sur la fenêtre choisie", y = "Densité",
           subtitle = "Courbe noire : loi normale de même moyenne et variance")
  })
  output$g_dd <- renderPlot(res = 96, {
    df <- Rw(); df[-1] <- lapply(df[-1], drawdown_serie)
    ggplot(en_long(df), aes(Date, 100 * Valeur, colour = Serie)) + evts() + geom_line(linewidth = .5) +
      scale_colour_manual(values = couleurs) + labs(x = NULL, y = "Drawdown (%)") + legende_evts()
  })
  output$g_var <- renderPlot(res = 96, {
    a <- input$a_var
    df <- data.frame(Date = R$Date, perte = -100 * R[[a]], var = 100 * RES$var_glissante[[a]])
    df <- df[df$Date >= input$dates[1] & df$Date <= input$dates[2], ]
    df$exc <- !is.na(df$var) & df$perte > df$var
    ggplot(df, aes(Date)) + geom_col(aes(y = perte), colour = "#C9CEC9", linewidth = .2) +
      geom_point(data = df[df$exc, ], aes(y = perte), colour = "#C0392B", size = 1) +
      geom_line(aes(y = var), colour = couleurs[a], linewidth = .9, na.rm = TRUE) + ligne_split +
      labs(x = NULL, y = "Perte quotidienne (%)",
           subtitle = sprintf("%d dépassements (en rouge) sur %d jours", sum(df$exc), sum(!is.na(df$var))))
  })
  output$g_cor <- renderPlot(res = 96, {
    C <- RES$cor[[per()]]
    df <- expand.grid(A = rownames(C), B = colnames(C)); df$r <- as.vector(C)
    ggplot(df, aes(A, B, fill = r)) + geom_tile(colour = "white", linewidth = 1) +
      geom_text(aes(label = sprintf("%.2f", r)), size = 4) +
      scale_fill_gradient2(low = "#2F6DB5", mid = "#F7F7F2", high = "#C0392B", limits = c(-1, 1)) +
      scale_y_discrete(limits = rev) + scale_x_discrete(position = "top") + labs(x = NULL, y = NULL) +
      theme(legend.position = "none", panel.grid = element_blank()) + coord_fixed()
  })

  # ---- CAPM et performance
  output$h_capm   <- titre("CAPM")
  output$h_ff3    <- titre("Fama-French 3 facteurs")
  output$h_ratios <- titre("Ratios de performance annualisés")
  output$t_capm   <- renderDT(tab_dt(RES$capm[[per()]], 3))
  output$t_ff3    <- renderDT(tab_dt(RES$ff3[[per()]], 3))
  output$t_ratios <- renderDT(tab_dt(RES$ratios[[per()]], 3))
  output$t_rupt   <- renderDT(tab_dt(RES$capm_rupture, 3))
  output$g_capm <- renderPlot(res = 96, {
    a <- input$a_capm
    ok <- R$Date >= input$dates[1] & R$Date <= input$dates[2]
    df <- data.frame(x = 100 * (R[[BENCH]] - RF)[ok], y = 100 * (R[[a]] - RF)[ok])
    b <- coef(lm(y ~ x, df))
    ggplot(df, aes(x, y)) + geom_point(alpha = .18, colour = couleurs[a], size = .9) +
      geom_abline(intercept = b[1], slope = b[2], linewidth = .9, colour = "#1E2A24") +
      geom_abline(slope = 1, intercept = 0, linetype = "22", colour = "#6B7570") +
      labs(x = paste("Rendement excédentaire", BENCH, "(%)"), y = paste("Rendement excédentaire", a, "(%)"),
           subtitle = sprintf("Bêta estimé : %.2f (pointillés : bêta = 1)", b[2]))
  })
  output$g_beta <- renderPlot(res = 96, {
    df <- RES$betas_glissants
    df <- df[df$Date >= input$dates[1] & df$Date <= input$dates[2], c("Date", intersect(input$actifs, ACTIFS)), drop = FALSE]
    req(ncol(df) > 1)
    ggplot(en_long(df), aes(Date, Valeur, colour = Serie)) + evts() + ligne_split +
      geom_line(na.rm = TRUE, linewidth = .6) + geom_hline(yintercept = 1, linetype = "22", colour = "#6B7570") +
      scale_colour_manual(values = couleurs) + labs(x = NULL, y = "Bêta") + legende_evts()
  })
  output$g_sharpe_an <- renderPlot(res = 96, {
    m <- RES$sharpe_annuel[, intersect(input$actifs, colnames(RES$sharpe_annuel)), drop = FALSE]
    df <- expand.grid(Annee = rownames(m), Actif = colnames(m)); df$s <- as.vector(m)
    ggplot(df, aes(Annee, s, fill = Actif)) + geom_col(position = position_dodge(.8), width = .75) +
      scale_fill_manual(values = couleurs) + geom_hline(yintercept = 0, colour = "#6B7570") +
      labs(x = NULL, y = "Sharpe annualisé") +
      theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid.major.x = element_blank())
  })

  # ---- Portefeuilles
  P <- reactive(RES$portefeuilles[[input$decoup]])
  output$txt_decoup <- renderUI({
    d <- META$decoupages[[input$decoup]]
    note(sprintf("Estimation du %s au %s, test du %s au %s. Coûts de %s pb par transaction.",
                 format(d$est[1], "%d/%m/%Y"), format(d$est[2], "%d/%m/%Y"),
                 format(d$test[1], "%d/%m/%Y"), format(d$test[2], "%d/%m/%Y"), META$cout_bps))
  })
  output$t_poids <- renderDT(tab_dt(100 * P()$poids, 1))
  output$g_poids <- renderPlot(res = 96, {
    w <- P()$poids
    df <- expand.grid(Strategie = rownames(w), Actif = colnames(w)); df$w <- 100 * as.vector(w)
    df$Strategie <- factor(df$Strategie, rev(rownames(w)))
    ggplot(df[df$w > 0, ], aes(w, Strategie, fill = Actif)) + geom_col(width = .65) +
      scale_fill_manual(values = couleurs) + labs(x = "Poids (%)", y = NULL) +
      theme(panel.grid.major.y = element_blank())
  })
  output$g_oos <- renderPlot(res = 96, {
    net <- P()$series; net[-1] <- lapply(net[-1], richesse)
    lim <- range(net$Date)
    g <- ggplot(en_long(net), aes(Date, Valeur, colour = Serie)) + evts(lim) +
      geom_hline(yintercept = 1, linetype = "22", colour = "#6B7570") + geom_line(linewidth = .8) +
      scale_colour_manual(values = coul_ptf) + scale_y_continuous(labels = function(x) paste(x, "$")) +
      labs(x = NULL, y = NULL) + legende_evts(lim)
    if (isTRUE(input$brut)) {
      br <- P()$series_brut; br[-1] <- lapply(br[-1], richesse)
      strat <- setdiff(names(net)[-1], BENCH)
      gain <- sapply(strat, function(s) 100 * (tail(br[[s]], 1) / tail(net[[s]], 1) - 1))
      g <- g + geom_line(data = en_long(br[, c("Date", strat)]), linetype = "22", linewidth = .6) +
        labs(subtitle = paste0("Pointillés : avant coûts. Écart de valeur finale :\n",
                               paste(sprintf("%s +%s %%", strat, formatC(gain, format = "f", digits = 2, decimal.mark = ",")),
                                     collapse = "   ")))
    }
    g
  })
  output$t_perf    <- renderDT(tab_dt(P()$perf, 3))
  output$t_prisque <- renderDT(tab_dt(P()$risque, 3))
  output$t_couts   <- renderDT(tab_dt(P()$couts, 3))
  output$t_boot    <- renderDT(tab_dt(P()$boot, 3))
  output$g_sharpe_in <- renderPlot(res = 96, {
    s_in <- P()$sharpe_in; s_out <- P()$perf[names(s_in), "Sharpe"]
    df <- data.frame(Strategie = rep(names(s_in), 2), Periode = rep(c("Estimation", "Test"), each = length(s_in)),
                     Sharpe = c(s_in, s_out))
    df$Strategie <- factor(df$Strategie, names(s_in))
    ggplot(df, aes(Strategie, Sharpe, fill = Periode)) + geom_col(position = position_dodge(.75), width = .7) +
      geom_text(aes(label = sprintf("%.2f", Sharpe)), position = position_dodge(.75), vjust = -.4, size = 3.4) +
      scale_fill_manual(values = c(Estimation = "#C9CEC9", Test = "#1F8A5B")) +
      labs(x = NULL, y = "Sharpe annualisé") + theme(panel.grid.major.x = element_blank())
  })

  # ---- Stress test
  ST <- RES$stress
  output$t_stress    <- renderDT(tab_dt(ST$portefeuilles, 1))
  output$t_chocs_ind <- renderDT(tab_dt(ST$chocs_industries, 1))
  output$t_chocs_act <- renderDT(tab_dt(100 * ST$chocs_actifs, 1))
  output$g_stress <- renderPlot(res = 96, {
    m <- ST$portefeuilles[, colnames(ST$chocs_actifs)]
    df <- expand.grid(Portefeuille = rownames(m), Scenario = colnames(m)); df$p <- as.vector(m)
    df$Portefeuille <- factor(df$Portefeuille, rownames(m))
    ggplot(df, aes(Scenario, p, fill = Portefeuille)) + geom_col(position = position_dodge(.85), width = .8) +
      scale_fill_manual(values = coul_ptf) + geom_hline(yintercept = 0, colour = "#6B7570") +
      labs(x = NULL, y = "Rendement à 1 an sous le choc (%)") + theme(panel.grid.major.x = element_blank())
  })
  output$sliders <- renderUI({
    ch <- ST$chocs_actifs[, input$scen]
    lapply(names(ch), function(a)
      sliderInput(paste0("choc_", a), paste("Choc", a, "(%)"), -100, 50, round(100 * ch[[a]], 1), step = 0.5, ticks = FALSE, post = " %"))
  })
  perso <- reactive({
    ch <- sapply(TOUS, function(a) input[[paste0("choc_", a)]])
    req(all(!vapply(ch, is.null, logical(1))))
    ch <- unlist(ch) / 100
    w <- RES$portefeuilles$principal$poids
    c(100 * impact_stress(w, ch[ACTIFS]), setNames(100 * ch[BENCH], BENCH))
  })
  output$g_perso <- renderPlot(res = 96, {
    p <- perso()
    df <- data.frame(Portefeuille = factor(names(p), names(p)), p = p)
    ggplot(df, aes(Portefeuille, p, fill = Portefeuille)) + geom_col(show.legend = FALSE, width = .65) +
      geom_text(aes(label = sprintf("%.1f %%", p), vjust = ifelse(p < 0, 1.4, -0.4)), size = 3.8) +
      scale_fill_manual(values = coul_ptf) + geom_hline(yintercept = 0, colour = "#6B7570") +
      scale_y_continuous(expand = expansion(mult = .15)) +
      labs(x = NULL, y = "Rendement à 1 an sous le choc (%)") + theme(panel.grid.major.x = element_blank())
  })
  output$t_perso <- renderDT({
    p <- perso()
    ref <- ST$portefeuilles[names(p), c("VaR99 1 an norm.", "Pire 252 j (est.)")]
    tab_dt(cbind(`Perte du scénario (%)` = p, ref,
                 `Choc / VaR99` = -p / ref[, "VaR99 1 an norm."]), 2)
  })
  output$t_episodes <- renderDT({
    k <- 21; n <- nrow(R)
    wb <- richesse(R[[BRUN]]); wv <- richesse(R[[VERT]])
    rb <- wb[k:n] / c(1, wb)[1:(n - k + 1)] - 1
    rv <- wv[k:n] / c(1, wv)[1:(n - k + 1)] - 1
    ecart <- rb - rv
    garde <- integer(0)
    for (s in c(1, -1)) {             # pires puis meilleurs épisodes pour le brun
      o <- order(s * ecart); g <- integer(0)
      for (i in o) { if (all(abs(i - g) > k)) g <- c(g, i); if (length(g) == 4) break }
      garde <- c(garde, g)
    }
    tab_dt(data.frame(Sens = rep(c("XLE en dessous", "XLE au-dessus"), each = 4),
                      Début = format(R$Date[garde], "%d/%m/%Y"), Fin = format(R$Date[garde + k - 1], "%d/%m/%Y"),
                      `XLE (%)` = 100 * rb[garde], `ICLN (%)` = 100 * rv[garde],
                      `Écart (pts)` = 100 * ecart[garde], check.names = FALSE), 1)
  })
}

shinyApp(ui, server)
