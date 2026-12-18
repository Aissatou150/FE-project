# =====================================================================
# Dashboard Shiny : Finance empirique, actifs bruns / verts et
# risque de transition climatique (support de soutenance, hors ZIP)
# ---------------------------------------------------------------------
# Lit donnees.csv et resultats.rds dans le dossier de l'application
# (copies par preparer.R), a defaut dans ../RENDU/.
# Tous les tableaux sont ceux de resultats.rds, produit par analyse.R :
# les chiffres sont donc identiques a ceux du rapport. Rien n'est
# re-estime ici, sauf le stress test personnalise (meme formule que
# analyse.R, section 8, avec des chocs choisis par l'utilisateur).
# =====================================================================

library(shiny)
library(bslib)
library(ggplot2)
library(DT)

source(file.path("R", "calculs.R"), local = TRUE)

# ---------- Chargement -----------------------------------------------

trouver <- function(...) {
  for (p in c(...)) if (file.exists(p)) return(p)
  NA_character_
}
f_csv <- trouver("donnees.csv", file.path("..", "RENDU", "donnees.csv"))
f_rds <- trouver("resultats.rds", file.path("..", "RENDU", "output", "resultats.rds"))
if (is.na(f_rds) || is.na(f_csv))
  stop("donnees.csv ou resultats.rds introuvable : executer analyse.R puis preparer.R.")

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

couleurs <- c(XLE = "#8C510A", ICLN = "#1B7837", XLK = "#2166AC", XLV = "#762A83", SPY = "#555555")
couleurs <- c(couleurs[intersect(names(couleurs), TOUS)],
              setNames(c("#E08214", "#B2182B", "#35978F")[seq_along(setdiff(TOUS, names(couleurs)))],
                       setdiff(TOUS, names(couleurs))))
coul_ptf <- c(EW = "#999999", MinVar = "#2166AC", MaxSR = "#B2182B",
              `MinVar climat` = "#1B7837", SPY = "#000000")

tab_dt <- function(m, digits = 2, pct_cols = NULL) {
  df <- if (is.matrix(m)) data.frame(` ` = rownames(m), m, check.names = FALSE) else m
  num <- names(df)[vapply(df, is.numeric, logical(1))]
  dt <- datatable(df, rownames = FALSE, class = "compact stripe",
                  options = list(dom = "t", pageLength = 100, ordering = FALSE, scrollX = TRUE))
  if (length(num)) dt <- formatRound(dt, num, digits)
  dt
}
theme_set(theme_minimal(base_size = 13) + theme(legend.position = "bottom"))
ligne_split <- geom_vline(xintercept = SPLIT, linetype = 2, colour = "grey40")

note <- function(...) tags$p(class = "text-muted small mb-0", ...)

# ---------- Interface ------------------------------------------------

ui <- page_navbar(
  title = "Brun, vert et risque de transition",
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#1B7837"),
  sidebar = sidebar(
    width = 270,
    radioButtons("periode", "Periode des tableaux", PERIODES, PERIODES[2]),
    selectInput("actifs", "Series des graphiques", TOUS, TOUS, multiple = TRUE),
    dateRangeInput("dates", "Fenetre des graphiques", min(R$Date), max(R$Date),
                   min(R$Date), max(R$Date), language = "fr"),
    checkboxInput("evts", "Afficher les evenements cles", TRUE),
    hr(),
    note(sprintf("Estimation : %s. Test hors echantillon : %s.",
                 PERIODES[2], PERIODES[3])),
    note("Chiffres issus de resultats.rds (analyse.R), identiques au rapport.")
  ),

  # ---- 1. Donnees
  nav_panel("Donnees",
    layout_columns(fill = FALSE,
      value_box("Actif brun / vert", paste(BRUN, "/", VERT), paste("Autres :", paste(setdiff(ACTIFS, c(BRUN, VERT)), collapse = ", "))),
      value_box("Benchmark et taux sans risque", paste(BENCH, "/", META$rf), "T-bill 3 mois (FRED)"),
      value_box("Periode", paste(format(min(R$Date), "%Y"), "a", format(max(R$Date), "%Y")),
                paste(format(nrow(R), big.mark = " "), "rendements quotidiens")),
      value_box("Hors echantillon", paste("depuis", format(SPLIT, "%d/%m/%Y")),
                paste(sum(R$Date >= SPLIT), "jours"))
    ),
    card(full_screen = TRUE, card_header("Valeur de 1 $ investi (echelle logarithmique)"),
         plotOutput("g_cumul", height = 400)),
    layout_columns(col_widths = c(7, 5),
      card(card_header("Rendement annuel par annee civile (%)"), plotOutput("g_annuel", height = 420)),
      card(card_header("Apercu de donnees.csv"), DTOutput("t_brut"),
           note("Prix ajustes (Yahoo Finance), DGS3MO en % (FRED), facteurs Fama-French en decimales (K. French)."))
    )
  ),

  # ---- 2. Rendements et risque
  nav_panel("Rendements et risque",
    card(card_header(textOutput("h_desc", inline = TRUE)), DTOutput("t_desc"),
         note("Rendements simples quotidiens. Moyenne x 252, volatilite x racine(252). Kurtosis non centree (normale = 3).")),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Distribution des rendements quotidiens et loi normale ajustee"),
           selectInput("a_hist", NULL, TOUS, BRUN, width = "200px"), plotOutput("g_hist", height = 330)),
      card(card_header("Autocorrelation (Ljung-Box, 10 retards, 2010-2025)"), DTOutput("t_lb"),
           note("Q(R^2) tres eleve : volatilite groupee (effet GARCH), ce qui fragilise la VaR historique a fenetre fixe."))
    ),
    card(card_header(textOutput("h_risque", inline = TRUE)), DTOutput("t_risque"),
         note("VaR et ES quotidiennes, en % de perte. MDD sur la richesse cumulee de la periode.")),
    layout_columns(col_widths = c(6, 6),
      card(full_screen = TRUE, card_header("Drawdowns"), plotOutput("g_dd", height = 360)),
      card(card_header("Drawdowns maximaux (2010-2025)"), DTOutput("t_dd"))
    ),
    layout_columns(col_widths = c(7, 5),
      card(full_screen = TRUE, card_header("VaR 95 % historique glissante (250 j) et pertes realisees"),
           selectInput("a_var", NULL, TOUS, BRUN, width = "200px"), plotOutput("g_var", height = 330)),
      card(card_header(textOutput("h_kupiec", inline = TRUE)), DTOutput("t_kupiec"),
           note("POF : test de Kupiec (taux d'exceptions = 5 %). IND : test d'independance de Christoffersen."))
    ),
    card(card_header("VaR figee estimee en 2010-2019 et appliquee en 2020-2025"), DTOutput("t_varfig")),
    card(card_header(textOutput("h_cor", inline = TRUE)), plotOutput("g_cor", height = 340))
  ),

  # ---- 3. CAPM et performance
  nav_panel("CAPM et performance",
    card(card_header(textOutput("h_capm", inline = TRUE)), DTOutput("t_capm"),
         note("Regression des rendements excedentaires sur ceux de ", BENCH, ". Erreurs standard de Newey-West.")),
    card(card_header(textOutput("h_ff3", inline = TRUE)), DTOutput("t_ff3"),
         note("Facteurs Fama-French quotidiens (Ken French Data Library). Erreurs standard de Newey-West.")),
    card(card_header(textOutput("h_ratios", inline = TRUE)), DTOutput("t_ratios")),
    layout_columns(col_widths = c(5, 7),
      card(card_header("Droite caracteristique"),
           selectInput("a_capm", NULL, ACTIFS, BRUN, width = "200px"), plotOutput("g_capm", height = 330)),
      card(full_screen = TRUE, card_header("Beta glissant sur 252 jours"), plotOutput("g_beta", height = 380))
    ),
    layout_columns(col_widths = c(5, 7),
      card(card_header("Rupture en 2020 (variable muette, 2010-2025)"), DTOutput("t_rupt")),
      card(card_header("Ratio de Sharpe par annee civile"), plotOutput("g_sharpe_an", height = 330))
    )
  ),

  # ---- 4. Portefeuilles
  nav_panel("Portefeuilles hors echantillon",
    layout_columns(fill = FALSE, col_widths = c(4, 8),
      radioButtons("decoup", "Decoupage estimation / test", DECOUP, DECOUP[1], inline = TRUE),
      uiOutput("txt_decoup")
    ),
    layout_columns(col_widths = c(5, 7),
      card(card_header("Poids fixes en fin de periode d'estimation (%)"),
           DTOutput("t_poids"), plotOutput("g_poids", height = 240),
           note("MinVar climat : variance minimale avec ", BRUN, " exclu et au moins ",
                100 * META$plancher_vert, " % dans ", VERT, ".")),
      card(full_screen = TRUE, card_header("Valeur de 1 $ sur la periode de test"),
           checkboxInput("brut", "Avant couts de transaction", FALSE),
           plotOutput("g_oos", height = 420))
    ),
    card(card_header("Performance hors echantillon (nette de couts)"), DTOutput("t_perf")),
    card(card_header("Risque hors echantillon"), DTOutput("t_prisque")),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Sharpe : estimation contre test"), plotOutput("g_sharpe_in", height = 300)),
      card(card_header("Sharpe hors echantillon selon les couts (points de base par aller)"), DTOutput("t_couts"))
    ),
    card(card_header("Differences de Sharpe : bootstrap par blocs"), DTOutput("t_boot"),
         note("Un intervalle qui contient 0 signifie qu'on ne peut pas distinguer les deux strategies."))
  ),

  # ---- 5. Stress test climat
  nav_panel("Stress test climat",
    card(card_header("Scenarios de transition a 1 an (Vermeulen et al., 2018, DNB ; cite par Monnin, 2018)"),
         layout_columns(col_widths = c(6, 6),
           plotOutput("g_stress", height = 340),
           DTOutput("t_stress"))),
    layout_columns(col_widths = c(6, 6),
      card(card_header("Chocs par industrie (%)"), DTOutput("t_chocs_ind"),
           note("B : extraction ; C19 : raffinage ; C27 : equipement electrique ; C26 : electronique ;",
                "J62 : services informatiques ; C21 : pharmacie ; Q86 : sante.")),
      card(card_header("Chocs retenus par actif (%)"), DTOutput("t_chocs_act"),
           note("XLE = moyenne B et C19 ; ICLN = C27 ; XLK = moyenne C26 et J62 ; XLV = moyenne C21 et Q86 ; SPY = indice.",
                "L'etude ne prevoit pas de gain pour les renouvelables : choc conservateur pour ICLN."))
    ),
    card(card_header("Scenario personnalise"),
      layout_columns(col_widths = c(4, 8),
        div(selectInput("scen", "Partir du scenario", colnames(RES$stress$chocs_actifs), "Double"),
            uiOutput("sliders"),
            note("Pertes calculees avec les poids du decoupage principal, comme dans analyse.R.")),
        div(plotOutput("g_perso", height = 300), DTOutput("t_perso"))
      )),
    card(card_header("Pires episodes historiques de l'ecart brun moins vert (21 jours glissants)"),
         DTOutput("t_episodes"))
  ),

  nav_spacer(),
  nav_item(tags$small(class = "text-muted", "AMSE M1, Finance empirique"))
)

# ---------- Serveur ---------------------------------------------------

server <- function(input, output, session) {

  Rw <- reactive({
    req(input$actifs, input$dates)
    R[R$Date >= input$dates[1] & R$Date <= input$dates[2], c("Date", input$actifs), drop = FALSE]
  })
  evts <- function() {
    if (!isTRUE(input$evts)) return(NULL)
    e <- EVT[EVT$date >= input$dates[1] & EVT$date <= input$dates[2], ]
    list(geom_vline(data = e, aes(xintercept = date), colour = "grey70"),
         geom_text(data = e, aes(x = date, y = Inf, label = label), inherit.aes = FALSE,
                   angle = 90, hjust = 1.05, vjust = -0.4, size = 3.2, colour = "grey40"))
  }
  per <- reactive(input$periode)
  titre <- function(t) renderText(paste0(t, " (", per(), ")"))

  # ---- Donnees
  output$g_cumul <- renderPlot({
    df <- Rw(); df[-1] <- lapply(df[-1], richesse)
    ggplot(en_long(df), aes(Date, Valeur, colour = Serie)) + evts() + geom_line() +
      scale_y_log10() + scale_colour_manual(values = couleurs) + ligne_split +
      labs(x = NULL, y = NULL, colour = NULL)
  })
  output$g_annuel <- renderPlot({
    m <- RES$rend_annuel
    df <- expand.grid(Annee = rownames(m), Actif = colnames(m)); df$r <- as.vector(m)
    df$Actif <- factor(df$Actif, colnames(m))
    ggplot(df, aes(Actif, Annee, fill = r)) + geom_tile(colour = "white") +
      geom_text(aes(label = sprintf("%.0f", r)), size = 3.4) +
      scale_fill_gradient2(low = "#B2182B", mid = "white", high = "#1B7837", midpoint = 0) +
      scale_y_discrete(limits = rev) + labs(x = NULL, y = NULL, fill = NULL) +
      theme(legend.position = "none", panel.grid = element_blank())
  })
  output$t_brut <- renderDT(datatable(D, rownames = FALSE, class = "compact",
                                      options = list(pageLength = 8, scrollX = TRUE, dom = "tp")))

  # ---- Rendements et risque
  output$h_desc   <- titre("Statistiques descriptives")
  output$h_risque <- titre("VaR, Expected Shortfall et maximum drawdown")
  output$h_kupiec <- titre("Backtest de la VaR 95 % glissante")
  output$h_cor    <- titre("Correlations des rendements quotidiens")
  output$t_desc <- renderDT(tab_dt(en_pourcent(RES$desc[[per()]],
                    c("Moy. ann.", "Rend. géo. ann.", "Vol. ann.", "Min", "Max")), 3))
  output$t_lb <- renderDT(tab_dt(RES$ljungbox, 3))
  output$t_risque <- renderDT(tab_dt(en_pourcent(RES$risque[[per()]], colnames(RES$risque[[1]])), 2))
  output$t_dd <- renderDT(tab_dt(RES$drawdowns))
  output$t_kupiec <- renderDT(tab_dt(RES$kupiec[[per()]], 3))
  output$t_varfig <- renderDT(tab_dt(RES$var_figee, 3))
  output$g_hist <- renderPlot({
    x <- R[[input$a_hist]]
    x <- x[R$Date >= input$dates[1] & R$Date <= input$dates[2]]
    v <- var_hist(x)
    ggplot(data.frame(x = 100 * x), aes(x)) +
      geom_histogram(aes(y = after_stat(density)), bins = 150, fill = couleurs[input$a_hist], alpha = .55) +
      stat_function(fun = dnorm, args = list(mean = 100 * mean(x), sd = 100 * sd(x)), linewidth = .8) +
      geom_vline(xintercept = -100 * v, colour = "#B2182B", linetype = 2) +
      annotate("label", x = -100 * v, y = Inf, vjust = 1.3, hjust = 1.05, size = 3.5,
               label = sprintf("VaR 95 %% = %.2f %%", 100 * v)) +
      coord_cartesian(xlim = 100 * quantile(x, c(.001, .999))) +
      labs(x = "Rendement quotidien (%), sur la fenetre choisie", y = "Densite")
  })
  output$g_dd <- renderPlot({
    df <- Rw(); df[-1] <- lapply(df[-1], drawdown_serie)
    ggplot(en_long(df), aes(Date, 100 * Valeur, colour = Serie)) + evts() + geom_line() +
      scale_colour_manual(values = couleurs) + labs(x = NULL, y = "Drawdown (%)", colour = NULL)
  })
  output$g_var <- renderPlot({
    a <- input$a_var
    df <- data.frame(Date = R$Date, perte = -100 * R[[a]], var = 100 * RES$var_glissante[[a]])
    df <- df[df$Date >= input$dates[1] & df$Date <= input$dates[2], ]
    df$exc <- !is.na(df$var) & df$perte > df$var
    ggplot(df, aes(Date)) + geom_col(aes(y = perte), colour = "grey75", linewidth = .2) +
      geom_point(data = df[df$exc, ], aes(y = perte), colour = "#B2182B", size = .9) +
      geom_line(aes(y = var), colour = couleurs[a], linewidth = .8, na.rm = TRUE) + ligne_split +
      labs(x = NULL, y = "Perte quotidienne (%)",
           subtitle = sprintf("%d exceptions (points rouges) sur %d jours avec VaR", sum(df$exc), sum(!is.na(df$var))))
  })
  output$g_cor <- renderPlot({
    C <- RES$cor[[per()]]
    df <- expand.grid(A = rownames(C), B = colnames(C)); df$r <- as.vector(C)
    ggplot(df, aes(A, B, fill = r)) + geom_tile(colour = "white") +
      geom_text(aes(label = sprintf("%.2f", r))) +
      scale_fill_gradient2(low = "#2166AC", high = "#B2182B", limits = c(-1, 1)) +
      scale_y_discrete(limits = rev) + labs(x = NULL, y = NULL, fill = NULL) +
      theme(legend.position = "right", panel.grid = element_blank())
  })

  # ---- CAPM et performance
  output$h_capm   <- titre("CAPM")
  output$h_ff3    <- titre("Fama-French 3 facteurs")
  output$h_ratios <- titre("Ratios de performance annualises")
  output$t_capm   <- renderDT(tab_dt(RES$capm[[per()]], 3))
  output$t_ff3    <- renderDT(tab_dt(RES$ff3[[per()]], 3))
  output$t_ratios <- renderDT(tab_dt(RES$ratios[[per()]], 3))
  output$t_rupt   <- renderDT(tab_dt(RES$capm_rupture, 3))
  output$g_capm <- renderPlot({
    a <- input$a_capm
    ok <- R$Date >= input$dates[1] & R$Date <= input$dates[2]
    df <- data.frame(x = 100 * (R[[BENCH]] - RF)[ok], y = 100 * (R[[a]] - RF)[ok])
    b <- coef(lm(y ~ x, df))
    ggplot(df, aes(x, y)) + geom_point(alpha = .15, colour = couleurs[a], size = .8) +
      geom_abline(intercept = b[1], slope = b[2], linewidth = .9) +
      geom_abline(slope = 1, intercept = 0, linetype = 3) +
      labs(x = paste("Rendement excedentaire", BENCH, "(%)"), y = paste("Rendement excedentaire", a, "(%)"),
           subtitle = sprintf("Beta MCO sur la fenetre choisie : %.2f", b[2]))
  })
  output$g_beta <- renderPlot({
    df <- RES$betas_glissants
    df <- df[df$Date >= input$dates[1] & df$Date <= input$dates[2], c("Date", intersect(input$actifs, ACTIFS)), drop = FALSE]
    req(ncol(df) > 1)
    ggplot(en_long(df), aes(Date, Valeur, colour = Serie)) + evts() + geom_line(na.rm = TRUE) +
      geom_hline(yintercept = 1, linetype = 3) + scale_colour_manual(values = couleurs) + ligne_split +
      labs(x = NULL, y = "Beta", colour = NULL)
  })
  output$g_sharpe_an <- renderPlot({
    m <- RES$sharpe_annuel[, intersect(input$actifs, colnames(RES$sharpe_annuel)), drop = FALSE]
    df <- expand.grid(Annee = rownames(m), Actif = colnames(m)); df$s <- as.vector(m)
    ggplot(df, aes(Annee, s, fill = Actif)) + geom_col(position = "dodge") +
      scale_fill_manual(values = couleurs) + geom_hline(yintercept = 0) +
      labs(x = NULL, y = "Sharpe annualise", fill = NULL) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })

  # ---- Portefeuilles
  P <- reactive(RES$portefeuilles[[input$decoup]])
  output$txt_decoup <- renderUI({
    d <- META$decoupages[[input$decoup]]
    note(sprintf("Estimation du %s au %s, test du %s au %s. Couts de %s pb par aller, sur la rotation.",
                 format(d$est[1], "%d/%m/%Y"), format(d$est[2], "%d/%m/%Y"),
                 format(d$test[1], "%d/%m/%Y"), format(d$test[2], "%d/%m/%Y"), META$cout_bps))
  })
  output$t_poids <- renderDT(tab_dt(100 * P()$poids, 1))
  output$g_poids <- renderPlot({
    w <- P()$poids
    df <- expand.grid(Strategie = rownames(w), Actif = colnames(w)); df$w <- 100 * as.vector(w)
    df$Strategie <- factor(df$Strategie, rownames(w))
    ggplot(df, aes(Strategie, w, fill = Actif)) + geom_col() + coord_flip() +
      scale_fill_manual(values = couleurs) + scale_x_discrete(limits = rev) +
      labs(x = NULL, y = "Poids (%)", fill = NULL)
  })
  output$g_oos <- renderPlot({
    df <- if (isTRUE(input$brut)) P()$series_brut else P()$series
    df[-1] <- lapply(df[-1], richesse)
    ggplot(en_long(df), aes(Date, Valeur, colour = Serie)) + evts() + geom_line(linewidth = .8) +
      scale_colour_manual(values = coul_ptf) + geom_hline(yintercept = 1, linetype = 3) +
      labs(x = NULL, y = NULL, colour = NULL)
  })
  output$t_perf    <- renderDT(tab_dt(P()$perf, 3))
  output$t_prisque <- renderDT(tab_dt(P()$risque, 3))
  output$t_couts   <- renderDT(tab_dt(P()$couts, 3))
  output$t_boot    <- renderDT(tab_dt(P()$boot, 3))
  output$g_sharpe_in <- renderPlot({
    s_in <- P()$sharpe_in; s_out <- P()$perf[names(s_in), "Sharpe"]
    df <- data.frame(Strategie = rep(names(s_in), 2), Periode = rep(c("Estimation", "Test"), each = length(s_in)),
                     Sharpe = c(s_in, s_out))
    df$Strategie <- factor(df$Strategie, names(s_in))
    ggplot(df, aes(Strategie, Sharpe, fill = Periode)) + geom_col(position = "dodge") +
      scale_fill_manual(values = c(Estimation = "#BBBBBB", Test = "#1B7837")) +
      labs(x = NULL, fill = NULL)
  })

  # ---- Stress test
  ST <- RES$stress
  output$t_stress    <- renderDT(tab_dt(ST$portefeuilles, 1))
  output$t_chocs_ind <- renderDT(tab_dt(ST$chocs_industries, 1))
  output$t_chocs_act <- renderDT(tab_dt(100 * ST$chocs_actifs, 1))
  output$g_stress <- renderPlot({
    m <- ST$portefeuilles[, colnames(ST$chocs_actifs)]
    df <- expand.grid(Portefeuille = rownames(m), Scenario = colnames(m)); df$p <- as.vector(m)
    df$Portefeuille <- factor(df$Portefeuille, rownames(m))
    ggplot(df, aes(Scenario, p, fill = Portefeuille)) + geom_col(position = "dodge") +
      scale_fill_manual(values = coul_ptf) + geom_hline(yintercept = 0) +
      labs(x = NULL, y = "Rendement a 1 an sous le choc (%)", fill = NULL)
  })
  output$sliders <- renderUI({
    ch <- ST$chocs_actifs[, input$scen]
    lapply(names(ch), function(a)
      sliderInput(paste0("choc_", a), paste("Choc", a, "(%)"), -100, 50, round(100 * ch[[a]], 1), step = 0.5))
  })
  perso <- reactive({
    ch <- sapply(TOUS, function(a) input[[paste0("choc_", a)]])
    req(all(!vapply(ch, is.null, logical(1))))
    ch <- unlist(ch) / 100
    w <- RES$portefeuilles$principal$poids
    c(100 * impact_stress(w, ch[ACTIFS]), setNames(100 * ch[BENCH], BENCH))
  })
  output$g_perso <- renderPlot({
    p <- perso()
    df <- data.frame(Portefeuille = factor(names(p), names(p)), p = p)
    ggplot(df, aes(Portefeuille, p, fill = Portefeuille)) + geom_col(show.legend = FALSE) +
      geom_text(aes(label = sprintf("%.1f %%", p), vjust = ifelse(p < 0, 1.3, -0.4))) +
      scale_fill_manual(values = coul_ptf) + geom_hline(yintercept = 0) +
      labs(x = NULL, y = "Rendement a 1 an sous le choc (%)")
  })
  output$t_perso <- renderDT({
    p <- perso()
    ref <- ST$portefeuilles[names(p), c("VaR99 1 an norm.", "Pire 252 j (est.)")]
    tab_dt(cbind(`Perte du scenario (%)` = p, ref,
                 `Choc / VaR99` = -p / ref[, "VaR99 1 an norm."]), 2)
  })
  output$t_episodes <- renderDT({
    k <- 21; n <- nrow(R)
    wb <- richesse(R[[BRUN]]); wv <- richesse(R[[VERT]])
    rb <- wb[k:n] / c(1, wb)[1:(n - k + 1)] - 1
    rv <- wv[k:n] / c(1, wv)[1:(n - k + 1)] - 1
    ecart <- rb - rv
    garde <- integer(0)
    for (s in c(1, -1)) {             # pires puis meilleurs episodes pour le brun
      o <- order(s * ecart); g <- integer(0)
      for (i in o) { if (all(abs(i - g) > k)) g <- c(g, i); if (length(g) == 4) break }
      garde <- c(garde, g)
    }
    tab_dt(data.frame(Sens = rep(c("Brun sous-performe", "Brun surperforme"), each = 4),
                      Debut = R$Date[garde], Fin = R$Date[garde + k - 1],
                      `Rend. brun (%)` = 100 * rb[garde], `Rend. vert (%)` = 100 * rv[garde],
                      `Ecart (pts)` = 100 * ecart[garde], check.names = FALSE), 1)
  })
}

shinyApp(ui, server)
