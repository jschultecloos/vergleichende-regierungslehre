# Zustimmung zu Minderheitsregierungen — GLES Panel 2026, Welle 35
# ZA10124, Stichprobe A
# Julia Schulte-Cloos
#
# Benötigte Pakete: tidyverse, broom, sandwich, lmtest, sysfonts, showtext, ragg, ggforce, here
# Benötigte Datei:  data/GLES_w35_zustimmung_minderheitsregierung.csv
# Projekt öffnen:   minderheitsregierungen.Rproj doppelklicken

if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(tidyverse, broom, sandwich, lmtest,
               sysfonts, showtext, ragg, ggforce, here)

sysfonts::font_add_google("Gudea", "gudea")
showtext::showtext_auto()
showtext::showtext_opts(dpi = 300)

# Farben und Designfunktion ----
farbe_blau <- "#2D3E71"
farbe_rot  <- "#b23a48"
farbe_bg   <- "#F3EFE0"
farbe_kopf <- "#00305b"
farbe_grau <- "#8a8265"

base_size        <- 18
geom_txt_size    <- base_size * 0.267
geom_txt_size_sm <- base_size * 0.247
geom_pt_size     <- base_size * 0.222
geom_lw_thin     <- 0.6
geom_lw_thick    <- 1.1

design_minderheitsreg <- function(base_size = 18) {
  theme_minimal(base_size = base_size, base_family = "gudea") +
    theme(
      plot.background  = element_rect(fill = farbe_bg, colour = NA),
      panel.background = element_rect(fill = farbe_bg, colour = NA),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = alpha(farbe_grau, 0.20)),
      axis.title       = element_text(colour = farbe_kopf),
      axis.text        = element_text(colour = "#33484d"),
      strip.text       = element_text(colour = farbe_kopf, face = "bold"),
      legend.position  = "top",
      legend.title     = element_blank(),
      legend.text      = element_text(colour = "#33484d")
    )
}

# Daten einlesen ----
# Variablen sind bereits rekodiert: negative Werte (Missing-Codes) → NA,
# afd_*-Variablen umgepolt (hohe Werte = mehr AfD-Ablehnung)
analysedaten <- read_csv(here::here("data", "GLES_w35_zustimmung_minderheitsregierung.csv"),
                         show_col_types = FALSE) |>
  mutate(
    # Faktorvariablen: Referenzkategorie als erstes Level
    geschlecht   = factor(geschlecht, levels = c("männlich", "weiblich")),
    abitur       = factor(abitur,     levels = c("nein", "ja")),
    altersgruppe = factor(altersgruppe,
                          levels = c("50-59", "bis 35", "36-49",
                                     "60-70", "71 und aelter")),
    region       = factor(region,
                          levels = c("Westdeutschland", "Ostdeutschland")),
    # pid: "keine" als Referenzkategorie, da größte Gruppe
    pid          = fct_relevel(factor(pid), "keine")
  )

# Modellvorbereitung ----
# Metrische Variablen gewichtet z-standardisieren → direkt vergleichbare Beta-Gewichte
metrische_variablen <- c("mr", "afd_affekt_neg", "afd_ausschluss",
                         "vertr_btag", "vertr_bvg")
z_standardisiere_gewichtet <- function(x, w) {
  ok <- !is.na(x) & !is.na(w)
  mu <- stats::weighted.mean(x[ok], w[ok])
  sd <- sqrt(stats::weighted.mean((x[ok] - mu)^2, w[ok]))
  (x - mu) / sd
}
kovariaten <- c("geschlecht", "abitur", "altersgruppe", "region")

# Einheitliche Analysestichprobe: alle Modelle auf denselben Fällen schätzen
analysedaten_z <- analysedaten |>
  drop_na(all_of(c(metrische_variablen, "gewicht", kovariaten))) |>
  mutate(across(
    all_of(metrische_variablen),
    ~ z_standardisiere_gewichtet(.x, gewicht),
    .names = "{.col}_z"
  ))
cat("\nAnalysestichprobe n =", nrow(analysedaten_z), "\n")

# Modelle schätzen ----
# Rechte Seite der Formel: Vertrauen + Soziodemografie (ohne Brandmauer-Prädiktor)
formel_rechts <- c("vertr_btag_z", "vertr_bvg_z", kovariaten)
erstelle_formel <- function(praediktor) {
  as.formula(paste0("mr_z ~ ", praediktor, "_z + ",
                    paste(formel_rechts, collapse = " + ")))
}
# Modell A: Brandmauer = negativer AfD-Affekt (Skalometer, breiteste Operationalisierung)
modell_affekt    <- lm(erstelle_formel("afd_affekt_neg"),
                       data = analysedaten_z, weights = gewicht)
# Modell B: Brandmauer = Einstellung zur AfD-Regierungsbeteiligung (spezifischer)
modell_ausschluss <- lm(erstelle_formel("afd_ausschluss"),
                        data = analysedaten_z, weights = gewicht)

# HC1-robuste Standardfehler: korrigiert Heteroskedastizität im gewichteten OLS
koeffizienten_robust <- function(modell) {
  broom::tidy(lmtest::coeftest(modell,
                               vcov. = sandwich::vcovHC(modell, type = "HC1")),
              conf.int = TRUE)
}
list(A_affekt = modell_affekt, B_ausschluss = modell_ausschluss) |>
  purrr::map_dfr(koeffizienten_robust, .id = "modell") |>
  filter(!stringr::str_detect(term, "Intercept")) |>
  mutate(across(where(is.numeric), ~ round(.x, 3))) |>
  print(n = 100)

# Abbildung: Koeffizientenplot ----
# afd_*-Prädiktoren je aus eigenem Modell, alle anderen aus modell_ausschluss
hole_koeffizient <- function(modell, term_name, gruppe, label) {
  koeffizienten_robust(modell) |>
    filter(term == term_name) |>
    transmute(gruppe, label, estimate, conf.low, conf.high, p.value)
}
plotdaten <- dplyr::bind_rows(
  hole_koeffizient(modell_ausschluss, "afd_ausschluss_z",
                   "Brandmauer", "AfD-Regierungsbeteiligung abgelehnt"),
  hole_koeffizient(modell_affekt,     "afd_affekt_neg_z",
                   "Brandmauer", "Negativer Affekt gegenüber der AfD"),
  hole_koeffizient(modell_ausschluss, "vertr_btag_z",
                   "Institutionenvertrauen", "Vertrauen in den Bundestag"),
  hole_koeffizient(modell_ausschluss, "vertr_bvg_z",
                   "Institutionenvertrauen", "Vertrauen in das Bundesverfassungsgericht"),
  hole_koeffizient(modell_ausschluss, "geschlechtweiblich",
                   "Soziodemografie", "Weiblich (vs. männlich)"),
  hole_koeffizient(modell_ausschluss, "abiturja",
                   "Soziodemografie", "Abitur (vs. kein Abitur)"),
  hole_koeffizient(modell_ausschluss, "regionOstdeutschland",
                   "Soziodemografie", "Ostdeutschland (vs. West)"),
  hole_koeffizient(modell_ausschluss, "altersgruppebis 35",
                   "Soziodemografie", "bis 35 Jahre (vs. 50–59)"),
  hole_koeffizient(modell_ausschluss, "altersgruppe36-49",
                   "Soziodemografie", "36–49 Jahre (vs. 50–59)"),
  hole_koeffizient(modell_ausschluss, "altersgruppe60-70",
                   "Soziodemografie", "60–70 Jahre (vs. 50–59)"),
  hole_koeffizient(modell_ausschluss, "altersgruppe71 und aelter",
                   "Soziodemografie", "71 und älter (vs. 50–59)")
) |>
  mutate(
    gruppe   = factor(gruppe, levels = c("Brandmauer", "Institutionenvertrauen",
                                         "Soziodemografie")),
    label    = forcats::fct_inorder(label) |> forcats::fct_rev(),
    sterne   = case_when(
      p.value < 0.01 ~ "***",
      p.value < 0.05 ~ "**",
      p.value < 0.1  ~ "*",
      TRUE           ~ ""
    ),
    ist_sign = p.value < 0.1
  ) |>
  group_by(gruppe) |>
  mutate(n_items = n()) |>
  ungroup()

vline_daten <- plotdaten |> distinct(gruppe, n_items)

grafik_koeffizienten <- ggplot(plotdaten, aes(estimate, label, colour = gruppe)) +
  geom_segment(
    data = vline_daten,
    aes(x = 0, xend = 0, y = 0.5, yend = n_items + 0.5),
    linetype = "dashed", colour = farbe_grau,
    linewidth = geom_lw_thin, inherit.aes = FALSE
  ) +
  geom_hline(yintercept = 0.5, colour = "white", linewidth = 0.8,
             inherit.aes = FALSE) +
  geom_linerange(aes(xmin = conf.low, xmax = conf.high, alpha = ist_sign),
                 linewidth = geom_lw_thick) +
  geom_point(aes(alpha = ist_sign), size = geom_pt_size) +
  geom_text(aes(x = 0.168, label = sub("\\.", ",", sprintf("%+.3f", estimate)),
                alpha = ist_sign),
            hjust = 1, size = geom_txt_size, fontface = "bold", show.legend = FALSE) +
  geom_text(aes(x = 0.170, label = sterne, colour = gruppe),
            hjust = 0, size = geom_txt_size_sm, fontface = "bold",
            show.legend = FALSE) +
  ggforce::facet_col(
    vars(gruppe),
    scales = "free_y",
    space  = "free",
    strip.position = "top"
  ) +
  scale_colour_manual(values = c("Brandmauer"             = farbe_rot,
                                 "Institutionenvertrauen" = farbe_blau,
                                 "Soziodemografie"        = farbe_grau)) +
  scale_alpha_manual(values = c("TRUE" = 1, "FALSE" = 0.3), guide = "none") +
  scale_x_continuous(limits = c(-0.15, 0.20),
                     breaks = c(-0.1, 0, 0.1),
                     labels = c("−0,10", "0", "+0,10")) +
  scale_y_discrete(expand = expansion(add = c(0.6, 0.0))) +
  coord_cartesian(clip = "off") +
  labs(
    title   = "Befürwortung von Minderheitsregierungen auf Individualebene",
    x       = "Standardisierter Effekt auf die Befürwortung von Minderheitsregierungen",
    y       = NULL,
    caption = paste0(
      "Abhängige Variable: Befürwortung von Minderheitsregierungen als Regierungsform (1–5). ",
      "Daten: GLES Panel 2026, Welle 35 (ZA10124), N = ",
      format(nobs(modell_ausschluss), big.mark = ".", decimal.mark = ","), ".\n",
      "Gewichtete OLS-Regression, HC1-robuste Standardfehler. ",
      "Punkte: standardisierte Koeffizienten; Linien: 95-%-Konfidenzintervalle. ",
      "* p < 0,10 ** p < 0,05 *** p < 0,01")
  ) +
  design_minderheitsreg() +
  theme(
    legend.position       = "none",
    strip.text            = element_text(face = "bold", hjust = 0,
                                         colour = farbe_kopf,
                                         margin = margin(b = 20)),
    strip.background      = element_blank(),
    panel.grid.major.y    = element_blank(),
    panel.grid.major.x    = element_blank(),
    panel.spacing.y       = unit(6, "pt"),
    plot.title            = element_text(face = "bold", colour = farbe_kopf,
                                          size = rel(1.15), margin = margin(b = 28)),
    plot.caption          = element_text(hjust = 0, colour = farbe_grau,
                                          size = rel(0.72), lineheight = 1.3,
                                          margin = margin(t = 20)),
    plot.caption.position = "plot",
    plot.title.position   = "plot",
    axis.title.x          = element_text(margin = margin(t = 12)),
    plot.margin           = margin(t = 10, r = 10, b = 10, l = 4)
  )

dir.create(here::here("figures"), showWarnings = FALSE)
ragg::agg_png(here::here("figures", "befuerwortung_minderheitsregierung.png"),
              width = 13.5, height = 9.5, units = "in", res = 300,
              background = farbe_bg)
print(grafik_koeffizienten)
dev.off()
cat("Abbildung gespeichert in figures/befuerwortung_minderheitsregierung.png\n")
