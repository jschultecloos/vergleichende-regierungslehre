# Affektive Polarisierung — Parteiaffinität nach Wahlabsicht
# Schulte-Cloos, Senninger & Bischof (2026)
#
# Benötigte Pakete: tidyverse, ggtext, sysfonts, showtext, ragg
# Benötigte Datei:  data/AP_party_affect_wahlabsicht.csv
# Projekt öffnen:   minderheitsregierungen.Rproj doppelklicken

if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(tidyverse, ggtext, sysfonts, showtext, ragg, here)

sysfonts::font_add_google("Gudea", "gudea")
showtext::showtext_auto()
showtext::showtext_opts(dpi = 300)

# Farben ----
farbe_blau <- "#2D3E71"
farbe_rot  <- "#b23a48"
farbe_bg   <- "#F3EFE0"
farbe_kopf <- "#00305b"
farbe_grau <- "#8a8265"

# Daten einlesen ----
respondent_daten <- read_csv(here::here("data", "AP_party_affect_wahlabsicht.csv"),
                             show_col_types = FALSE)

# Reihenfolge: links → rechts, für beide Achsen
partei_reihenfolge <- c("Linke", "Grüne", "SPD", "CDU/CSU", "FDP", "BSW", "AfD")
gueltige_wahlabsichten <- c("CDU/CSU", "SPD", "AfD", "FDP", "Linke", "Greens", "BSW")

# Aggregieren ----
# Individualdaten → Mittelwert je Wahlabsicht × beurteilter Partei
# pivot_longer: eine Zeile pro Befragtem × Partei-Bewertungspaar
plot_daten <- respondent_daten |>
  select(vote_domestic, starts_with("party_affect_")) |>
  filter(!is.na(vote_domestic), vote_domestic %in% gueltige_wahlabsichten) |>
  pivot_longer(starts_with("party_affect_"),
               names_to  = "partei_code",
               values_to = "sympathie") |>
  mutate(
    partei_code = str_remove(partei_code, "party_affect_"),
    partei = case_when(
      partei_code == "cdu"    ~ "CDU/CSU",
      partei_code == "spd"    ~ "SPD",
      partei_code == "afd"    ~ "AfD",
      partei_code == "fdp"    ~ "FDP",
      partei_code == "linke"  ~ "Linke",
      partei_code == "greens" ~ "Grüne",
      partei_code == "bsw"    ~ "BSW"
    ),
    # Greens → Grüne für einheitliche Achsenbeschriftung
    wahlabsicht = case_when(
      vote_domestic == "CDU/CSU" ~ "CDU/CSU",
      vote_domestic == "SPD"     ~ "SPD",
      vote_domestic == "AfD"     ~ "AfD",
      vote_domestic == "FDP"     ~ "FDP",
      vote_domestic == "Linke"   ~ "Linke",
      vote_domestic == "Greens"  ~ "Grüne",
      vote_domestic == "BSW"     ~ "BSW"
    )
  ) |>
  filter(!is.na(sympathie), !is.na(wahlabsicht), !is.na(partei)) |>
  group_by(wahlabsicht, partei) |>
  summarise(mittlere_sympathie = mean(sympathie, na.rm = TRUE), .groups = "drop") |>
  mutate(
    # Auf 0–1 skalieren: steuert Bubble-Größe und Farbverlauf
    sympathie_skaliert = mittlere_sympathie / 10,
    wahlabsicht        = factor(wahlabsicht, levels = rev(partei_reihenfolge)),
    partei             = factor(partei,      levels = partei_reihenfolge),
    beschriftung       = gsub("\\.", ",", sprintf("%.1f", mittlere_sympathie)),
    # heller_text: Beschriftung in Hellfarbe bei dunklem (hohem) oder hellem (niedrigem) Hintergrund
    heller_text        = sympathie_skaliert < 0.25 | sympathie_skaliert > 0.72,
    # afd_kreuz: hebt AfD-Zeile und -Spalte visuell hervor; alle anderen Bubbles gedimmt
    afd_kreuz          = partei == "AfD" | wahlabsicht == "AfD"
  )

anzahl_befragte <- respondent_daten |>
  filter(vote_domestic %in% gueltige_wahlabsichten) |>
  nrow()

# Heatmap ----
grafik <- ggplot(plot_daten, aes(partei, wahlabsicht)) +
  geom_point(aes(size = sympathie_skaliert + 0.03, fill = sympathie_skaliert,
                 alpha = afd_kreuz),
             shape = 21, colour = farbe_bg, stroke = 1.0) +
  scale_alpha_manual(values = c("TRUE" = 1, "FALSE" = 0.3), guide = "none") +
  # Beschriftungen nur im AfD-Kreuz — Rest wäre zu dicht
  geom_text(data = filter(plot_daten, afd_kreuz),
            aes(label = beschriftung, colour = heller_text),
            size = 4.0, family = "gudea", fontface = "bold") +
  scale_size_continuous(range = c(8, 24), guide = "none") +
  scale_fill_gradient2(
    low = farbe_blau, mid = "#E8E3D5", high = farbe_rot, midpoint = 0.5,
    limits = c(0, 1), guide = "none"
  ) +
  scale_colour_manual(
    values = c("FALSE" = farbe_kopf, "TRUE" = "#F3EFE0"),
    guide  = "none"
  ) +
  scale_x_discrete() +
  labs(
    title   = "Durchschnittliche Sympathie gegenüber Parteien nach Wahlverhalten",
    x       = "Durchschnittliche Sympathie gegenüber ...",
    y       = "Wahlverhalten ...",
    caption = paste0(
      "Schulte-Cloos, Senninger & Bischof (2026).<br>",
      "Mittlere Sympathiewerte (0–10) nach Wahlabsicht. ",
      "N = ", format(anzahl_befragte, big.mark = ".", decimal.mark = ","),
      " Befragte mit gültiger Wahlabsicht."
    )
  ) +
  theme_minimal(base_size = 18, base_family = "gudea") +
  theme(
    plot.background       = element_rect(fill = farbe_bg, colour = NA),
    panel.background      = element_rect(fill = farbe_bg, colour = NA),
    panel.grid            = element_blank(),
    axis.text.x           = element_text(colour = farbe_kopf, face = "plain",
                                          size = rel(1.0), margin = margin(t = 10)),
    axis.text.y           = element_text(colour = farbe_kopf, size = rel(1.0)),
    axis.title.x          = element_text(colour = farbe_kopf, size = rel(0.85),
                                          margin = margin(t = 14)),
    axis.title.y          = element_text(colour = farbe_kopf, size = rel(0.85)),
    plot.title            = element_text(face = "bold", colour = farbe_kopf, size = rel(1.0)),
    plot.caption          = ggtext::element_textbox_simple(
                              hjust = 0, colour = farbe_grau, size = rel(0.85),
                              lineheight = 1.3, margin = margin(t = 20)),
    plot.caption.position = "plot",
    plot.title.position   = "plot",
    legend.position       = "none",
    plot.margin           = margin(12, 12, 12, 12)
  )

dir.create(here::here("figures"), showWarnings = FALSE)
ragg::agg_png(here::here("figures", "affektive_polarisierung_heatmap.png"),
              width = 10, height = 7, units = "in", res = 300,
              background = farbe_bg)
print(grafik)
dev.off()
cat("Abbildung gespeichert in figures/affektive_polarisierung_heatmap.png\n")
