# Minderheitsregierungen in Europa — interaktive Heatmap
# Lehrprobe – Universität der Bundeswehr München
# Julia Schulte-Cloos
#
# Benötigte Pakete: tidyverse, ggiraph, sysfonts, showtext, htmlwidgets, withr
# Benötigte Datei:  data/minderheitsregierungen_europa.csv
# Projekt öffnen:   minderheitsregierungen.Rproj doppelklicken

if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, ggiraph, sysfonts, showtext, htmlwidgets, withr, here)

# Gudea via Google Fonts; erfordert Internetverbindung beim ersten Aufruf
sysfonts::font_add_google("Gudea", "gudea")
showtext::showtext_auto()

# Daten einlesen ----
# y_pos: vorberechnete vertikale Reihenfolge der Länder (aus ParlGov-Regionszuordnung)
cab_data <- read_csv(here::here("data", "minderheitsregierungen_europa.csv"),
                     show_col_types = FALSE) |>
  mutate(start_date = as.Date(start_date),
         end_date   = as.Date(end_date))

# Farben und Labels ----
background  <- "#F3EFE0"
color_main  <- "#00305b"
color_muted <- "#6b6555"

gov_colors <- c(
  majority  = "#8fa8b2",
  minority  = "#b23a48",
  caretaker = "#c9c2b4",
  unknown   = "#dbd6cb"
)
gov_labels <- c(
  majority  = "Mehrheitsregierung",
  minority  = "Minderheitsregierung",
  caretaker = "Geschäftsführend",
  unknown   = "Daten unvollständig"
)

# CSS für ggiraph-Tooltips (inline wegen fehlender externen Stylesheet-Unterstützung)
tooltip_css <- paste0(
  "background-color:", background, ";color:", color_main, ";",
  "border:1.5px solid #8a8265;border-radius:6px;",
  "padding:8px 12px;font-size:12px;line-height:1.5;",
  "box-shadow:2px 3px 10px rgba(0,0,0,0.12);max-width:240px;font-family:Gudea,sans-serif;"
)

# Länderreihenfolge und y-Positionen ----
# y_pos ist im CSV gespeichert und spiegelt die geografische Regionszuordnung wider
country_pos <- cab_data |>
  distinct(country_name_short, country_de, y_pos) |>
  arrange(y_pos)

# benannter Vektor: ISO-Kürzel → deutscher Ländername; für scale_y_continuous labels
y_labels <- setNames(country_pos$country_de, country_pos$country_name_short)
country_order <- country_pos$country_name_short

# Trennlinien zwischen Regionen (Westeuropa / Nordeuropa / Osteuropa)
# max_pos < max(max_pos): letzte Region braucht keine Linie darunter
region_boundaries <- cab_data |>
  distinct(country_name_short, y_pos, region) |>
  group_by(region) |>
  summarise(min_pos = min(y_pos), max_pos = max(y_pos), .groups = "drop") |>
  mutate(line_pos = max_pos + 0.5) |>   # Linie leicht unterhalb des letzten Landes
  filter(max_pos < max(max_pos))         # unterste Region ohne Abschlusslinie

# Mittelpunkt jeder Region für Regionsbeschriftung rechts außerhalb der Achse
region_labels_pos <- cab_data |>
  distinct(country_name_short, y_pos, region, region_de) |>
  group_by(region, region_de) |>
  summarise(mid_pos = mean(y_pos), .groups = "drop")

# Heatmap-Daten aufbereiten ----
heatmap_data <- cab_data |>
  mutate(
    # seat_pct: fehlende Werte aus cabinet_seats/total_seats nachberechnen
    seat_pct       = coalesce(round(100 * cabinet_seats / total_seats, 1), seat_pct),
    duration_days  = as.numeric(end_date - start_date),
    # Lesbare Dauer: unter 365 Tage → "X Tage", sonst "X Jahre"
    duration_label = if_else(
      duration_days < 365,
      paste0(duration_days, " Tage"),
      paste0(round(duration_days / 365.25, 1), " Jahre")
    ),
    # Höhe jedes Rechtecks: ±0.44 um die y-Position (leichter Abstand zwischen Ländern)
    ymin       = y_pos - 0.44,
    ymax       = y_pos + 0.44,
    # tile_start: Kabinette vor 1944 auf Achsenbeginn kürzen, damit keine Balken nach links überlaufen
    tile_start = pmax(start_date, as.Date("1944-07-01")),
    date_range = paste0(format(start_date, "%m/%Y"), " – ", format(end_date, "%m/%Y")),
    # HTML-Tooltip: je nach gov_type unterschiedlicher Inhalt
    tooltip_html = case_when(
      gov_type == "caretaker" ~ paste0(
        "<b>", country_de, "</b><br>",
        "Kabinett: <b>", cabinet_name, "</b><br>",
        date_range, " (", duration_label, ")<br>",
        "<span style='color:#8a8265'>Geschäftsführend</span>"
      ),
      TRUE ~ paste0(
        "<b>", country_de, "</b><br>",
        "Kabinett: <b>", cabinet_name, "</b><br>",
        if_else(!is.na(pm_party_short) & pm_party_short != "",
                paste0("PM-Partei: ", pm_party_short, "<br>"), ""),
        "Kabinettssitze: ", cabinet_seats, " / ", total_seats,
        " (", seat_pct, " %)<br>",
        date_range, " (", duration_label, ")<br>",
        "<b style='color:", gov_colors[as.character(gov_type)], "'>",
        gov_labels[as.character(gov_type)], "</b>",
        # Klick-Hinweis nur bei Minderheitsregierungen mit Wikipedia-Eintrag
        if_else(gov_type == "minority" & !is.na(wiki_url),
                "<br><span style='color:#b23a48;font-size:0.9em'>↗ Klicken für Wikipedia</span>", "")
      )
    ),
    # onclick: öffnet Wikipedia-Artikel in neuem Tab; nur für Minderheitsregierungen
    onclick_js = if_else(
      gov_type == "minority" & !is.na(wiki_url),
      paste0("window.open(\"", wiki_url, "\",\"_blank\")"),
      NA_character_
    ),
    # data_id: ggiraph-Identifier für synchronisiertes Hover (alle Kabinette eines Landes)
    data_id = as.character(country_name_short)
  )

# Europa-Heatmap ----
heatmap <- ggplot(
  heatmap_data,
  aes(xmin = tile_start, xmax = end_date, ymin = ymin, ymax = ymax,
      fill = gov_type, tooltip = tooltip_html, data_id = data_id,
      onclick = onclick_js)
) +
  geom_rect_interactive(color = background, linewidth = 0.25) +
  geom_hline(
    data = region_boundaries, aes(yintercept = line_pos),
    color = color_muted, linewidth = 0.45, inherit.aes = FALSE
  ) +
  scale_fill_manual(
    values = gov_colors, labels = gov_labels, drop = FALSE,
    guide = guide_legend(
      nrow = 1, title = NULL,
      keywidth = unit(0.85, "cm"), keyheight = unit(0.32, "cm"),
      label.theme = element_text(size = 8, color = color_muted)
    )
  ) +
  scale_x_date(
    breaks = as.Date(paste0(c(1945, seq(1950, 2020, by = 10), 2025), "-01-01")),
    labels = c("1945", as.character(seq(1950, 2020, by = 10)), "2025"),
    expand = expansion(add = c(0, 0))
  ) +
  scale_y_continuous(
    breaks = seq_along(y_labels),
    labels = y_labels[country_order],
    expand = expansion(add = c(0.5, 0.5))
  ) +
  # Regionsbeschriftung außerhalb der Plotfläche (clip = "off" in coord_cartesian)
  annotate("text",
           x = as.Date("2028-01-01"), y = region_labels_pos$mid_pos,
           label = region_labels_pos$region_de,
           size = 2.6, color = color_muted, hjust = 0, fontface = "italic") +
  labs(
    x = NULL, y = NULL, fill = NULL,
    caption = "1945–2024: ParlGov (Döring & Manow 2024) · 2025–2026: eigene Recherche"
  ) +
  theme_minimal(base_size = 11, base_family = "gudea") +
  theme(
    plot.background   = element_rect(fill = background, color = NA),
    panel.background  = element_rect(fill = background, color = NA),
    panel.grid        = element_blank(),
    axis.text.y       = element_text(size = 8.5, color = color_main, hjust = 1),
    axis.text.x       = element_text(size = 8.5, color = color_muted),
    axis.ticks.x      = element_line(color = color_muted, linewidth = 0.3),
    axis.ticks.length = unit(0.15, "cm"),
    legend.position   = "bottom",
    legend.background = element_rect(fill = background, color = NA),
    plot.caption      = element_text(size = 7, color = color_muted, hjust = 1,
                                     margin = margin(t = 6)),
    # rechter Rand: Platz für Regionsbeschriftung außerhalb der Achse
    plot.margin       = margin(t = 6, r = 70, b = 4, l = 4)
  ) +
  # clip = "off": erlaubt Regionsbeschriftung rechts außerhalb der Plotfläche
  coord_cartesian(xlim = as.Date(c("1944-07-01", "2027-07-01")), clip = "off")

grafik_interaktiv <- girafe(
  ggobj = heatmap,
  width_svg = 11, height_svg = 6.2,
  options = list(
    opts_tooltip(opacity = 0.97, css = tooltip_css,
                 use_fill = FALSE, use_stroke = FALSE, offx = 10, offy = -20),
    opts_hover(css = "opacity:1;stroke:white;stroke-width:1.2px;cursor:pointer;"),
    opts_hover_inv(css = "opacity:0.35;"),
    opts_sizing(rescale = TRUE, width = 1)
  )
)
dir.create(here::here("figures"), showWarnings = FALSE)
withr::with_dir(here::here("figures"), {
  htmlwidgets::saveWidget(grafik_interaktiv,
                          "minderheitsregierungen_europa.html",
                          selfcontained = TRUE)
})
cat("Abbildung gespeichert in figures/minderheitsregierungen_europa.html\n")
