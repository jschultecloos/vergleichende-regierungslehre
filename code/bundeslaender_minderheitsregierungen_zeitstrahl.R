# Minderheitsregierungen in deutschen Bundesländern — Zeitstrahl
# Lehrprobe – Universität der Bundeswehr München
# Julia Schulte-Cloos
#
# Benötigte Pakete: tidyverse, ggiraph, sysfonts, showtext, htmlwidgets, withr
# Benötigte Datei:  data/minderheitsregierungen_bundeslaender.csv
# Projekt öffnen:   minderheitsregierungen.Rproj doppelklicken

if (!require("pacman")) install.packages("pacman")
pacman::p_load(tidyverse, ggiraph, sysfonts, showtext, htmlwidgets, withr, here)

# Gudea via Google Fonts; erfordert Internetverbindung beim ersten Aufruf
sysfonts::font_add_google("Gudea", "gudea")
showtext::showtext_auto()

# Daten einlesen ----
episodes_raw <- read_csv(here::here("data", "minderheitsregierungen_bundeslaender.csv"),
                         show_col_types = FALSE)

# Farben ----
background  <- "#F3EFE0"
color_main  <- "#00305b"
color_muted <- "#6b6555"

pal_typ <- c(
  "Vertragsparlamentarismus" = "#2D3E71",
  "Informelle Tolerierung"   = "#b23a48",
  "Wechselnde Mehrheiten"    = "#c47c3a",
  "Übergang"                 = "#b8b2a4"   # gestrichelt dargestellt, kein eigener Legendeneintrag
)

# CSS für ggiraph-Tooltips (inline wegen fehlender externen Stylesheet-Unterstützung)
tooltip_css <- paste0(
  "background-color:", background, ";color:", color_main, ";",
  "border:1.5px solid #8a8265;border-radius:6px;",
  "padding:8px 12px;font-size:12px;line-height:1.5;font-family:Gudea,sans-serif;"
)

# Episoden aufbereiten ----
episodes <- episodes_raw |>
  mutate(
    # Mittelpunkt der Episode: für Platzierung der Leitlinien und Labels
    mid = (start + end) / 2,
    # leader_y0/y1: vertikale Leitlinien zwischen Zeitleisten-Segment und Länderkürzel-Label
    # y0 = Startpunkt der Linie (leicht vom Segment abgerückt), y1 = Endpunkt kurz vor dem Label
    leader_y0 = seg_y + if_else(label_y > 0,  0.07, -0.07),
    leader_y1 = if_else(label_y > 0, label_y - 0.12, label_y + 0.12),
    # is_trans: "Übergang"-Episoden erhalten gestrichelten Linienstil statt Vollfarbe
    is_trans = typ == "Übergang",
    # onclick: öffnet Wikipedia-Artikel bei Klick in neuem Tab
    onclick = paste0("window.open(\"", wiki_url, "\", \"_blank\")"),
    # HTML-Tooltip: Kurzinfo zu Kabinett, Tolerierungspartner und Sitzanteil
    tooltip_html = paste0(
      "<b>", lbl, "</b> · <span style='color:#8a8265'>", datum, "</span><br>",
      mp, "<br>",
      if_else(tolerierung != "keine", paste0("Tolerierung: ", tolerierung, "<br>"), ""),
      if_else(sitze != "k.A.", paste0("Sitze: ", sitze, "<br>"), ""),
      "<i>Typ: ", typ, "</i>",
      "<br><span style='color:#8a8265;font-size:10px'>↗ Wikipedia</span>"
    ),
    # data_id: ggiraph-Identifier für synchronisiertes Hover von Segment, Linie und Label
    data_id = paste0(lbl, "_", round(start * 12))
  )

# Annotierungen für historische Wegmarken
key_annots <- tibble(
  x     = c(1984.5, 1994.5),
  y     = c(1.60,   1.13),
  label = c("erste Tolerier.-Vereinb.", "Magdeburger\nModell")
)

# Bundesländer-Zeitstrahl ----
p <- ggplot(episodes) +
  # Basislinie: trennt Episoden oberhalb von Episoden unterhalb (rein visuell)
  geom_hline(yintercept = 0, color = "#c5bfb2", linewidth = 0.5) +
  # Leitlinien: verbinden Zeitleisten-Segment mit dem Länderkürzel-Label
  geom_segment_interactive(
    aes(x = mid, xend = mid, y = leader_y0, yend = leader_y1,
        tooltip = tooltip_html, data_id = data_id, onclick = onclick),
    color = "#a09880", linewidth = 0.4
  ) +
  # Farbige Segmente für alle Episoden außer Übergängen
  geom_segment_interactive(
    data = filter(episodes, !is_trans),
    aes(x = start, xend = end, y = seg_y, yend = seg_y,
        color = typ, tooltip = tooltip_html, data_id = data_id, onclick = onclick),
    linewidth = 3, lineend = "round"
  ) +
  # Gestrichelte Segmente für Übergangsregierungen (kein fester Tolerierungstyp)
  geom_segment_interactive(
    data = filter(episodes, is_trans),
    aes(x = start, xend = end, y = seg_y, yend = seg_y,
        tooltip = tooltip_html, data_id = data_id, onclick = onclick),
    color = pal_typ["Übergang"], linewidth = 3, lineend = "round", linetype = "dotted"
  ) +
  # Länderkürzel-Labels an den Endpunkten der Leitlinien
  geom_label_interactive(
    aes(x = mid, y = label_y, label = lbl,
        tooltip = tooltip_html, data_id = data_id, onclick = onclick),
    size = 2.6, label.padding = unit(0.18, "lines"),
    label.size = 0.25, fill = background, color = color_main
  ) +
  # Historische Wegmarken (nicht interaktiv)
  geom_text(
    data = key_annots,
    aes(x = x, y = y, label = label),
    size = 1.9, color = color_main, fontface = "italic", hjust = 0
  ) +
  scale_color_manual(
    values = pal_typ,
    guide = guide_legend(nrow = 1, title = NULL,
                         keywidth = unit(0.9, "cm"), keyheight = unit(0.2, "cm"),
                         label.theme = element_text(size = 7.5, color = color_muted),
                         override.aes = list(linewidth = 3))
  ) +
  scale_x_continuous(
    breaks = c(1975, 1980, 1985, 1990, 1995, 2000, 2005, 2010, 2015, 2020, 2025),
    expand = expansion(add = 0.5)
  ) +
  scale_y_continuous(limits = c(-1.3, 1.9)) +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 10, base_family = "gudea") +
  theme(
    plot.background    = element_rect(fill = background, color = NA),
    panel.background   = element_rect(fill = background, color = NA),
    panel.grid.major.x = element_line(color = "#dbd6cb", linewidth = 0.3),
    panel.grid.major.y = element_blank(),
    panel.grid.minor   = element_blank(),
    axis.text.y        = element_blank(),   # keine y-Achsenbeschriftung: Labels als geom_label
    axis.ticks.y       = element_blank(),
    axis.text.x        = element_text(size = 8, color = color_muted),
    legend.position    = "bottom",
    legend.background  = element_rect(fill = background, color = NA),
    plot.margin        = margin(t = 2, r = 10, b = 2, l = 4)
  )

grafik_interaktiv <- girafe(
  ggobj = p, width_svg = 10, height_svg = 2.8,
  options = list(
    opts_tooltip(opacity = 0.97, css = tooltip_css,
                 use_fill = FALSE, use_stroke = FALSE, offx = 10, offy = -20),
    opts_hover(css = "opacity:1;cursor:pointer;"),
    opts_hover_inv(css = "opacity:0.3;"),
    opts_sizing(rescale = TRUE, width = 1)
  )
)
dir.create(here::here("figures"), showWarnings = FALSE)
withr::with_dir(here::here("figures"), {
  htmlwidgets::saveWidget(grafik_interaktiv,
                          "minderheitsregierungen_bundeslaender.html",
                          selfcontained = TRUE)
})
cat("Abbildung gespeichert in figures/minderheitsregierungen_bundeslaender.html\n")
