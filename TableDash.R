header <- c("1 Projekt planen", "2 Vorarbeiten", "3 Design Plattformarchitektur", "4 Proof of Concept", " 5 Implementation Architektur", "6 Konzeption", "7 Entwicklung", "8 Verbreitung", "9 Entwicklung")


data <- tibble::tribble(
                            ~c1,                                       ~c2,                                      ~c3,                         ~c4,                                   ~c5,                      ~c6,                            ~c7,                    ~c8,                 ~c9,
              "Team Onboarding", "Rolle des Ext. Dienstleister definieren",                                 "DevOps",         "Minimal TechStack",           "Entwicklungsinfrastruktur",       "Bedarf bestimmen",        "Statistik konzipieren",  "Datennutzung klären",      "Dashboard GS",
      "Projektplan ausarbeiten",         "Ext. Dienstleister ausschreiben",                             "Data Flows",       "Prototypentwicklung",              "Produktivinfrastruktur", "Ergebnisse diskutieren",       "Ergebnisse diskutieren",   "Prozess entwickeln", "Dashboard GS SAUF",
        "Unterstützung sichern",                 "Requirements erarbeiten",                          "Anbindung IDM", "Erster PEN Test TechStack",            "PEN Test Produktivsystem",     "Dashboard designen",           "Dashboard designen",  "Schulung entwickeln",                 "…",
        "Projektpartner klären",                    "TechStack definieren",                          "Frontend User",                          NA, "Aufbau und Pflege der Dokumentation",                       NA,            "Daten aufbereiten", "Rollout Organisation",                  NA,
            "Ressourcen planen",                   "DevOps implementieren",                         "Frontend Admin",                          NA,                                    NA,                       NA,       "Ergebnisse analysieren",                     NA,                  NA,
    "Wirtschaftlichkeit prüfen",                    "Verortung IDM klären",                   "Monitoring / Logging",                          NA,                                    NA,                       NA,               "Programmierung",                     NA,                  NA,
  "Haushaltsmittel erschließen",                   "API-Zugang ASD klären", "Backup and Disaster Recovery Strategie",                          NA,                                    NA,                       NA,                "Dokumentation",                     NA,                  NA,
           "Datenschutz klären", "Frontend /Backend Frameworks definieren",                                "Storage",                          NA,                                    NA,                       NA,           "Qualitätssicherung",                     NA,                  NA,
                             NA,                                        NA,                    "Serverinfrastruktur",                          NA,                                    NA,                       NA, "Überführung Produktivbetrieb",                     NA,                  NA
  )




data


library(gt)

colnames(data) <- header

# Create a gt table
library(gt)
library(purrr)

# Spanner info: label, columns, color
spanner_info <- list(
  list(label = "Projektinitiierung", columns = 1, color = "#ffb703"),           # blue
  list(label = "Infrastrukturaufbau", columns = 2:5, color = "#0098D4"), # dark orange
  list(label = "Dashboardentwicklung", columns = 6:8, color = "aquamarine1"),             # lime green
  list(label = "Interation", columns = 9, color = "#fdf0d5")              # deep pink
)

# Create GT table
gt_table <- reduce(
  spanner_info,
  .init = gt(data) %>%
    tab_header(title = "Projektstruktur Dashboarding") %>%
    sub_missing(columns = everything(), missing_text = ""),
  .f = function(tbl, sp) {
    tbl %>%
      tab_spanner(label = sp$label, columns = sp$columns) %>%

      # Fill spanner background
      tab_style(
        style = cell_fill(color = sp$color),
        locations = cells_column_spanners(spanners = sp$label)
      ) %>%

      # Bold spanner text
      tab_style(
        style = cell_text(weight = "bold", size = px(14)),
        locations = cells_column_spanners(spanners = sp$label)
      ) %>%

      # Fill column headers with same color as spanner
      tab_style(
        style = list(
          cell_fill(color = sp$color),
          cell_text(weight = "bold", font = "Arial", size = px(14))
        ),
        locations = cells_column_labels(columns = sp$columns)
      )
  }
) %>%
  # General font and alignment
  opt_table_font(font = list(google_font("Roboto"), default_fonts())) %>%
  cols_align(align = "center", columns = everything()) %>%
  tab_options(
    table.font.size = px(13),
    data_row.padding = px(6),
    table.background.color = "white",

    # Remove unnecessary grid lines
    table.border.top.color = "white",
    table.border.bottom.color = "white",
    table.border.left.color = "white",
    table.border.right.color = "white",
    table.border.top.width = px(0),
    table.border.bottom.width = px(0),
    table.border.left.width = px(0),
    table.border.right.width = px(0),
    column_labels.border.top.color = "white",
    column_labels.border.bottom.color = "white",
    column_labels.border.top.width = px(0),
    column_labels.border.bottom.width = px(0)
  ) |>
  # Add only manual vertical lines you defined
  tab_style(
    style = cell_borders(
      sides = "right",
      color = "lightgray",
      weight = px(2)
    ),
    locations = cells_body(columns = c(1, 5, 8))
  )

gt_table

