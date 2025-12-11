# Escape newlines for D2 labels
escape_newlines <- function(x) {
  gsub("\n", "\\\\n", x)
}

# Create a D2 phase with two parallel subproject tracks
create_d2_phase_parallel <- function(file_path, phase_name, track1, track2, direction = "down") {
  
  # Escape newlines in all labels
  track1 <- lapply(track1, escape_newlines)
  track2 <- lapply(track2, escape_newlines)
  
  # Start D2 code
  d2_code <- paste0("direction: ", direction, "\n")
  d2_code <- paste0(d2_code, phase_name, ": {\n",
                    "  label: \"", phase_name, "\"\n",
                    "  style: {\n",
                    "    font-color: black\n",
                    "    fill: white\n",
                    "    opacity: 0.5\n",
                    "  }\n\n")
  
  # Add all nodes from track1
  for (sp in names(track1)) {
    d2_code <- paste0(d2_code,
                      "  ", sp, ": {\n",
                      "    label: \"", track1[[sp]], "\"\n",
                      "    style: {\n",
                      "      font-color: black\n",
                      "      fill: white\n",
                      "    }\n",
                      "  }\n\n")
  }
  
  # Add all nodes from track2
  for (sp in names(track2)) {
    d2_code <- paste0(d2_code,
                      "  ", sp, ": {\n",
                      "    label: \"", track2[[sp]], "\"\n",
                      "    style: {\n",
                      "      font-color: black\n",
                      "      fill: white\n",
                      "    }\n",
                      "  }\n\n")
  }
  
  # Add arrows for track1
  track1_names <- names(track1)
  if(length(track1_names) > 1){
    for(i in 1:(length(track1_names)-1)){
      d2_code <- paste0(d2_code, "  ", track1_names[i], " -> ", track1_names[i+1], "\n")
    }
  }
  
  # Add arrows for track2
  track2_names <- names(track2)
  if(length(track2_names) > 1){
    for(i in 1:(length(track2_names)-1)){
      d2_code <- paste0(d2_code, "  ", track2_names[i], " -> ", track2_names[i+1], "\n")
    }
  }
  
  d2_code <- paste0(d2_code, "}\n")
  
  # Write to file
  writeLines(d2_code, file_path)
  message("D2 diagram saved to: ", file_path)
}

# ------------------------------
# Example usage: two parallel tracks
track1 <- list(
  onboarding = "Onboarding Team 1",
  pplan = "Projectplan\\nausarbeiten",
  support = "Unterstützung\\nsichern",
  partner = "Projectpartner\\nklären",
  econ = "Wirtschaftlichkeit\\nprüfen",
  mittel = "Haushaltsmittel prüfen"
)


track2 <- list(
  onboarding2 = "Onboarding Team 2",
  pplan2 = "Projectplan\\nausarbeiten",
  support2 = "Unterstützung\\nsichern",
  partner2 = "Projectpartner\\nklären",
  econ2 = "Wirtschaftlichkeit\\nprüfen",
  mittel2 = "Haushaltsmittel prüfen"
)


create_d2_phase_parallel("delete.d2", "Projectphase", track1, track2, direction = "down")
