# Function to create D2 code for a project phase and save to file
create_d2_phase_file <- function(file_path, phase_name, subprojects) {
  
  # Start the phase block
  d2_code <- paste0("direction: down\n", phase_name, ": {\n")
  
  # Add phase label and style
  d2_code <- paste0(d2_code,
                    "  label: \"", phase_name, "\"\n",
                    "  style: {\n",
                    "    font-color: black\n",
                    "    fill: white\n",
                    "    opacity: 0.5\n",
                    "  }\n\n")
  
  # Add subprojects
  for (sub in names(subprojects)) {
    d2_code <- paste0(d2_code,
                      "  ", sub, ": {\n",
                      "    label: \"", subprojects[[sub]], "\"\n",
                      "    style: {\n",
                      "      font-color: black\n",
                      "      fill: white\n",
                      "    }\n",
                      "  }\n\n")
  }
  
  # Add connections (arrows) sequentially
  if(length(subprojects) > 1) {
    for (i in 1:(length(subprojects)-1)) {
      from <- names(subprojects)[i]
      to <- names(subprojects)[i+1]
      d2_code <- paste0(d2_code, "  ", from, " -> ", to, "\n")
    }
  }
  
  d2_code <- paste0(d2_code, "}\n")
  
  # Write to file
  writeLines(d2_code, con = file_path)
  
  message("D2 diagram code saved to: ", file_path)
}

# Example usage
subprojects <- list(
  onboarding = "Onboarding Team 1",
  pplan = "Projectplan\\nausarbeiten",
  support = "Unterstützung\\nsichern",
  partner = "Projectpartner\\nklären",
  econ = "Wirtschaftlichkeit\\nprüfen",
  mittel = "Haushaltsmittel prüfen"
)

# Export directly to test.d2
create_d2_phase_file("delete.d2", "Projectinititieriung", subprojects)
