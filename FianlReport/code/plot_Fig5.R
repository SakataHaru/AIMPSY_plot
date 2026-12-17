# FIGURE SETTINGS -------------------------------------------------------------
scenario_keys <- c("LimCCS_bio", "ZeroFossil")
figure_width_mm <- 300
header_height_mm <- 7
matrix_height_mm <- 124
row_gap_mm <- 5
text_size <- c(panel = 11, heading = 9, axis = 9, label = 8, legend = 8.5)

# SHARED INPUTS AND PANEL BUILDERS --------------------------------------------
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[[1L]])
code <- dirname(normalizePath(script, winslash = "/"))
source(file.path(code, "figure_data.R"))
scenarios <- target_scenarios[scenario_keys]
invisible(read_status(unname(scenarios)))
primary_cases <- setNames(lapply(unname(scenarios), read_primary_case), unname(scenarios))
fig5_composition <- TRUE
primary_case <- function(id) primary_cases[[id]]
panel_heading <- function(label, transport, scenario) {
  ggdraw() + draw_label(sprintf("%s  %s  |  %s", label, transport, scenario), x = .005, hjust = 0,
                        size = text_size[["panel"]], fontface = "bold")
}

land <- new.env()
maritime <- new.env()
sys.source(file.path(code, "plot_Fig5_land_network_trial.R"), envir = land)
sys.source(file.path(code, "plot_maritime_bivariate_heatmap.R"), envir = maritime)

# COMPOSITION AND OUTPUT ------------------------------------------------------
if (!check_only) {
  upper_panels <- Map(land$make_scenario_panel, unname(scenarios), names(scenarios), c("a", "b"))
  upper <- plot_grid(upper_panels[[1L]], NULL, upper_panels[[2L]], nrow = 1,
                     rel_widths = c(sum(land$columns), 4, sum(land$columns)))

  lower_panels <- Map(function(name, label) {
    matrix <- maritime$draw_matrix(name, maritime$main_palette)
    plot_grid(panel_heading(label, "Maritime transport", name), matrix, ncol = 1,
              rel_heights = c(header_height_mm, matrix_height_mm))
  }, names(scenarios), c("c", "d"))
  legend <- maritime$draw_key(maritime$main_palette, base_size = text_size[["axis"]],
                              tick_size = text_size[["label"]])
  lower <- plot_grid(lower_panels[[1L]], NULL, lower_panels[[2L]], legend, nrow = 1,
                     rel_widths = c(.42, .018, .42, .142))

  row_heights <- c(sum(land$scenario_heights), row_gap_mm, header_height_mm + matrix_height_mm)
  figure <- plot_grid(upper, NULL, lower, ncol = 1, rel_heights = row_heights)
  out <- file.path(project, "output", "Fig5")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  ggsave(file.path(out, "Fig5.png"), figure,
         width = figure_width_mm, height = sum(row_heights), units = "mm", dpi = 300,
         device = ragg::agg_png, bg = "white")
}
