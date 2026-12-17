# PLOT SETTINGS ---------------------------------------------------------------
baseline <- "Default"
absolute_scale_cases <- c("Default", "ZeroFossil")
region <- "Global"
aimt_run <- "2611251712"

# SHARED SETTINGS AND INPUTS --------------------------------------------------
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[[1L]])
code <- dirname(normalizePath(script, winslash = "/"))
if ("--fig6-storage" %in% commandArgs(TRUE)) {
  source(file.path(code, "plot_FigSI_fig6_storage.R"))
  quit(save = "no")
}
if ("--fig6-carbon" %in% commandArgs(TRUE)) {
  source(file.path(code, "plot_FigSI_fig6_carbon.R"))
  quit(save = "no")
}
if ("--fig6" %in% commandArgs(TRUE)) {
  source(file.path(code, "plot_Fig6_aligned.R"))
  quit(save = "no")
}
source(file.path(code, "figure_data.R"))
out <- file.path(project, "output", "FigSI")
source(file.path(code, "figure_si_region_boundaries.R"))
if ("--region-boundaries" %in% commandArgs(TRUE)) {
  write_region_boundaries()
  quit(save = "no")
}
source(file.path(code, "figure_si_transport_costs.R"))
if ("--transport-costs" %in% commandArgs(TRUE)) {
  write_transport_costs()
  quit(save = "no")
}
source(file.path(code, "figure_si_production_maps.R"))
if ("--production-maps" %in% commandArgs(TRUE)) {
  write_production_maps()
  quit(save = "no")
}

# SUPPLEMENTARY FIGURE: GLOBAL LAND TRANSPORT ---------------------------------
write_global_land_transport <- function() {
  land <- list2env(list(fig5_composition = TRUE, primary_case = read_primary_case,
                        header_height_mm = 7, text_size = c(legend = 8.5)))
  sys.source(file.path(code, "plot_Fig5_land_network_trial.R"), envir = land)

  world <- list(x = c(-180, 180), y = c(-60, 84))
  stopifnot(all(between(land$ports$lon, world$x[1L], world$x[2L])),
            all(between(land$ports$lat, world$y[1L], world$y[2L])),
            all(between(land$paths$lat, world$y[1L], world$y[2L])))
  maps <- lapply(unname(land$scenarios), function(id) {
    land$make_region(world, width_mm = 220, id = id, show_ports = TRUE, lane_mm = .8)
  })
  if (check_only) return(invisible(NULL))

  key <- land$make_boxed_legend(show_ports = TRUE)
  panels <- Map(function(map, label, scenario) {
    heading <- cowplot::ggdraw() +
      cowplot::draw_label(paste0(label, "  Land transport  |  ", scenario),
                          x = .005, hjust = 0, size = 11, fontface = "bold")
    map_with_key <- cowplot::ggdraw(map) +
      cowplot::draw_grob(key, x = .025, y = .045, width = 35 / 220, height = 26 / 88)
    cowplot::plot_grid(heading, map_with_key, ncol = 1, rel_heights = c(7, 88))
  }, maps, letters[seq_along(maps)], names(land$scenarios))

  # LimCCS_bio world map / gap / ZeroFossil world map.
  figure <- cowplot::plot_grid(panels[[1L]], NULL, panels[[2L]], ncol = 1, rel_heights = c(95, 4, 95))
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(file.path(out, sprintf("SI_global_land_transport_%d.png", year)), figure,
                  width = 220, height = 194, units = "mm", dpi = 300, device = ragg::agg_png, bg = "white")
}

if ("--global-land-transport" %in% commandArgs(TRUE)) {
  write_global_land_transport()
  quit(save = "no")
}

# SUPPLEMENTARY FIGURE: REGIONAL FINAL ENERGY DEMAND --------------------------
write_final_energy_demand <- function(status) {
  local_main <- file.path(Sys.getenv("USERPROFILE"), "OneDrive - Kyoto University",
                          "My work", "AIM-Tech", "output", aimt_run, "main")
  input_main <- Sys.getenv("AIMPSY_FIG1_AIMT_MAIN",
                          unset = if (file.exists(file.path(local_main, "merged_output.gdx"))) local_main else aimt_main)
  demand_spec <- bind_rows(FINAL_ENERGY_SPEC,
                          tibble::tibble(Variable = "Fin_Ene_Geo", Legend = "Geothermal", Multiplier = 1))
  carrier_levels <- append(CARRIER_LEVELS, "Geothermal", after = match("Solar", CARRIER_LEVELS))
  carrier_colors <- c(CARRIER_COLORS, Geothermal = "peru")
  regional <- read_aimt(status, read_iamc_gdx(input_main, "AIM-Technology")) %>%
    filter(.data$Year == year, .data$Region %in% PSM_WORLD_REGIONS,
           .data$Variable %in% c("Fin_Ene", demand_spec$Variable)) %>%
    inner_join(scenario_crosswalk(list(metadata = list(scenario_map = target_scenarios))), by = "Scenario")
  stopifnot(nrow(distinct(regional, ScenarioKey, Region)) == length(ids) * length(PSM_WORLD_REGIONS),
            !anyDuplicated(regional[c("Scenario", "Region", "Variable")]), all(is.finite(regional$Value)))
  assert_variables_present(regional, unique(demand_spec$Variable), "Regional final energy demand")

  demand <- regional %>%
    inner_join(demand_spec, by = "Variable", relationship = "many-to-many") %>%
    group_by(.data$ScenarioKey, .data$Region, .data$Legend) %>%
    summarise(Value = sum(.data$Value * .data$Multiplier), .groups = "drop") %>%
    mutate(Region = factor(.data$Region, levels = PSM_WORLD_REGIONS),
           Legend = factor(.data$Legend, levels = carrier_levels))
  stopifnot(all(demand$Value >= -1e-8))
  totals <- demand %>% group_by(.data$ScenarioKey, .data$Region) %>%
    summarise(StackEJ = sum(.data$Value), .groups = "drop") %>%
    inner_join(filter(regional, .data$Variable == "Fin_Ene") %>%
                 select(ScenarioKey, Region, TotalEJ = Value),
               by = c("ScenarioKey", "Region"))
  stopifnot(nrow(totals) == length(ids) * length(PSM_WORLD_REGIONS),
            max(abs(totals$StackEJ - totals$TotalEJ)) < 1e-6)
  print(demand %>% group_by(.data$ScenarioKey) %>%
          summarise(Regions = n_distinct(.data$Region), TotalEJ = sum(.data$Value), .groups = "drop"))

  labels <- replace(scenario_short, names(scenario_short) == "Default", "Def")
  p <- ggplot(demand, aes(.data$ScenarioKey, .data$Value, fill = .data$Legend)) +
    geom_col(width = .73, position = position_stack(reverse = TRUE)) +
    facet_wrap(vars(.data$Region), ncol = 8, scales = "free_y", axes = "all_x") +
    scale_x_discrete(labels = labels) +
    scale_y_continuous(breaks = scales::breaks_pretty(n = 3), expand = expansion(mult = c(0, .07))) +
    scale_fill_manual(values = carrier_colors, breaks = carrier_levels, drop = FALSE) +
    labs(x = NULL, y = "Final energy demand (EJ/yr)", fill = NULL) +
    guides(fill = guide_legend(nrow = 2, byrow = TRUE, reverse = TRUE)) +
    MyTheme +
    theme(axis.text.x = element_text(size = 6.6, angle = 0, hjust = .5, margin = margin(t = 3)),
          axis.text.y = element_text(size = 6.6, margin = margin(r = 3)),
          axis.title.y = element_text(size = 8.8, margin = margin(r = 5)),
          axis.ticks.length = grid::unit(.9, "mm"),
          strip.text.x = element_text(size = 8.2, margin = margin(t = 2, b = 3)),
          panel.spacing = grid::unit(2.5, "mm"),
          panel.grid.major.y = element_line(colour = "#E8E8E8", linewidth = .2),
          legend.position = "bottom", legend.text = element_text(size = 8),
          legend.key.size = grid::unit(3.5, "mm"))

  if (!check_only) {
    dir.create(out, recursive = TRUE, showWarnings = FALSE)
    ggplot2::ggsave(file.path(out, sprintf("SI_regional_final_energy_demand_%d.png", year)), p,
                    width = 220, height = 177, units = "mm", dpi = 300, device = ragg::agg_png, bg = "white")
  }
}

status <- read_status()
write_final_energy_demand(status)
if ("--final-energy-demand" %in% commandArgs(TRUE)) quit(save = "no")
write_global_land_transport()
write_production_maps()
write_transport_costs()
write_region_boundaries()

# SUPPLEMENTARY FIGURE: TRANSMISSION CAPACITY ---------------------------------
source(file.path(dirname(project), "transport_comparison_2612071815", "code",
                 "transmission_capacity_maps.R"))
stopifnot(baseline %in% absolute_scale_cases, all(absolute_scale_cases %in% names(target_scenarios)))
capacity <- read_transmission_capacity_maps(psm_run, year, ids, file.path(report, "data"))

# Match the original absolute scale and use one common scale for both differences.
absolute_maps <- make_transmission_capacity_maps(
  capacity, target_scenarios[absolute_scale_cases], year, region, timeresol,
  linewidth_range = c(.08, 1.35), basemap_linewidth = .21
)
difference_maps <- make_transmission_capacity_maps(
  capacity, target_scenarios, year, region, timeresol, baseline_name = baseline,
  linewidth_range = c(.08, 1.35), basemap_linewidth = .21
)
absolute_map <- absolute_maps$panels[[match(baseline, absolute_maps$case_titles)]]
legend_theme <- theme(legend.text = element_text(size = 8), legend.title = element_text(size = 9),
                      legend.key.width = grid::unit(7, "mm"), legend.key.height = grid::unit(3.5, "mm"),
                      legend.margin = margin(0, 0, 0, 0))
absolute_key <- cowplot::get_plot_component(absolute_map + legend_theme, "^guide-box-bottom$")
difference_key <- cowplot::get_plot_component(difference_maps$panels[[1L]] + legend_theme, "^guide-box-bottom$")
stopifnot(inherits(absolute_key, "gtable"), inherits(difference_key, "gtable"))

map_panels <- lapply(c(list(absolute_map), difference_maps$panels), function(p) {
  p + labs(title = NULL, subtitle = NULL) +
    theme(legend.position = "none", plot.margin = margin(0, 5, 0, 5))
})
comparison_cases <- setdiff(names(target_scenarios), baseline)
panel_titles <- c(baseline, paste(comparison_cases, "\u2212", baseline))
headings <- Map(function(label, title) {
  cowplot::ggdraw() + cowplot::draw_label(paste(label, title, sep = "  "), x = .025, hjust = 0,
                                         size = 11, fontface = "bold")
}, letters[seq_along(panel_titles)], panel_titles)

# a Default (absolute capacity) / capacity legend
# b LimCCS_bio minus Default
# c ZeroFossil minus Default / shared difference legend
transmission <- cowplot::plot_grid(
  headings[[1L]], map_panels[[1L]], absolute_key, NULL,
  headings[[2L]], map_panels[[2L]], NULL,
  headings[[3L]], map_panels[[3L]], difference_key, NULL,
  ncol = 1, rel_heights = c(6, 70, 16, 3, 6, 70, 3, 6, 70, 16, 2)
)

# EXPORT SUPPLEMENTARY FIGURES ------------------------------------------------
if (!check_only) {
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(file.path(out, sprintf("SI_transmission_capacity_%d.png", year)), transmission,
                  width = 180, height = 268, units = "mm", dpi = 300, device = ragg::agg_png, bg = "white")
}
