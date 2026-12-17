# FIGURE 1: AIM-TECHNOLOGY DEMAND AND EMISSIONS --------------------------------
local_aimt_main <- file.path(Sys.getenv("USERPROFILE"), "OneDrive - Kyoto University",
                             "My work", "AIM-Tech", "output", "2611251712", "main")
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[[1L]])
code <- dirname(normalizePath(script, winslash = "/"))
source(file.path(code, "figure_data.R"))
options(device = function(...) grDevices::pdf(file = NULL, ...))
combined_synfuel <- !"--legacy-separate-synfuel" %in% commandArgs(TRUE)
aimt_main <- Sys.getenv("AIMPSY_FIG1_AIMT_MAIN", unset = if (dir.exists(local_aimt_main)) local_aimt_main else aimt_main)
has_aimt <- nzchar(aimt_main)
if (!has_aimt) stop("Set aimt_main to the AIM-Technology run's main directory.")
for (letter in letters[1:3]) source(file.path(report, "code", "fig1", paste0("fig1_", letter, ".R")))

status <- read_status()
upstream <- read_iamc_gdx(aimt_main, "AIM-Technology")
data <- list(aimt_iamc = read_aimt(status, upstream), psm_iamc = NULL,
             variable_specs = load_variable_specs(file.path(report, "code", "dataframe.R")),
             metadata = list(scenario_map = target_scenarios))
render_demand <- function(renderer, data) {
  if (combined_synfuel) return(renderer(data))

  labels <- c(Fin_Ene_Liq_Hyd_syn = "Liquids-synthetic", Fin_Ene_Gas_Hyd_syn = "Gas-synthetic")
  colors <- c("Liquids-synthetic" = "#D451DC", "Gas-synthetic" = "#793568")
  FINAL_ENERGY_SPEC <- FINAL_ENERGY_SPEC %>% mutate(Legend = coalesce(unname(labels[Variable]), Legend))
  CARRIER_LEVELS <- c(setdiff(CARRIER_LEVELS, "Synfuel"), names(colors))
  CARRIER_COLORS <- c(CARRIER_COLORS[setdiff(names(CARRIER_COLORS), "Synfuel")], colors)
  environment(renderer) <- environment()
  renderer(data)
}

legend_style <- theme(legend.position = "bottom", legend.text = element_text(size = 10.5),
                      legend.key.size = grid::unit(3.5, "mm"), legend.margin = margin(0, 0, 0, 0))
sector_style <- theme(axis.text.x = element_text(size = 9, angle = 30, hjust = 1),
                      strip.text.x = element_text(size = 10, face = "bold"))
demand <- render_demand(make_fig1_a, data) + legend_style +
  theme(legend.position = "right", legend.text = element_text(size = 13),
        legend.key.size = grid::unit(4.5, "mm"), legend.box.spacing = grid::unit(5, "mm")) +
  guides(fill = guide_legend(ncol = 1, reverse = TRUE))
bar_scenarios <- c(Default = "Def", LimCCS_bio = "Lim", ZeroFossil = "ZF")
b <- render_demand(make_fig1_b, data) + sector_style +
  scale_x_discrete(labels = bar_scenarios, expand = expansion(add = .4)) +
  theme(axis.text.x = element_text(size = 8.2, angle = 0, hjust = .5), panel.spacing.x = grid::unit(1.6, "mm"))
c <- make_fig1_c(data) + legend_style +
  scale_x_discrete(labels = bar_scenarios, expand = expansion(add = .4)) +
  theme(axis.text.x = element_text(size = 8.2, angle = 0, hjust = .5), legend.position = "right",
        legend.text = element_text(size = 8.8), legend.key.size = grid::unit(2.8, "mm"),
        legend.box.spacing = grid::unit(2, "mm")) +
  labs(y = expression("CO"[2] * " (Gt/yr)")) +
  guides(fill = guide_legend(ncol = 1))
c$data$Value <- c$data$Value / 1000

# EMISSIONS PATHWAYS AND POWER-MODE CO2 CAPS ---------------------------------
years <- seq(2020L, year, by = 5L)
cap_years <- years[years >= 2025L]
power_components <- c("Emi_CO2_Ene_Sup_Ele", "Emi_CO2_Ene_Sup_Oth_Sec")
total_component <- "Emi_CO2_Ene_and_Ind_Pro_inc_Dir_Air_Cap"
climate <- transmute(status, Source = .data$scen_cpol, Scenario = .data$Scenario)
stopifnot(all(climate$Source %in% upstream$Scenario), !anyDuplicated(climate$Source))

# The Default upstream run supplies the common 1.5 C reference trajectory.
total_label <- "1.5\u00B0C energy system"
reference <- climate$Source[match(target_scenarios[["Default"]], climate$Scenario)]
world_reference <- as.data.table(upstream)[Scenario == reference & Region == "World"]
total <- world_reference[Variable == total_component & Year %in% years,
                         .(Year, Mt = Value, Path = total_label)]
stopifnot(identical(sort(total$Year), years), all(is.finite(total$Mt)))
history <- world_reference[Variable == power_components[1L] & Year == 2020L,
                           .(Year, Mt = Value)]
stopifnot(nrow(history) == 1L, is.finite(history$Mt))

# POWER mode includes other energy supply. The producer scales the 2025 cap by 1.2.
policy <- as.data.table(upstream)[Scenario %chin% climate$Source & Region %chin% PSM_WORLD_REGIONS &
  Variable %chin% power_components & Year %in% cap_years]
policy[, Scenario := climate$Scenario[match(Scenario, climate$Source)]]
stopifnot(nrow(policy[Variable == power_components[1L], .N, by = .(Scenario, Year)]) ==
            length(ids) * length(cap_years))
power <- policy[, .(Mt = sum(Value)), by = .(Scenario, Year)]
power[Year == 2025L, Mt := Mt * 1.2]
power[, Path := names(target_scenarios)[match(Scenario, target_scenarios)]]
print(dcast(power, Year ~ Path, value.var = "Mt"))
path_colors <- c(setNames("#777777", total_label), Default = SCENARIO_COLORS[["H2"]],
                 LimCCS_bio = SCENARIO_COLORS[["ELE"]], ZeroFossil = SCENARIO_COLORS[["SYF"]])
draw_order <- c("ZeroFossil", "LimCCS_bio", "Default", total_label)
# The shared 2020 point joins the observed trajectory to the first cap visually.
branch_start <- data.table(Year = 2020L, Mt = history[Year == 2020L, Mt], Path = names(target_scenarios))
trajectories <- rbind(power[, .(Year, Mt, Path)], branch_start, total)
path_plot <- function(line_width) ggplot() +
  geom_hline(yintercept = 0, colour = "grey75", linewidth = .3) +
  lapply(draw_order, function(path) {
    geom_line(data = trajectories[Path == path], aes(Year, Mt / 1000, colour = Path), linewidth = line_width)
  }) +
  scale_colour_manual(values = path_colors, breaks = names(path_colors), limits = names(path_colors))

# MAIN FIGURE: GLOBAL DEMAND | EMISSIONS PATHWAYS -----------------------------
if (combined_synfuel) {
  demand <- demand +
    scale_x_continuous(breaks = seq(2020, year, by = 10), expand = expansion(add = 2.1)) +
    guides(fill = guide_legend(nrow = 2, byrow = TRUE, reverse = TRUE)) +
    theme(axis.text.x = element_text(size = 7.5, angle = 0, hjust = .5),
          axis.title.y = element_text(size = 9),
          strip.text = element_text(size = 9, face = "bold"),
          panel.spacing.x = grid::unit(2.8, "mm"), legend.position = "bottom",
          legend.text = element_text(size = 8.4), legend.key.size = grid::unit(3.2, "mm"),
          legend.box.spacing = grid::unit(0, "mm"), plot.margin = margin(5, 5, 2, 4))

  d <- path_plot(.92) +
    scale_x_continuous(breaks = seq(2020, year, by = 10), expand = expansion(add = .8)) +
    labs(x = NULL, y = expression("CO"[2] * " emissions (Gt/yr)"), colour = NULL) +
    MyTheme + legend_style +
    theme(axis.text.x = element_text(size = 7.5, angle = 0, hjust = .5),
          axis.title.y = element_text(size = 9), legend.text = element_text(size = 8.4),
          legend.key.width = grid::unit(4, "mm"), plot.margin = margin(5, 8, 2, 4)) +
    guides(colour = guide_legend(nrow = 1))

  demand_key <- get_plot_component(demand, "^guide-box-bottom$")
  pathway_key <- function(paths, labels = paths) {
    legend_plot <- suppressMessages(d +
      scale_colour_manual(values = path_colors, breaks = paths, labels = labels, limits = names(path_colors)) +
      theme(legend.justification.bottom = "left"))
    get_plot_component(legend_plot, "^guide-box-bottom$")
  }
  reference_key <- pathway_key(total_label, paste(total_label, "(Total)"))
  scenario_key <- pathway_key(names(target_scenarios))
  stopifnot(inherits(demand_key, "gtable"), inherits(reference_key, "gtable"), inherits(scenario_key, "gtable"))
  emissions_key <- ggdraw() + draw_plot(plot_grid(reference_key, scenario_key, ncol = 1),
                                       x = .155, y = .12, width = .845, height = .76)
  panels <- align_plots(demand + theme(legend.position = "none"), d + theme(legend.position = "none"),
                       align = "h", axis = "tb")
  a_main <- tag_panel(panels[[1L]], "a")
  b_main <- tag_panel(panels[[2L]], "b")
  # a Global final energy | b Emissions
  #   Energy carrier key  |   Pathway key
  main_legend_heights <- c(.83, .17)
  main_a <- plot_grid(a_main, demand_key, ncol = 1, rel_heights = main_legend_heights)
  main_b <- plot_grid(b_main, emissions_key, ncol = 1, rel_heights = main_legend_heights)
  figure <- plot_grid(main_a, main_b, nrow = 1, rel_widths = c(5.60, 3.15))

  # Supplementary figure: sector demand | sector emissions.
  si_demand <- b + guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
    theme(legend.position = "bottom", legend.text = element_text(size = 7.4),
          legend.key.size = grid::unit(2.7, "mm"), legend.margin = margin(0, 0, 0, 0))
  si_demand_key <- get_plot_component(si_demand, "^guide-box-bottom$")
  stopifnot(inherits(si_demand_key, "gtable"))
  si_panels <- align_plots(si_demand + theme(legend.position = "none"), c, align = "h", axis = "tb")
  si_a <- plot_grid(tag_panel(si_panels[[1L]], "a"), si_demand_key, ncol = 1, rel_heights = c(.84, .16))
  si_b <- tag_panel(c, "b")
  si_emissions_column <- plot_grid(tag_panel(si_panels[[2L]], "b"), NULL, ncol = 1, rel_heights = c(.84, .16))
  supplementary <- plot_grid(si_a, si_emissions_column, nrow = 1, rel_widths = c(4.45, 3.75))
} else {
  # Reproduce the original four-panel layout for the separated-fuel archive.
  d <- path_plot(.92) +
    geom_point(data = history, aes(Year, Mt / 1000), colour = "#3D3D3D", size = 1.8) +
    scale_x_continuous(limits = c(2020, year), breaks = seq(2020, year, by = 10)) +
    labs(x = NULL, y = expression("CO"[2] * " (Gt/yr)"), colour = NULL) +
    MyTheme + legend_style +
    theme(axis.text.x = element_text(size = 7.5, angle = 0, hjust = .5),
          legend.text = element_text(size = 8.8), legend.key.width = grid::unit(4, "mm")) +
    guides(colour = guide_legend(ncol = 1))
  legacy_a <- tag_panel(demand, "a")
  legacy_b <- tag_panel(b, "b")
  bottom <- plot_grid(legacy_b, tag_panel(c, "c"), tag_panel(d, "d"),
                      nrow = 1, rel_widths = c(4.05, 3.20, 2.05))
  figure <- plot_grid(legacy_a, bottom, ncol = 1, rel_heights = c(3.35, 3.25))
}

# EXPORT ---------------------------------------------------------------------
if (!check_only) {
  out <- file.path(project, "output", "Fig1")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  if (combined_synfuel) {
    appendix <- file.path(project, "output", "appendix")
    dir.create(appendix, recursive = TRUE, showWarnings = FALSE)
    ggsave(file.path(out, "Fig1a.png"), main_a, width = 5.60, height = 3.55,
           units = "in", dpi = 300, device = ragg::agg_png, bg = "white")
    ggsave(file.path(out, "Fig1b.png"), main_b, width = 3.15, height = 3.55,
           units = "in", dpi = 300, device = ragg::agg_png, bg = "white")
    ggsave(file.path(out, "Fig1.png"), figure, width = 8.75, height = 3.55,
           units = "in", dpi = 300, device = ragg::agg_png, bg = "white")
    ggsave(file.path(appendix, "SI_sector_final_energy_demand.png"), si_a, width = 4.45, height = 3.4,
           units = "in", dpi = 300, device = ragg::agg_png, bg = "white")
    ggsave(file.path(appendix, "SI_sector_co2_emissions.png"), si_b, width = 3.75, height = 3.4,
           units = "in", dpi = 300, device = ragg::agg_png, bg = "white")
    ggsave(file.path(appendix, "SI_sector_demand_and_emissions.png"), supplementary, width = 8.2, height = 3.4,
           units = "in", dpi = 300, device = ragg::agg_png, bg = "white")
  } else {
    ggsave(file.path(out, "Fig1a_legacy_separate_synfuel.png"), legacy_a, width = 9.30, height = 3.35,
           units = "in", dpi = 300, device = ragg::agg_png, bg = "white")
    ggsave(file.path(out, "Fig1b_legacy_separate_synfuel.png"), legacy_b, width = 4.05, height = 3.25,
           units = "in", dpi = 300, device = ragg::agg_png, bg = "white")
    ggsave(file.path(out, "Fig1_legacy_separate_synfuel.png"), figure, width = 9.30, height = 6.60,
           units = "in", dpi = 300, device = ragg::agg_png, bg = "white")
  }
}
