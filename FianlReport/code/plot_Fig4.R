# PLOT SETTINGS ---------------------------------------------------------------
route_threshold <- .001
sensitivity_threshold <- .01

# TRANSPORT INPUTS ------------------------------------------------------------
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[[1L]])
code <- dirname(normalizePath(script, winslash = "/"))
source(file.path(code, "figure_data.R"))
invisible(read_status())
cases <- setNames(lapply(ids, read_primary_case), ids)

# SHARED PANEL TYPOGRAPHY AND SPACING -------------------------------------------
compact_theme <- theme(
  axis.text.x = element_text(size = 8, angle = 0, hjust = .5, margin = margin(t = 3)),
  axis.text.y = element_text(size = 7.7, margin = margin(r = 4)),
  axis.title.y = element_text(size = 8.3, margin = margin(r = 5)),
  axis.ticks.length = grid::unit(1, "mm"),
  strip.text.x = element_text(size = 8.2, face = "bold"),
  panel.grid.major.y = element_line(colour = "#E6E6E6", linewidth = .24),
  panel.spacing.x = grid::unit(1.8, "mm"),
  plot.margin = margin(3, 3, 0, 4)
)

# PANEL A: FUEL TRANSPORT BY MODE --------------------------------------------
fuel_colors <- c("H2 pipeline"="thistle3","H2 road"="#A88BBA","H2 ship"="#88618E",
                 "NH3 rail"="#8E5EA2","NH3 road"="#C3A3CF","NH3 ship"="#553768","Synfuel ship"="mediumorchid1")
carrier_names <- c("Hydrogen","Ammonia","Synfuel")
fuel <- bind_rows(lapply(ids, function(id) {
  directed_transport(cases[[id]])[, .(Value = sum(Value)), by = Mode][, Scenario := id]
}))
active_modes <- fuel %>% group_by(.data$Mode) %>% summarise(Max=max(.data$Value),.groups="drop") %>% filter(.data$Max>0)
fuel_colors <- fuel_colors[names(fuel_colors) %in% active_modes$Mode]
fuel <- fuel %>% filter(.data$Mode %in% names(fuel_colors)) %>%
  tidyr::complete(Scenario=ids,Mode=names(fuel_colors),fill=list(Value=0)) %>%
  mutate(Carrier=factor(case_when(startsWith(.data$Mode,"H2")~"Hydrogen",startsWith(.data$Mode,"NH3")~"Ammonia",
                                  TRUE~"Synfuel"),levels=carrier_names),
         ScenarioKey=factor(names(target_scenarios)[match(.data$Scenario,ids)],levels=names(target_scenarios)),
         Mode=factor(.data$Mode,levels=names(fuel_colors)))
transport_totals <- fuel %>% group_by(.data$ScenarioKey, .data$Carrier) %>%
  summarise(Transport = sum(.data$Value), .groups = "drop")
stopifnot(nrow(transport_totals) == length(ids) * length(carrier_names),
          all(is.finite(transport_totals$Transport) & transport_totals$Transport >= 0))
print(as.data.frame(transport_totals))
fuel_plot <- ggplot(fuel,aes(.data$ScenarioKey,.data$Value,fill=.data$Mode)) +
  geom_col(width=.69,colour="white",linewidth=.15,position=position_stack(reverse=TRUE)) +
  facet_wrap(vars(.data$Carrier),nrow=1,scales="free_y") +
  scale_fill_manual(values=fuel_colors,labels=c("H2 pipeline"="H2 pipeline","H2 ship"="H2 ship","NH3 rail"="NH3 rail",
    "NH3 ship"="NH3 ship","Synfuel ship"="SYF ship","H2 road"="H2 road","NH3 road"="NH3 road")) +
  scale_x_discrete(labels=replace(scenario_short, names(scenario_short) == "Default", "Def")) +
  scale_y_continuous(expand=expansion(mult=c(0,.06)),breaks=scales::breaks_pretty(n=4)) +
  labs(x=NULL,y="Gross transport (EJ/yr)",fill=NULL) + MyTheme + compact_theme
fuel_legend <- cowplot::get_plot_component(fuel_plot + guides(fill = guide_legend(nrow = 1)) +
  theme(legend.position = "bottom", legend.direction = "horizontal", legend.text = element_text(size = 7.3),
        legend.key.width = grid::unit(3, "mm"), legend.key.height = grid::unit(3, "mm"),
        legend.margin = margin(0, 0, 0, 0)), "^guide-box-bottom$")

comparison_cases <- target_scenarios[2:3]
names(comparison_cases) <- scenario_short[names(comparison_cases)]

# ANNUAL FLOWS ON DISTINCT, DIRECTED LINKS -------------------------------------
transport_codes <- c("H2 pipeline" = "pipeline_h2", "NH3 rail" = "rail_nh3",
                     "NH3 ship" = "ship_nh3", "Synfuel ship" = "ship_liq_synliq")
mode_labels <- c(pipeline_h2 = "Hydrogen pipeline", rail_nh3 = "Ammonia rail",
                 ship_nh3 = "Ammonia ship", ship_liq_synliq = "Synfuel ship")
overland <- names(mode_labels)[1:2]
maritime <- names(mode_labels)[3:4]
routes <- rbindlist(lapply(comparison_cases, function(id) {
  flows <- directed_transport(cases[[id]])[Mode %chin% names(transport_codes)]
  flows[, `:=`(Mode = unname(transport_codes[Mode]), EJ = Value)]
  stopifnot(all(flows[Mode %chin% overland, Origin %chin% region_map$Node & Destination %chin% region_map$Node]),
            all(flows[Mode %chin% maritime, Origin %chin% paste0("R31-", PSM_WORLD_REGIONS) &
                             Destination %chin% paste0("R31-", PSM_WORLD_REGIONS)]))
  flows
}), idcol = "Scenario")

summarise_routes <- function(threshold) {
  selected <- routes[EJ >= threshold]
  selected[, Common := .N == length(comparison_cases), by = .(Mode, Origin, Destination)]
  stats <- selected[, .(Routes = .N, EJ = sum(EJ)), by = .(Scenario, Mode, Common)]
  totals <- selected[, .(TotalRoutes = .N, TotalEJ = sum(EJ)), by = .(Scenario, Mode)]
  stats <- merge(stats, totals, by = c("Scenario", "Mode"))
  stats[, Share := EJ / TotalEJ]
  common_counts <- stats[Common == TRUE, .(Matches = .N, SameCount = uniqueN(Routes) == 1L), by = Mode]
  stopifnot(nrow(totals) == length(mode_labels) * length(comparison_cases),
            all(totals$TotalEJ > 0), all(common_counts$Matches == length(comparison_cases) & common_counts$SameCount),
            all(abs(stats[, sum(Share), by = .(Scenario, Mode)]$V1 - 1) < 1e-12))
  stats
}
stats <- summarise_routes(route_threshold)
print(stats[order(Mode, Scenario, -Common)], nrows = 16L)
print(summarise_routes(sensitivity_threshold)[Common == TRUE][order(Mode, Scenario)], nrows = 8L)

# MATCHED OVERLAND AND MARITIME FACETS ----------------------------------------
class_labels <- c(common = "Common direction in LimCCS_bio and ZeroFossil", exclusive = "Only in this pathway")
class_colors <- c(common = "#78B5BA", exclusive = "#D8E5E8")
stats[, `:=`(Case = factor(Scenario, levels = names(comparison_cases)),
             Transport = factor(Mode, levels = names(mode_labels), labels = unname(mode_labels)),
             Class = factor(ifelse(Common, "common", "exclusive"), levels = names(class_labels)))]
setorder(stats, Mode, Case, Class)
stats[, End := cumsum(Share), by = .(Mode, Case)]
stats[, Mid := End - Share / 2]

panel <- function(modes, right = FALSE) {
  bars <- stats[Mode %chin% modes]
  labels_inside <- bars[Share >= .065]
  thin <- bars[Share < .065]
  thin[, TextY := ifelse(Common, .077, .923)]
  p <- ggplot(bars, aes(.data$Case, .data$Share, fill = .data$Class)) +
    geom_col(width = .67, position = position_stack(reverse = TRUE), colour = "white", linewidth = .2) +
    geom_text(data = labels_inside, aes(y = .data$Mid, label = .data$Routes), size = 2.9, colour = "#19343D") +
    geom_segment(data = thin, aes(xend = .data$Case, y = .data$Mid, yend = .data$TextY),
                 colour = "#4A656C", linewidth = .21) +
    geom_label(data = thin, aes(y = .data$TextY, label = .data$Routes), size = 2.7,
               label.padding = grid::unit(.55, "mm"), label.r = grid::unit(.45, "mm"),
               label.size = 0, colour = "#19343D", show.legend = FALSE) +
    facet_wrap(vars(.data$Transport), nrow = 1) +
    scale_fill_manual(values = class_colors, breaks = names(class_labels), labels = unname(class_labels)) +
    scale_y_continuous(breaks = seq(0, 1, .25), labels = scales::label_percent(),
                       expand = expansion(mult = c(0, .03))) +
    labs(x = NULL, y = "Share of transport volume", fill = NULL) +
    MyTheme + compact_theme +
    theme(legend.position = "bottom", legend.direction = "horizontal",
          legend.text = element_text(size = 7.3), legend.key.width = grid::unit(3, "mm"),
          legend.key.height = grid::unit(3, "mm"), legend.margin = margin(0, 0, 0, 0)) +
    guides(fill = guide_legend(nrow = 1))
  if (right) p + theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(),
                        axis.title.y = element_blank(), axis.line.y = element_blank()) else p
}

# ASSEMBLE AND EXPORT THE MAIN FIGURE -----------------------------------------
land <- panel(overland)
sea <- panel(maritime, right = TRUE)
route_legend <- cowplot::get_plot_component(land, "^guide-box-bottom$")
stopifnot(inherits(fuel_legend, "gtable"), inherits(route_legend, "gtable"))

# | a: fuel by mode | b: overland | maritime |
# | a: fuel legend  | b: route legend        |
route_body <- cowplot::plot_grid(land + theme(legend.position = "none"), sea + theme(legend.position = "none"),
                                nrow = 1, rel_widths = c(.54, .46))
panel_a <- tag_panel(cowplot::plot_grid(fuel_plot + theme(legend.position = "none"), fuel_legend,
                                      ncol = 1, rel_heights = c(.9, .1)), "a")
panel_b <- tag_panel(cowplot::plot_grid(route_body, route_legend,
                                      ncol = 1, rel_heights = c(.9, .1)), "b")
figure <- cowplot::plot_grid(panel_a, panel_b, nrow = 1, rel_widths = c(5.1, 6.1))
if (!check_only) {
  out <- file.path(project, "output", "Fig4")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(file.path(out, "Fig4a.png"), panel_a, width = 5.1, height = 2.35,
         units = "in", dpi = 300, device = ragg::agg_png, bg = "white")
  ggplot2::ggsave(file.path(out, "Fig4b.png"), panel_b, width = 6.1, height = 2.35,
         units = "in", dpi = 300, device = ragg::agg_png, bg = "white")
  ggplot2::ggsave(file.path(out, "Fig4.png"), figure, width = 11.2, height = 2.35,
         units = "in", dpi = 300, device = ragg::agg_png, bg = "white")
}
