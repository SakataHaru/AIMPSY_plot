# FIGURE 3: REGIONAL HYDROGEN USE AND PRODUCTION CONCENTRATION ------------------
order_scenario <- "Default"
pie_n <- 7L
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[[1L]])
code <- dirname(normalizePath(script, winslash = "/"))
source(file.path(code, "figure_data.R"))
source(file.path(code, "figure3_concentration.R"))
options(device = function(...) grDevices::pdf(file = NULL, ...))
invisible(read_status())
scenario_keys <- names(target_scenarios)
combined_synfuel <- !"--legacy-separate-synfuel" %in% commandArgs(TRUE)

# ANNUAL PRODUCTION, LOCAL USE, AND TRADE BY R31 -------------------------------
annual <- as.data.table(read_psm())
production <- select_fig3_production(annual)
use_fields <- c("Direct", "Ammonia", "SyntheticLiquid", "SyntheticMethane")
conversion <- c("C-H2_C-NH3" = "Ammonia", "C-H2_C-SYF" = "SyntheticLiquid", "C-H2_C-SYM" = "SyntheticMethane")
case_regional <- function(id) {
  case <- read_primary_case(id, demand = TRUE)
  demand <- case$demand[Fuel %chin% c("H2", "H2D", "H2S", "H2TRD"),
                        .(Value = sum(Value)), by = .(Region = region_of(Node))][, Use := "Direct"]
  inputs <- case$flow[Conversion %chin% names(conversion), .(
    Value = sum(ifelse(Direction == "forward", Value, -Value))),
    by = .(Region = region_of(From), Use = unname(conversion[Conversion]))]
  local <- dcast(rbind(demand, inputs, use.names = TRUE), Region ~ Use, value.var = "Value", fill = 0)
  for (field in setdiff(use_fields, names(local))) local[, (field) := 0]
  flows <- directed_transport(case)[Mode %chin% c("H2 pipeline", "H2 road", "H2 ship")]
  # Pipeline and road carry the H2 energy as sent. LOHC applies its maritime fuel retention.
  ship_retention <- 1 - 2 * 2025 / 3600 / (34000 * .062 * 33.4)
  flows[, `:=`(R0 = region_of(Origin), R1 = region_of(Destination),
                Received = ifelse(Mode == "H2 ship", Value * ship_retention, Value))]
  flows <- flows[R0 != R1]
  net <- rbind(flows[, .(Region = R0, NetTrade = Value)], flows[, .(Region = R1, NetTrade = -Received)])[
    , .(NetTrade = sum(NetTrade)), by = Region]
  regional <- merge(production[Scenario == id & Carrier == "H2", .(Region, Production)], local, by = "Region", all.x = TRUE)
  regional <- merge(regional, net, by = "Region", all.x = TRUE)
  setnafill(regional, fill = 0, cols = c(use_fields, "NetTrade"))
  regional[, UseTotal := rowSums(.SD), .SDcols = use_fields]
  regional
}
data <- rbindlist(lapply(setNames(ids, scenario_keys), case_regional), idcol = "Scenario")
world <- data[, .(Production = sum(Production)), by = Scenario]
stopifnot(nrow(data) == length(PSM_WORLD_REGIONS) * length(ids), !anyDuplicated(data[, .(Scenario, Region)]))

# PANEL A: REGIONAL USE, TRADE AND PRODUCTION SHARES ---------------------------
region_order <- fig3_hydrogen_region_order(production)
regions <- region_order[[target_scenarios[[order_scenario]]]]
panel_regions <- if (combined_synfuel) region_order[unname(target_scenarios)] else
  rep(list(regions), length(scenario_keys))
names(panel_regions) <- scenario_keys
plot_fields <- c(use_fields, "NetTrade")
if (combined_synfuel) {
  data[, Synfuel := SyntheticLiquid + SyntheticMethane]
  plot_fields <- c("Direct", "Ammonia", "Synfuel", "NetTrade")
}
use <- melt(data, id.vars = c("Scenario", "Region"), measure.vars = plot_fields,
            variable.name = "Category", value.name = "Amount")
use[, Category := factor(Category, levels = plot_fields)]
data[, `:=`(BarTop = UseTotal + pmax(NetTrade, 0), BarBottom = pmin(NetTrade, 0))]
y_limits <- 1.07 * c(min(data$BarBottom), max(data$BarTop))
case_limits <- setNames(rep(list(y_limits), length(scenario_keys)), scenario_keys)
case_limits[["Default"]][2L] <- 20

# Keep the production denominator at all 31 regions for both figure versions.
production_shares <- data[order(-Production, Region), {
  major <- seq_len(pie_n)
  .(Region = c(Region[major], "Other"),
    Production = c(Production[major], sum(Production[-major])))
}, by = Scenario]
production_shares[, Share := Production / world$Production[match(Scenario, world$Scenario)]]
stopifnot(pie_n < length(regions),
          all(production_shares[, .N, by = Scenario]$N == pie_n + 1L),
          all(abs(production_shares[, sum(Share), by = Scenario]$V1 - 1) < 1e-12))

# SCENARIO PANELS -------------------------------------------------------------
synfuel_color <- CARRIER_COLORS[["Synfuel"]]
colors <- c(Direct = unname(CARRIER_COLORS["Hydrogen"]), Ammonia = unname(CARRIER_COLORS["Ammonia"]),
            SyntheticLiquid = synfuel_color, SyntheticMethane = "#743261", Synfuel = synfuel_color,
            NetTrade = "#AD8797")
labels <- c(Direct = "Direct H2 use", Ammonia = "Ammonia",
            SyntheticLiquid = "Synthetic liquids (FT)", SyntheticMethane = "Synthetic methane",
            Synfuel = "Synfuel", NetTrade = "Net H2 exports")
panel <- function(scenario, selected_regions) {
  regional_use <- use[Scenario == scenario & Region %chin% selected_regions]
  regional_use[, Region := factor(Region, levels = selected_regions)]
  dense_axis <- length(selected_regions) > 10L
  limits <- case_limits[[scenario]]
  breaks <- if (scenario == "Default") seq(0, 20, by = 5) else scales::breaks_pretty(n = 6)
  p <- ggplot(regional_use, aes(.data$Region, .data$Amount, fill = .data$Category)) +
    geom_col(width = if (dense_axis) .82 else .68,
             colour = "white", linewidth = .1, position = position_stack(reverse = TRUE)) +
    geom_hline(yintercept = 0, colour = "grey35", linewidth = .3) +
    scale_fill_manual(values = colors[plot_fields], labels = labels[plot_fields], limits = plot_fields, drop = FALSE) +
    scale_x_discrete(limits = selected_regions, expand = expansion(add = .7)) +
    scale_y_continuous(breaks = breaks, limits = limits, expand = expansion()) +
    labs(x = NULL, y = "Hydrogen use and trade (EJ/yr)", fill = NULL) +
    MyTheme + theme(
      plot.margin = margin(4, 5, 3, 4),
      panel.grid.major.y = element_line(colour = "#E6E6E6", linewidth = .22),
      axis.text.x = if (dense_axis) {
        element_text(size = 6.0, angle = 90, vjust = .5, hjust = 1, margin = margin(t = 2))
      } else {
        element_text(size = 7.0, angle = 0, vjust = 1, hjust = .5, margin = margin(t = 3))
      },
      axis.text.y = element_text(size = 7.4, margin = margin(r = 4)),
      axis.title.y = element_text(size = 8, margin = margin(r = 5)),
      axis.ticks.length = grid::unit(1.15, "mm"),
      legend.position = "bottom", legend.text = element_text(size = 7.3),
      legend.key.width = grid::unit(3.0, "mm"), legend.key.height = grid::unit(3.0, "mm"),
      legend.margin = margin(0, 0, 0, 0)
    ) + guides(fill = guide_legend(nrow = 1, byrow = TRUE))
  if (combined_synfuel) {
    return(p + facet_wrap(vars(.data$Scenario)) +
             theme(strip.text.x = element_text(size = 8.5, face = "bold", hjust = 0,
                                               margin = margin(t = 3, b = 3, l = 22))))
  }
  p + annotate("text", x = selected_regions[2L], y = limits[2L] - .12 * diff(limits),
               label = target_scenarios[[scenario]], hjust = 0, fontface = "bold", size = 3.2)
}

pie_colors <- c(CHN = "#D85750", USA = "#477DC0", XE15 = "#369E96", IND = "#E58C36",
                XME = "#8A71BA", XLM = "#CD629A", THA = "#818747", IDN = "#D5AB31",
                BRA = "#67A458", CAN = "#87664D", Other = "#D1D1D1")
pie_names <- c(CHN = "China", USA = "United States", XE15 = "EU-15", IND = "India",
               XME = "Middle East", XLM = "Other Latin America", THA = "Thailand", IDN = "Indonesia",
               BRA = "Brazil", CAN = "Canada", Other = "Other")
extra_regions <- setdiff(unique(production_shares$Region), names(pie_colors))
pie_colors <- c(pie_colors, setNames(grDevices::hcl.colors(length(extra_regions), "Dark 3"), extra_regions))
pie_names <- c(pie_names, setNames(extra_regions, extra_regions))
production_panel <- function(scenario) {
  sectors <- production_shares[Scenario == scenario]
  sectors[, End := pi / 2 - 2 * pi * cumsum(Share)]
  sectors[, Start := shift(End, fill = pi / 2)]
  wedges <- sectors[, {
    arc <- seq(Start, End, length.out = max(3L, ceiling(150 * Share)))
    .(X = c(0, cos(arc)), Y = c(0, sin(arc)))
  }, by = Region]
  sectors[, `:=`(X = cos((Start + End) / 2), Y = sin((Start + End) / 2),
                 RegionName = unname(pie_names[Region]))]
  sectors[, Side := ifelse(X < 0, -1, 1)]
  sectors[order(Y), LabelY := if (.N == 1L) Y else seq(-.97, .97, length.out = .N), by = Side]
  sectors[, Justification := ifelse(Side < 0, 1, 0)]
  total <- world[Scenario == scenario, Production]

  ggplot() +
    geom_polygon(data = wedges, aes(X, Y, group = Region, fill = Region),
                 colour = "white", linewidth = .32) +
    geom_segment(data = sectors, aes(x = X, y = Y, xend = Side * 1.28, yend = LabelY),
                 colour = "grey35", linewidth = .23) +
    geom_text(data = sectors, aes(x = Side * 1.32, y = LabelY,
                                 label = RegionName, hjust = Justification), size = 2.88) +
    annotate("text", x = 0, y = 1.27, label = sprintf("Total %.2f EJ/yr", total), size = 3.6) +
    scale_fill_manual(values = pie_colors, guide = "none") +
    coord_fixed(xlim = c(-4.15, 3.1), ylim = c(-1.13, 1.53), expand = FALSE) +
    theme_void() + theme(plot.margin = margin(0, 0, 0, 0))
}

panels <- setNames(Map(panel, scenario_keys, panel_regions), scenario_keys)
for (scenario in scenario_keys) {
  selected_regions <- panel_regions[[scenario]]
  built <- ggplot_build(panels[[scenario]])
  expected <- data[Scenario == scenario][match(selected_regions, Region)]
  segments <- as.data.table(built$data[[1L]])
  drawn <- segments[, .(Top = max(ymax), Bottom = min(ymin)), by = x][order(x)]
  stopifnot(identical(built$layout$panel_scales_x[[1L]]$get_limits(), selected_regions), nrow(drawn) == length(selected_regions),
            all(abs(drawn$Top - expected$BarTop) < 1e-8), all(abs(drawn$Bottom - expected$BarBottom) < 1e-8))
  if (combined_synfuel) {
    drawn_synfuel <- segments[fill == synfuel_color][order(x), ymax - ymin]
    expected_synfuel <- abs(expected$SyntheticLiquid + expected$SyntheticMethane)
    stopifnot(length(drawn_synfuel) == length(selected_regions), all(abs(drawn_synfuel - expected_synfuel) < 1e-8))
  }
  if (scenario == "Default") {
    y_scale <- built$layout$panel_scales_y[[1L]]
    stopifnot(y_scale$get_limits()[2L] == 20, identical(as.numeric(y_scale$get_breaks()), seq(0, 20, by = 5)))
  }
}
legend_a <- get_plot_component(panels[[1L]], "^guide-box-bottom$")
stopifnot(inherits(legend_a, "gtable"))
if (combined_synfuel) {
  wide_legend_a <- get_plot_component(panels[[1L]] + theme(legend.text = element_text(size = 7.7)),
                                      "^guide-box-bottom$")
  stopifnot(inherits(wide_legend_a, "gtable"))
}
# Place the pie above the low-volume bars, in the same plotting area.
inset_x <- c(12.9, 31.65)
inset_y <- c(5, 30)
use_rows <- lapply(scenario_keys, function(scenario) {
  limits <- case_limits[[scenario]]
  pie_y <- limits[1L] + (inset_y - y_limits[1L]) / diff(y_limits) * diff(limits)
  stopifnot(all(data[Scenario == scenario & Region %chin% panel_regions[[scenario]][13:31]]$BarTop < pie_y[1L]))
  panels[[scenario]] +
    annotation_custom(ggplotGrob(production_panel(scenario)),
                      xmin = inset_x[1], xmax = inset_x[2], ymin = pie_y[1L], ymax = pie_y[2L]) +
    theme(legend.position = "none")
})

# PANEL B: SCENARIO-ALIGNED SHARE COMPARISON -----------------------------------
panel_widths <- c(6.25, 2.60)
figure_height <- 7.10
combined_heights <- c(6.42, .34, .04)
out <- file.path(project, "output", "Fig3")
assemble_fig3 <- function(share_plot) {
  aligned <- align_plots(plotlist = c(use_rows, share_plot$rows), align = "h", axis = "tb")
  shared_legend_row <- !is.null(share_plot$wide_legend)
  column_a <- assemble_fig3_column(head(aligned, length(scenario_keys)),
                                    if (!shared_legend_row) legend_a, "a")
  column_b <- assemble_fig3_column(tail(aligned, length(scenario_keys)),
                                    if (!shared_legend_row) share_plot$legend, "b")
  body <- plot_grid(column_a, column_b, nrow = 1, rel_widths = panel_widths)
  if (!shared_legend_row) return(body)
  # a Regional use | b Production shares
  #      A single row for both legends
  legend_items <- plot_grid(wide_legend_a, share_plot$wide_legend, nrow = 1, rel_widths = c(.48, .52))
  legend <- ggdraw() + draw_plot(legend_items, x = .055, width = .89)
  plot_grid(body, legend, NULL, ncol = 1, rel_heights = combined_heights)
}

if (combined_synfuel) {
  share_plot <- build_combined_synfuel_share(annual, production, region_order)
  figure <- assemble_fig3(share_plot)
  if (!check_only) {
    dir.create(out, recursive = TRUE, showWarnings = FALSE)
    panel_a <- assemble_fig3_column(use_rows, legend_a, "a")
    ggsave(file.path(out, "Fig3a.png"), panel_a,
           width = panel_widths[1L], height = figure_height, units = "in", dpi = 300,
           device = ragg::agg_png, bg = "white")
    ggsave(file.path(out, "Fig3b.png"), standalone_share_panel(share_plot),
           width = panel_widths[2L], height = figure_height, units = "in", dpi = 300,
           device = ragg::agg_png, bg = "white")
    ggsave(file.path(out, "Fig3.png"), figure,
           width = sum(panel_widths), height = sum(combined_heights), units = "in", dpi = 300,
           device = ragg::agg_png, bg = "white")
  }
} else {
  top_counts <- c(4L, 5L)
  concentration_by_count <- setNames(lapply(top_counts, function(top_n) {
    summarise_concentration(production, fig3_carrier_labels, regions, top_n)
  }), top_counts)
  share_axis_min <- concentration_axis_min(concentration_by_count)
  panel_a <- assemble_fig3_column(use_rows, legend_a, "a")
  versions <- setNames(lapply(top_counts, function(top_n) {
    concentration <- concentration_by_count[[as.character(top_n)]]
    share_plot <- build_share_rows(concentration, fig3_carrier_labels, top_n, share_axis_min,
                                   sprintf("Top %d hydrogen producers", top_n))
    list(panel_b = standalone_share_panel(share_plot), figure = assemble_fig3(share_plot))
  }), top_counts)
  if (!check_only) {
    dir.create(out, recursive = TRUE, showWarnings = FALSE)
    ggsave(file.path(out, "Fig3a_legacy_separate_synfuel.png"), panel_a, width = panel_widths[1L], height = figure_height,
           units = "in", dpi = 300, device = ragg::agg_png, bg = "white")
    for (top_n in top_counts) {
      version <- versions[[as.character(top_n)]]
      suffix <- if (top_n == 4L) "_legacy_separate_synfuel" else "_top5_legacy_separate_synfuel"
      ggsave(file.path(out, paste0("Fig3b", suffix, ".png")), version$panel_b,
             width = panel_widths[2L], height = figure_height, units = "in", dpi = 300, device = ragg::agg_png, bg = "white")
      ggsave(file.path(out, paste0("Fig3", suffix, ".png")), version$figure,
             width = sum(panel_widths), height = figure_height, units = "in", dpi = 300, device = ragg::agg_png, bg = "white")
    }
  }
}
