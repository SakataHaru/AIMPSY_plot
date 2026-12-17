# PLOT SETTINGS ---------------------------------------------------------------
diagnostic_run <- "2612071114"
year <- 2050L
target_scenarios <- c(Default = "NPi500-Def", Lim = "NPi500-LimCCS_bio", ZF = "NPi500-ZF2050")
power_cases <- c(XME = "Middle East", XLM = "Other Latin America", IND = "India")
trade_cases <- c(IND = "India", XLM = "Other Latin America", XE15 = "EU-15", XME = "Middle East")

# SAVED REGIONAL AND NODE-LEVEL RESULTS ---------------------------------------
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[[1L]])
code <- dirname(normalizePath(script, winslash = "/"))
legacy_flags <- c("--legacy", "--options", "--network-draft")
if (!any(legacy_flags %in% commandArgs(TRUE))) {
  entry <- if ("--with-carbon" %in% commandArgs(TRUE)) "plot_Fig6_regional_operation.R" else "plot_Fig6_trade_supply.R"
  source(file.path(code, entry))
  quit(save = "no")
}
suppressPackageStartupMessages({library(data.table); library(ggplot2); library(cowplot)})
project <- dirname(code)
final_report <- normalizePath(file.path(project, "../.."), winslash = "/")
workspace <- dirname(dirname(final_report))
geo <- file.path(workspace, "AIMPSY_plot", "IntermReport", "data")
diagnostics <- file.path(final_report, "analysis", paste0("results_", diagnostic_run), "output")
out <- file.path(project, "output", "Fig6")
check_only <- "--check-only" %in% commandArgs(TRUE)
network_draft <- "--network-draft" %in% commandArgs(TRUE)
cowplot::set_null_device("agg")

report_lines <- function(name) readLines(file.path(diagnostics, paste0(name, "_", year, ".txt")), warn = FALSE)
report_data <- function(lines, pattern, width) {
  found <- grep(pattern, lines)
  stopifnot(length(found) >= 2L)
  rows <- strsplit(trimws(grep("^ *[0-9]+: ", lines[seq.int(found[1L] + 1L, found[2L] - 1L)], value = TRUE)), " +")
  if (is.null(width)) return(rows)
  do.call(rbind, rows[lengths(rows) == width])
}
case_factor <- function(ids) factor(names(target_scenarios)[match(ids, target_scenarios)], levels = names(target_scenarios))
scenario <- names(target_scenarios)
regional_lines <- report_lines("region_typology")
r <- report_data(regional_lines, "^ +Scenario +R31 +Generation +VRE", 21L)
n <- report_data(regional_lines, "^ +Scenario +R31 +PowerStatus +FuelStatus .*Net_H2 +Net_NH3 +Net_SYF$", NULL)
regional <- data.table(Case = case_factor(r[, 2]), Region = r[, 3], Generation = as.numeric(r[, 4]),
                       VRE = as.numeric(r[, 5]), AC2 = as.numeric(r[, 6]), Electrolysis = as.numeric(r[, 7]),
                       DAC = as.numeric(r[, 8]), Demand = as.numeric(r[, 14]), Production = as.numeric(r[, 17]))
net <- rbindlist(lapply(n, function(row) data.table(Case = case_factor(row[2]), Region = row[3],
  NetPower = as.numeric(row[length(row) - 3L]), NetH2 = as.numeric(row[length(row) - 2L]),
  NetNH3 = as.numeric(row[length(row) - 1L]), NetFT = as.numeric(tail(row, 1L)))))
regional <- merge(regional, net, by = c("Case", "Region"))
stopifnot(nrow(regional) == 93L, !anyDuplicated(regional[, .(Case, Region)]), !anyNA(regional),
          all(regional[, uniqueN(Region), by = Case]$V1 == 31L))
solar_wind <- report_data(report_lines("power_resources"), "^ +Scenario +R31 +SolarEJ +WindEJ", 7L)
generation <- data.table(Case = case_factor(solar_wind[, 2]), Region = solar_wind[, 3],
                         Solar = as.numeric(solar_wind[, 4]), Wind = as.numeric(solar_wind[, 5]))
sites <- fread(file.path(diagnostics, paste0("r272_hub_sites_", year, ".csv")))
routes <- fread(file.path(diagnostics, paste0("r272_hub_routes_", year, ".csv")))
sites[, Case := case_factor(Scenario)]
routes[, Case := case_factor(Scenario)]
stopifnot(nrow(sites) == 177L, !anyNA(sites$Case), !anyNA(routes$Case))

# COMMON PANEL FORMATTING -----------------------------------------------------
theme_set(theme_minimal(base_size = 9.5) + theme(
  panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = "grey91", linewidth = .25),
  strip.text = element_text(face = "bold"), plot.title = element_text(face = "bold", size = 10.5),
  plot.subtitle = element_text(size = 8.4, colour = "grey30"), legend.position = "bottom",
  legend.title = element_blank(), plot.margin = margin(4, 7, 4, 7)))
zero <- geom_vline(xintercept = 0, colour = "grey55", linewidth = .3)
load_colours <- c(AC2 = "#6D8FAC", Electrolysis = "#8658A5", DAC = "#CF875B")
load_names <- c(AC2 = "External electricity load", Electrolysis = "Electrolysis", DAC = "Direct air capture")
case_colours <- c(Default = "#D92B25", Lim = "#DDA600", ZF = "#2779AE")
as_panel <- function(panel, letter) plot_grid(panel, labels = letter, label_size = 12, label_x = .003, label_y = 1,
                                            hjust = 0, vjust = 1)

# OPTION 1: REGIONAL ELECTRICITY IMPLICATIONS ----------------------------------
load <- melt(regional, id.vars = c("Region", "Case"), measure.vars = names(load_colours),
             variable.name = "Use", value.name = "Energy")
change_load <- merge(load[Case != scenario[1]], load[Case == scenario[1], .(Region, Use, Base = Energy)],
                     by = c("Region", "Use"))
change_load[, Change := Energy - Base]
region_order <- change_load[Use == "Electrolysis", .(Largest = max(Change)), by = Region][order(Largest), Region]
change_load[, Region := factor(Region, levels = region_order)]
change_load[, Comparison := factor(paste(Case, "vs", scenario[1]), levels = paste(scenario[-1], "vs", scenario[1]))]
stopifnot(nrow(change_load) == 186L)
power_a <- ggplot(change_load, aes(Use, Region, fill = Change)) + geom_tile(colour = "white", linewidth = .18) +
  facet_grid(cols = vars(Comparison)) + scale_x_discrete(labels = c(AC2 = "External load", Electrolysis = "Electrolysis", DAC = "DAC")) +
  scale_fill_gradient2(low = "#23689C", mid = "#F7F7F6", high = "#AC4778", midpoint = 0,
                        transform = scales::pseudo_log_trans(sigma = .7), breaks = c(-10, -3, 0, 3, 10, 25)) +
  guides(fill = guide_colourbar(title = "Change (EJ/yr)", title.position = "left", barwidth = grid::unit(64, "mm"))) +
  labs(title = "Change in electricity use across 31 regions", x = NULL, y = NULL) +
  theme(panel.grid = element_blank(), axis.text.y = element_text(size = 6.8), legend.title = element_text(size = 8))

power_panels <- function(regions) {
  focus_power <- merge(regional[Region %chin% names(regions)], generation, by = c("Case", "Region"))
  stopifnot(nrow(focus_power) == 3L * length(regions), all(abs(focus_power$Solar + focus_power$Wind - focus_power$VRE) < 1e-4))
  focus_power[, `:=`(Place = factor(regions[Region], levels = unname(regions)),
                     Other = pmax(0, Generation - Solar - Wind))]
  load_focus <- melt(focus_power, id.vars = c("Place", "Case"), measure.vars = names(load_colours),
                   variable.name = "Part", value.name = "EJ")
  supply_focus <- melt(focus_power, id.vars = c("Place", "Case"), measure.vars = c("Solar", "Wind", "Other", "NetPower"),
                     variable.name = "Part", value.name = "EJ")
  uses <- ggplot(load_focus, aes(EJ, Case, fill = Part)) + geom_col(width = .68) +
  facet_grid(rows = vars(Place), switch = "y") + scale_fill_manual(values = load_colours, labels = load_names) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(title = "Selected electricity uses", x = "EJ/yr", y = NULL) +
  theme(strip.text.y.left = element_text(angle = 0, size = 7))
  supply <- ggplot(supply_focus, aes(EJ, Case, fill = Part)) + zero + geom_col(width = .68) +
  facet_grid(rows = vars(Place)) +
  scale_fill_manual(values = c(Solar = "#F3A45E", Wind = "#6299B5", Other = "#B6B8BB", NetPower = "#295E6E"),
                    labels = c(Solar = "Solar", Wind = "Wind", Other = "Other generation", NetPower = "Net power imports")) +
  guides(fill = guide_legend(nrow = 2)) + labs(title = "Generation and net power imports", x = "EJ/yr", y = NULL) +
  theme(strip.text.y = element_blank())
  # Selected electricity uses | generation and net power imports.
  plot_grid(uses, supply, nrow = 1, align = "h", axis = "tb")
}
power_b <- power_panels(power_cases)
# All-R31 changes / case studies (electricity uses | supply).
option1 <- plot_grid(as_panel(power_a, "a"), as_panel(power_b, "b"), ncol = 1, rel_heights = c(1.27, 1))

# OPTION 2: REGIONAL SYNTHETIC-LIQUID BALANCES ---------------------------------
trade <- dcast(regional[Case %in% scenario[-1]], Region ~ Case, value.var = c("Demand", "Production", "NetFT"))
trade[, `:=`(Demand = get(paste0("Demand_", scenario[3])) - get(paste0("Demand_", scenario[2])),
             Production = get(paste0("Production_", scenario[3])) - get(paste0("Production_", scenario[2])),
             Net = get(paste0("NetFT_", scenario[3])) - get(paste0("NetFT_", scenario[2])))]
trade[, Gap := Production - Demand]
trade[, Place := factor(trade_cases[Region], levels = rev(unname(trade_cases)))]
trade_colours <- c(Production = "#16847D", Demand = "#C67446", Net = "#26343A")
trade_labels <- trade[!is.na(Place)]
trade_labels[, `:=`(LabelX = Demand + c(0.13, 0.10, 0.12, 0.09), LabelY = Production + c(.15, .12, .14, -.17))]
trade_a <- ggplot(trade, aes(Demand, Production)) + zero + geom_hline(yintercept = 0, colour = "grey65", linewidth = .28) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey45", linewidth = .36) +
  geom_point(colour = "#9DA8AF", size = 2) + geom_point(data = trade_labels, colour = "#245B6B", size = 2.7) +
  geom_text(data = trade_labels, aes(LabelX, LabelY, label = Place), size = 2.65, hjust = 0, colour = "#245B6B") +
  scale_x_continuous(limits = c(-2.1, 2.1)) + scale_y_continuous(limits = c(-1.95, 1.95)) +
  labs(title = "Regional changes in synthetic-liquid production and demand", subtitle = "ZeroFossil minus Lim across all 31 regions",
       x = "Change in demand (EJ/yr)", y = "Change in production (EJ/yr)")
trade_parts <- melt(trade_labels[, .(Place, Production, Demand = -Demand)], id.vars = "Place", variable.name = "Term", value.name = "EJ")
trade_b <- ggplot(trade_parts, aes(EJ, Place, fill = Term)) + zero + geom_col(width = .6) +
  geom_point(data = trade_labels, aes(Net, Place), inherit.aes = FALSE, colour = trade_colours[["Net"]], shape = 18, size = 3.4) +
  scale_fill_manual(values = trade_colours, labels = c(Production = "Production change", Demand = "Minus demand change")) +
  labs(title = "What moved regional net exports?", subtitle = "Diamonds show the change in net exports from transport links",
       x = "ZeroFossil minus Lim (EJ/yr)", y = NULL)

carbon_lines <- report_lines("power_resources")
actual <- carbon_lines[seq.int(match("actual", trimws(carbon_lines)) + 1L, match("caps", trimws(carbon_lines)) - 1L)]
rows <- strsplit(trimws(grep("^ *[0-9]+: ", actual, value = TRUE)), " +")
heads <- do.call(rbind, rows[lengths(rows) == 6L])
tails <- do.call(rbind, rows[lengths(rows) == 4L])
heads <- heads[heads[, 2L] %in% target_scenarios, , drop = FALSE]
tails <- tails[!tails[, 2L] %in% target_scenarios, , drop = FALSE]
stopifnot(nrow(heads) == 30L, identical(heads[, 1L], tails[, 1L]))
carbon <- data.table(Case = case_factor(heads[, 2L]), Region = heads[, 3L],
                     DAC = as.numeric(heads[, 4L]), Biomass = as.numeric(heads[, 5L]), Fossil = as.numeric(tails[, 2L]))
h2 <- fread(file.path(diagnostics, paste0("fig3_hydrogen_r31_", year, ".csv")))
h2[, Case := factor(Scenario, levels = scenario)]
inputs <- merge(h2[, .(Case, Region, SyntheticLiquid, SyntheticMethane)], carbon, by = c("Case", "Region"))[
  Case %in% scenario[-1] & Region %chin% names(trade_cases)]
inputs[, Place := factor(trade_cases[Region], levels = unname(trade_cases))]
stopifnot(nrow(inputs) == 8L, !anyNA(inputs), all(abs(inputs$DAC + inputs$Biomass + inputs$Fossil -
  71.5 * .73 * inputs$SyntheticLiquid - 56.1 * .77 * inputs$SyntheticMethane) < .01))
input_panel <- function(columns, colours, labels, title, unit, show_regions = FALSE) {
  values <- melt(inputs, id.vars = c("Place", "Case"), measure.vars = columns, variable.name = "Source", value.name = "Amount")
  ggplot(values, aes(Amount, Case, fill = Source)) + geom_col(width = .65) +
    facet_grid(rows = vars(Place), switch = "y") + scale_fill_manual(values = colours, labels = labels) +
    labs(title = title, x = unit, y = NULL) +
    theme(strip.text.y.left = if (show_regions) element_text(angle = 0, size = 7) else element_blank())
}
trade_c <- plot_grid(
  input_panel(c("SyntheticLiquid", "SyntheticMethane"), c(SyntheticLiquid = "#A74EC7", SyntheticMethane = "#4E2D68"),
              c(SyntheticLiquid = "FT liquids", SyntheticMethane = "Methanation"), "Hydrogen inputs", "EJ-H2/yr", TRUE),
  input_panel(c("DAC", "Biomass", "Fossil"), c(DAC = "#699DC4", Biomass = "#599475", Fossil = "#888B8C"),
              c(DAC = "Air", Biomass = "Biogenic", Fossil = "Fossil"), "Regional carbon pool", "Mt CO2/yr"),
  nrow = 1, align = "h", axis = "tb")
# Regional changes / balance contributions / hydrogen and carbon inputs.
option2 <- plot_grid(as_panel(trade_a, "a"), as_panel(trade_b, "b"), as_panel(trade_c, "c"),
                     ncol = 1, rel_heights = c(.93, .69, 1.15))

# REVISED FIGURE: REGIONAL TRADE BALANCES / ELECTRICITY USE AND SUPPLY --------
revised_a <- trade_b + labs(title = "Regional changes in synthetic-liquid net exports")
revised_b <- power_panels(trade_cases)
# Trade balances for four regions / same regions' electricity uses and supply.
revised <- plot_grid(as_panel(revised_a, "a"), as_panel(revised_b, "b"), ncol = 1, rel_heights = c(.72, 1.65))

# OPTION 3: CO-LOCATION AND WITHIN-REGION DIVISION OF LABOUR -------------------
# Each product independently gets first claim on the entire local H2 supply.
# The resulting lower bounds cannot be added across products.
conversion <- melt(sites[, .(Case, R31, N, Available = H2Primary + RecoveredH2,
                             Ammonia = H2ToNH3, `FT liquids` = H2ToSYF)],
                   id.vars = c("Case", "R31", "N", "Available"), variable.name = "Product", value.name = "H2")
conversion[, Shortfall := pmax(H2 - Available, 0)]
bound <- conversion[, .(Share = sum(Shortfall) / sum(H2), Total = sum(H2)), by = .(Case, R31, Product)]
bound <- bound[Total >= .01]
bound[, Place := factor(c(XME = "Middle East", XE15 = "EU-15", CHN = "China")[R31],
                        levels = c("Middle East", "EU-15", "China"))]
stopifnot(all(bound$Share >= 0 & bound$Share <= 1), uniqueN(bound$R31) == 3L)
sites_a <- ggplot(bound, aes(Case, Share, colour = Product, shape = Product)) +
  geom_point(position = position_dodge(width = .25), size = 2.6) + facet_grid(cols = vars(Place)) +
  scale_colour_manual(values = c(Ammonia = "#6348A1", `FT liquids` = "#C95BD0")) +
  scale_shape_manual(values = c(Ammonia = 16, `FT liquids` = 17)) +
  scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
  labs(title = "Minimum hydrogen that must come from another model node",
       subtitle = "Share of conversion inputs, calculated independently for each product", x = NULL, y = "Minimum non-local share")

shapes <- jsonlite::fromJSON(file.path(geo, "nodes_centroid.geojson"), simplifyVector = FALSE)$features
nodes <- rbindlist(lapply(shapes, function(f) data.table(N = f$properties$N_PSY,
  x = f$properties$centroid_x, y = f$properties$centroid_y)))
borders <- rbindlist(lapply(seq_along(shapes), function(i) {
  g <- shapes[[i]]$geometry
  parts <- if (g$type == "Polygon") list(g$coordinates) else g$coordinates
  rbindlist(lapply(seq_along(parts), function(j) {
    xy <- do.call(rbind, lapply(parts[[j]][[1L]], unlist))
    data.table(x = xy[, 1L], y = xy[, 2L], Group = paste(i, j, cumsum(c(0, abs(diff(xy[, 1L])) > 180))))
  }))
}))
case_map <- scenario[3L]
types <- c(Power = "Power", H2 = "H2 pipeline")
network_colours <- c(Power = "#207A92", `H2 pipeline` = "#945380")
network_types <- c(Power = "dashed", `H2 pipeline` = "solid")
map_region <- function(region, x_limits, y_limits, named_nodes, label_x, label_y, title, model_case = case_map,
                       key_links = NULL) {
  in_view <- nodes[x >= x_limits[1] & x <= x_limits[2] & y >= y_limits[1] & y <= y_limits[2]]
  point <- merge(sites[Case == model_case & R31 %chin% region], in_view, by = "N")
  regional_links <- routes[Case == model_case & OriginRegion %chin% region & DestinationRegion %chin% region &
                             Origin %chin% in_view$N & Destination %chin% in_view$N & Mode %chin% names(types)]
  links <- regional_links[Sent >= .10]
  links <- merge(links, in_view[, .(Origin = N, x, y)], by = "Origin")
  links <- merge(links, in_view[, .(Destination = N, x1 = x, y1 = y)], by = "Destination")
  links[, Link := unname(types[Mode])]
  study_nodes <- in_view[match(names(named_nodes), N)]
  stopifnot(nrow(links) > 0L, identical(study_nodes$N, names(named_nodes)))
  study_nodes[, `:=`(Label = unname(named_nodes), lx = label_x, ly = label_y)]
  subtitle <- NULL
  if (!is.null(key_links)) {
    selected <- regional_links[key_links, on = c("Mode", "Origin", "Destination")]
    stopifnot(nrow(selected) == nrow(key_links))
    values <- fifelse(is.na(selected$Sent) | selected$Sent < .01, "<0.01", sprintf("%.2f", selected$Sent))
    subtitle <- paste(paste(selected$Caption, values), collapse = "  |  ")
  }
  extent <- borders[, .(xmin = min(x), xmax = max(x), ymin = min(y), ymax = max(y)), by = Group][
    xmax >= x_limits[1] & xmin <= x_limits[2] & ymax >= y_limits[1] & ymin <= y_limits[2], Group]
  ggplot() + geom_polygon(data = borders[Group %chin% extent], aes(x, y, group = Group),
                           fill = "grey96", colour = "grey80", linewidth = .23) +
    geom_curve(data = links[Link == "Power"], aes(x, y, xend = x1, yend = y1, linewidth = Sent, colour = Link, linetype = Link),
               curvature = .12, alpha = .78, arrow = grid::arrow(length = grid::unit(1.25, "mm"))) +
    geom_curve(data = links[Link == "H2 pipeline"], aes(x, y, xend = x1, yend = y1, linewidth = Sent, colour = Link, linetype = Link),
               curvature = -.12, alpha = .87, arrow = grid::arrow(length = grid::unit(1.25, "mm"))) +
    geom_point(data = point[Electrolysis >= .05], aes(x, y, size = Electrolysis, shape = "Electrolysis"),
               colour = "#303A40", fill = "white", stroke = .48) +
    geom_point(data = point[H2ToNH3 >= .05], aes(x + .24, y - .15, shape = "Ammonia"), size = 2.1,
               colour = "#6348A1", fill = "#6348A1", stroke = .45) +
    geom_point(data = point[H2ToSYF >= .05], aes(x - .24, y + .15, shape = "FT liquids"), size = 2.3,
               colour = "#A336A9", fill = "#D979DD", stroke = .45) +
    geom_segment(data = study_nodes, aes(x, y, xend = lx, yend = ly), colour = "grey40", linewidth = .24) +
    geom_label(data = study_nodes, aes(lx, ly, label = Label), size = 2.45,
               label.size = 0, label.padding = grid::unit(.6, "mm"), fill = "white") +
    scale_colour_manual(values = network_colours, limits = names(network_colours)) +
    scale_linetype_manual(values = network_types, limits = names(network_types)) +
    scale_shape_manual(values = c(Electrolysis = 21, Ammonia = 22, `FT liquids` = 24)) +
    scale_size_area(max_size = 5.6, limits = c(0, max(sites$Electrolysis))) +
    scale_linewidth_continuous(range = c(.24, 1.22), limits = c(0, max(routes$Sent)), transform = "sqrt") +
    coord_quickmap(xlim = x_limits, ylim = y_limits, expand = FALSE) +
    labs(title = paste(title, model_case, sep = " | "), subtitle = subtitle) + theme_void(base_size = 9) +
    theme(plot.title = element_text(face = "bold", hjust = .1), plot.subtitle = element_text(size = 7, hjust = .1),
          legend.position = "none", plot.margin = margin(3, 4, 3, 4))
}
europe <- map_region("XE15", c(-13, 19), c(34, 59),
                     c(`GBR-XX` = "United Kingdom", `FRA-XX` = "France", `ESP-XX` = "Spain"),
                     c(-7, 9, -8), c(56, 47, 38), "Western Europe")
china <- map_region("CHN", c(102, 126), c(29, 50),
                    c(`CHN-NM` = "Inner Mongolia", `CHN-HE` = "Hebei", `CHN-SD` = "Shandong"),
                    c(107, 120.8, 122.7), c(46, 40, 34), "Northern China")
map_key <- ggdraw() + draw_label("Power (dashed blue)    H2 pipeline (solid mauve)    Flows in EJ/yr",
                                    x = .5, y = .72, size = 8) +
  draw_label("Electrolysis (circle area)    Ammonia (square)    FT liquids (triangle)",
             x = .5, y = .27, size = 8)
# Product-specific lower bounds / regional maps side by side / common key.
sites_maps <- plot_grid(as_panel(europe, "b"), as_panel(china, "c"), nrow = 1)
option3 <- plot_grid(as_panel(sites_a, "a"), sites_maps, map_key,
                     ncol = 1, rel_heights = c(1, 1.13, .22))

# REGIONAL MAP PLATE: MATCHED LIM AND ZF PANELS --------------------------------
regional_maps <- lapply(scenario[-1L], function(model_case) list(
  map_region("XE15", c(-13, 19), c(34, 59), c(`GBR-XX` = "United Kingdom", `FRA-XX` = "France", `ESP-XX` = "Spain"),
             c(-7, 9, -8), c(56, 47, 38), "Western Europe", model_case,
             data.table(Mode = c("Power", "H2"), Origin = "GBR-XX", Destination = "FRA-XX",
                        Caption = c("UK to France power", "H2"))),
  map_region("CHN", c(102, 126), c(29, 50), c(`CHN-NM` = "Inner Mongolia", `CHN-HE` = "Hebei", `CHN-SD` = "Shandong"),
             c(107, 120.8, 122.7), c(46, 40, 34), "Northern China", model_case,
             data.table(Mode = c("Power", "H2"), Origin = "CHN-NM", Destination = "CHN-HE",
                        Caption = c("Inner Mongolia to Hebei power", "H2"))),
  map_region(c("XME", "XNF"), c(23, 65), c(10, 37),
             c(`EGY-XX` = "Egypt", `SAU-XX` = "Saudi Arabia", `ARE-XX` = "UAE", `OMN-XX` = "Oman"),
             c(25, 39, 58.5, 61.5), c(30, 18, 29, 17), "Middle East and Egypt", model_case,
             data.table(Mode = c("Power", "H2"), Origin = c("SAU-XX", "OMN-XX"), Destination = c("EGY-XX", "ARE-XX"),
                        Caption = c("Saudi Arabia to Egypt power", "Oman to UAE H2")))
))
# Each row uses matching map bounds (Lim | ZF), with a common key below.
map_rows <- Map(function(lim, zf) plot_grid(lim, zf, nrow = 1), regional_maps[[1]], regional_maps[[2]])
regional_plate <- plot_grid(plotlist = c(map_rows, list(map_key)), ncol = 1, rel_heights = c(1, 1, 1, .16))

# NETWORK DRAFT: GLOBAL FLOWS / EXPORT HUBS / WITHIN-REGION INFRASTRUCTURE -----
if (network_draft) {
  methods <- c(pipeline_h2 = "H2 pipeline", rail_nh3 = "NH3 rail", ship_nh3 = "NH3 ship", ship_liq_synliq = "Synthetic liquids ship")
  method_colors <- c("H2 pipeline" = "#AD89AF", "NH3 rail" = "#74458A", "NH3 ship" = "#553768", "Synthetic liquids ship" = "#CE51E8")
  f <- report_data(report_lines("diagnostics"), "^ +Tech +Gross +CrossR31 +Scenario$", 5L)
  flows <- data.table(Case = case_factor(f[, 5]), Tech = f[, 2], Gross = as.numeric(f[, 3]), Cross = as.numeric(f[, 4]))[
    Tech %chin% names(methods)]
  stopifnot(nrow(flows) == 12L, !anyNA(flows), all(flows$Gross + 1e-6 >= flows$Cross))
  flows[, `:=`(Mode = factor(methods[Tech], levels = unname(methods)), Family = fifelse(Tech == "pipeline_h2", "Hydrogen", "Products"),
               `Within R31` = pmax(0, Gross - Cross), `Across R31` = Cross)]
  flow_chart <- melt(flows, id.vars = c("Case", "Mode", "Family"), measure.vars = c("Within R31", "Across R31"),
                     variable.name = "Scope", value.name = "EJ")
  totals <- flow_chart[, .(EJ = sum(EJ)), by = .(Case, Scope, Family)]
  stopifnot(all(abs(totals[Scope == "Across R31" & Family == "Products"][order(Case)]$EJ - c(2.95, 13.74, 14.60)) < .01))
  network_a <- ggplot(flow_chart, aes(Family, EJ, fill = Mode)) + geom_col(width = .66) +
    geom_text(data = totals, aes(Family, EJ, label = sprintf("%.1f", EJ)), inherit.aes = FALSE, vjust = -.45, size = 2.6) +
    facet_grid(rows = vars(Scope), cols = vars(Case), switch = "y") +
    scale_fill_manual(values = method_colors) + scale_y_continuous(expand = expansion(mult = c(0, .17))) +
    labs(title = "Fuel transport within and across R31 boundaries", x = NULL, y = "Gross flow (EJ/yr)") +
    theme(strip.text.y.left = element_text(angle = 0), panel.grid.major.x = element_blank())

  # Across-boundary gross sends + gross sends by neighbours is G; net imports
  # use loss-adjusted receipts. (G + net imports)/2 is an upper bound on receipts.
  power_gross <- data.table(Case = case_factor(r[, 2]), Region = r[, 3], AcrossPower = as.numeric(r[, 10]))
  exporters <- merge(regional, power_gross, by = c("Case", "Region"))[
    NetNH3 > .05 | NetFT > .05]
  stopifnot(nrow(exporters) > 0, all(-exporters$NetH2 <= .001), all(exporters$AcrossPower + exporters$NetPower >= -1e-6))
  hub_names <- c(XME = "Middle East", XE15 = "EU-15", XLM = "Other Latin America", BRA = "Brazil", CHN = "China")
  hubs <- exporters[Case %in% scenario[-1L] & Region %chin% names(hub_names)]
  stopifnot(setequal(hubs$Region, names(hub_names)), all(hubs$Electrolysis > 0))
  hubs[, `:=`(Place = factor(hub_names[Region], levels = rev(unname(hub_names))),
              PowerBound = pmax(AcrossPower + NetPower, 0) / (2 * Electrolysis), H2Import = -NetH2)]
  supply_chart <- melt(hubs, id.vars = c("Case", "Place"), measure.vars = c("H2Import", "PowerBound"),
                       variable.name = "Metric", value.name = "Raw")
  supply_chart[, `:=`(Value = fifelse(Metric == "PowerBound", 100 * Raw, Raw),
                       Row = as.integer(Place) + fifelse(Case == scenario[2L], .15, -.15),
                       Metric = factor(Metric, levels = c("H2Import", "PowerBound"),
                        labels = c("Net H2 imports (EJ/yr)", "Power import ceiling (% of electrolysis load)")))]
  network_b <- ggplot(supply_chart, aes(Value, Row, colour = Case, shape = Case)) + zero +
    geom_point(size = 2.8) + scale_y_continuous(breaks = seq_along(levels(hubs$Place)), labels = levels(hubs$Place)) +
    facet_grid(cols = vars(Metric), scales = "free_x") +
    scale_colour_manual(values = case_colours) + scale_shape_manual(values = c(Lim = 17, ZF = 16)) +
    labs(title = "Cross-boundary inputs for selected product exporters",
         subtitle = "Negative H2 values indicate net exports", x = NULL, y = NULL)

  # Western Europe (ZF) | northern China (ZF), with a common key.
  network_c <- plot_grid(plot_grid(regional_maps[[2L]][[1L]], regional_maps[[2L]][[2L]], nrow = 1), map_key,
                         ncol = 1, rel_heights = c(1, .15))
  # Global transport by scope / selected exporters / two examples of node-level infrastructure.
  network_figure <- plot_grid(as_panel(network_a, "a"), as_panel(network_b, "b"), as_panel(network_c, "c"),
                              ncol = 1, rel_heights = c(1.0, .78, 1.05))
  print(totals[Scope == "Across R31"][order(Case, Family)])
  print(hubs[, .(Case, Region, H2Import, PowerBound)])
  if (!check_only) {
    dir.create(out, recursive = TRUE, showWarnings = FALSE)
    ggsave(file.path(out, "Fig6_network_draft.png"), network_figure, width = 176, height = 235, units = "mm", dpi = 300, device = ragg::agg_png, bg = "white")
    ggsave(file.path(out, "Fig6a_network_draft.png"), network_a, width = 176, height = 82, units = "mm", dpi = 300, device = ragg::agg_png, bg = "white")
    ggsave(file.path(out, "Fig6b_network_draft.png"), network_b, width = 176, height = 65, units = "mm", dpi = 300, device = ragg::agg_png, bg = "white")
    ggsave(file.path(out, "Fig6c_network_draft.png"), network_c, width = 176, height = 88, units = "mm", dpi = 300, device = ragg::agg_png, bg = "white")
  }
}

# DRAFT PNG EXPORT -------------------------------------------------------------
if (!check_only && !network_draft) {
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  ggsave(file.path(out, "Fig6_revised.png"), revised, width = 176, height = 184, units = "mm", dpi = 300, device = ragg::agg_png, bg = "white")
  ggsave(file.path(out, "Fig6a_revised.png"), revised_a, width = 176, height = 62, units = "mm", dpi = 300, device = ragg::agg_png, bg = "white")
  ggsave(file.path(out, "Fig6b_revised.png"), revised_b, width = 176, height = 122, units = "mm", dpi = 300, device = ragg::agg_png, bg = "white")
  ggsave(file.path(out, "Fig6_regional_maps.png"), regional_plate, width = 176, height = 221, units = "mm", dpi = 300, device = ragg::agg_png, bg = "white")
  ggsave(file.path(out, "Fig6_maps_europe.png"), plot_grid(map_rows[[1]], map_key, ncol = 1, rel_heights = c(1, .15)), width = 176, height = 78, units = "mm", dpi = 300, device = ragg::agg_png, bg = "white")
  ggsave(file.path(out, "Fig6_maps_china.png"), plot_grid(map_rows[[2]], map_key, ncol = 1, rel_heights = c(1, .15)), width = 176, height = 78, units = "mm", dpi = 300, device = ragg::agg_png, bg = "white")
  ggsave(file.path(out, "Fig6_maps_middle_east.png"), plot_grid(map_rows[[3]], map_key, ncol = 1, rel_heights = c(1, .15)), width = 176, height = 78, units = "mm", dpi = 300, device = ragg::agg_png, bg = "white")
}
if (!check_only && "--options" %in% commandArgs(TRUE)) {
  ggsave(file.path(out, "Fig6_option1.png"), option1, width = 176, height = 240, units = "mm", dpi = 300, device = ragg::agg_png, bg = "white")
  ggsave(file.path(out, "Fig6_option2.png"), option2, width = 176, height = 224, units = "mm", dpi = 300, device = ragg::agg_png, bg = "white")
  ggsave(file.path(out, "Fig6_option3.png"), option3, width = 176, height = 148, units = "mm", dpi = 300, device = ragg::agg_png, bg = "white")
  standalone <- list(option1a = power_a, option1b = power_b, option2a = trade_a, option2b = trade_b,
                     option2c = trade_c, option3a = sites_a, option3b = europe, option3c = china)
  for (panel in names(standalone)) {
    ggsave(file.path(out, paste0("Fig6_", panel, ".png")), standalone[[panel]], width = 176,
           height = 122, units = "mm", dpi = 300, device = ragg::agg_png, bg = "white")
  }
}
