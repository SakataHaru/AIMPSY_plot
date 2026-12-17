# FIGURE 2: GLOBAL POWER, CAPACITY, CONVERSION  ------------------
local_aimt_main <- file.path(Sys.getenv("USERPROFILE"), "OneDrive - Kyoto University",
                             "My work", "AIM-Tech", "output", "2611251712", "main")
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[[1L]])
code <- dirname(normalizePath(script, winslash = "/"))
source(file.path(code, "figure_data.R"))
aimt_main <- Sys.getenv("AIMPSY_FIG2_AIMT_MAIN", unset = if (dir.exists(local_aimt_main)) local_aimt_main else aimt_main)
has_aimt <- nzchar(aimt_main)
for (file in c("fig1/fig1_d.R", "fig2/fig2_a.R", "fig2/fig2_b.R", "fig2/fig2_d.R")) {
  source(file.path(report, "code", file))
}
status <- read_status()
style_order <- c("H2", "ELE", "SYF")
SCENARIO_COLORS <- setNames(SCENARIO_COLORS[style_order], names(target_scenarios))
SCENARIO_SHAPES <- setNames(SCENARIO_SHAPES[style_order], names(target_scenarios))

# RENDER GENERATION HISTORY BY FUEL AND CCS STATUS -----------------------------
generation_spec <- read_psm()
stopifnot(all(vapply(ids,function(id) all(seq(2020,2050,5) %in% generation_spec$Year[generation_spec$Scenario==id]),logical(1))))
# The shared renderer uses the IAMC table and the names / order in the crosswalk.
data <- list(psm_iamc=generation_spec,aimt_iamc=NULL,variable_specs=NULL,metadata=list(scenario_map=target_scenarios))
generation <- make_fig1_d(data, include_losses = FALSE)
generation_base <- generation$data %>% select(ScenarioKey, Year, Legend, Value)
base_levels <- levels(generation_base$Legend)
base_scale <- generation$scales$get_scales("fill")
base_colors <- base_scale$palette(length(base_levels))

# Use the detailed ele_map.gms series, including coal-biomass and hydrogen cofiring.
# Oil has no CCS technology in this model run's reporting map.
generation_ccs_spec <- tibble::tribble(
  ~Variable,                        ~Fuel,      ~WithCCS,
  "Sec_Ene_Ele_Oil_wo_CCS",          "Oil",       FALSE,
  "Sec_Ene_Ele_Coa_wo_CCS",          "Coal",      FALSE,
  "Sec_Ene_Ele_Coa_Bio_Cof_wo_CCS",  "Coal",      FALSE,
  "Sec_Ene_Ele_Coa_Hyd_Cof",         "Coal",      FALSE,
  "Sec_Ene_Ele_Coa_w_CCS",           "Coal",      TRUE,
  "Sec_Ene_Ele_Coa_Bio_Cof_w_CCS",   "Coal",      TRUE,
  "Sec_Ene_Ele_Gas_wo_CCS",          "Gas",       FALSE,
  "Sec_Ene_Ele_Gas_Hyd_Cof",         "Gas",       FALSE,
  "Sec_Ene_Ele_Gas_w_CCS",           "Gas",       TRUE,
  "Sec_Ene_Ele_Bio_wo_CCS",          "Biomass",   FALSE,
  "Sec_Ene_Ele_Bio_w_CCS",           "Biomass",   TRUE
)
ccs_colors <- c(Coal="#4B5563", Gas="#AA850F", Biomass="#4F862D")
ccs_keys <- generation_ccs_spec %>% distinct(Fuel, WithCCS) %>%
  mutate(Legend=paste(.data$Fuel, if_else(.data$WithCCS, "w/ CCS", "w/o CCS")),
         Color=if_else(.data$WithCCS, unname(ccs_colors[.data$Fuel]), unname(base_colors[.data$Fuel])))
split_generation <- generation_spec %>%
  filter(.data$Region %in% PSM_WORLD_REGIONS, .data$Year %in% seq(2020, 2050, by=5)) %>%
  inner_join(scenario_crosswalk(data), by="Scenario") %>%
  inner_join(generation_ccs_spec, by="Variable") %>%
  group_by(.data$ScenarioKey, .data$Year, .data$Fuel, .data$WithCCS) %>%
  summarise(Value=sum(.data$Value), .groups="drop")
split_totals <- split_generation %>% group_by(.data$ScenarioKey, .data$Year, .data$Fuel) %>%
  summarise(SplitValue=sum(.data$Value), .groups="drop") %>%
  full_join(generation_base %>% filter(.data$Legend %in% ccs_keys$Fuel) %>% rename(Fuel=Legend),
            by=c("ScenarioKey", "Year", "Fuel"))
stopifnot(all(abs(coalesce(split_totals$SplitValue, 0) - coalesce(split_totals$Value, 0)) < 1e-8))

# Missing rows in the annual GDX represent zero generation. Leave zero-only series out of the legend.
active_ccs_keys <- split_generation %>% filter(.data$Value>0) %>% distinct(Fuel, WithCCS) %>%
  inner_join(ccs_keys, by=c("Fuel", "WithCCS")) %>% arrange(.data$WithCCS)
split_groups <- split(active_ccs_keys$Legend, active_ccs_keys$Fuel)
expand_generation_legend <- function(labels) {
  unlist(lapply(labels, function(label) {
    if (label %in% ccs_keys$Fuel) split_groups[[label]] else label
  }), use.names=FALSE)
}
split_panel_data <- generation_base %>% transmute(ScenarioKey, Year, Fuel=as.character(.data$Legend)) %>%
  inner_join(active_ccs_keys, by="Fuel", relationship="many-to-many") %>%
  left_join(split_generation, by=c("ScenarioKey", "Year", "Fuel", "WithCCS")) %>%
  transmute(ScenarioKey, Year, Legend, Value=coalesce(.data$Value, 0))
generation$data <- generation_base %>% filter(!(.data$Legend %in% ccs_keys$Fuel)) %>%
  mutate(Legend=as.character(.data$Legend)) %>% bind_rows(split_panel_data) %>%
  mutate(Legend=factor(.data$Legend, levels=expand_generation_legend(base_levels)))
generation <- suppressMessages(generation + scale_fill_manual(
  values=c(base_colors, setNames(active_ccs_keys$Color, active_ccs_keys$Legend)),
  breaks=expand_generation_legend(base_scale$breaks), drop=FALSE
))
checks <- generation$data %>% filter(.data$Year==2050,.data$Value>0) %>% group_by(.data$ScenarioKey) %>% summarise(EJ=sum(.data$Value))
stopifnot(identical(as.character(checks$ScenarioKey),names(target_scenarios)),all(is.finite(checks$EJ)))
print(as.data.frame(checks))
print(as.data.frame(filter(split_generation, .data$Year==2050, .data$WithCCS)))
generation <- generation + labs(y="Generation (EJ/yr)") +
  theme(axis.title.y=element_text(size=8.5,margin=margin(r=6)),
        axis.text.x=element_text(size=6.5),axis.text.y=element_text(size=6.5))
cowplot::set_null_device("agg")
legend <- get_plot_component(generation + theme(legend.position="right",legend.key.height=grid::unit(2.65,"mm"),
                                                legend.key.width=grid::unit(3.3,"mm"),legend.text=element_text(size=7.2),
                                                legend.margin=margin(0,0,0,0)),"guide-box-right")
generation_panel <- plot_grid(generation+theme(legend.position="none",plot.margin=margin(2,2,1,3)),legend,
                              nrow=1,rel_widths=c(.81,.19))

# EQUIPMENT CAPACITY WITH A SHARED VERTICAL SCENARIO LEGEND ---------------------
capacity <- make_fig2_a(data)
capacity_legend <- get_plot_component(capacity +
  guides(color=guide_legend(ncol=1),shape=guide_legend(ncol=1)) +
  theme(legend.position="right",legend.box="vertical",legend.direction="vertical",
        legend.key.height=grid::unit(4,"mm"),legend.margin=margin(0,0,0,0)),"guide-box-right")
capacity_panel <- plot_grid(capacity+theme(legend.position="none"),capacity_legend,
                            nrow=1,rel_widths=c(.86,.14))

# HYDROGEN CONVERSION WITH WIDE FACETS AND A SHARED CARRIER LEGEND ---------------
cases <- setNames(lapply(ids, read_primary_case, demand = !has_aimt, capacity = TRUE), ids)
conversion_x <- 2.5
conversion_result <- read_figure_conversion(data, status, cases, conversion_x = conversion_x,
                                            contiguous_conversion = TRUE)
conversion <- conversion_result$plot
primary <- conversion_result$primary
conversion$layers <- Filter(function(layer) !inherits(layer$geom,"GeomText"),conversion$layers)
flow_palette <- c(FIG2_FLOW_COLORS,"Cracked H2"="#D73027")
flow_order <- c("Hydrogen","Ammonia","Synfuel","Cracked H2","Loss","Other")
flow_labels <- c(Hydrogen="H2",Ammonia="NH3",Synfuel="Synfuel",
                 "Cracked H2"="H2 from NH3",Loss="Loss",Other="Other")
conversion <- suppressMessages(conversion +
  scale_fill_manual(values=flow_palette,breaks=flow_order,labels=flow_labels,limits=flow_order,drop=FALSE) +
  scale_x_continuous(breaks=c(1,conversion_x,4),labels=c("Production","Conversion","Use"),
                     limits=c(.75,4.25),expand=c(0,0))) +
  labs(y="Energy flow (EJ/yr)",fill=NULL) +
  theme(strip.text.x=element_text(size=8,face="bold"),axis.text.x=element_text(size=7),
        axis.text.y=element_text(size=7),axis.title.y=element_text(size=8,margin=margin(r=6)),
        plot.margin=margin(1,2,0,4))
conversion_legend <- get_plot_component(conversion +
  guides(fill=guide_legend(nrow=1,byrow=TRUE,override.aes=list(alpha=1))) +
  theme(legend.position="bottom",legend.key.height=grid::unit(3.2,"mm"),legend.key.width=grid::unit(3.2,"mm"),
        legend.text=element_text(size=7.1),legend.margin=margin(0,0,0,0)),"guide-box-bottom")
stopifnot(inherits(conversion_legend, "gtable"))
conversion_panel <- plot_grid(conversion + theme(legend.position="none"), conversion_legend,
                             ncol=1,rel_heights=c(.90,.10))

# WORLD TRANSMISSION CAPACITY -------------------------------------------------
transmission <- make_fig2_b(primary, include_within_r31 = TRUE)
capacity_by_scope <- attr(transmission, "fig2_b_physical_capacity") %>%
  group_by(.data$Scenario) %>%
  summarise(WithinTW = sum(.data$CapacityGW[!.data$AcrossR31]) / 1000,
            AcrossTW = sum(.data$CapacityGW[.data$AcrossR31]) / 1000,
            TotalTW = sum(.data$CapacityGW) / 1000, .groups = "drop")
stopifnot(all(abs(capacity_by_scope$TotalTW - capacity_by_scope$WithinTW - capacity_by_scope$AcrossTW) < 1e-10))
print(as.data.frame(capacity_by_scope))
transmission <- transmission + labs(title=NULL,y="Transmission capacity (TW)") +
  scale_x_discrete(labels=scenario_short) +
  theme(axis.text.x=element_text(angle=0,hjust=.5,size=6.8),axis.text.y=element_text(size=7),
        plot.margin=margin(8,8,6,8))

# ASSEMBLE THE FOUR PANELS --------------------------------
generation_panel <- tag_panel(generation_panel, "a")
capacity_panel <- tag_panel(capacity_panel, "b")
transmission_panel <- tag_panel(transmission, "c")
conversion_panel <- tag_panel(conversion_panel, "d")
bottom <- plot_grid(transmission_panel, conversion_panel, nrow = 1, rel_widths = c(.245, .755))
figure <- plot_grid(generation_panel, capacity_panel, bottom,
                    ncol = 1, rel_heights = c(537, 494, 606))
if (!check_only) {
  out <- file.path(project, "output", "Fig2")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  ggsave(file.path(out, "Fig2a.png"), generation_panel, width = 2055, height = 537, units = "px", dpi = 300, device = ragg::agg_png, bg = "white")
  ggsave(file.path(out, "Fig2b.png"), capacity_panel, width = 2055, height = 494, units = "px", dpi = 300, device = ragg::agg_png, bg = "white")
  ggsave(file.path(out, "Fig2c.png"), transmission_panel, width = 503, height = 606, units = "px", dpi = 300, device = ragg::agg_png, bg = "white")
  ggsave(file.path(out, "Fig2d.png"), conversion_panel, width = 1552, height = 606, units = "px", dpi = 300, device = ragg::agg_png, bg = "white")
  ggsave(file.path(out, "Fig2.png"), figure, width = 2055, height = 1637, units = "px", dpi = 300, device = ragg::agg_png, bg = "white")
}
