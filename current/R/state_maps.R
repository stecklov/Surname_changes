## state_maps.R
## Choropleth maps of name-change rates by Social Security state
## 6 maps: 3 outcomes × 2 (raw, origin-adjusted)
##
## Outcomes:
##   1. English-hiding (ethnicity_hiding + pre_hidden)
##   2. Ethnic-retaining (ethnicity_retaining)
##   3. Any change (mismatch)
##
## Adjustment: residualize on origin FE, add back grand mean

library(data.table)
library(usmap)
library(ggplot2)

dt <- fread("data/many_countries_classified.csv")

## drop Ireland (no classification) and unclassified changes
dt <- dt[origin != "Ireland" & change_type != "unclassified_change"]

## outcome indicators
dt[, hiding    := as.integer(change_type %in% c("ethnicity_hiding", "pre_hidden"))]
dt[, retaining := as.integer(change_type == "ethnicity_retaining")]
## mismatch already exists as 0/1

## origin factor for adjustment
dt[, origin_fac := factor(origin)]

## minimum N per state
MIN_N <- 100

## ============================================================
## Compute state-level rates (raw and origin-adjusted)
## ============================================================

outcomes <- list(
    list(var = "hiding",    label = "English-hiding changes"),
    list(var = "retaining", label = "Ethnic-retaining changes"),
    list(var = "mismatch",  label = "Any name change")
)

state_data <- list()

for (oc in outcomes) {
    v <- oc$var

    ## --- raw rate ---
    raw <- dt[, .(rate = 100 * mean(get(v)), N = .N), by = socstate_string]
    raw <- raw[N >= MIN_N]
    setnames(raw, "socstate_string", "state")

    ## --- origin-adjusted rate ---
    ## residualize outcome on origin, then aggregate
    grand_mean <- 100 * mean(dt[[v]])
    m <- lm(as.formula(paste(v, "~ origin_fac")), data = dt)
    dt[, resid_tmp := residuals(m)]
    adj <- dt[, .(rate = grand_mean + 100 * mean(resid_tmp), N = .N),
              by = socstate_string]
    adj <- adj[N >= MIN_N]
    setnames(adj, "socstate_string", "state")
    dt[, resid_tmp := NULL]

    state_data[[paste0(v, "_raw")]] <- raw
    state_data[[paste0(v, "_adj")]] <- adj
}

## ============================================================
## Plotting
## ============================================================

## Single palette for all maps: each map scales to its own range
## YlOrRd (yellow → orange → red): low = cool/pale, high = hot/dark
pal <- c("#FFFFCC", "#FEB24C", "#F03B20", "#BD0026")

library(sf)

make_map <- function(dat, title, group_borders = NULL) {
    ## usmap needs "state" column with full state names
    p <- plot_usmap(data = dat, values = "rate", regions = "states",
                    exclude = c("PR", "GU", "VI", "AS"),
                    linewidth = 0.15, color = "grey70") +
        scale_fill_gradientn(
            colours = pal,
            name = "%",
            na.value = "grey85"
        ) +
        labs(title = title) +
        theme(
            legend.position = "right",
            plot.title = element_text(size = 11, face = "bold", hjust = 0.5),
            legend.title = element_text(size = 9),
            legend.text = element_text(size = 8)
        )
    ## overlay thick region/division borders
    if (!is.null(group_borders)) {
        p <- p + geom_sf(data = group_borders,
                         fill = NA, color = "black", linewidth = 0.9,
                         inherit.aes = FALSE)
    }
    p
}

## ============================================================
## Panel figure: 3 rows × 2 columns
## ============================================================

pad <- function(r) c(floor(r[1]), ceiling(r[2]))

p1 <- make_map(state_data$hiding_raw,    "English-hiding — Raw")
p2 <- make_map(state_data$hiding_adj,    "English-hiding — Origin-adjusted")
p3 <- make_map(state_data$retaining_raw, "Ethnic-retaining — Raw")
p4 <- make_map(state_data$retaining_adj, "Ethnic-retaining — Origin-adjusted")
p5 <- make_map(state_data$mismatch_raw,  "Any name change — Raw")
p6 <- make_map(state_data$mismatch_adj,  "Any name change — Origin-adjusted")

library(patchwork)

combined <- (p1 | p2) / (p3 | p4) / (p5 | p6) +
    plot_annotation(
        title = "Name-change rates by state of SS-5 application, 1936–1970",
        subtitle = paste0("States with N < ", MIN_N, " shown in grey"),
        theme = theme(
            plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
            plot.subtitle = element_text(size = 10, hjust = 0.5, color = "grey40")
        )
    )

ggsave("figures/state_maps_panel.pdf", combined,
       width = 14, height = 16, device = cairo_pdf)
cat("Wrote figures/state_maps_panel.pdf\n")

## ============================================================
## Also save individual maps as separate PDFs
## ============================================================

maps <- list(
    list(d = state_data$hiding_raw,    f = "state_map_hiding_raw.pdf",
         t = "English-hiding changes — Raw rate"),
    list(d = state_data$hiding_adj,    f = "state_map_hiding_adj.pdf",
         t = "English-hiding changes — Origin-adjusted"),
    list(d = state_data$retaining_raw, f = "state_map_retaining_raw.pdf",
         t = "Ethnic-retaining changes — Raw rate"),
    list(d = state_data$retaining_adj, f = "state_map_retaining_adj.pdf",
         t = "Ethnic-retaining changes — Origin-adjusted"),
    list(d = state_data$mismatch_raw,  f = "state_map_mismatch_raw.pdf",
         t = "Any name change — Raw rate"),
    list(d = state_data$mismatch_adj,  f = "state_map_mismatch_adj.pdf",
         t = "Any name change — Origin-adjusted")
)

for (m in maps) {
    p <- make_map(m$d, m$t)
    ggsave(paste0("figures/", m$f), p, width = 8, height = 5, device = cairo_pdf)
    cat("Wrote figures/", m$f, "\n")
}

## ============================================================
## REGION-LEVEL MAPS
## ============================================================
## Census regions and divisions: assign to each state, compute
## region-level rates, then paint every state by its region's value

region_lookup <- data.table(
    state = c(
        ## Northeast — New England
        "Connecticut", "Maine", "Massachusetts", "New Hampshire",
        "Rhode Island", "Vermont",
        ## Northeast — Mid-Atlantic
        "New Jersey", "New York", "Pennsylvania",
        ## Midwest — East North Central
        "Illinois", "Indiana", "Michigan", "Ohio", "Wisconsin",
        ## Midwest — West North Central
        "Iowa", "Kansas", "Minnesota", "Missouri", "Nebraska",
        "North Dakota", "South Dakota",
        ## South — South Atlantic
        "Delaware", "District of Columbia", "Florida", "Georgia",
        "Maryland", "North Carolina", "South Carolina", "Virginia",
        "West Virginia",
        ## South — East South Central
        "Alabama", "Kentucky", "Mississippi", "Tennessee",
        ## South — West South Central
        "Arkansas", "Louisiana", "Oklahoma", "Texas",
        ## West — Mountain
        "Arizona", "Colorado", "Idaho", "Montana", "Nevada",
        "New Mexico", "Utah", "Wyoming",
        ## West — Pacific
        "Alaska", "California", "Hawaii", "Oregon", "Washington"
    ),
    division = c(
        rep("New England", 6),
        rep("Mid-Atlantic", 3),
        rep("East North Central", 5),
        rep("West North Central", 7),
        rep("South Atlantic", 9),
        rep("East South Central", 4),
        rep("West South Central", 4),
        rep("Mountain", 8),
        rep("Pacific", 5)
    ),
    region = c(
        rep("Northeast", 9),
        rep("Midwest", 12),
        rep("South", 17),
        rep("West", 13)
    )
)

## Build region/division boundary overlays by dissolving state polygons
library(dplyr)
states_sf <- us_map(regions = "states")
states_sf <- merge(states_sf, region_lookup, by.x = "full", by.y = "state",
                   all.x = TRUE)

region_borders <- states_sf |>
    group_by(region) |>
    summarise(geometry = st_union(geometry), .groups = "drop")

division_borders <- states_sf |>
    group_by(division) |>
    summarise(geometry = st_union(geometry), .groups = "drop")

## merge region info onto individual-level data
dt <- merge(dt, region_lookup, by.x = "socstate_string", by.y = "state",
            all.x = TRUE)

## --- Region-level (4 regions) ---
region_data <- list()
for (oc in outcomes) {
    v <- oc$var
    ## raw
    raw <- dt[!is.na(region), .(rate = 100 * mean(get(v)), N = .N), by = region]
    ## origin-adjusted
    grand_mean <- 100 * mean(dt[[v]], na.rm = TRUE)
    m <- lm(as.formula(paste(v, "~ origin_fac")), data = dt)
    dt[, resid_tmp := residuals(m)]
    adj <- dt[!is.na(region), .(rate = grand_mean + 100 * mean(resid_tmp), N = .N),
              by = region]
    dt[, resid_tmp := NULL]
    region_data[[paste0(v, "_raw")]] <- raw
    region_data[[paste0(v, "_adj")]] <- adj
}

## --- Division-level (9 divisions) ---
division_data <- list()
for (oc in outcomes) {
    v <- oc$var
    raw <- dt[!is.na(division), .(rate = 100 * mean(get(v)), N = .N), by = division]
    grand_mean <- 100 * mean(dt[[v]], na.rm = TRUE)
    m <- lm(as.formula(paste(v, "~ origin_fac")), data = dt)
    dt[, resid_tmp := residuals(m)]
    adj <- dt[!is.na(division), .(rate = grand_mean + 100 * mean(resid_tmp), N = .N),
              by = division]
    dt[, resid_tmp := NULL]
    division_data[[paste0(v, "_raw")]] <- raw
    division_data[[paste0(v, "_adj")]] <- adj
}

## Helper: expand region/division rates to state-level for usmap
expand_to_states <- function(agg_dt, group_col) {
    merged <- merge(region_lookup, agg_dt,
                    by.x = group_col, by.y = group_col, all.x = TRUE)
    merged[, .(state, rate)]
}

## --- Region panel (4 regions × 3 outcomes × 2 adjustments) ---
r1 <- make_map(expand_to_states(region_data$hiding_raw, "region"),
               "English-hiding — Raw", region_borders)
r2 <- make_map(expand_to_states(region_data$hiding_adj, "region"),
               "English-hiding — Origin-adjusted", region_borders)
r3 <- make_map(expand_to_states(region_data$retaining_raw, "region"),
               "Ethnic-retaining — Raw", region_borders)
r4 <- make_map(expand_to_states(region_data$retaining_adj, "region"),
               "Ethnic-retaining — Origin-adjusted", region_borders)
r5 <- make_map(expand_to_states(region_data$mismatch_raw, "region"),
               "Any name change — Raw", region_borders)
r6 <- make_map(expand_to_states(region_data$mismatch_adj, "region"),
               "Any name change — Origin-adjusted", region_borders)

region_panel <- (r1 | r2) / (r3 | r4) / (r5 | r6) +
    plot_annotation(
        title = "Name-change rates by Census region, 1936–1970",
        theme = theme(
            plot.title = element_text(size = 14, face = "bold", hjust = 0.5)
        )
    )
ggsave("figures/region_maps_panel.pdf", region_panel,
       width = 14, height = 16, device = cairo_pdf)
cat("Wrote figures/region_maps_panel.pdf\n")

## --- Division panel (9 divisions) ---
d1 <- make_map(expand_to_states(division_data$hiding_raw, "division"),
               "English-hiding — Raw", division_borders)
d2 <- make_map(expand_to_states(division_data$hiding_adj, "division"),
               "English-hiding — Origin-adjusted", division_borders)
d3 <- make_map(expand_to_states(division_data$retaining_raw, "division"),
               "Ethnic-retaining — Raw", division_borders)
d4 <- make_map(expand_to_states(division_data$retaining_adj, "division"),
               "Ethnic-retaining — Origin-adjusted", division_borders)
d5 <- make_map(expand_to_states(division_data$mismatch_raw, "division"),
               "Any name change — Raw", division_borders)
d6 <- make_map(expand_to_states(division_data$mismatch_adj, "division"),
               "Any name change — Origin-adjusted", division_borders)

division_panel <- (d1 | d2) / (d3 | d4) / (d5 | d6) +
    plot_annotation(
        title = "Name-change rates by Census division, 1936–1970",
        theme = theme(
            plot.title = element_text(size = 14, face = "bold", hjust = 0.5)
        )
    )
ggsave("figures/division_maps_panel.pdf", division_panel,
       width = 14, height = 16, device = cairo_pdf)
cat("Wrote figures/division_maps_panel.pdf\n")

## --- Print region/division summary tables ---
cat("\n=== REGION-LEVEL SUMMARY ===\n")
for (v in c("hiding", "retaining", "mismatch")) {
    cat(sprintf("\n%s:\n", v))
    raw <- region_data[[paste0(v, "_raw")]][order(-N)]
    adj <- region_data[[paste0(v, "_adj")]][order(-N)]
    merged <- merge(raw, adj, by = "region", suffixes = c("_raw", "_adj"))
    cat(sprintf("  %-15s %6s %8s %8s\n", "Region", "N", "Raw%", "Adj%"))
    for (i in seq_len(nrow(merged))) {
        r <- merged[i]
        cat(sprintf("  %-15s %6d %8.1f %8.1f\n",
                    r$region, r$N_raw, r$rate_raw, r$rate_adj))
    }
}

cat("\n=== DIVISION-LEVEL SUMMARY ===\n")
for (v in c("hiding", "retaining", "mismatch")) {
    cat(sprintf("\n%s:\n", v))
    raw <- division_data[[paste0(v, "_raw")]][order(-N)]
    adj <- division_data[[paste0(v, "_adj")]][order(-N)]
    merged <- merge(raw, adj, by = "division", suffixes = c("_raw", "_adj"))
    cat(sprintf("  %-25s %6s %8s %8s\n", "Division", "N", "Raw%", "Adj%"))
    for (i in seq_len(nrow(merged))) {
        r <- merged[i]
        cat(sprintf("  %-25s %6d %8.1f %8.1f\n",
                    r$division, r$N_raw, r$rate_raw, r$rate_adj))
    }
}

## ============================================================
## Print summary table
## ============================================================
cat("\n=== STATE-LEVEL SUMMARY ===\n")
cat(sprintf("%-25s %6s %8s %8s %8s %8s %8s %8s\n",
            "State", "N",
            "Hide%", "HideAdj%",
            "Ret%", "RetAdj%",
            "Any%", "AnyAdj%"))
cat(strrep("-", 95), "\n")

## merge all rates
all_states <- Reduce(function(a, b) merge(a, b, by = "state", all = TRUE),
    list(
        state_data$hiding_raw[, .(state, N, hide_raw = round(rate, 1))],
        state_data$hiding_adj[, .(state, hide_adj = round(rate, 1))],
        state_data$retaining_raw[, .(state, ret_raw = round(rate, 1))],
        state_data$retaining_adj[, .(state, ret_adj = round(rate, 1))],
        state_data$mismatch_raw[, .(state, any_raw = round(rate, 1))],
        state_data$mismatch_adj[, .(state, any_adj = round(rate, 1))]
    )
)
all_states <- all_states[order(-N)]

for (i in seq_len(nrow(all_states))) {
    r <- all_states[i]
    cat(sprintf("%-25s %6d %8.1f %8.1f %8.1f %8.1f %8.1f %8.1f\n",
                r$state, r$N,
                r$hide_raw, r$hide_adj,
                r$ret_raw, r$ret_adj,
                r$any_raw, r$any_adj))
}
