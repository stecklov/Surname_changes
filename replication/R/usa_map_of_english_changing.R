## usa_map_of_english_changing.R
##
## Figure 2. Map of the English-changing rate by census division, showing that
## name changing was not evenly spread across the country.
##
## Input:   data/many_countries_classified.csv
## Output:  figures/usa_map_of_english_changing.pdf

library(data.table)
library(usmap)
library(sf)
library(dplyr)

## ============================================================
## Data
## ============================================================

dt <- fread("data/many_countries_classified.csv")
dt <- dt[!origin %in% c("Ireland", "Netherlands") & change_type != "unclassified_change"]
dt[, hiding := as.integer(change_type %in% c("english_changer", "pre_changer"))]

division_lookup <- data.table(
    state = c(
        "Connecticut", "Maine", "Massachusetts", "New Hampshire",
        "Rhode Island", "Vermont",
        "New Jersey", "New York", "Pennsylvania",
        "Illinois", "Indiana", "Michigan", "Ohio", "Wisconsin",
        "Iowa", "Kansas", "Minnesota", "Missouri", "Nebraska",
        "North Dakota", "South Dakota",
        "Delaware", "District of Columbia", "Florida", "Georgia",
        "Maryland", "North Carolina", "South Carolina", "Virginia",
        "West Virginia",
        "Alabama", "Kentucky", "Mississippi", "Tennessee",
        "Arkansas", "Louisiana", "Oklahoma", "Texas",
        "Arizona", "Colorado", "Idaho", "Montana", "Nevada",
        "New Mexico", "Utah", "Wyoming",
        "Alaska", "California", "Hawaii", "Oregon", "Washington"
    ),
    division = c(
        rep("New England", 6), rep("Mid-Atlantic", 3),
        rep("East North Central", 5), rep("West North Central", 7),
        rep("South Atlantic", 9), rep("East South Central", 4),
        rep("West South Central", 4), rep("Mountain", 8),
        rep("Pacific", 5)
    )
)

dt <- merge(dt, division_lookup, by.x = "socstate_string", by.y = "state",
            all.x = TRUE)

div_rates <- dt[!is.na(division),
                .(rate = 100 * mean(hiding), N = .N),
                by = division]

## ============================================================
## Build sf objects
## ============================================================

## State polygons (Albers projection, no AK/HI)
states_sf <- us_map(regions = "states",
                    exclude = c("AK", "HI", "PR", "GU", "VI", "AS"))
states_sf <- merge(states_sf, division_lookup,
                   by.x = "full", by.y = "state", all.x = TRUE)

## Merge rate onto each state (for fill color)
states_sf <- merge(states_sf, div_rates[, .(division, rate)],
                   by = "division", all.x = TRUE)

## Division borders (dissolved)
div_borders <- states_sf |>
    group_by(division) |>
    summarise(geometry = st_union(geometry), .groups = "drop")

## Division centroids for labels
div_centroids <- st_centroid(div_borders)
div_centroids <- merge(div_centroids, div_rates, by = "division")
coords <- st_coordinates(div_centroids)
div_centroids$x <- coords[, 1]
div_centroids$y <- coords[, 2]

## ============================================================
## Color ramp: yellow → orange → red
## ============================================================

make_colors <- function(rates, n = 256) {
    pal <- colorRampPalette(c("#FFFFCC", "#FEB24C", "#F03B20", "#BD0026"))
    cols <- pal(n)
    rng <- range(rates, na.rm = TRUE)
    idx <- round((rates - rng[1]) / (rng[2] - rng[1]) * (n - 1)) + 1
    cols[idx]
}

states_sf$fill_col <- make_colors(states_sf$rate)

## ============================================================
## Manual label nudges (in projected Albers coordinates)
## ============================================================

nudge <- data.frame(
    division = c("New England", "Mid-Atlantic", "East North Central",
                 "West North Central", "South Atlantic",
                 "East South Central", "West South Central",
                 "Mountain", "Pacific"),
    dx = c(250000, 0, 0, 0, 0, 0, 0, 0, -100000),
    dy = c(-10^5, 0, -200000, 0, 0, -10^5, -10^5, 0, 200000),
    stringsAsFactors = FALSE
)
div_centroids <- merge(div_centroids, nudge, by = "division", all.x = TRUE)
div_centroids$x <- div_centroids$x + div_centroids$dx
div_centroids$y <- div_centroids$y + div_centroids$dy

## ============================================================
## Plot
## ============================================================

cairo_pdf("figures/usa_map_of_english_changing.pdf", width = 10, height = 6.5)

par(mar = c(1, 1, 1, 1))

## state fills
plot(st_geometry(states_sf), col = states_sf$fill_col,
     border = "grey70", lwd = 0.3, main = "")

## division borders
plot(st_geometry(div_borders), add = TRUE,
     col = NA, border = "black", lwd = 2)

## percentage labels
text(div_centroids$x, div_centroids$y,
     labels = sprintf("%.1f%%", div_centroids$rate),
     cex = 1.2, font = 2)

## title
## title(main = "English-hiding name changes by Census division",
##       cex.main = 1.4, line = 1.5)
## mtext("Rate of ethnicity-hiding + pre-hidden changes, 1936–1970",
##       side = 3, line = 0.3, cex = 0.9, col = "grey40")

## color legend
## legend_rates <- seq(floor(min(div_rates$rate)),
##                     ceiling(max(div_rates$rate)), length.out = 5)
## legend_cols <- make_colors(legend_rates)
## legend("bottomright", inset = c(0.02, 0.02),
##        legend = sprintf("%.0f%%", legend_rates),
##        fill = legend_cols, border = NA,
##        title = "Rate", cex = 0.9, bty = "n")

dev.off()
cat("Wrote figures/usa_map_of_english_changing.pdf\n")
