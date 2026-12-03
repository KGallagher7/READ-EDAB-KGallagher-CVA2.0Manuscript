### plot additional metrics (directionality & shifts)
################
### set up
here::i_am('READ-EDAB-KGallagher-CVA2.0Manuscript/additional_metric_plots.R')

#load in data 
#CVA2.0 results
cva2_summary <- read.csv(here::here('READ-EDAB-KGallagher-CVA2.0Manuscript/data', 'cva_2_0_results_summary.csv'))
cva2_summary$Name <- cva2_summary$CommonName
cva2_summary$CommonName <- gsub(' ', '', cva2_summary$CommonName) 
dist_shifts <- read.csv(here::here('READ-EDAB-KGallagher-CVA2.0Manuscript/data', 'distribution_shifts_2_0.csv'))

#merge for functional groups 
cva2_dists <- merge(cva2_summary, dist_shifts, by = 'CommonName')

#CVA1.0 results 
cva1_summary <- read.csv(here::here('READ-EDAB-KGallagher-CVA2.0Manuscript/data', 'cva_1_0_results_summary.csv'))
cva1_summary$CommonName <- gsub(' ', '', cva1_summary$CommonName) 

#merge for previous ranks
cva2_dists <- merge(cva2_dists, cva1_summary[,c(1,10)], by = 'CommonName')

##############
##directionality 

#fix functional groups
cva2_summary$FunctionalGroup[cva2_summary$FunctionalGroup %in% c(
  "Elasmobranch", 
  "Elasmobranch/HMS", 
  "Pelagic Fish and Cephalopods/HMS"
)] <- "Elasmobranchs/HMS"

cva1_summary$FunctionalGroup[cva1_summary$FunctionalGroup %in% c(
  "Elasmobranch", 
  "Elasmobranch/HMS", 
  "Pelagic Fish and Cephalopods/HMS"
)] <- "Elasmobranchs/HMS"


# Map each FunctionalGroup to a single superscript letter
fg_letters <- c(
  "Benthic Invertebrates"        = "B",
  "Coastal Fish"                 = "C",
  "Elasmobranchs/HMS"            = "E",
  "Groundfish"                   = "G",
  "Pelagic Fish and Cephalopods" = "P"
)

# Helper to build Base R plotmath expressions: bold species name + regular superscript
# (Plotmath ignores font = 2, so bold() is applied inside bquote())
make_sup_labels <- function(names_vec, codes_vec) {
  as.expression(mapply(function(nm, cd) {
    bquote(bold(.(nm))^.(cd))
  }, names_vec, codes_vec, SIMPLIFY = FALSE))
}

tab <- table(cva2_summary$Directionality)

#pdf(here::here('READ-EDAB-KGallagher-CVA2.0Manuscript/figures',"Figure7_Directionality.pdf"), width=16, height=8)
png(here::here('READ-EDAB-KGallagher-CVA2.0Manuscript/figures',"Figure7_Directionality.png"), width=8, height=8, res = 300, units = 'in')

par(mar=c(5,4.5,2,2),mfrow = c(1,1))
bp <- barplot(tab[c(3,2,1)], 
              names = c( 'Positive', 'Neutral','Negative'), 
              col = c("#8CC63F", 'burlywood4' ,"#D32F2F"), 
              ylim = c(0, 25),
              xlab = "Directional Effect",
              ylab = "Number of Species", cex.axis = 1.2, cex.lab = 1.5)
box()

# Helper to draw superscripted species names inside a bar
draw_bar_labels <- function(dir_val, bar_x, bar_height, line_step = 0.95) {
  idx <- which(cva2_summary$Directionality == dir_val)
  if (length(idx) == 0) return()
  
  # Sort alphabetically
  idx <- idx[order(cva2_summary$Name[idx])]
  
  spp_names <- cva2_summary$Name[idx]
  spp_codes <- fg_letters[as.character(cva2_summary$FunctionalGroup[idx])]
  spp_expr  <- make_sup_labels(spp_names, spp_codes)
  
  # Step downward from just below the top of the bar
  y_seq <- seq(from = bar_height - 0.6, by = -line_step, length.out = length(idx))
  
  text(x = bar_x - 0.4, y = y_seq, labels = spp_expr, adj = c(0, 0.5), cex = 0.8)
}

# Draw the labels on each of the three bars
draw_bar_labels(dir_val =  1, bar_x = bp[1], bar_height = tab["1"])
draw_bar_labels(dir_val =  0, bar_x = bp[2], bar_height = tab["0"])
draw_bar_labels(dir_val = -1, bar_x = bp[3], bar_height = tab["-1"])

# 5. Update the legend to serve as the letter key
fg_levels <- levels(as.factor(cva2_summary$FunctionalGroup))
legend_labels <- paste0(fg_letters[fg_levels], " = ", fg_levels)

legend("topleft", 
       legend = legend_labels,
       bty = "n",
       ncol = 2,
       cex = 0.95)
dev.off()

##change - bicolor plot
## Right Panel: 3x3 Transition Grid with Species Names
plot(1, type = "n",
     xlim = c(-1.5, 1.5), ylim = c(-1.5, 1.5),
     xaxs = "i", yaxs = "i",
     xaxt = "n", yaxt = "n", xlab = "", ylab = "")

u <- par("usr")

# 1. Background shading
col_neg <- adjustcolor("#D32F2F", alpha.f = 0.1)
col_neu <- adjustcolor("burlywood4", alpha.f = 0.1)
col_pos <- adjustcolor("#8CC63F", alpha.f = 0.1)

# Horizontal bands (Previous Directionality)
rect(u[1], u[3], u[2], -0.5, col = col_neg, border = NA)
rect(u[1], -0.5, u[2],  0.5, col = col_neu, border = NA)
rect(u[1],  0.5, u[2], u[4], col = col_pos, border = NA)

# Vertical bands (New Directionality)
rect(u[1], u[3], -0.5, u[4], col = col_neg, border = NA)
rect(-0.5, u[3],  0.5, u[4], col = col_neu, border = NA)
rect( 0.5, u[3], u[2], u[4], col = col_pos, border = NA)

# 2. Grid lines & subtle 1:1 line (drawn BEFORE text so they stay in the background)
abline(v = c(-0.5, 0.5), h = c(-0.5, 0.5))

# 3. Draw black species names with superscript functional group letters
for (x_val in c(-1, 0, 1)) {
  for (y_val in c(-1, 0, 1)) {
    
    idx <- which(cva2_summary$Directionality == x_val & 
                   cva1_summary$Directionality == y_val)
    if (length(idx) == 0) next
    
    ord <- order(cva2_summary$Name[idx])
    idx <- idx[ord]
    
    spp_names <- cva2_summary$Name[idx]
    spp_codes <- fg_letters[as.character(cva2_summary$FunctionalGroup[idx])]
    spp_expr  <- make_sup_labels(spp_names, spp_codes)
    n <- length(spp_names)
    
    if (n <= 10) {
      y_seq <- seq(from = y_val + 0.42, by = -0.088, length.out = n)
      y_seq <- y_seq - mean(y_seq) + y_val
      text(x = x_val, y = y_seq, labels = spp_expr, col = "black", cex = 0.75)
    } else {
      n_col1 <- ceiling(n / 2)
      n_col2 <- n - n_col1
      
      y_seq1 <- seq(from = y_val + 0.43, to = y_val - 0.43, length.out = n_col1)
      y_seq2 <- y_seq1[1:n_col2]
      
      text(x = x_val - 0.47, y = y_seq1, labels = spp_expr[1:n_col1], 
           col = "black", adj = c(0, 0.5), cex = 0.65)
      text(x = x_val + 0.02, y = y_seq2, labels = spp_expr[(n_col1 + 1):n], 
           col = "black", adj = c(0, 0.5), cex = 0.65)
    }
  }
}

# 4. Axes
axis(1, at = c(-1, 0, 1), labels = c("Negative", "Neutral", "Positive"), 
     tick = TRUE, line = 0, cex.axis = 1.2)
mtext("New Directional Effect", side = 1, line = 2.5, cex = 1.5)

axis(2, at = c(-1, 0, 1), labels = c("Negative", "Neutral", "Positive"), 
     tick = TRUE, las = 1, line = 0, cex.axis = 1.2)
mtext("Previous Directional Effect", side = 2, line = 4.5, cex = 1.5)

dev.off()

##change - violins
plot_split_violin <- function(y_left, y_right, group_left, group_right,
                              ylab = "Score", ylabels, xlabels, offset = 0.06,
                              col_left = "#4C72B0", col_right = "#DD8452",
                              bar_left = "#1F3B66", bar_right = "#8C4319",
                              jit_min = 0.04, jit_max = 0.22, y_jit = 0) {
  
  # 1. Draw split violins WITHOUT default overlapping bars/medians
  vioplot(
    y_left ~ group_left,
    col = col_left, side = "left", drawRect = FALSE,
    xlab = "Functional Group", ylab = '', las = 1, ylim = c(-1, 1), yaxt = "n",
    names = xlabels
  )
  axis(2, at = -1:1, labels = ylabels, las = 1)
  mtext(ylab, side = 2, line = 4.8)
  
  vioplot(
    y_right ~ group_right,
    col = col_right, side = "right", drawRect = FALSE, add = TRUE
  )
  
  # 2. Overlay one-sided jittered raw data points
  set.seed(123) # Keeps jitter reproducible across exports
  
  x_raw_left  <- as.numeric(factor(group_left))  - runif(length(y_left),  jit_min, jit_max)
  x_raw_right <- as.numeric(factor(group_right)) + runif(length(y_right), jit_min, jit_max)
  
  points(
    x = x_raw_left,
    y = y_left + runif(length(y_left), -y_jit, y_jit),
    pch = 16, cex = 1, col = adjustcolor(bar_left, alpha.f = 0.45)
  )
  points(
    x = x_raw_right,
    y = y_right + runif(length(y_right), -y_jit, y_jit),
    pch = 16, cex = 1, col = adjustcolor(bar_right, alpha.f = 0.45)
  )
  
  # 3. Compute quantiles (25%, 50%, 75%) for both sides
  q_left  <- tapply(y_left,  group_left,  quantile, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)
  q_right <- tapply(y_right, group_right, quantile, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)
  
  x_pos <- seq_along(q_left)
  
  # 4. Draw offset IQR bars on top
  segments(
    x0 = x_pos - offset, y0 = sapply(q_left, `[`, 1),
    x1 = x_pos - offset, y1 = sapply(q_left, `[`, 3),
    col = bar_left, lwd = 3.5
  )
  segments(
    x0 = x_pos + offset, y0 = sapply(q_right, `[`, 1),
    x1 = x_pos + offset, y1 = sapply(q_right, `[`, 3),
    col = bar_right, lwd = 3.5
  )
  
  # 5. Draw offset median points on top
  points(
    x = x_pos - offset, y = sapply(q_left, `[`, 2),
    pch = 24, bg = "white", col = bar_left, cex = 1.5, lwd = 2
  )
  points(
    x = x_pos + offset, y = sapply(q_right, `[`, 2),
    pch = 21, bg = "white", col = bar_right, cex = 1.5, lwd = 2
  )
}

#pdf(here::here('READ-EDAB-KGallagher-CVA2.0Manuscript/figures',"Figure5_ChangeViolins.pdf"), width=8, height=11)
png(here::here('READ-EDAB-KGallagher-CVA2.0Manuscript/figures',"Figure7_ChangeDirectionality.png"), width=11, height=8, res = 300, units = 'in')
#tiff(here::here('READ-EDAB-KGallagher-CVA2.0Manuscript/figures',"Figure5_ChangeViolins.png"), width=8, height=11, res = 300, units = 'in', pointsize = 10,compression = "lzw")

par(mar=c(5,6.5,2,2))
# 1. Vulnerability
plot_split_violin(
  y_left = cva2_summary$Directionality, group_left = cva2_summary$FunctionalGroup,
  y_right = cva1_summary$Directionality,    group_right = cva1_summary$FunctionalGroup,
  ylab = "Directionality", ylabels = c("Negative", "Neutral", "Positive"),
  xlabels = c("Benthic Invertebrates", "Coastal Fish", "Elasmobranchs & HMS", 'Groundfish', "Pelagic Fish & Cephalopods")
)
abline(h = 0, lty = 2)
legend('topleft', bty = 'n', fill = c("#4C72B0","#DD8452"),
       legend = c("2025-2035", "2006-2055"))
dev.off()


##############
#distribution shifts

## Ladder Plot: South-to-North, Distance Shifted from 1993
# 1. Sort by starting latitude: South at bottom (y=1), North at top (y=max)
# (Check if your column is named Lat_1993 or Lat1993)
shift_data_final <- cva2_dists[order(cva2_dists$Lat_1993, decreasing = FALSE), ]

# ==========================================
# SETUP: CALCULATE SHIFTS & COLORS
# ==========================================
# Convert latitudinal degrees to km (set to 1 if you prefer degrees)
deg_to_km <- 111.1

# Trailing Edge cumulative shifts from 1993
trail_23 <- (shift_data_final$trailing_edge_y_2019_2023 - shift_data_final$trailing_edge_y_1993_1997) * deg_to_km
trail_35 <- (shift_data_final$trailing_edge_y_2031_2035 - shift_data_final$trailing_edge_y_2019_2023) * deg_to_km

# Centroid cumulative shifts from 1993
cent_23  <- (shift_data_final$Lat_2023 - shift_data_final$Lat_1993) * deg_to_km
cent_35  <- (shift_data_final$Lat_2035 - shift_data_final$Lat_2023) * deg_to_km

# Leading Edge cumulative shifts from 1993
lead_23  <- (shift_data_final$leading_edge_y_2019_2023 - shift_data_final$leading_edge_y_1993_1997) * deg_to_km
lead_35  <- (shift_data_final$leading_edge_y_2031_2035 - shift_data_final$leading_edge_y_2019_2023) * deg_to_km

# Colors for the two arrow intervals based on Area Change
cols_interval_1 <- ifelse(shift_data_final$AreaChange_93_23 > 0, "dodgerblue", "#D32F2F")
cols_interval_2 <- ifelse(shift_data_final$AreaChange_23_35 > 0, "dodgerblue", "#D32F2F")
# Semitransparent colors for segments (50% alpha blends blue + red into purple)
seg_cols_1 <- adjustcolor(cols_interval_1, alpha.f = 0.5)
seg_cols_2 <- adjustcolor(cols_interval_2, alpha.f = 0.5)

# Global x-axis limits across all three panels (always includes 0)
all_shifts <- c(0, trail_23, trail_35, cent_23, cent_35, lead_23, lead_35)
# Cap x-axis so the 40 other species aren't compressed
x_lims <- c(-120, 120)

# Helper function to annotate any species that shoots past the right edge
label_offscale <- function(vals, y_pos, x_max, cols) {
  idx <- which(vals > x_max)
  if (length(idx) > 0) {
    # Draw an arrowhead right at the border to show the line continues
    arrows(x0 = x_max - 15, y0 = y_pos[idx], x1 = x_max, y1 = y_pos[idx],
           length = 0.08, angle = 25, lwd = 2, col = cols[idx])
    # Place the exact rounded value neatly above the line, inside the right edge
    text(x = x_max, y = y_pos[idx] + 0.65,
         labels = paste0("\u2192 ", round(vals[idx]), " km"),
         pos = 2, cex = 0.75, font = 2, col = cols[idx])
  }
}
y_pos <- 1:nrow(shift_data_final)
x_lab_text <- "Latitudinal Shift from 1993 (km)"

# Shared maximum absolute change across both intervals
max_change <- max(abs(c(shift_data_final$core_percent_change_2019_2023,
                        shift_data_final$core_percent_change_2031_2035)), na.rm = TRUE)

# Option A: Scale point size (cex) from 0.7 to 1.8
# Using sqrt() makes the visual area of each point proportional to the change
cex_23 <- 0.5 + 2.5 * sqrt(abs(shift_data_final$core_percent_change_2019_2023) / max_change)
cex_35 <- 0.5 + 2.5 * sqrt(abs(shift_data_final$core_percent_change_2031_2035) / max_change)

# 1. Bin starting centroid latitudes into groups (adjust breaks to fit your range)
lat_breaks <- c(-Inf, 37, 40, 42, Inf)
lat_labels <- c("< 37\u00b0N", "37\u201340\u00b0N", "40\u201342\u00b0N", "> 42\u00b0N")

lat_groups <- cut(shift_data_final$Lat_1993, 
                  breaks = lat_breaks, 
                  labels = lat_labels)

# 2. Find the exact rows where the latitude band changes
group_breaks <- which(lat_groups[-1] != lat_groups[-length(lat_groups)])
divider_y <- group_breaks + 0.5


pdf(here::here('READ-EDAB-KGallagher-CVA2.0Manuscript/figures',"Figure9_ShiftsLadder.pdf"), width=11, height=8)
#png(here::here('READ-EDAB-KGallagher-CVA2.0Manuscript/figures',"Figure9_ShiftsLadder.png"), width=11, height=8, res = 300, units = 'in')

# Set up 1x3 layout
par(mfrow = c(1, 3))

# ==========================================
# PANEL 1: TRAILING EDGE 
# ==========================================
par(mar = c(5, 10, 4, 1) + 0.1)

plot(1, type = "n", xlim = x_lims, ylim = c(1, nrow(shift_data_final)),
     xlab = x_lab_text, ylab = "", yaxt = "n", main = "Trailing Edge")

abline(h = y_pos, col = adjustcolor("gray", alpha.f = 0.3), lty = 3)
abline(h = divider_y, col = "black", lwd = 1.2, lty = 2)
abline(v = 0, col = "black", lty = 2)

# Clean connecting lines (no arrowheads colliding with points)
segments(x0 = 0,        y0 = y_pos, x1 = trail_23, y1 = y_pos, lwd = 2, col = seg_cols_1)
segments(x0 = trail_23, y0 = y_pos, x1 = trail_35, y1 = y_pos, lwd = 2.0, col = seg_cols_2)

# Distinct shapes for each timestep
# 1993: White square (baseline at 0)
points(x = rep(0, length(y_pos)), y = y_pos, pch = 22, bg = "white",       col = "gray40", cex = 0.8)
# 2023: Gray diamond
points(x = trail_23,              y = y_pos, pch = 23, bg = cols_interval_1,      col = "black",  cex = cex_23)
# 2035: Colored circle (Expansion/Contraction)
points(x = trail_35,              y = y_pos, pch = 21, bg = cols_interval_2, col = "black", cex = cex_35)

# Color-coded species names
axis(2, at = y_pos, labels = shift_data_final$Name, tick = TRUE, las = 2)

# ==========================================
# PANEL 2: CENTROID
# ==========================================
par(mar = c(5, 1, 4, 1) + 0.1)

plot(1, type = "n", xlim = x_lims, ylim = c(1, nrow(shift_data_final)),
     xlab = x_lab_text, ylab = "", yaxt = "n", main = "Centroid")

abline(h = y_pos, col = adjustcolor("gray", alpha.f = 0.3), lty = 3)
abline(h = divider_y, col = "black", lwd = 1.2, lty = 2)
abline(v = 0, col = "black", lty = 2)

# Clean connecting lines (no arrowheads colliding with points)
segments(x0 = 0,        y0 = y_pos, x1 = cent_23, y1 = y_pos, lwd = 2, col = seg_cols_1)
segments(x0 = cent_23, y0 = y_pos, x1 = cent_35, y1 = y_pos, lwd = 2.0, col = seg_cols_2)

# Distinct shapes for each timestep
# 1993: White square (baseline at 0)
points(x = rep(0, length(y_pos)), y = y_pos, pch = 22, bg = "white",       col = "gray40", cex = 0.8)
# 2023: Gray diamond
points(x = cent_23,              y = y_pos, pch = 23, bg = cols_interval_1,      col = "black",  cex = cex_23)
# 2035: Colored circle (Expansion/Contraction)
points(x = cent_35,              y = y_pos, pch = 21, bg = cols_interval_2, col = "black", cex = cex_35)

label_offscale(cent_35, y_pos, x_lims[2], cols_interval_2)

# Timestep shape legend (stacked above the color legend)
# Pick two clean reference values matching your AreaChange units
 ref_vals <- c(0.01, 0.1)
 ref_labels <- c("1% Habitat Area Change", "10% Habitat Area Change")
ref_cex  <- 0.5 + 2.5 * sqrt(ref_vals / max_change)

legend("topright",
       legend = c("2023", "2035",
                  "Habitat Gain", "Habitat Loss",
                  "1% Change", "10% Change"),
       pch    = c(23, 21, 15, 15, 21, 21),
       pt.bg  = c("white", "white", NA, NA, "gray80", "gray80"),
       col    = c("black", "black", "dodgerblue", "#D32F2F", "black", "black"),
       pt.cex = c(0.9, 1.0, 1.2, 1.2, ref_cex[1], ref_cex[2]),
       bty = "n", cex = 1.2)

# ==========================================
# PANEL 3: LEADING EDGE
# ==========================================
par(mar = c(5, 1, 4, 10) + 0.1)

plot(1, type = "n", xlim = x_lims, ylim = c(1, nrow(shift_data_final)),
     xlab = x_lab_text, ylab = "", yaxt = "n", main = "Leading Edge")

abline(h = y_pos, col = adjustcolor("gray", alpha.f = 0.3), lty = 3)
abline(h = divider_y, col = "black", lwd = 1.2, lty = 2)
abline(v = 0, col = "black", lty = 2)

# Clean connecting lines (no arrowheads colliding with points)
segments(x0 = 0,        y0 = y_pos, x1 = lead_23, y1 = y_pos, lwd = 2, col = seg_cols_1)
segments(x0 = lead_23, y0 = y_pos, x1 = lead_35, y1 = y_pos, lwd = 2.0, col = seg_cols_2)

# Distinct shapes for each timestep
# 1993: White square (baseline at 0)
points(x = rep(0, length(y_pos)), y = y_pos, pch = 22, bg = "white",       col = "gray40", cex = 0.8)
# 2023: Gray diamond
points(x = lead_23,              y = y_pos, pch = 23, bg = cols_interval_1,      col = "black",  cex = cex_23)
# 2035: Colored circle (Expansion/Contraction)
points(x = lead_35,              y = y_pos, pch = 21, bg = cols_interval_2, col = "black", cex = cex_35)

label_offscale(lead_35, y_pos, x_lims[2], cols_interval_2)

# Find the vertical midpoint of each latitude block
block_starts <- c(0.5, divider_y)
block_ends   <- c(divider_y, nrow(shift_data_final) + 0.5)
text_y_pos   <- (block_starts + block_ends) / 2

# Only keep labels for bands that actually contain species
present_labels <- unique(as.character(lat_groups))

text(x = x_lims[2] + 5, y = text_y_pos, labels = present_labels,
     pos = 4, xpd = NA, font = 2, cex = 1.5, las = 2)
dev.off()
############################
##VIOPLOTS BY PREVIOUS RANK 
# Remove rows where DistributionRank is NA
cva2_dists <- cva2_dists[!is.na(cva2_dists$DistributionRank), ]

#calculate trailing/leading trailing edge shifts
cva2_dists$LeadingEdgeShiftPresent <- cva2_dists$leading_edge_y_1993_1997 - cva2_dists$leading_edge_y_2019_2023
cva2_dists$LeadingEdgeShiftFuture <- cva2_dists$leading_edge_y_2019_2023 - cva2_dists$leading_edge_y_2031_2035

cva2_dists$TrailingEdgeShiftPresent <- cva2_dists$trailing_edge_y_1993_1997 - cva2_dists$trailing_edge_y_2019_2023
cva2_dists$TrailingEdgeShiftFuture <- cva2_dists$trailing_edge_y_2019_2023 - cva2_dists$trailing_edge_y_2031_2035

#fix functional groups
cva2_dists$FunctionalGroup[cva2_dists$FunctionalGroup %in% c(
  "Elasmobranch", 
  "Elasmobranch/HMS", 
  "Pelagic Fish and Cephalopods/HMS"
)] <- "Elasmobranchs/HMS"

#set up colors by functional group
base_colors <- c("#CC6677", "#999933", "#117733", "#332288", "#D55E00")

# 2. Map your grouping vector to those colors
# This converts your groups to numbers (1, 2, 3) and selects the matching color
color_vector <- base_colors[as.numeric(as.factor(cva2_dists$FunctionalGroup))]
# 3. Add transparency to the entire vector so overlapping points remain visible
transparent_colors <- adjustcolor(color_vector, alpha.f = 0.75)

# Map shapes
base_shapes <- c(1, 0, 2, 5, 6)
shape_vector <- base_shapes[as.numeric(as.factor(cva2_dists$FunctionalGroup))]

# 4. Lock in the exact x-axis positions that boxplot() uses (1, 2, 3...)
x_pos <- as.numeric(as.factor(cva2_dists$DistributionRank))

#pdf(here::here('READ-EDAB-KGallagher-CVA2.0Manuscript/figures',"Figure8_DistShifts.pdf"), width=8, height=11)
png(here::here('READ-EDAB-KGallagher-CVA2.0Manuscript/figures',"Figure8_DistShifts.png"), width=8, height=11, res = 300, units = 'in')
par(mfrow=c(3,2), mar = c(5,5,2,2))
# --- Row 1: Centroid Shifts ---
vioplot(CentroidShiftPresent ~ DistributionRank, data = cva2_dists, outline = FALSE, names = c("Low", "Moderate", "High", "Very High"), xlab = 'Species Distribution Change Potential Rank', ylab = "Weighted Centroid Shift\nbetween 1993 and 2023 (km)",cex.axis = 1.2, cex.lab = 1.25, col = 'grey85')
points(jitter(x_pos, amount = 0.15), cva2_dists$CentroidShiftPresent, 
       pch = shape_vector, col = transparent_colors, cex = 1.1, lwd = 1.5)
# 2. Calculate medians and draw larger median points ON TOP
meds <- tapply(cva2_dists$CentroidShiftPresent, cva2_dists$DistributionRank, median, na.rm = TRUE)
points(x = 1:length(meds), y = meds, 
       pch = 21, bg = "white", col = "black", cex = 1.6, lwd = 1.5)

vioplot(CentroidShiftFuture ~ DistributionRank, data = cva2_dists, outline = FALSE, names = c("Low", "Moderate", "High", "Very High"), xlab = 'Species Distribution Change Potential Rank', ylab = "Weighted Centroid Shift\nbetween 2023 and 2035 (km)",cex.axis = 1.2, cex.lab = 1.25, col = 'grey85')
points(jitter(x_pos, amount = 0.15), cva2_dists$CentroidShiftFuture, 
       pch = shape_vector, col = transparent_colors, cex = 1.1, lwd = 1.5)
# 2. Calculate medians and draw larger median points ON TOP
meds <- tapply(cva2_dists$CentroidShiftFuture, cva2_dists$DistributionRank, median, na.rm = TRUE)
points(x = 1:length(meds), y = meds, 
       pch = 21, bg = "white", col = "black", cex = 1.6, lwd = 1.5)

# --- Row 2: Core Area Change ---
vioplot(CoreAreaChangePresent ~ DistributionRank, data = cva2_dists, outline = FALSE, names = c("Low", "Moderate", "High", "Very High"), xlab = 'Species Distribution Change Potential Rank', ylab = "Core Habitat Area Change\nbetween 1993 and 2023 (km\u00b2)",cex.axis = 1.2, cex.lab = 1.25, col = 'grey85')
abline(h = 0, lty = 2, lwd = 2)
points(jitter(x_pos, amount = 0.15), cva2_dists$CoreAreaChangePresent, 
       pch = shape_vector, col = transparent_colors, cex = 1.1, lwd = 1.5)
# 2. Calculate medians and draw larger median points ON TOP
meds <- tapply(cva2_dists$CoreAreaChangePresent, cva2_dists$DistributionRank, median, na.rm = TRUE)
points(x = 1:length(meds), y = meds, 
       pch = 21, bg = "white", col = "black", cex = 1.6, lwd = 1.5)

vioplot(CoreAreaChangeFuture ~ DistributionRank, data = cva2_dists, outline = FALSE, names = c("Low", "Moderate", "High", "Very High"), xlab = 'Species Distribution Change Potential Rank', ylab = "Core Habitat Area Change\nbetween 2023 and 2035 (km\u00b2)",cex.axis = 1.2, cex.lab = 1.25, col = 'grey85')
abline(h = 0, lty = 2, lwd = 2)
points(jitter(x_pos, amount = 0.15), cva2_dists$CoreAreaChangeFuture, 
       pch = shape_vector, col = transparent_colors, cex = 1.1, lwd = 1.5)
# 2. Calculate medians and draw larger median points ON TOP
meds <- tapply(cva2_dists$CoreAreaChangeFuture, cva2_dists$DistributionRank, median, na.rm = TRUE)
points(x = 1:length(meds), y = meds, 
       pch = 21, bg = "white", col = "black", cex = 1.6, lwd = 1.5)

# Setup shared positions and limits for Row 3
n_ranks <- length(unique(cva2_dists$DistributionRank))
rank_pos <- 1:n_ranks

# Calculate a shared y-limit so both edges fit cleanly without clipping
# Separate y-limits for Present and Future
ylim_present <- range(c(cva2_dists$LeadingEdgeShiftPresent, 
                        cva2_dists$TrailingEdgeShiftPresent), na.rm = TRUE)

ylim_future  <- range(c(cva2_dists$LeadingEdgeShiftFuture, 
                        cva2_dists$TrailingEdgeShiftFuture), na.rm = TRUE)

# --- Row 3, Left: Edge Shifts (Present) ---
vioplot(LeadingEdgeShiftPresent ~ DistributionRank, data = cva2_dists,
        at = rank_pos, side = "left", plotCentre = "line",
        xlim = c(0.5, n_ranks + 0.5), ylim = ylim_present,
        col = "white", xaxt = "n",
        xlab = 'Species Distribution Change Potential Rank',
        ylab = "Latitudinal Edge Shift\nbetween 1993 and 2023 (°)",cex.axis = 1.2, cex.lab = 1.25)
abline(h = 0, lty = 2, lwd = 2)

vioplot(TrailingEdgeShiftPresent ~ DistributionRank, data = cva2_dists,
        at = rank_pos, side = "right", plotCentre = "line",
        add = TRUE, col = "gray70")

axis(1, at = rank_pos, labels = c("Low", "Moderate", "High", "Very High"))

# Offset points slightly onto their respective halves
points(jitter(x_pos - 0.12, amount = 0.06), cva2_dists$LeadingEdgeShiftPresent,
       pch = shape_vector, col = transparent_colors, cex = 1.1, lwd = 1.5)
points(jitter(x_pos + 0.12, amount = 0.06), cva2_dists$TrailingEdgeShiftPresent,
       pch = shape_vector, col = transparent_colors, cex = 1.1, lwd = 1.5)

med_lead <- tapply(cva2_dists$LeadingEdgeShiftPresent, cva2_dists$DistributionRank, median, na.rm = TRUE)
med_trail <- tapply(cva2_dists$TrailingEdgeShiftPresent, cva2_dists$DistributionRank, median, na.rm = TRUE)

points(x = rank_pos - 0.12, y = med_lead, pch = 21, bg = "white", col = "black", cex = 1.4, lwd = 1.5)
points(x = rank_pos + 0.12, y = med_trail, pch = 21, bg = "white", col = "black", cex = 1.4, lwd = 1.5)

legend("bottomleft", legend = c("Leading Edge", "Trailing Edge"),
       fill = c("white", "gray70"), bty = "n", cex = 1.0)


# --- Row 3, Right: Edge Shifts (Future) ---
vioplot(LeadingEdgeShiftFuture ~ DistributionRank, data = cva2_dists,
        at = rank_pos, side = "left", plotCentre = "line",
        xlim = c(0.5, n_ranks + 0.5), ylim = ylim_future,
        col = "white", xaxt = "n",
        xlab = 'Species Distribution Change Potential Rank',
        ylab = "Latitudinal Edge Shift\nbetween 2023 and 2035 (°)",cex.axis = 1.2, cex.lab = 1.25)
abline(h = 0, lty = 2, lwd = 2)

vioplot(TrailingEdgeShiftFuture ~ DistributionRank, data = cva2_dists,
        at = rank_pos, side = "right", plotCentre = "line",
        add = TRUE, col = "gray70")

axis(1, at = rank_pos, labels = c("Low", "Moderate", "High", "Very High"))

points(jitter(x_pos - 0.12, amount = 0.06), cva2_dists$LeadingEdgeShiftFuture,
       pch = shape_vector, col = transparent_colors, cex = 1.1, lwd = 1.5)
points(jitter(x_pos + 0.12, amount = 0.06), cva2_dists$TrailingEdgeShiftFuture,
       pch = shape_vector, col = transparent_colors, cex = 1.1, lwd = 1.5)

med_lead <- tapply(cva2_dists$LeadingEdgeShiftFuture, cva2_dists$DistributionRank, median, na.rm = TRUE)
med_trail <- tapply(cva2_dists$TrailingEdgeShiftFuture, cva2_dists$DistributionRank, median, na.rm = TRUE)

points(x = rank_pos - 0.12, y = med_lead, pch = 21, bg = "white", col = "black", cex = 1.4, lwd = 1.5)
points(x = rank_pos + 0.12, y = med_trail, pch = 21, bg = "white", col = "black", cex = 1.4, lwd = 1.5)

# Using pch = shape_vector to match your points and cex = 0.95 so it doesn't hit the "High" tail
legend("bottomleft",
       legend = levels(as.factor(cva2_dists$FunctionalGroup)),
       pch = base_shapes, 
       col = adjustcolor(base_colors, alpha.f = 0.75),
       pt.cex = 1.1, pt.lwd = 1.5, bty = "n", cex = 0.95)
dev.off()
