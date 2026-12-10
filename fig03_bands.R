# Figure 3 (V2) as an SVG: the sandbox coloured by P95 category, glass panes on the category boundaries,
# and an editable legend
ng <- 240   # finer grid: smoother category boundaries on the sand
source("R/render.R")      # data + renderer
source("R/svg_tools.R")

# glass panes along the category boundaries: ln GM = ln A - 1.645 ln GSD
# front = FALSE when sand lies in front of the pane (its grid and cut line are then hidden by that sand)
vline <- seq(0, 1, length.out = 60)
ec_lab_svg <- c("< 1% of OEL", "1&#8211;10% of OEL", "10&#8211;50% of OEL", "50&#8211;100% of OEL", "> OEL")   # &#8211; = en dash
ec_panes <- list()
for (A in c(0.01, 0.1, 0.5, 1)) {
  uu <- (log(A) - qnorm(0.95) * to_sg(vline) - mu_rng[1]) / diff(mu_rng); ok <- uu >= 0 & uu <= 1
  if (sum(ok) >= 2) ec_panes[[length(ec_panes) + 1]] <- list(u = uu[ok], v = vline[ok], front = A <= 0.1,
                                                          ghost = A == 0.5)   # V2: 0.5 x OEL pane seen through the green mound
}
p <- sandbox_picture("tmp/fig3v2_raster.png", sc(post), col_of = function(u, v) ec_cols[ec_of(u, v)], panes = ec_panes)

# layout: picture, then the legend on its right
x0 <- 1.2 * fs; y0 <- 1.9 * fs
lx <- x0 + p$w + 1.0 * fs                 # legend left edge
ly <- y0 + 0.30 * p$h                     # legend top
box <- 0.9 * fs; row <- 1.55 * fs
hex <- function(col) { v <- col2rgb(col); sprintf("#%02X%02X%02X", v[1], v[2], v[3]) }
legend <- c(txt(lx, ly, "P95 category", fs, "start", weight = "bold"),
            txt(lx, ly + 1.15 * fs, "share of the sand", fs_small, "start", fill = "#444444"))
for (i in 5:1) {                          # top row = above the OEL
  yy <- ly + 1.0 * fs + (6 - i) * row
  legend <- c(legend,
    sprintf('<rect x="%.0f" y="%.0f" width="%.0f" height="%.0f" fill="%s" stroke="#666666" stroke-width="4"/>',
            lx, yy, box, box, hex(ec_cols[i])),
    txt(lx + box + 0.5 * fs, yy + 0.75 * box, ec_lab_svg[i], fs, "start"),
    txt(lx + box + 0.5 * fs + 10.2 * fs, yy + 0.75 * box, sprintf("%.0f%%", 100 * ec_prob[i]), fs, "end", weight = "bold"))
}
W <- lx + box + 0.5 * fs + 10.2 * fs + 0.6 * fs; H <- y0 + p$h + 0.6 * fs
writeLines(c(svg_open(W, H), img_tag(p$file, x0, y0, p$w, p$h),
             '<g font-family="Arial, Helvetica, sans-serif">', sandbox_labels(p, x0, y0), legend, '</g>', '</svg>'),
           "output/fig3_bands.svg"); svg_to_png("output/fig3_bands.svg")
