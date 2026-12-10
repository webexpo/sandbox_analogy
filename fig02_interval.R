# Figure 2 as an SVG: the 95% band of ln(GM/OEL), cut by two glass panes
source("R/render.R")      # data + renderer
source("R/svg_tools.R")
cdf <- cumsum(rowSums(post)) / sum(post)
lo <- ui[which(cdf >= 0.025)[1]]; hi <- ui[which(cdf >= 0.975)[1]]
vline <- seq(0, 1, length.out = 60)
p <- sandbox_picture("tmp/fig2_raster.png", sc(post),
                     col_of = function(u, v) if (u >= lo && u <= hi) "#E3B873" else "#F4E6CC",
                     panes = list(list(u = rep(lo, 60), v = vline),                  # front pane: grid shown to the floor
                                  list(u = rep(hi, 60), v = vline, front = FALSE)))   # back pane: the mound hides it
x0 <- 1.2 * fs; y0 <- 1.9 * fs   # top room for the "Probability density" label
W <- x0 + p$w + 0.4 * fs; H <- y0 + p$h + 0.6 * fs
writeLines(c(svg_open(W, H), img_tag(p$file, x0, y0, p$w, p$h),
             '<g font-family="Arial, Helvetica, sans-serif">', sandbox_labels(p, x0, y0), '</g>', '</svg>'),
           "output/fig2_interval.svg"); svg_to_png("output/fig2_interval.svg")
