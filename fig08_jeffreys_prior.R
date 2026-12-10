# Figure 8 as an SVG: the Jeffreys prior, flat along ln GM, height proportional to 1 / ln(GSD).
# Here the axes are swapped compared with the other figures (ln GSD along the front edge, ln GM going back),
# so that the 1 / ln(GSD) profile is seen side-on.
ng <- 200
source("R/render.R")      # data + renderer
source("R/svg_tools.R")

sg_front <- 0.02 + ui * (1.6 - 0.02)               # ln(GSD) along the front edge (GSD 1.02 to 5)
k <- 0.2                                            # display scale: height = k / ln(GSD), capped at 1
z <- outer(pmin(1, k / sg_front), rep(1, ng))       # the true prior keeps rising without limit as GSD -> 1
p <- sandbox_picture("tmp/fig8_raster.png", z)

x0 <- 1.2 * fs; y0 <- 1.9 * fs
note_y <- y0 + p$h + 0.9 * fs
svg <- c(svg_open(x0 + p$w + 0.4 * fs, note_y + 0.6 * fs), img_tag(p$file, x0, y0, p$w, p$h),
         '<g font-family="Arial, Helvetica, sans-serif">',
         sandbox_labels(p, x0, y0, front_label = "ln(GSD)", side_label = "ln(GM / OEL)"),
         txt(x0, note_y, "Drawn capped near GSD = 1, where the true height grows without limit.", fs_small, "start", fill = "#444444"),
         '</g>', '</svg>')
writeLines(svg, "output/fig8_jeffreys_prior.svg"); svg_to_png("output/fig8_jeffreys_prior.svg")
