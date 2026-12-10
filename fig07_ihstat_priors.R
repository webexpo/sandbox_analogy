# Figure 7 as an SVG: the three prior sandboxes offered by IHSTAT_Bayes 2.0
mu_rng <- c(-9.5, 2.6); sg_rng <- c(0, 1.6); ng <- 200
source("R/render.R")      # data + renderer
source("R/svg_tools.R")
fs <- 210; fs_small <- 170   # larger text: this wide figure is shrunk more when placed on a page

M <- to_mu(ui); S <- pmax(to_sg(vi), 1e-3)
# 1. default (Expostats): flat along ln GM, informative along ln GSD
p_default <- outer(M, S, function(m, s) dlnorm(s, -0.1744, 1 / sqrt(2.5523)))
# 2. uniform rectangle (here the IHDA default limits; the user can change them)
gm_lim <- log(c(1 / 2000, 5)); gsd_lim <- log(c(1.05, 4))
p_rect <- outer(M, S, function(m, s) as.numeric(m >= gm_lim[1] & m <= gm_lim[2] & s >= gsd_lim[1] & s <= gsd_lim[2]))
# 3. past measurements: GM, GSD and sample size entered by the user (illustration: GM = 0.2 x OEL, GSD = 2.5, n = 3)
past <- list(gm = 0.2, gsd = 2.5, n = 3)
# display trick: panel 3 is drawn as if its GM axis covered a third of the range of the other panels
# (same box width), so the mound looks about three times as wide. Not to scale with panels 1 and 2.
M_half <- log(past$gm) + (M - log(past$gm)) / 3
p_past <- outer(M_half, S, function(m, s) {
  n <- past$n; mbar <- log(past$gm); s2 <- log(past$gsd)^2
  s^(-(n + 1)) * exp(-((n - 1) * s2 + n * (m - mbar)^2) / (2 * s^2)) })

shown  <- list(0.45 * sc(p_default), 0.45 * sc(p_rect), 0.55 * sc(p_past))   # display heights
titles <- c("Default (Expostats prior)", "Uniform rectangle", "Past measurements")
subs   <- c("flat along GM, typical GSDs", "limits chosen by the user", "user's GM, GSD and sample size")
pics <- lapply(1:3, function(k) sandbox_picture(sprintf("tmp/fig7_raster_%d.png", k), shown[[k]],
                                                density_lab = FALSE, phi = 28, trim = FALSE, flat_steps = (k == 2)))
pics <- crop_together(pics)

gap <- 2.4 * fs; x0 <- 1.4 * fs; y0 <- 2.9 * fs
xs  <- x0 + (0:2) * (pics[[1]]$w + gap)
svg <- c(svg_open(xs[3] + pics[[3]]$w + 0.5 * fs, y0 + pics[[1]]$h + 0.6 * fs))
for (k in 1:3) svg <- c(svg, img_tag(pics[[k]]$file, xs[k], y0, pics[[k]]$w, pics[[k]]$h))
svg <- c(svg, '<g font-family="Arial, Helvetica, sans-serif">')
for (k in 1:3) svg <- c(svg,
  txt(xs[k] + pics[[k]]$w / 2, y0 - 1.55 * fs, titles[k], round(1.1 * fs), weight = "bold"),
  txt(xs[k] + pics[[k]]$w / 2, y0 - 0.45 * fs, subs[k], fs_small, fill = "#444444"),
  sandbox_labels(pics[[k]], xs[k], y0, density = FALSE))
writeLines(c(svg, '</g>', '</svg>'), "output/fig7_ihstat_priors.svg"); svg_to_png("output/fig7_ihstat_priors.svg")
