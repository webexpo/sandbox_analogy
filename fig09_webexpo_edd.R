# Figure 9 as an SVG: WebExpo riskband and EDD with the same "uniform" input (20% per category), on the IHDA default rectangle
mu_rng <- c(-9.5, 2.6); sg_rng <- c(0, 1.6); ng <- 240
source("R/render.R")      # data + renderer
source("R/svg_tools.R")
fs <- 210; fs_small <- 170   # larger text: this wide figure is shrunk more when placed on a page

gm_lim  <- log(c(1 / 2000, 5))             # IHDA default limits: GM from OEL/2000 to 5 x OEL
gsd_lim <- log(c(1.05, 4))                 #                      GSD from 1.05 to 4
w <- rep(0.2, 5)                           # the user's five values ("uniform")
inside <- outer(to_mu(ui), to_sg(vi), function(m, s) m >= gm_lim[1] & m <= gm_lim[2] & s >= gsd_lim[1] & s <= gsd_lim[2])
ec <- outer(ui, vi, ec_of)
area <- sapply(1:5, function(k) sum(inside & ec == k)) / sum(inside)   # share of the rectangle in each category

# WebExpo riskband (riskband.rjags.parms): (ln GM, ln GSD) uniform within each category zone of the rectangle,
# height f[i] = w[i] / area of zone i -> one flat plane per category ("plane")
h_ihda <- ifelse(inside, (w / area)[ec], 0); h_ihda <- h_ihda / sum(h_ihda)
# EDD (Hines et al. 2026, supplement code): ln(GSD) uniform on [ln 1.05, ln 4]; for each GSD (each row across the
# GM axis) category i gets the amount w[i], spread evenly over its GM interval, clipped to GM >= OEL/2000 and
# GM <= 5 x OEL. Height in a zone = w[i] / width of its GM interval in that row.
A <- log(c(1e-12, 0.01, 0.1, 0.5, 1, 1e6))             # category boundaries on P95 / OEL; u[6] set very large by the EDD authors (no P95 cap), so lGmax = 5 x OEL binds
edd_height <- function(m, s) {
  if (s < gsd_lim[1] || s > gsd_lim[2] || m < gm_lim[1]) return(0)
  lo <- pmax(A[1:5] - qnorm(0.95) * s, gm_lim[1]); hi <- pmin(A[2:6] - qnorm(0.95) * s, gm_lim[2])
  i <- which(m >= lo & m < hi); if (length(i) == 0) return(0)
  w[i] / (hi[i] - lo[i])
}
h_edd <- outer(to_mu(ui), to_sg(vi), Vectorize(edd_height)); h_edd <- h_edd / sum(h_edd)
in_edd <- h_edd > 0
share_ihda <- sapply(1:5, function(k) sum(h_ihda[ec == k])); share_edd <- sapply(1:5, function(k) sum(h_edd[ec == k]))
top <- max(h_edd)                          # same vertical scale in both panels: same total amount of sand
in_rect <- function(u, v) { m <- to_mu(u); s <- to_sg(v); m >= gm_lim[1] & m <= gm_lim[2] & s >= gsd_lim[1] & s <= gsd_lim[2] }
col_rect <- function(u, v) if (in_rect(u, v)) ec_cols[ec_of(u, v)] else "#E6D6B8"   # bare floor outside the rectangle
col_edd  <- function(u, v) { i <- round(u * (ng - 1)) + 1; j <- round(v * (ng - 1)) + 1
  if (in_edd[i, j]) ec_cols[ec_of(u, v)] else "#E6D6B8" }                            # bare floor outside EDD's region
pics <- list(sandbox_picture("tmp/fig9_raster_1.png", h_ihda / top, col_of = col_rect, trim = FALSE, flat_steps = TRUE),
             sandbox_picture("tmp/fig9_raster_2.png", h_edd / top,  col_of = col_edd, trim = FALSE, density_lab = FALSE, flat_steps = TRUE))
pics <- crop_together(pics)

gap <- 2.6 * fs; x0 <- 1.2 * fs; y0 <- 3.2 * fs
xs <- x0 + c(0, pics[[1]]$w + gap)
titles <- c("WebExpo: one flat level per category", "EDD: the amount is set row by row")
lg <- ec_legend(xs[2] + pics[[2]]$w + 1.0 * fs, y0 + 0.25 * pics[[1]]$h, list(share_ihda, share_edd),
                headers = c("WebExpo", "EDD"))
svg <- c(svg_open(xs[2] + pics[[2]]$w + 1.0 * fs + attr(lg, "width") + 0.6 * fs, y0 + pics[[1]]$h + 0.6 * fs))
for (k in 1:2) svg <- c(svg, img_tag(pics[[k]]$file, xs[k], y0, pics[[k]]$w, pics[[k]]$h))
svg <- c(svg, '<g font-family="Arial, Helvetica, sans-serif">')
for (k in 1:2) svg <- c(svg, txt(xs[k] + pics[[k]]$w / 2, y0 - 1.6 * fs, titles[k], round(1.1 * fs), weight = "bold"),
                        sandbox_labels(pics[[k]], xs[k], y0, density = (k == 1)))
writeLines(c(svg, lg, '</g>', '</svg>'), "output/fig9_webexpo_edd.svg"); svg_to_png("output/fig9_webexpo_edd.svg")
cat("rectangle areas (%):", round(100 * area, 1), "\nWebExpo shares:", round(100 * share_ihda, 1),
    "\nEDD shares:", round(100 * share_edd, 1), "\n")
# marginal prior on GSD implied by each
sg <- to_sg(vi); keep <- sg >= gsd_lim[1] & sg <= gsd_lim[2]
mq <- function(h) { m <- colSums(h)[keep]; c <- cumsum(m) / sum(m); exp(sg[keep][sapply(c(.05, .5, .95), function(p) which(c >= p)[1])]) }
cat("GSD 5/50/95%  WebExpo:", round(mq(h_ihda), 2), "  EDD:", round(mq(h_edd), 2), "\n")
