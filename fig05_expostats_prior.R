# Figure 5 as an SVG: the Expostats prior (flat in ln GM over -20..20, informative on ln GSD), coloured by P95 category
mu_rng <- c(-20, 20); sg_rng <- c(0.02, 2.3); ng <- 240
source("R/render.R")      # data + renderer
source("R/svg_tools.R")

# category shares implied by the prior (Monte Carlo on the exact prior, not on the drawn window)
set.seed(1); m <- runif(1e6, -20, 20); s <- exp(rnorm(1e6, -0.1744, 1 / sqrt(2.5523)))
share_expostats <- tabulate(findInterval(exp(m + qnorm(0.95) * s), c(0.01, 0.1, 0.5, 1)) + 1, 5) / 1e6

z <- 0.6 * sc(prior)                       # display height (the prior's sand is spread over the whole floor)
p <- sandbox_picture("tmp/fig5_raster.png", z, col_of = function(u, v) ec_cols[ec_of(u, v)])
x0 <- 1.2 * fs; y0 <- 1.9 * fs
lg <- ec_legend(x0 + p$w + 1.0 * fs, y0 + 0.30 * p$h, list(share_expostats))
W <- x0 + p$w + 1.0 * fs + attr(lg, "width") + 0.6 * fs; H <- y0 + p$h + 0.6 * fs
writeLines(c(svg_open(W, H), img_tag(p$file, x0, y0, p$w, p$h),
             '<g font-family="Arial, Helvetica, sans-serif">', sandbox_labels(p, x0, y0), lg, '</g>', '</svg>'),
           "output/fig5_expostats_prior.svg"); svg_to_png("output/fig5_expostats_prior.svg")
cat("Expostats prior, category shares (%):", round(100 * share_expostats, 1), "\n")
