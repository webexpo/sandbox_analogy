# Figure 10, step 2 of 3: draws the Expostats prior panel of the summary slide into tmp/p10_expostats.png
# (same prior as fig05_expostats_prior.R, without the density label). Run in its own R session: it needs other mu_rng / sg_rng.
mu_rng <- c(-20, 20); sg_rng <- c(0.02, 2.3); ng <- 240
source("R/render.R")      # data + renderer
source("R/svg_tools.R")
z <- 0.6 * sc(prior)
p <- sandbox_picture("tmp/p10_expostats.png", z, col_of = function(u, v) ec_cols[ec_of(u, v)], density_lab = FALSE)
