# Figure 4 as an SVG: prior x likelihood -> posterior, three sandboxes drawn separately and placed side by side
source("R/render.R")      # data + renderer
source("R/svg_tools.R")
fs <- 210; fs_small <- 170   # larger text: this wide figure is shrunk more when placed on a page

shown  <- list(0.45 * sc(prior), sc(lik), sc(post))   # display heights; the prior's sand is spread out, so it is lower
titles <- c("Prior (judgment)", "Likelihood (the measurements)", "Posterior (combined)")
pics <- lapply(1:3, function(k) sandbox_picture(sprintf("tmp/fig4_raster_%d.png", k), shown[[k]],
                                                density_lab = FALSE, phi = 28, trim = FALSE))
pics <- crop_together(pics)                            # same crop for all three: identical geometry

gap <- 3.0 * fs                                        # space between pictures (holds the x / arrow symbol)
x0  <- 1.4 * fs; y0 <- 1.8 * fs                        # room for the first ln(GSD) label and the titles
xs  <- x0 + (0:2) * (pics[[1]]$w + gap)
svg <- c()
for (k in 1:3) {
  p <- pics[[k]]
  svg <- c(svg, img_tag(p$file, xs[k], y0, p$w, p$h))
}
svg <- c(svg, '<g font-family="Arial, Helvetica, sans-serif">')
for (k in 1:3) {
  p <- pics[[k]]
  svg <- c(svg, txt(xs[k] + p$w / 2, y0 - 0.5 * fs, titles[k], round(1.1 * fs), weight = "bold"),
           sandbox_labels(p, xs[k], y0, density = FALSE))
}
sym_y <- y0 + 0.42 * pics[[1]]$h
ay  <- sym_y - 0.9 * fs                                # arrow at the height of the centre of the x sign
ax0 <- xs[2] + pics[[2]]$w + 0.18 * gap; ax1 <- xs[2] + pics[[2]]$w + 0.82 * gap
svg <- c(svg,
  txt(xs[1] + pics[[1]]$w + gap / 2, sym_y, "&#215;", round(2.6 * fs), weight = "bold"),   # multiplication sign
  sprintf('<path d="M %.0f %.0f L %.0f %.0f" stroke="#222222" stroke-width="%.0f" fill="none"/>',   # arrow: shaft
          ax0, ay, ax1 - 0.3 * fs, ay, 0.22 * fs),
  sprintf('<path d="M %.0f %.0f L %.0f %.0f L %.0f %.0f Z" fill="#222222"/>',                          # arrow: head
          ax1 - 0.55 * fs, ay - 0.5 * fs, ax1, ay, ax1 - 0.55 * fs, ay + 0.5 * fs),
  '</g>')
W <- xs[3] + pics[[3]]$w + 0.5 * fs; H <- y0 + pics[[1]]$h + 0.6 * fs
writeLines(c(svg_open(W, H), svg, '</svg>'), "output/fig4_bayes.svg"); svg_to_png("output/fig4_bayes.svg")
