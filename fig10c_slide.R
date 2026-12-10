# One-slide summary (16:9): how IHDA, EDD, WebExpo riskband and Expostats/IHSTAT_Bayes handle a "uniform" 20% category prior
# Figure 10, step 3 of 3: assembles the four panels drawn by fig10a_panels.R and fig10b_panel_expostats.R (tmp/p10_*.png)
# with editable text into output/fig10_slide.svg (+ _hi.png). Run fig10a and fig10b first.
source("R/svg_tools.R")
ec_cols <- c("darkcyan", "chartreuse4", "darkseagreen2", "orange", "red")
hex <- function(col) { v <- col2rgb(col); sprintf("#%02X%02X%02X", v[1], v[2], v[3]) }

W <- 7680; H <- 4320
f_body <- 92; f_head <- 150; f_title <- 190; f_small <- 80
blue <- "#2E6DB4"
x_left <- 60; w_left <- 1250                      # row-label column
n_col <- 4; w_col <- (W - x_left - w_left - 60) / n_col
xc <- x_left + w_left + (0:(n_col - 1)) * w_col  # left edge of each column
y_head <- 330; y_r1 <- 640; y_r2 <- 1420; y_r3 <- 2950; y_end <- 4060

lines_txt <- function(x, y, s, size = f_body, anchor = "start", fill = "#222222", weight = "normal", lh = 1.28)
  unlist(lapply(seq_along(s), function(i) txt(x, y + (i - 1) * lh * size, s[i], size, anchor, fill = fill, weight = weight)))

heads <- list(c("IHDA"), c("EDD"), c("WEBEXPO"), c("Expostats & IHSTAT_Bayes", "default analysis"))
row1 <- list(
  c("The 20% values set the HEIGHT.", "Same height in every zone of", "the rectangle, so each category", "gets a share equal to its area."),
  c("The 20% values set the AMOUNT,", "one GSD row at a time.", "Edge categories (<1%, >OEL)", "become ramps."),
  c("The 20% values set the AMOUNT,", "spread evenly over each zone:", "one flat level per category."),
  c("No category input: a fixed prior,", "flat in ln GM, with a GSD prior", "based on observed GSDs.*")
)
pics <- c("tmp/p10_ihda.png", "tmp/p10_edd.png", "tmp/p10_webexpo.png", "tmp/p10_expostats.png")
pinfo <- readRDS("tmp/p10_pics.rds")   # anchors of the IHDA picture, for its axis labels
shares <- list(c(19.7, 25.0, 17.5, 7.5, 30.4), rep(20, 5), rep(20, 5), c(34.3, 5.8, 4.0, 1.7, 54.2))

svg <- c(svg_open(W, H), '<g font-family="Arial, Helvetica, sans-serif">',
         txt(x_left, 200, "Interpretation of a “uniform” category prior (20% to each of the 5 categories)", f_title, "start"))
# grid lines
hl <- function(y) sprintf('<line x1="%.0f" y1="%.0f" x2="%.0f" y2="%.0f" stroke="%s" stroke-width="5"/>', x_left, y, W - 60, y, blue)
vl <- function(x) sprintf('<line x1="%.0f" y1="%.0f" x2="%.0f" y2="%.0f" stroke="%s" stroke-width="5"/>', x, y_head, x, y_end, blue)
svg <- c(svg, hl(y_r2 - 60), hl(y_r3 - 40), vapply(xc, vl, ""))

# row labels
svg <- c(svg,
  lines_txt(x_left, y_r1 + 60, c("What the user's", "20% values do")),
  lines_txt(x_left, y_r2 + 260, c("Resulting prior,", "drawn as a sandbox", "(n = 0)")),
  lines_txt(x_left, y_r2 + 760, c("height: probability", "density"), f_small, fill = "#555555"),
  lines_txt(x_left, y_r3 + 260, c("Resulting share", "of each P95 category", "(n = 0)")))

bar_chart <- function(x0, y0, w, h, s) {            # 5 bars, 0-60% scale, dashed line at 20%
  out <- character(0); bw <- w / 5 * 0.62; base <- y0 + h; sc <- h / 60
  y20 <- base - 20 * sc
  out <- c(out, sprintf('<line x1="%.0f" y1="%.0f" x2="%.0f" y2="%.0f" stroke="#888888" stroke-width="5"/>', x0, base, x0 + w, base),
           sprintf('<line x1="%.0f" y1="%.0f" x2="%.0f" y2="%.0f" stroke="#888888" stroke-width="4" stroke-dasharray="25,20"/>', x0, y20, x0 + w, y20),
           txt(x0 - 15, y20 + 0.3 * f_small, "20%", f_small, "end", fill = "#888888"))
  labs <- c("<1%", "1–10", "10–50", "50–100", ">OEL")
  for (i in 1:5) {
    cx <- x0 + (i - 0.5) * w / 5
    out <- c(out, sprintf('<rect x="%.0f" y="%.0f" width="%.0f" height="%.0f" fill="%s" stroke="#555555" stroke-width="4"/>',
                          cx - bw / 2, base - s[i] * sc, bw, s[i] * sc, hex(ec_cols[i])),
             txt(cx, base - s[i] * sc - 25, sprintf("%.0f%%", s[i]), f_small, weight = "bold"),
             txt(cx, base + 1.1 * f_small, labs[i], round(0.8 * f_small), fill = "#444444"))
  }
  out
}

for (k in 1:n_col) {
  x <- xc[k]; cx <- x + w_col / 2
  svg <- c(svg, lines_txt(cx, y_head + 170 - (length(heads[[k]]) - 1) * 0.75 * f_head, heads[[k]], if (length(heads[[k]]) > 1) round(0.72 * f_head) else f_head, "middle", fill = blue, lh = 1.0),
           lines_txt(x + 60, y_r1 + 40, row1[[k]]))
  dim <- dim(png::readPNG(pics[k])); iw <- w_col - 200; ih <- iw * dim[1] / dim[2]
  ix <- x + 100; iy <- y_r2 + (y_r3 - y_r2 - 80 - ih) / 2
  svg <- c(svg, img_tag(pics[k], ix, iy, iw, ih))
  if (k == 1) {                                   # axis labels on the first sandbox only
    a <- pinfo[[1]]$anc; sc_ <- iw / dim[2]
    svg <- c(svg, axis_txt(c(ix, iy) + sc_ * a$gm, a$gm_angle, "ln(GM / OEL)", f_small, 1.1 * f_small),
             axis_txt(c(ix, iy) + sc_ * a$gsd, a$gsd_angle, "ln(GSD)", f_small, 1.1 * f_small))
  }
  svg <- c(svg, bar_chart(x + 260, y_r3 + 120, w_col - 400, y_end - y_r3 - 330, shares[[k]]))
}
svg <- c(svg,
  txt(xc[4] + w_col / 2, y_r3 - 90, "(wider GM axis: ln GM from −20 to 20)", f_small, fill = "#555555"),
  lines_txt(x_left, y_r2 + 1000, c("IHDA, EDD, WEBEXPO:", "same rectangle, GM from", "OEL/2000 to 5×OEL,", "GSD from 1.05 to 4"), f_small, fill = "#555555"))
svg <- c(svg, lines_txt(x_left, y_end + 110, c(
  "* IHSTAT_Bayes 2.0 also offers a uniform prior on a GM/GSD rectangle (user-set limits) and a prior based on past measurements (GM, GSD, n). Category values can also be applied",
  "  after the analysis: the posterior probability of each category is multiplied by the user's value and the results are rescaled to sum to 100%, which reproduces IHDA."),
  f_small, fill = "#444444", lh = 1.3))
writeLines(c(svg, '</g>', '</svg>'), "output/fig10_slide.svg", useBytes = TRUE); svg_to_png("output/fig10_slide.svg")
