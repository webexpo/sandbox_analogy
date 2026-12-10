# Helpers to turn a picture drawn in R into an SVG with editable text on top
library(base64enc)   # install.packages("base64enc") if missing
library(png)         # install.packages("png") if missing
dir.create("tmp", showWarnings = FALSE); dir.create("output", showWarnings = FALSE)   # so any script can run on its own
RES <- 600
fs <- 150; fs_small <- 120            # font sizes, in picture pixels at 600 dpi

trim_png <- function(file, pad = 20) {  # crop white margins; returns the offset removed
  img <- readPNG(file); nonwhite <- img[, , 1] < 0.98 | img[, , 2] < 0.98 | img[, , 3] < 0.98
  rows <- which(rowSums(nonwhite) > 0); cols <- which(colSums(nonwhite) > 0)
  r0 <- max(1, min(rows) - pad); r1 <- min(nrow(img), max(rows) + pad)
  c0 <- max(1, min(cols) - pad); c1 <- min(ncol(img), max(cols) + pad)
  writePNG(img[r0:r1, c0:c1, ], file)
  list(dx = c0 - 1, dy = r0 - 1, w = c1 - c0 + 1, h = r1 - r0 + 1)
}
esc <- function(s) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&(?!#)", "&amp;", s, perl = TRUE), fixed = TRUE), fixed = TRUE)   # keeps &#8211; etc.
txt <- function(x, y, s, size, anchor = "middle", rot = 0, fill = "#222222", weight = "normal")
  sprintf('<text x="%.0f" y="%.0f" font-size="%d" font-weight="%s" text-anchor="%s" fill="%s"%s>%s</text>',
          x, y, size, weight, anchor, fill, if (rot != 0) sprintf(' transform="rotate(%d %.0f %.0f)"', rot, x, y) else "", esc(s))
axis_txt <- function(mid, angle_r, s, size, off) {      # label lying along an axis arrow
  a <- -angle_r; if (a > 90) a <- a - 180; if (a <= -90) a <- a + 180
  sprintf('<text transform="translate(%.0f %.0f) rotate(%.1f)" x="0" y="%.0f" font-size="%d" text-anchor="middle" fill="#222222">%s</text>',
          mid[1], mid[2], a, off, size, s)
}
img_tag <- function(file, x, y, w, h)
  sprintf('<image x="%.0f" y="%.0f" width="%.0f" height="%.0f" xlink:href="data:image/png;base64,%s"/>', x, y, w, h, base64encode(file))
svg_open <- function(W, H)       # opens the SVG with a white background over the whole canvas
  c(sprintf('<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" width="%.1fcm" height="%.1fcm" viewBox="0 0 %d %d">',
            W / RES * 2.54, H / RES * 2.54, ceiling(W), ceiling(H)),
    sprintf('<rect x="0" y="0" width="%d" height="%d" fill="#FFFFFF"/>', ceiling(W), ceiling(H)))

# draw one sandbox without text, trim it, and return its picture file, size and label anchors
sandbox_picture <- function(file, ..., width = 5000, height = 4000, trim = TRUE) {
  png(file, width, height, res = RES); par(lwd = 2.2)
  anc <- draw_box(..., labels = FALSE, mar = c(0.5, 0.5, 0.5, 0.5)); dev.off()
  t <- if (trim) trim_png(file) else list(dx = 0, dy = 0, w = width, h = height)
  for (k in c("density", "gm", "gsd")) if (!is.null(anc[[k]])) anc[[k]] <- anc[[k]] - c(t$dx, t$dy)
  c(t, list(file = file, anc = anc))
}
# the text of a sandbox placed at (x0, y0)
sandbox_labels <- function(p, x0, y0, density = TRUE, front_label = "ln(GM / OEL)", side_label = "ln(GSD)") {
  A <- function(q) c(q[1] + x0, q[2] + y0); a <- p$anc
  c(if (density) c(
      txt(A(a$density)[1] - 60, A(a$density)[2] - 0.25 * fs, "Probability density", fs, "end"),
      txt(A(a$density)[1] - 60, A(a$density)[2] + 0.9 * fs, "(higher = more likely)", fs_small, "end", fill = "#444444")),
    axis_txt(A(a$gm), a$gm_angle, front_label, fs, 1.25 * fs),
    axis_txt(A(a$gsd), a$gsd_angle, side_label, fs, 1.2 * fs))
}

# crop several pictures of the same size to the box that holds all of them (keeps their geometry identical)
crop_together <- function(pics, pad = 20) {
  boxes <- lapply(pics, function(p) { img <- readPNG(p$file)
    nw <- img[, , 1] < 0.98 | img[, , 2] < 0.98 | img[, , 3] < 0.98
    c(range(which(rowSums(nw) > 0)), range(which(colSums(nw) > 0))) })
  b <- do.call(rbind, boxes)
  r0 <- max(1, min(b[, 1]) - pad); r1 <- max(b[, 2]) + pad; c0 <- max(1, min(b[, 3]) - pad); c1 <- max(b[, 4]) + pad
  lapply(pics, function(p) {
    img <- readPNG(p$file); r1 <- min(r1, nrow(img)); c1 <- min(c1, ncol(img))
    writePNG(img[r0:r1, c0:c1, ], p$file)
    for (k in c("density", "gm", "gsd")) if (!is.null(p$anc[[k]])) p$anc[[k]] <- p$anc[[k]] - c(c0 - 1, r0 - 1)
    p$w <- c1 - c0 + 1; p$h <- r1 - r0 + 1; p })
}

# legend of the P95 categories: coloured squares, labels, and one column of shares per entry of `shares`
ec_lab_svg <- c("< 1% of OEL", "1&#8211;10% of OEL", "10&#8211;50% of OEL", "50&#8211;100% of OEL", "> OEL")
ec_legend <- function(lx, ly, shares, headers = NULL, title = "P95 category", subtitle = "share of the sand",
                      label_w = 8.0 * fs, col_w = 2.8 * fs) {
  hex <- function(col) { v <- col2rgb(col); sprintf("#%02X%02X%02X", v[1], v[2], v[3]) }
  box <- 0.9 * fs; row <- 1.55 * fs
  out <- c(txt(lx, ly, title, fs, "start", weight = "bold"),
           txt(lx, ly + 1.15 * fs, subtitle, fs_small, "start", fill = "#444444"))
  top <- ly + 1.0 * fs
  if (!is.null(headers)) {
    for (j in seq_along(headers))
      out <- c(out, txt(lx + box + 0.5 * fs + label_w + j * col_w, top + 1.1 * fs, headers[j], fs_small, "end", weight = "bold"))
    top <- top + 1.4 * fs
  }
  for (i in 5:1) {
    yy <- top + (5 - i) * row + 0.55 * fs
    out <- c(out, sprintf('<rect x="%.0f" y="%.0f" width="%.0f" height="%.0f" fill="%s" stroke="#666666" stroke-width="4"/>',
                          lx, yy, box, box, hex(ec_cols[i])),
             txt(lx + box + 0.5 * fs, yy + 0.75 * box, ec_lab_svg[i], fs, "start"))
    for (j in seq_along(shares))
      out <- c(out, txt(lx + box + 0.5 * fs + label_w + j * col_w, yy + 0.75 * box,
                        sprintf("%.0f%%", 100 * shares[[j]][i]), fs, "end", weight = "bold"))
  }
  attr(out, "width") <- box + 0.5 * fs + label_w + length(shares) * col_w
  attr(out, "height") <- top - ly + 5 * row + 0.6 * fs
  out
}

# high-resolution PNG next to an SVG (needs the rsvg package: install.packages("rsvg"))
svg_to_png <- function(svg_file, width = 6000) {
  png_file <- sub("\\.svg$", "_hi.png", svg_file)
  if (requireNamespace("rsvg", quietly = TRUE)) rsvg::rsvg_png(svg_file, png_file, width = width)
  else message("rsvg not installed: no PNG written for ", svg_file)
  invisible(png_file)
}
