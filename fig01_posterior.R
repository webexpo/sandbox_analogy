# Figure 1 as an SVG: the 3D sandbox and the heat map are drawn separately, trimmed to their content,
# then placed side by side in one SVG with editable text on top.
source("R/render.R")      # data + renderer
source("R/svg_tools.R")   # for svg_to_png (its other helpers are redefined below)
library(base64enc)   # install.packages("base64enc") if missing
library(png)         # install.packages("png") if missing
RES <- 600

# trim white margins of a PNG; returns the offset removed so anchors can be shifted
trim_png <- function(file, pad = 20) {
  img <- readPNG(file); nonwhite <- img[, , 1] < 0.98 | img[, , 2] < 0.98 | img[, , 3] < 0.98
  rows <- which(rowSums(nonwhite) > 0); cols <- which(colSums(nonwhite) > 0)
  r0 <- max(1, min(rows) - pad); r1 <- min(nrow(img), max(rows) + pad)
  c0 <- max(1, min(cols) - pad); c1 <- min(ncol(img), max(cols) + pad)
  writePNG(img[r0:r1, c0:c1, ], file)
  list(dx = c0 - 1, dy = r0 - 1, w = c1 - c0 + 1, h = r1 - r0 + 1)
}

## 1. the 3D sandbox alone
png("tmp/fig1a_raster.png", 5000, 4000, res = RES)
par(lwd = 2.2)
anc <- draw_box(sc(post), labels = FALSE, mar = c(0.5, 0.5, 0.5, 0.5))
dev.off()
ta <- trim_png("tmp/fig1a_raster.png")
shift <- function(p, t) c(p[1] - t$dx, p[2] - t$dy)
anc$density <- shift(anc$density, ta); anc$gm <- shift(anc$gm, ta); anc$gsd <- shift(anc$gsd, ta)

## 2. the heat map and its colour scale alone
pal <- colorRampPalette(c("#FAEEDA", "#854F0B"))(100)
png("tmp/fig1b_raster.png", 3600, 3000, res = RES)
par(lwd = 2.2)
layout(matrix(1:2, 1), widths = c(1, 0.12))
par(mar = c(0.5, 0.5, 0.5, 0.5), pty = "s")
image(ui, vi, post, col = pal, axes = FALSE, xlab = "", ylab = "", useRaster = TRUE); box(col = "grey40")
hm <- c(x0 = grconvertX(0, "user", "device"), x1 = grconvertX(1, "user", "device"),
        y0 = grconvertY(0, "user", "device"), y1 = grconvertY(1, "user", "device"))
par(mar = c(3, 0.5, 3, 0.5), pty = "m")
image(1, seq(0, 1, length.out = 100), matrix(seq(0, 1, length.out = 100), 1), col = pal, axes = FALSE, xlab = "", ylab = "")
box(col = "grey40")
lg <- c(xm = grconvertX(1, "user", "device"), y0 = grconvertY(0, "user", "device"), y1 = grconvertY(1, "user", "device"))
dev.off()
tb <- trim_png("tmp/fig1b_raster.png")
hm <- hm - c(tb$dx, tb$dx, tb$dy, tb$dy); lg <- lg - c(tb$dx, tb$dy, tb$dy)

## 3. layout: both pictures side by side, the heat map scaled to `hm_scale` of the sandbox height
fs <- 150; fs_small <- 120            # font sizes, in picture pixels at 600 dpi
hm_scale <- 0.78                      # heat map height relative to the sandbox height
gap <- 2.2 * fs                       # space between the two pictures (room for the rotated ln(GSD))
k  <- hm_scale * ta$h / tb$h          # scale factor applied to the heat-map picture
xa <- 1.2 * fs; ya <- 1.0 * fs        # where the sandbox picture starts (room for its ln(GSD) label)
xb <- xa + ta$w + gap; yb <- ya + (ta$h - k * tb$h) / 2 - 0.3 * fs
W  <- ceiling(xb + k * tb$w + 0.6 * fs); H <- ceiling(ya + ta$h + 0.6 * fs)

txt <- function(x, y, s, size, anchor = "middle", rot = 0, fill = "#222222")
  sprintf('<text x="%.0f" y="%.0f" font-size="%d" text-anchor="%s" fill="%s"%s>%s</text>',
          x, y, size, anchor, fill, if (rot != 0) sprintf(' transform="rotate(%d %.0f %.0f)"', rot, x, y) else "", s)
axis_txt <- function(mid, angle_r, s, size, off) {      # label lying along an axis arrow
  a <- -angle_r; if (a > 90) a <- a - 180; if (a <= -90) a <- a + 180
  sprintf('<text transform="translate(%.0f %.0f) rotate(%.1f)" x="0" y="%.0f" font-size="%d" text-anchor="middle" fill="#222222">%s</text>',
          mid[1], mid[2], a, off, size, s)
}
A <- function(p) c(p[1] + xa, p[2] + ya)                         # sandbox picture -> SVG
B <- function(x, y) c(xb + k * x, yb + k * y)                    # heat-map picture -> SVG
hm_c <- B((hm["x0"] + hm["x1"]) / 2, (hm["y0"] + hm["y1"]) / 2)
hm_b <- B(hm["x0"], hm["y0"]); hm_l <- B(hm["x0"], 0)
lg_t <- B(lg["xm"], lg["y1"]); lg_b <- B(lg["xm"], lg["y0"])

svg <- c(
  sprintf('<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" width="%.1fcm" height="%.1fcm" viewBox="0 0 %d %d">',
          W / RES * 2.54, H / RES * 2.54, W, H),
  sprintf('<rect x="0" y="0" width="%d" height="%d" fill="#FFFFFF"/>', W, H),   # white background
  sprintf('<image x="%.0f" y="%.0f" width="%d" height="%d" xlink:href="data:image/png;base64,%s"/>', xa, ya, ta$w, ta$h, base64encode("tmp/fig1a_raster.png")),
  sprintf('<image x="%.0f" y="%.0f" width="%.0f" height="%.0f" xlink:href="data:image/png;base64,%s"/>', xb, yb, k * tb$w, k * tb$h, base64encode("tmp/fig1b_raster.png")),
  '<g font-family="Arial, Helvetica, sans-serif">',
  '<!-- 3D sandbox -->',
  txt(A(anc$density)[1] - 60, A(anc$density)[2] + 0.35 * fs, "Probability density", fs, "end"),
  txt(A(anc$density)[1] - 60, A(anc$density)[2] + 0.35 * fs + 1.15 * fs, "(higher = more likely)", fs_small, "end", fill = "#444444"),
  axis_txt(A(anc$gm), anc$gm_angle, "ln(GM / OEL)", fs, 1.25 * fs),
  axis_txt(A(anc$gsd), anc$gsd_angle, "ln(GSD)", fs, 1.2 * fs),
  '<!-- heat map -->',
  txt(hm_c[1], hm_b[2] + 1.2 * fs, "ln(GM / OEL)", fs),
  txt(hm_l[1] - 0.45 * fs, hm_c[2], "ln(GSD)", fs, rot = -90),
  '<!-- colour scale -->',
  txt(lg_t[1], lg_t[2] - 0.4 * fs_small, "High", fs_small),
  txt(lg_b[1], lg_b[2] + 1.1 * fs_small, "Low", fs_small),
  '</g>', '</svg>')
writeLines(svg, "output/fig1_posterior.svg"); svg_to_png("output/fig1_posterior.svg")
cat(sprintf("SVG %d x %d px (%.1f x %.1f cm)\n", W, H, W / RES * 2.54, H / RES * 2.54))
