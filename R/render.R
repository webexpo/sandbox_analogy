# Sandbox figures for the explanation, all from one viewpoint.
# Hand-made painter's algorithm: sand facets, glass panes and grid lines are sorted by depth, drawn back to front.

## ---- toy Bayesian calculation -------------------------------------------------------------
if (!exists("ng")) ng <- 160      # grid resolution (set ng before loading this file to change it)
if (!exists("mu_rng")) mu_rng <- c(-3.8, 0.8)   # ln(GM/OEL) shown on the sandbox floor (overridable)
if (!exists("sg_rng")) sg_rng <- c(0.05, 1.4)   # ln(GSD) shown on the sandbox floor (overridable)
ui <- seq(0, 1, length.out = ng); vi <- seq(0, 1, length.out = ng)
to_mu <- function(u) mu_rng[1] + u * diff(mu_rng)
to_sg <- function(v) sg_rng[1] + v * diff(sg_rng)
y <- c(-2.6, -2.0, -1.6, -1.3, -0.6)       # five made-up ln(x/OEL) measurements
prior <- outer(to_mu(ui), to_sg(vi), function(m, s) dlnorm(s, -0.1744, 1 / sqrt(2.5523)))  # flat in ln GM
lik   <- outer(to_mu(ui), to_sg(vi), Vectorize(function(m, s) prod(dnorm(y, m, s))))
post  <- prior * lik
sc <- function(z) z / max(z)

ec_cols <- c("darkcyan", "chartreuse4", "darkseagreen2", "orange", "red")   # Tool1 scheme
ec_lab  <- c("< 1% OEL", "1-10% OEL", "10-50% OEL", "50-100% OEL", "> OEL")
ec_of <- function(u, v) findInterval(exp(to_mu(u) + qnorm(0.95) * to_sg(v)), c(0.01, 0.1, 0.5, 1)) + 1
ec_prob <- sapply(1:5, function(k) sum(post[outer(ui, vi, ec_of) == k])) / sum(post)

## ---- renderer ------------------------------------------------------------------------------
# z: ng x ng heights (max 1); col_of(u, v): facet colour (hex); panes: list of list(u =, v =) floor traces,
# each with front = FALSE for a pane seen behind the sand (no grid drawn through the sand, cut line hidden by the mound),
# and ghost = TRUE to show such a pane faintly through the sand in front of it
draw_box <- function(z, col_of = function(u, v) "#F2D9AE", panes = list(), theta = -28, phi = 26,
                     zmax = 1.15, pane_top = 1.0, density_lab = TRUE, cex = 0.85, mar = c(2, 5, 1, 0), main = NULL, labels = TRUE, flat_steps = FALSE) {
  op <- par(mar = mar)
  pm <- persp(ui, vi, z * 0, zlim = c(0, zmax), theta = theta, phi = phi, expand = 0.55, d = 4,
              box = FALSE, border = NA, col = NA, scale = TRUE)
  proj <- function(x, y, h) { v4 <- cbind(x, y, h, 1) %*% pm; list(x = v4[,1]/v4[,4], y = v4[,2]/v4[,4], d = v4[,3]) }
  zfun <- function(uu, vv) {
    i <- pmin(pmax(uu * (ng - 1) + 1, 1), ng); j <- pmin(pmax(vv * (ng - 1) + 1, 1), ng)
    i0 <- floor(i); j0 <- floor(j); i1 <- pmin(i0 + 1, ng); j1 <- pmin(j0 + 1, ng); a <- i - i0; b <- j - j0
    (1-a)*(1-b)*z[cbind(i0,j0)] + a*(1-b)*z[cbind(i1,j0)] + (1-a)*b*z[cbind(i0,j1)] + a*b*z[cbind(i1,j1)]
  }
  wall <- function(x, y, fill, h = 0.05) {
    p <- proj(c(x, rev(x)), c(y, rev(y)), c(0, 0, h, h)); polygon(p$x, p$y, col = fill, border = "#6E5636", lwd = 0.8)
  }
  wall(c(0, 1), c(1, 1), "#B89B72"); wall(c(1, 1), c(0, 1), "#A88B62")          # back walls

  items <- list(); add <- function(it) items[[length(items) + 1]] <<- it
  L <- c(-0.5, -0.6, 0.8); L <- L / sqrt(sum(L^2)); k <- 0.55 / zmax; du <- ui[2] - ui[1]
  for (i in 1:(ng - 1)) for (j in 1:(ng - 1)) {
    xs <- ui[c(i, i+1, i+1, i)]; ys <- vi[c(j, j, j+1, j+1)]; zs <- z[cbind(c(i, i+1, i+1, i), c(j, j, j+1, j+1))]
    nx <- -(zs[2] - zs[1] + zs[3] - zs[4]) / 2 * k / du; ny <- -(zs[4] - zs[1] + zs[3] - zs[2]) / 2 * k / du
    f <- 0.55 + 0.5 * max(0, sum(c(nx, ny, 1) * L) / sqrt(nx^2 + ny^2 + 1))
    # colour from the facet centre; on a steep step (piecewise-flat priors) from its highest corner,
    # so that the side wall of a block takes the colour of the block
    k_top <- which.max(zs)
    steep <- flat_steps && diff(range(zs)) > 0.05     # only for piecewise-flat priors (flat_steps = TRUE)
    cpos <- if (steep) c(xs[k_top], ys[k_top]) else c(mean(xs), mean(ys))
    if (steep) f <- 0.78                      # step walls: one even shade (avoids stripes)
    cc <- pmin(1, col2rgb(col_of(cpos[1], cpos[2])) / 255 * f)
    p <- proj(xs, ys, zs)
    add(list(type = "poly", x = p$x, y = p$y, d = mean(p$d), col = rgb(cc[1], cc[2], cc[3])))
  }
  below <- list(); cuts <- list()
  pane_fill <- adjustcolor("#5B7FA6", 0.07); pane_line <- adjustcolor("#3C5A7D", 0.55)
  for (pn in panes) {
    uu <- pn$u; vv <- pn$v; m <- length(uu); hs <- seq(0, pane_top, length.out = 9)
    front <- !isFALSE(pn$front) && !isFALSE(pn$below)   # front pane: grid shown through the sand down to the floor
    zs <- zfun(uu, vv)                                   # sand height along the pane
    for (a in 1:(m - 1)) for (b in 1:8) {
      p <- proj(uu[c(a, a+1, a+1, a)], vv[c(a, a+1, a+1, a)], hs[c(b, b, b+1, b+1)])
      add(list(type = "poly", x = p$x, y = p$y, d = mean(p$d), col = pane_fill))
    }
    for (a in round(seq(1, m, length.out = 12))) {
      # part above the sand: depth-sorted with everything else, in short pieces
      h_from <- if (front) zs[a] else 0
      hh <- seq(h_from, pane_top, length.out = 9)
      for (b in 1:8) {
        p <- proj(rep(uu[a], 2), rep(vv[a], 2), hh[c(b, b+1)])
        add(list(type = "line", x = p$x, y = p$y, d = mean(p$d), col = pane_line))
      }
      # part under the sand of a front pane: drawn lighter, on top, from the floor to the sand surface
      if (front && zs[a] > 0.002) below[[length(below) + 1]] <- proj(rep(uu[a], 2), rep(vv[a], 2), c(0, zs[a]))
    }
    for (a in 1:(m - 1)) {
      p <- proj(uu[c(a, a+1)], vv[c(a, a+1)], rep(pane_top, 2))
      add(list(type = "line", x = p$x, y = p$y, d = mean(p$d), col = adjustcolor("#3C5A7D", 0.35)))
    }
    # the pane's bottom edge on the floor: lighter and on top for a front pane, depth-sorted otherwise
    f <- proj(uu, vv, rep(0, m))
    if (front) below[[length(below) + 1]] <- f
    else for (a in 1:(m - 1))
      add(list(type = "line", x = f$x[c(a, a+1)], y = f$y[c(a, a+1)], d = mean(f$d[c(a, a+1)]) + 0.03, col = pane_line))
    # where the pane cuts the sand: on top for a front pane, depth-sorted (so the mound can hide it) otherwise
    q <- proj(uu, vv, zs)
    if (front) cuts[[length(cuts) + 1]] <- q
    else for (a in 1:(m - 1))
      add(list(type = "line", x = q$x[c(a, a+1)], y = q$y[c(a, a+1)], d = mean(q$d[c(a, a+1)]) + 0.03,
               col = "#2F4A6A", lwd = 1.1))
  }
  for (it in items[order(sapply(items, `[[`, "d"))]) {
    if (it$type == "poly") polygon(it$x, it$y, col = it$col, border = NA) else lines(it$x, it$y, col = it$col, lwd = if (is.null(it$lwd)) 0.6 else it$lwd)
  }
  for (p in below) lines(p$x, p$y, col = adjustcolor("#3C5A7D", 0.3), lwd = 0.5)   # buried part of the grid, lighter
  for (p in cuts) lines(p$x, p$y, col = "#2F4A6A", lwd = 1.1)                       # where each pane cuts the sand
  # "ghost" panes: the whole pane drawn again, faintly, over the sand that hides it
  for (pn in panes) if (isTRUE(pn$ghost)) {
    uu <- pn$u; vv <- pn$v; m <- length(uu); zs <- zfun(uu, vv)
    p1 <- proj(uu, vv, rep(0, m)); p2 <- proj(rev(uu), rev(vv), rep(pane_top, m))
    polygon(c(p1$x, p2$x), c(p1$y, p2$y), col = adjustcolor("#5B7FA6", 0.06), border = NA)
    for (a in round(seq(1, m, length.out = 12))) {
      p <- proj(rep(uu[a], 2), rep(vv[a], 2), c(0, pane_top)); lines(p$x, p$y, col = adjustcolor("#3C5A7D", 0.28), lwd = 0.5)
    }
    lines(p1$x, p1$y, col = adjustcolor("#3C5A7D", 0.35), lwd = 0.6)
    q <- proj(uu, vv, zs); lines(q$x, q$y, col = adjustcolor("#2F4A6A", 0.55), lwd = 1.0)
  }
  # cut faces of the sand along the two front edges (visible when sand reaches an edge)
  p1 <- proj(rep(0, ng), vi, z[1, ]); p0 <- proj(rep(0, ng), rev(vi), rep(0, ng))
  polygon(c(p1$x, p0$x), c(p1$y, p0$y), col = "#D9B987", border = NA)
  p1 <- proj(ui, rep(0, ng), z[, 1]); p0 <- proj(rev(ui), rep(0, ng), rep(0, ng))
  polygon(c(p1$x, p0$x), c(p1$y, p0$y), col = "#E2C79B", border = NA)
  wall(c(0, 0), c(0, 1), "#C9AE86"); wall(c(0, 1), c(0, 0), "#D8BF98")              # front walls
  if (!is.null(main)) title(main, line = 0.5, font.main = 1, cex.main = 1.6)

  P <- function(x, y, h) trans3d(x, y, h, pm)
  dev_xy <- function(p) c(grconvertX(p$x, "user", "device"), grconvertY(p$y, "user", "device"))
  anchors <- list()
  if (density_lab) {
    a0 <- P(1, 1, 0); a1 <- P(1, 1, zmax)
    arrows(a0$x, a0$y, a1$x, a1$y, length = 0.07, col = "grey30")
    if (labels) text(a1$x, a1$y, "Probability density\n(higher = more likely)", pos = 4, cex = cex * 0.95, col = "grey20", xpd = NA)
    anchors$density <- dev_xy(a1)
  }
  e <- P(c(0, 1), c(0, 0), c(0, 0))
  arrows(e$x[1], e$y[1] - 0.045, e$x[2], e$y[2] - 0.045, length = 0.06, col = "grey30", xpd = NA)
  if (labels) text(mean(e$x), mean(e$y) - 0.075, "ln(GM / OEL)", pos = 1, cex = cex, xpd = NA)
  anchors$gm <- dev_xy(list(x = mean(e$x), y = mean(e$y) - 0.045))
  anchors$gm_angle <- atan2(-(grconvertY(e$y[2], "user", "device") - grconvertY(e$y[1], "user", "device")),
                            grconvertX(e$x[2], "user", "device") - grconvertX(e$x[1], "user", "device")) * 180 / pi
  e <- P(c(0, 0), c(0, 1), c(0, 0))
  arrows(e$x[1] - 0.03, e$y[1] - 0.045, e$x[2] - 0.03, e$y[2] - 0.045, length = 0.06, col = "grey30", xpd = NA)
  if (labels) text(mean(e$x) - 0.03, mean(e$y) - 0.045, "ln(GSD)", pos = 2, cex = cex, xpd = NA)
  anchors$gsd <- dev_xy(list(x = mean(e$x) - 0.03, y = mean(e$y) - 0.045))
  anchors$gsd_angle <- atan2(-(grconvertY(e$y[2], "user", "device") - grconvertY(e$y[1], "user", "device")),
                             grconvertX(e$x[2], "user", "device") - grconvertX(e$x[1], "user", "device")) * 180 / pi
  par(op)
  invisible(anchors)
}
heatmap2d <- function(z) {
  pal <- colorRampPalette(c("#FAEEDA", "#854F0B"))(100)
  par(pty = "s"); image(ui, vi, z, col = pal, axes = FALSE, xlab = "", ylab = "", useRaster = TRUE)
  box(col = "grey40"); mtext("ln(GM / OEL)", 1, 1, cex = 0.9); mtext("ln(GSD)", 2, 1, cex = 0.9); par(pty = "m")
}

