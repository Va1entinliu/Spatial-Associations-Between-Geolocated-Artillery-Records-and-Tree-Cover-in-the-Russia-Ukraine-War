# Weekly Thiessen contact line, signed distance to it, and the ESA WorldCover pixel under a point.

LAT0 <- 48.5                                   # projection: x = lon * KX, y = lat * KY (km)
KX <- 111.32 * cos(LAT0 * (pi / 180))
KY <- 110.57
NW <- 104                                      # weeks 0..103; week w = days 7w+1 .. 7w+7 (day 0 = 2023-01-01)
BORDER_OBLASTS <- c("Kharkiv", "Sumy")         # outer edges of these oblasts are the Russia-Ukraine border
SIDE <- c("Russian", "Ukrainian")              # side code 0 / 1; control codes: 1 Ukraine, 2 Russia
WC_PX <- 1 / 12000                             # WorldCover pixel size in degrees

week <- function(day) pmin(pmax((day - 1) %/% 7, 0), NW - 1)
unproject <- function(x, y) list(lon = x / KX, lat = y / KY)

# first index of the row minimum; max.col with ties "first" compares exactly
row_argmin <- function(m) max.col(-m, ties.method = "first")

nearest <- function(qx, qy, px, py, chunk = 1500) {
  idx <- integer(length(qx))
  for (s in seq(1, by = chunk, length.out = ceiling(length(qx) / chunk))) {
    r <- s:min(length(qx), s + chunk - 1)
    idx[r] <- row_argmin(outer(qx[r], px, "-")^2 + outer(qy[r], py, "-")^2)
  }
  idx
}

segment_distance <- function(xy, a, v, chunk = 1000) {
  n <- nrow(xy)
  dist <- numeric(n)
  best <- integer(n)
  vv <- v[, 1]^2 + v[, 2]^2
  for (s in seq(1, by = chunk, length.out = ceiling(n / chunk))) {
    r <- s:min(n, s + chunk - 1)
    nr <- length(r)
    dx <- outer(xy[r, 1], a[, 1], "-")
    dy <- outer(xy[r, 2], a[, 2], "-")
    vx <- rep(v[, 1], each = nr)
    vy <- rep(v[, 2], each = nr)
    frac <- pmin(pmax((dx * vx + dy * vy) / rep(vv, each = nr), 0), 1)
    rx <- dx - frac * vx
    ry <- dy - frac * vy
    sq <- rx * rx + ry * ry
    b <- row_argmin(sq)
    best[r] <- b
    dist[r] <- sqrt(sq[cbind(seq_len(nr), b)])
  }
  list(dist = dist, best = best)
}

# ------------------------------------------------------------------ WorldCover
worldcover <- function(dir) {
  files <- sort(list.files(dir, "^ESA_WorldCover_10m_2021_v200_.*_Map\\.tif$", full.names = TRUE))
  stopifnot(length(files) == 5)
  tiles <- lapply(files, function(f) {
    r <- terra::rast(f)
    list(r = r, lon0 = terra::xmin(r), lat0 = terra::ymax(r), nc = terra::ncol(r), nr = terra::nrow(r))
  })
  keys <- vapply(tiles, function(t) paste(round(t$lat0), round(t$lon0)), "")
  sample <- function(lon, lat) {
    out <- integer(length(lon))
    key <- paste(floor(lat / 3) * 3 + 3, floor(lon / 3) * 3)
    for (kk in unique(key)) {
      t <- match(kk, keys)
      if (is.na(t)) next                       # outside the five tiles: 0
      m <- which(key == kk)
      tl <- tiles[[t]]
      col <- trunc((lon[m] - tl$lon0) / WC_PX)
      row <- trunc((tl$lat0 - lat[m]) / WC_PX)
      ok <- col < tl$nc & row < tl$nr
      v <- integer(length(m))
      if (any(ok)) {
        vals <- terra::extract(tl$r, row[ok] * tl$nc + col[ok] + 1)[, 1]
        vals[is.na(vals)] <- 0L
        v[ok] <- as.integer(vals)
      }
      out[m] <- v
    }
    out
  }
  list(sample = sample)
}

# ------------------------------------------------------------------ Thiessen contact line
# tess_path: VIINA's Thiessen polygons; fr: the weekly control of each place (03_weekly_control.R).
tess_front <- function(tess_path, fr) {
  gid <- fr$geonameid
  cx <- fr$x
  cy <- fr$y
  shp <- sf::st_read(tess_path, quiet = TRUE)
  stopifnot(all(as.numeric(shp$geonameid) == gid), all(sf::st_geometry_type(shp) == "MULTIPOLYGON"))
  adm1 <- shp$ADM1_NAME
  adm1[is.na(adm1)] <- ""
  nf <- nrow(shp)
  co <- sf::st_coordinates(shp)                # X, Y, L1 ring, L2 polygon, L3 feature, in file order
  X <- co[, "X"]; Y <- co[, "Y"]; feat <- co[, "L3"]
  ring <- cumsum(c(TRUE, diff(co[, "L1"]) != 0 | diff(co[, "L2"]) != 0 | diff(feat) != 0))
  e1 <- which(ring[-1] == ring[-length(ring)])  # edge from vertex e1 to e1 + 1
  e2 <- e1 + 1
  efeat <- feat[e1]

  # shared edges: vertices rounded to 7 decimals (half to even); an edge used by two
  # polygons is internal, an edge used by one is on the outer boundary
  IX <- round(X * 1e7); IY <- round(Y * 1e7)
  swap <- !(IX[e1] < IX[e2] | (IX[e1] == IX[e2] & IY[e1] < IY[e2]))
  p1 <- ifelse(swap, e2, e1); p2 <- ifelse(swap, e1, e2)
  key <- paste(IX[p1], IY[p1], IX[p2], IY[p2])
  uk <- unique(key)                            # first-appearance order
  kid <- match(key, uk)
  cnt <- tabulate(kid, length(uk))
  stopifnot(max(cnt) <= 2)
  first <- !duplicated(kid)
  o1 <- integer(length(uk)); o1[kid[first]] <- efeat[first]
  o2 <- integer(length(uk)); o2[kid[!first]] <- efeat[!first]
  k1 <- p1[first][order(kid[first])]; k2 <- p2[first][order(kid[first])]
  P_all <- cbind((IX[k1] / 1e7) * KX, (IY[k1] / 1e7) * KY, (IX[k2] / 1e7) * KX, (IY[k2] / 1e7) * KY)
  internal <- which(cnt == 2 & o1 != o2)
  outer_e <- which(cnt == 1)
  I <- o1[internal]; J <- o2[internal]; Pi <- P_all[internal, , drop = FALSE]
  border <- adm1[o1[outer_e]] %in% BORDER_OBLASTS
  O <- o1[outer_e][border]; Po <- P_all[outer_e[border], , drop = FALSE]

  # weekly control: weekly mode; contested -> previous week's holder; contested since the baseline -> DeepState
  hold <- fr$mode
  dsm <- fr$mode_dsm
  for (c in 2:(NW + 1)) {
    m <- hold[, c] == 3
    hold[m, c] <- hold[m, c - 1]
  }
  left <- hold == 3
  hold[left] <- dsm[left]
  hold[hold == 3] <- 0L                        # column 1 = baseline, column w + 2 = week w; 1 UA, 2 RU, 0 unknown

  hI <- hold[I, -1, drop = FALSE]; hJ <- hold[J, -1, drop = FALSE]
  on_int <- (hI == 1 & hJ == 2) | (hI == 2 & hJ == 1)
  on_bor <- hold[O, -1, drop = FALSE] == 1
  ever_i <- rowSums(on_int) > 0
  ever_b <- rowSums(on_bor) > 0
  P <- rbind(Pi[ever_i, , drop = FALSE], Po[ever_b, , drop = FALSE])
  on <- rbind(on_int[ever_i, , drop = FALSE], on_bor[ever_b, , drop = FALSE])
  kind <- c(integer(sum(ever_i)), rep(1L, sum(ever_b)))
  A <- P[, 1:2, drop = FALSE]
  V <- P[, 3:4, drop = FALSE] - P[, 1:2, drop = FALSE]
  keep <- V[, 1]^2 + V[, 2]^2 > 0
  A <- A[keep, , drop = FALSE]; V <- V[keep, , drop = FALSE]; on <- on[keep, , drop = FALSE]; kind <- kind[keep]

  # point in polygon: ring edges in km, polygon bounding boxes, and a 5 km grid of place centres
  ex1 <- X[e1] * KX; ey1 <- Y[e1] * KY; ex2 <- X[e2] * KX; ey2 <- Y[e2] * KY
  ecount <- tabulate(efeat, nf)
  estart <- cumsum(c(1, ecount))[seq_len(nf)]
  vx <- X * KX; vy <- Y * KY
  bbox <- cbind(tapply(vx, feat, min), tapply(vy, feat, min), tapply(vx, feat, max), tapply(vy, feat, max))
  G <- 5
  gx <- floor(cx / G); gy <- floor(cy / G)
  g0x <- min(gx) - 1; g0y <- min(gy) - 1
  nx <- max(gx) - g0x + 2; ny <- max(gy) - g0y + 2
  cell <- (gx - g0x) * ny + (gy - g0y)
  cc <- as.vector(outer(cell, as.vector(outer(c(-1, 0, 1), c(-1, 0, 1), function(dx, dy) dx * ny + dy)), "+"))
  ii <- rep(seq_along(cell), 9)
  o <- order(cc, ii)
  cc <- cc[o]; ii <- ii[o]
  pos <- sequence(rle(cc)$lengths)
  gtable <- matrix(0L, nx * ny, max(pos))      # the places in each cell's 3 x 3 neighbourhood, in index order
  gtable[cbind(cc + 1, pos)] <- ii

  pip <- function(px, py, poly) {              # is point k inside polygon poly[k]? (even-odd rule)
    cnt <- ecount[poly]
    if (sum(cnt) == 0) return(logical(length(px)))
    rep_i <- rep(seq_along(px), cnt)
    e <- rep(estart[poly], cnt) + sequence(cnt) - 1
    x <- px[rep_i]; y <- py[rep_i]
    x1 <- ex1[e]; y1 <- ey1[e]; x2 <- ex2[e]; y2 <- ey2[e]
    cond <- (y1 > y) != (y2 > y)
    xint <- x1 + (y - y1) * (x2 - x1) / ifelse(cond, y2 - y1, 1)
    tabulate(rep_i[cond & (x < xint)], length(px)) %% 2 == 1
  }

  locate <- function(px, py) {                 # polygon containing each point; 0 = none (e.g. inside Russia)
    out <- integer(length(px))
    gxp <- floor(px / G) - g0x
    gyp <- floor(py / G) - g0y
    idx <- which(gxp >= 0 & gxp < nx & gyp >= 0 & gyp < ny)
    for (s in seq(1, by = 20000, length.out = ceiling(length(idx) / 20000))) {
      k <- idx[s:min(length(idx), s + 19999)]
      cand <- gtable[gxp[k] * ny + gyp[k] + 1, , drop = FALSE]
      valid <- cand > 0
      c1 <- pmax(cand, 1)
      d2 <- matrix(ifelse(valid, (cx[c1] - px[k])^2 + (cy[c1] - py[k])^2, Inf), nrow = length(k))
      j <- row_argmin(d2)
      at <- cbind(seq_along(k), j)
      has <- valid[at]
      kk <- k[has]; ff <- cand[at][has]       # first candidate: the polygon of the nearest place centre
      inside <- pip(px[kk], py[kk], ff)
      out[kk[inside]] <- ff[inside]
    }
    rest <- which(out == 0)                    # otherwise test every polygon whose bounding box holds the point
    for (s in seq(1, by = 200, length.out = ceiling(length(rest) / 200))) {
      k <- rest[s:min(length(rest), s + 199)]
      pk <- px[k]; qk <- py[k]
      cp <- which(bbox[, 1] <= max(pk) & bbox[, 3] >= min(pk) & bbox[, 2] <= max(qk) & bbox[, 4] >= min(qk))
      if (!length(cp)) next
      hit <- outer(pk, bbox[cp, 1], ">=") & outer(pk, bbox[cp, 3], "<=") &
             outer(qk, bbox[cp, 2], ">=") & outer(qk, bbox[cp, 4], "<=")
      w <- which(hit, arr.ind = TRUE)
      if (!nrow(w)) next
      w <- w[order(w[, 1], w[, 2]), , drop = FALSE]
      a <- w[, 1]; b <- cp[w[, 2]]
      inside <- pip(pk[a], qk[a], b)
      out[k[a[inside]]] <- b[inside]          # a point inside several polygons keeps the last
    }
    out
  }

  project <- function(xy, days, sides) {       # signed distance to the week's line, + on the point's own side
    n <- nrow(xy)
    wk <- rep_len(week(days), n)
    sides <- rep_len(sides, n)
    d <- numeric(n); held <- integer(n)
    poly <- locate(xy[, 1], xy[, 2])
    for (w in sort(unique(wk))) {
      i <- which(wk == w)
      k <- which(on[, w + 1])
      sd <- segment_distance(xy[i, , drop = FALSE], A[k, , drop = FALSE], V[k, , drop = FALSE])
      h <- ifelse(poly[i] > 0, hold[cbind(pmax(poly[i], 1), w + 2)], 2L)   # outside every polygon = Russia
      opp <- ifelse(sides[i] == 0, 1L, 2L)
      d[i] <- ifelse(h == opp, -sd$dist, sd$dist)
      held[i] <- h
    }
    list(d = d, poly = poly, held = held)
  }

  week_segments <- function(w) {
    k <- which(on[, w + 1])
    list(a = A[k, , drop = FALSE], v = V[k, , drop = FALSE], kind = kind[k])
  }

  list(project = project, locate = locate, week_segments = week_segments,
       A = A, V = V, on = on, kind = kind, hold = hold, coords = cbind(X, Y))
}
