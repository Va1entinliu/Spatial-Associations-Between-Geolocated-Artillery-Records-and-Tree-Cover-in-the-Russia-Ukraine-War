# Shared code for building the sample: constants, the keyword screen, csv helpers, draw() and build_records().
# Sourced by build_sample.R and by the scripts in robustness/. Set CODE_DIR before sourcing when the working folder
# is not this one. Input locations are in paths.R.
if (!exists("CODE_DIR")) CODE_DIR <- "."
source(file.path(CODE_DIR, "paths.R"))
ART <- "artillery"; NOT_ART <- "not artillery"; CANT_TELL <- "cannot tell"
source(file.path(CODE_DIR, "tess_front.R"))
source(file.path(CODE_DIR, "judgments.R"))

SEED <- 20261126
EXAMPLE_POINT <- 16784                         # archive point (0-based) of the record drawn in the schematic
WC_NAMES <- c("10" = "tree cover", "20" = "shrubland", "30" = "grassland", "40" = "cropland", "50" = "built-up",
              "60" = "bare / sparse vegetation", "70" = "snow and ice", "80" = "permanent water",
              "90" = "herbaceous wetland", "95" = "mangroves", "100" = "moss and lichen")

# broad artillery keyword screen (case-insensitive)
GEN <- paste0(r"{artiller\w*|howitzers?|cannons?|mortars?|counter.?battery|firing (position|point|location|spot)|rocket launchers?}",
              r"{|self.propelled|towed|\bguns?\b|salvos?|barrages?}")
SHELL <- r"{shell(s|ed|ing)?}"
MOD <- paste0(r"{mlrs\w*|rszo|spgs?|sphs?|grads?|bm-?2[17]|bm-?30|uragan|smerch|tornado|tos-?1a?|sol?n?tsepe?y?o?k|buratino|himars|gmlrs}",
              r"{|m270|mars|rm-?70|vampire|9p138|prima|d-?30|d-?20|2a65|2a36|msta\w*|giatsint\w*|hyacinth|2s\d+\w*|gvo[zd]+ika}",
              r"{|akat?s?iya|akacia|tyulpan|pion|malka|nona\w*|hosta|koalitsiya|malva|phlox|m-?777s?|m109\w*|paladin|m119|l11[89]}",
              r"{|krab|caesar|pzh\w*|panzerhaubitze|archer|zuzana|dana|bohdana|as-?90|fh-?70|mt-?12|rapira|zis-?3|2b11|2b9|vasilek}",
              r"{|2b14|podnos|sani|m120|rbu-?6000|krasnopol|excalibur|\d{2,3}\s?mm}")
WIDE <- paste0("(*UCP)\\b(", GEN, "|", SHELL, "|", MOD, ")\\b")   # (*UCP): Unicode \w and \b
wide_hit <- function(text) grepl(WIDE, text, perl = TRUE, ignore.case = TRUE)

read_csv_chr <- function(path) {
  read.csv(path, colClasses = "character", na.strings = character(0), check.names = FALSE,
           encoding = "UTF-8", fileEncoding = "UTF-8-BOM")
}
# minimal quoting, CRLF line ends, UTF-8 without BOM
write_csv <- function(df, path) {
  q <- function(v) {
    v <- enc2utf8(as.character(v))
    need <- grepl("[,\"\r\n]", v)
    v[need] <- paste0("\"", gsub("\"", "\"\"", v[need]), "\"")
    v
  }
  lines <- c(paste(q(names(df)), collapse = ","), do.call(paste, c(unname(lapply(df, q)), sep = ",")))
  con <- file(path, "wb")
  writeBin(charToRaw(paste0(lines, "\r\n", collapse = "")), con)
  close(con)
}
fmt_num <- function(x, digits) {              # x rounded to digits decimals, trailing zeros dropped
  s <- sprintf(paste0("%.", digits, "f"), x)
  s <- sub("0+$", "", s)
  sub("\\.$", ".0", s)
}
int_str <- function(x) sprintf("%d", as.integer(x))
comma <- function(x) formatC(as.integer(x), big.mark = ",", format = "d")
day_date <- function(day) as.Date("2023-01-01") + day

# ------------------------------------------------------------------ draw(): matched random points
# For each record: uniform points in a disk of `radius` km (30), on WorldCover land (class not 0 or 80), with
# |d - d_record| <= `band` km (2), d measured to the front line of the record's week and signed for the record's
# side; rounds of 60 candidates, at most 300, keep the first 5 that qualify. Records are processed week by week from
# R's random stream (call set.seed() first). front = NULL drops the front condition (the band).
draw <- function(front, wc, R, rec_d, radius = 30, band = 2, n_ctrl = 5, per_round = 60, max_cand = 300) {
  wk <- week(R$day)
  res <- list()
  for (w in sort(unique(wk))) {
    ev <- which(wk == w)
    found <- integer(length(ev))
    for (round in seq_len(max_cand %/% per_round)) {
      pend <- ev[found < n_ctrl]
      if (!length(pend)) break
      n <- length(pend) * per_round
      r <- radius * sqrt(runif(n))
      th <- 2 * pi * runif(n)
      cx <- rep(R$x[pend], each = per_round) + r * cos(th)
      cy <- rep(R$y[pend], each = per_round) + r * sin(th)
      owner <- rep(pend, each = per_round)
      ll <- unproject(cx, cy)
      cls <- wc$sample(ll$lon, ll$lat)
      land <- cls > 0 & cls != 80
      if (!any(land)) next
      cx <- cx[land]; cy <- cy[land]; owner <- owner[land]; cls <- cls[land]
      if (is.null(front)) {                    # no front condition: the first land points in the disk
        ok <- seq_along(cx)
        pd <- rep(NA_real_, length(cx))
      } else {
        pd <- front$project(cbind(cx, cy), R$day[owner], R$side[owner])$d
        ok <- which(abs(pd - rec_d[owner]) <= band)
      }
      if (!length(ok)) next
      pos <- match(owner[ok], ev)
      take <- ave(seq_along(ok), pos, FUN = seq_along) <= n_ctrl - found[pos]
      ok <- ok[take]
      found <- found + tabulate(pos[take], length(ev))
      res[[length(res) + 1]] <- data.frame(owner = owner[ok], x = cx[ok], y = cy[ok], d = pd[ok], cls = cls[ok])
    }
  }
  do.call(rbind, res)
}

# ------------------------------------------------------------------ the sample (steps 1-3)
# Returns an environment holding the archive points, the study area, the keyword screen, the judgment table (jt),
# the candidate artillery records (R) in archive order with their signed distance (pn) and pixel class (rec_cls),
# the front (tf) and the WorldCover reader (wc).
build_records <- function() {
  # ------------------------------------------------------------------ 1. study area and keyword screen
  g <- readRDS(need(intermediate("archive_points.rds"), "archive_points.rds (run 01_extract_kmz.R first)"))
  stopifnot(all(g$i == seq_len(nrow(g)) - 1L))
  text_of <- function(i0) g$text[i0 + 1L]                              # i0: 0-based archive point index
  url_of <- function(i0) g$url[i0 + 1L]
  side_all <- ifelse(g$code >= 0, g$code, g$side)                      # the side code, else the side from the label
  in_window <- g$day >= 0 & g$day <= 730
  sel <- which(in_window & side_all >= 0)
  wc <- worldcover(WORLDCOVER_DIR)
  tf <- tess_front(need(file.path(VIINA_DIR, "gn_UA_tess.geojson"), "VIINA Thiessen polygons"),
                   readRDS(need(intermediate("weekly_control.rds"), "weekly_control.rds (run 02 and 03 first)")))
  cls_sel <- wc$sample(g$lon[sel], g$lat[sel])
  pr_sel <- tf$project(cbind(g$x[sel], g$y[sel]), g$day[sel], side_all[sel])
  gi <- sel[abs(pr_sel$d) <= 60 & cls_sel > 0]                         # 1-based
  case <- gi[g$cat[gi] != 6]
  hit <- case[wide_hit(text_of(case - 1L))]
  hit0 <- hit - 1L
  n_hit_text <- length(unique(text_of(hit0)))
  cat(sprintf("points 2023-2024 %s; with a side %s; within 60 km, on land %s; mapped category %s; keyword screen %s (%s descriptions)
",
              comma(sum(in_window)), comma(length(sel)), comma(length(gi)), comma(length(case)), comma(length(hit)),
              comma(n_hit_text)))

  # ------------------------------------------------------------------ 2. identification: one judgment table
  jt <- judge_points(text_of(hit0), ifelse(side_all[hit] == 0, "RU", "UA"))
  J <- function(i0) jt[match(i0, hit0), ]

  # ------------------------------------------------------------------ 3. candidate records, numbered in archive order
  gis <- hit[jt$C_code == ART]                                         # 1-based archive index
  ids <- seq_along(gis)
  dates <- day_date(g$day[gis])
  R <- list(id = ids, x = g$x[gis], y = g$y[gis], lon = g$lon[gis], lat = g$lat[gis], day = g$day[gis],
            side = as.integer(side_all[gis]), month = as.integer(format(dates, "%Y")) * 12L + as.integer(format(dates, "%m")))
  pn <- tf$project(cbind(R$x, R$y), R$day, R$side)
  rec_cls <- wc$sample(R$lon, R$lat)
  environment()
}
