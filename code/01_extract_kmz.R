# Step 1: geolocated points of the Ukraine Control Map archive, with their descriptions and a rule-based category.
#
# Snapshots: OWL_ARCHIVE_DIR holds daily KMZ exports named YYMMDD_HHMM.kmz; the last export of each day is read.
# Folders read: the current geolocation folders of every snapshot (below, CURRENT) and the archive folders (name
# containing "Archive", which accumulate older geolocations) of the first snapshot of each month and of the last one.
# A point is a Placemark with a Point. The same point appears in many snapshots; points are matched on the key
# (longitude and latitude rounded to 4 decimals, the first URL in the description, or name + first 60 characters of the
# description when there is none) and kept in the order in which they first appear, with the values of their first
# appearance. A point counts as archive-only if it never appeared in a current folder; an empty description is filled
# from a later appearance.
# Date: the bracketed date at the start of the name, read as dd/mm/yy or yy/mm/dd, whichever is valid, not after the
# first snapshot showing the point and at most 400 days before it, the latest such date; "XX" as day -> 15th
# (precision month). Otherwise the date of the first snapshot (precision snapshot).
# Side: "Ru" / "Ua" in the name, else the side code ("code: RU|UA") in the description, else the folder name. The side
# code itself is kept as `code`.
# Category of the object at the point, from the description:
#   1. passive "X <strike verb> ... by Y" -> object phrase X;  2. active "Y <strike verb> X" -> X (role target);
#   3. only firing / launch verbs -> whole text (role shooter); 4. otherwise whole text (role object).
#   category = first match in the order air defence / EW, artillery, armour, logistics, drone team, infantry /
#   position, other. drone = the text mentions a drone, FPV, UAV, loitering munition or a drop.
# Regular expressions use Unicode \w, \b and \d ((*UCP)); \s and trimming use the full Unicode whitespace set.
#
# Writes INTERMEDIATE_DIR/archive_points.rds: one row per point; i is the 0-based point number used everywhere else.
# Run from code/:  Rscript 01_extract_kmz.R      Packages: xml2, parallel. About 5 minutes with 8 workers.
local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(f) && file.exists(file.path(dirname(f), "paths.R"))) setwd(dirname(normalizePath(f)))
})
source("paths.R")
suppressPackageStartupMessages(library(xml2))

# ------------------------------------------------------------------ text helpers
# Unicode whitespace, as literal characters so that PCRE always runs in UTF-8 mode
WS <- "\t\n\u000b\u000c\r\u001c-\u001f \u0085   -     　"
u_re <- function(p) {                          # PCRE with Unicode classes and Unicode whitespace
  p <- gsub("\\s", paste0("[", WS, "]"), p, fixed = TRUE)
  paste0("(*UCP)", gsub("\\S", paste0("[^", WS, "]"), p, fixed = TRUE))
}
ws_strip <- function(x) gsub(sprintf("^[%s]+|[%s]+$", WS, WS), "", x, perl = TRUE)
na0 <- function(x) ifelse(is.na(x), "", x)
first_match <- function(pattern, x, ignore.case = FALSE) {   # first match of pattern in x, "" if none
  m <- regexpr(pattern, x, perl = TRUE, ignore.case = ignore.case)
  out <- rep("", length(x))
  out[m > 0] <- regmatches(x, m)
  out
}
group1 <- function(pattern, x) {                # first capture group of the first match, NA if none
  m <- regexpr(pattern, x, perl = TRUE)
  s <- attr(m, "capture.start")[, 1]; l <- attr(m, "capture.length")[, 1]
  ifelse(m > 0, substr(x, s, s + l - 1), NA_character_)
}

# Coordinates are read as the double nearest to the decimal string. With at most 15 significant
# digits the digits form an integer N < 2^53 and N / 10^k is a single IEEE division of exact operands, hence correctly
# rounded (as.numeric is not always). round4: the decimal rounding of the exact binary value x, half to even;
# it only depends on x when the string is exactly a midpoint (e.g. 38.26815), where x is compared with the string
# exactly (Dekker's product); the result is the double nearest to the rounded 4-decimal value.
P10 <- 10^(0:22)
NUM_RX <- "^([+-]?)([0-9]*)(?:[.]([0-9]*))?$"
split_num <- function(s) {                       # sign, all digits, number of decimals; NA if not a plain decimal
  m <- regmatches(s, regexec(NUM_RX, s, perl = TRUE))
  ok <- lengths(m) == 4
  ok[ok] <- vapply(m[ok], function(v) nchar(v[3]) + nchar(v[4]) > 0, TRUE)
  neg <- rep(NA, length(s)); digits <- rep(NA_character_, length(s)); ndec <- rep(NA_integer_, length(s))
  neg[ok] <- vapply(m[ok], `[`, "", 2) == "-"
  digits[ok] <- paste0(vapply(m[ok], `[`, "", 3), vapply(m[ok], `[`, "", 4))
  ndec[ok] <- nchar(vapply(m[ok], `[`, "", 4))
  data.frame(neg, digits, ndec)
}
parse_coord <- function(s) {
  s <- ws_strip(s)
  p <- split_num(s)
  d <- sub("^0+(?=[0-9])", "", p$digits, perl = TRUE)
  fast <- !is.na(d) & nchar(d) <= 15 & p$ndec <= 22
  x <- suppressWarnings(as.numeric(s))
  x[fast] <- as.numeric(d[fast]) / P10[p$ndec[fast] + 1]
  x[fast & p$neg] <- -x[fast & p$neg]
  attr(x, "slow") <- sum(!fast & !is.na(x))
  x
}
two_prod <- function(a, b) {                     # a * b = p + e exactly (Dekker / Veltkamp)
  p <- a * b
  ca <- 134217729 * a; ah <- ca - (ca - a); al <- a - ah
  cb <- 134217729 * b; bh <- cb - (cb - b); bl <- b - bh
  list(p = p, e = ((ah * bh - p) + ah * bl + al * bh) + al * bl)
}
round4 <- function(s, x) {
  p <- split_num(ws_strip(s))
  out <- x
  for (j in which(!is.na(p$digits) & p$ndec > 4)) {
    dg <- p$digits[j]; nd <- p$ndec[j]
    A <- as.numeric(substr(dg, 1, nchar(dg) - nd + 4))  # integer part and four decimals, as an integer
    tail <- sub("0+$", "", substr(dg, nchar(dg) - nd + 5, nchar(dg)))
    up <- if (tail == "") FALSE else if (tail != "5") substr(tail, 1, 1) >= "5" else {
      dz <- sub("0+$", "", dg)
      N <- as.numeric(dz); k <- nd - (nchar(dg) - nchar(dz))
      stopifnot(N < 2^53, k <= 22)
      tp <- two_prod(abs(x[j]), P10[k + 1])
      sgn <- sign((tp$p - N) + tp$e)                    # sign of |x| * 10^k - N, exact
      if (sgn != 0) sgn > 0 else A %% 2 == 1
    }
    out[j] <- (A + up) / 1e4 * (if (p$neg[j]) -1 else 1)
  }
  out
}

# HTML entity decoding: numeric references; named references of HTML5. Names that HTML5 also accepts without the
# semicolon are the Latin-1 set below, and a longer run of letters starting with one of them is decoded up to it
# (e.g. "&para=1" -> "¶=1"). Named references with a semicolon outside the table are reported.
LATIN1 <- c("nbsp", "iexcl", "cent", "pound", "curren", "yen", "brvbar", "sect", "uml", "copy", "ordf", "laquo", "not",
  "shy", "reg", "macr", "deg", "plusmn", "sup2", "sup3", "acute", "micro", "para", "middot", "cedil", "sup1", "ordm",
  "raquo", "frac14", "frac12", "frac34", "iquest", "Agrave", "Aacute", "Acirc", "Atilde", "Auml", "Aring", "AElig",
  "Ccedil", "Egrave", "Eacute", "Ecirc", "Euml", "Igrave", "Iacute", "Icirc", "Iuml", "ETH", "Ntilde", "Ograve",
  "Oacute", "Ocirc", "Otilde", "Ouml", "times", "Oslash", "Ugrave", "Uacute", "Ucirc", "Uuml", "Yacute", "THORN",
  "szlig", "agrave", "aacute", "acirc", "atilde", "auml", "aring", "aelig", "ccedil", "egrave", "eacute", "ecirc",
  "euml", "igrave", "iacute", "icirc", "iuml", "eth", "ntilde", "ograve", "oacute", "ocirc", "otilde", "ouml",
  "divide", "oslash", "ugrave", "uacute", "ucirc", "uuml", "yacute", "thorn", "yuml")
LEGACY <- c(setNames(160:255, LATIN1), quot = 34, amp = 38, lt = 60, gt = 62, QUOT = 34, AMP = 38, LT = 60, GT = 62,
            COPY = 169, REG = 174)
SEMI <- c(LEGACY, apos = 39, ndash = 8211, mdash = 8212, lsquo = 8216, rsquo = 8217, sbquo = 8218, ldquo = 8220,
          rdquo = 8221, bdquo = 8222, hellip = 8230, bull = 8226, euro = 8364, trade = 8482, larr = 8592,
          rarr = 8594, uarr = 8593, darr = 8595, prime = 8242, Prime = 8243, laquo = 171, raquo = 187, dagger = 8224,
          Dagger = 8225, permil = 8240, lsaquo = 8249, rsaquo = 8250, minus = 8722, thinsp = 8201, ensp = 8194,
          emsp = 8195, zwj = 8205, zwnj = 8204, lrm = 8206, rlm = 8207, deg = 176)
SEMI <- SEMI[!duplicated(names(SEMI))]
CP1252 <- c(`128` = 8364, `130` = 8218, `131` = 402, `132` = 8222, `133` = 8230, `134` = 8224, `135` = 8225,
            `136` = 710, `137` = 8240, `138` = 352, `139` = 8249, `140` = 338, `142` = 381, `145` = 8216, `146` = 8217,
            `147` = 8220, `148` = 8221, `149` = 8226, `150` = 8211, `151` = 8212, `152` = 732, `153` = 8482,
            `154` = 353, `155` = 8250, `156` = 339, `158` = 382, `159` = 376)
CHARREF <- "&(#[0-9]+;?|#[xX][0-9a-fA-F]+;?|[^\\t\\n\\f <&#;]{1,32};?)"
unknown_refs <- character(0)
charref <- function(s) {                        # s = the reference without "&"
  if (substr(s, 1, 1) == "#") {
    hex <- substr(s, 2, 2) %in% c("x", "X")
    digits <- sub(";$", "", substr(s, if (hex) 3 else 2, nchar(s)))
    num <- if (hex) sum(strtoi(strsplit(tolower(digits), "")[[1]], 16L) * 16^((nchar(digits) - 1):0))
           else as.numeric(digits)
    if (num == 0) return("�")
    if (num == 13) return("\r")
    if (num >= 128 && num <= 159) return(if (as.character(num) %in% names(CP1252)) intToUtf8(CP1252[[as.character(num)]])
                                         else intToUtf8(num))
    if ((num >= 0xD800 && num <= 0xDFFF) || num > 0x10FFFF) return("�")
    if ((num >= 1 && num <= 8) || num == 11 || (num >= 14 && num <= 31) || num == 127 ||
        (num >= 0xFDD0 && num <= 0xFDEF) || num %% 65536 >= 0xFFFE) return("")
    return(intToUtf8(num))
  }
  if (endsWith(s, ";") && substr(s, 1, nchar(s) - 1) %in% names(SEMI)) return(intToUtf8(SEMI[[substr(s, 1, nchar(s) - 1)]]))
  if (s %in% names(LEGACY)) return(intToUtf8(LEGACY[[s]]))
  if (endsWith(s, ";") && grepl("^[A-Za-z][A-Za-z0-9]*;$", s)) unknown_refs <<- c(unknown_refs, s)
  if (nchar(s) > 2) for (x in (nchar(s) - 1):2) {
    pre <- substr(s, 1, x)
    if (pre %in% names(LEGACY)) return(paste0(intToUtf8(LEGACY[[pre]]), substr(s, x + 1, nchar(s))))
  }
  paste0("&", s)
}
html_unescape <- function(x) {
  k <- which(grepl("&", x, fixed = TRUE))
  if (!length(k)) return(x)
  m <- gregexpr(CHARREF, x[k], perl = TRUE)
  regmatches(x[k], m) <- lapply(regmatches(x[k], m), function(v) vapply(substring(v, 2), charref, ""))
  x
}

# ------------------------------------------------------------------ reading one snapshot
NS <- c(k = "http://www.opengis.net/kml/2.2")
CURRENT <- c("Russian Geolocations (~30 Days)", "Ukraine Geolocations (~30 Days)",
             "Russian Federation & Pro-Russian Areas Geolocations", "Ukraine")
URL <- u_re("https?://\\S+")
BR <- u_re("^\\s*\\[([^\\]]+)\\]")
CODE_RX <- u_re("code:\\s*(RU|UA)")

read_snapshot <- function(path, dstr, read_archive) {
  names_in <- utils::unzip(path, list = TRUE)$Name
  kml <- if ("doc.kml" %in% names_in) "doc.kml" else names_in[endsWith(tolower(names_in), ".kml")][1]
  doc <- read_xml(unz(path, kml))
  folders <- xml_find_all(doc, "/*/k:Document[1]/k:Folder", NS)
  out <- list()
  slow <- 0                                       # coordinates parsed with as.numeric (more than 15 digits)
  for (fo in folders) {
    fname <- ws_strip(na0(xml_text(xml_find_first(fo, "./k:name", NS))))
    arch <- grepl("Archive", fname, fixed = TRUE)
    if (!(fname %in% CURRENT || (arch && read_archive))) next
    pm <- xml_find_all(fo, ".//k:Placemark", NS)
    if (!length(pm)) next
    co <- strsplit(ws_strip(na0(xml_text(xml_find_first(pm, ".//k:Point/k:coordinates", NS)))), ",", fixed = TRUE)
    ok <- lengths(co) >= 2
    lon_s <- vapply(co, function(v) if (length(v) >= 1) v[1] else NA_character_, "")
    lat_s <- vapply(co, function(v) if (length(v) >= 2) v[2] else NA_character_, "")
    lon <- parse_coord(lon_s); lat <- parse_coord(lat_s)
    slow <- slow + attr(lon, "slow") + attr(lat, "slow")
    ok <- ok & !is.na(lon) & !is.na(lat)
    if (!any(ok)) next
    pm <- pm[ok]; lon <- as.vector(lon[ok]); lat <- as.vector(lat[ok]); lon_s <- lon_s[ok]; lat_s <- lat_s[ok]
    nm <- ws_strip(na0(xml_text(xml_find_first(pm, "./k:name", NS))))
    de <- html_unescape(na0(xml_text(xml_find_first(pm, "./k:description", NS))))
    u <- sub("[).,]+$", "", first_match(URL, de))
    side <- ifelse(grepl("(*UCP)\\bru\\b", nm, perl = TRUE, ignore.case = TRUE), 0L,
                   ifelse(grepl("(*UCP)\\bua\\b", nm, perl = TRUE, ignore.case = TRUE), 1L, -1L))
    mc <- group1(CODE_RX, de)
    code <- ifelse(is.na(mc), -1L, ifelse(mc == "RU", 0L, 1L))
    by_folder <- if (grepl("Russia", fname, fixed = TRUE)) 0L else if (grepl("Ukrain", fname, fixed = TRUE)) 1L else -1L
    side <- ifelse(side < 0, ifelse(code >= 0, code, by_folder), side)
    out[[length(out) + 1]] <- data.frame(
      key = sprintf("%.17g|%.17g|%s", round4(lon_s, lon), round4(lat_s, lat),
                    ifelse(u != "", u, paste0(nm, substr(de, 1, 60)))),
      dstr = dstr, lon = lon, lat = lat, side = side, tok = na0(group1(BR, nm)), arch = arch, nm = nm, de = de,
      code = code, url = u)
  }
  list(rows = do.call(rbind, out), unknown = unknown_refs, slow = slow)
}

# ------------------------------------------------------------------ date, cleaning, classification
valid_date <- function(y, mo, d) {
  ok <- !is.na(y) & !is.na(mo) & !is.na(d) & y >= 1 & y <= 9999 & mo >= 1 & mo <= 12 & d >= 1
  leap <- (y %% 4 == 0 & y %% 100 != 0) | y %% 400 == 0
  mdays <- c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)[pmin(pmax(mo, 1), 12)] + (mo == 2 & leap)
  ok & d <= mdays
}
mk_date <- function(y, mo, d) as.Date(sprintf("%04d-%02d-%02d", as.integer(y), as.integer(mo), as.integer(d)))
is_digits <- function(s) grepl("^[0-9]+$", s)

parse_date <- function(tok, seen) {             # one bracketed date token; returns list(date, prec)
  parts <- ws_strip(strsplit(tok, "/", fixed = TRUE)[[1]])
  if (endsWith(tok, "/")) parts <- c(parts, "")  # a trailing slash gives an empty part
  cands <- as.Date(character(0))
  prec <- 0L
  if (length(parts) == 3) {
    a <- parts[1]; b <- parts[2]; c <- parts[3]
    if (grepl("[xX]", b)) return(list(seen, 2L))
    if (grepl("[xX]", a) || grepl("[xX]", c)) prec <- 1L
    num <- function(s, default) if (grepl("[xX]", s) || !is_digits(s)) default else as.numeric(s)
    if (!grepl("^[+-]?[0-9]+(_[0-9]+)*$", b)) return(list(seen, 2L))
    mo <- as.numeric(gsub("_", "", b))
    for (yd in list(list(num(c, NA), num(a, 15)), list(num(a, NA), num(c, 15)))) {
      y <- yd[[1]]; d <- yd[[2]]
      if (is.na(y)) next
      if (y < 100) y <- y + 2000
      if (valid_date(y, mo, d)) cands <- c(cands, mk_date(y, mo, d))
    }
  } else if (length(parts) == 2 && all(is_digits(parts))) {
    d <- as.numeric(parts[1]); mo <- as.numeric(parts[2])
    yr <- as.numeric(format(seen, "%Y"))
    for (y in c(yr, yr - 1)) if (valid_date(y, mo, d)) cands <- c(cands, mk_date(y, mo, d))
  }
  cands <- cands[cands <= seen & as.numeric(seen - cands) <= 400]
  if (!length(cands)) return(list(seen, 2L))
  list(max(cands), prec)
}

TIMESTAMP <- u_re("^\\s*(\\d{1,2}:\\d{2}(\\s*-\\s*\\d{1,2}:\\d{2})?\\s*)+")
clean <- function(desc) {
  t <- gsub(u_re("<br\\s*/?>"), "\n", desc, perl = TRUE)
  t <- gsub("<[^>]+>", " ", t, perl = TRUE)
  body <- group1(u_re("(?s)Description:\\s*(.*?)(?:\\n|$)"), t)
  body <- ifelse(is.na(body), t, body)
  body <- gsub(URL, " ", body, perl = TRUE)
  body <- gsub(u_re("\\b(code|layer):\\s*\\S+"), " ", body, perl = TRUE)
  body <- sub(TIMESTAMP, "", body, perl = TRUE)
  ws_strip(gsub(u_re("\\s+"), " ", body, perl = TRUE))
}

CATS <- c("adew", "artillery", "armour", "logistics", "droneteam", "infantry", "other")
KW <- c(
  adew = paste0(r"(\b(tor(-m\d)?|buk(-m\d)?|pantsir(-s1)?|osa|strela(-10)?|s-?300|s-?400|sam|sam system|air defen[cs]e|anti-?aircraft)",
                r"(|zu-23(-2)?|shilka|tunguska|iris-t|nasams|patriot|gepard|avenger|stormer|ew|ew system|electronic warfare)",
                r"(|jammer|jammers|jamming|radar|radars|krasukha|zhitel|pole-21|borisoglebsk|leer-3|rb-341v|r-330\w*)\b)"),
  artillery = paste0(r"(\b(artillery|howitzers?|spg|sph|2s\d+\w*|msta(-s|-b)?|giatsint|hyacinth|akatsiya|gvozdika|pion|malva)",
                     r"(|d-30|d-20|2a65|2a36|m777s?|m109\w*|m119|l119|krab|caesar|pzh(-?2000)?|bohdana|zuzana|dana|archer)",
                     r"(|as-90|fh-70|grad|bm-21|bm-27|bm-30|uragan|smerch|tornado(-s|-g)?|tos-1a?|solntsepyok|mlrs|rszo|himars)",
                     r"(|m270|rm-70|vampire mlrs|mortars?|cannon|rapira|mt-12|towed gun|gun crew|artillery crew|anti-tank gun)\b)"),
  armour = paste0(r"(\b(tanks?|t-\d\d\w*|bmp(-\d\w*)?|bmd(-\d\w*)?|btr(-\d+\w*)?|mt-?lbs?|afvs?|ifvs?|apcs?|bradleys?|strykers?)",
                  r"(|leopards?|abrams|challenger|marders?|cv90|m113s?|kozak|maxxpro|mraps?|humvees?|hmmwvs?|tigr|typhoon-k)",
                  r"(|armou?red vehicles?|armou?red|armou?r|vehicle column|columns?|bmpt|brdm(-2)?|kirpi|senator|roshel)",
                  r"(|varta|bushmaster|mastiff|husky|novator|bmr|imr|mine-?clearing|engineering vehicle|bridgelayer)\b)"),
  logistics = paste0(r"(\b(trucks?|lorr(y|ies)|ural|kamaz|gaz-\w+|vehicles?|cars?|vans?|pickups?|supply|supplies|logistics)",
                     r"(|ammo|ammunition|depot|warehouse|fuel|train|trains|bridge|pontoon|crossing|boats?|ferry|ferries)\b)"),
  droneteam = paste0(r"(\b(drone operators?|drone teams?|drone crews?|drone group positions?|uav operators?|uav teams?)",
                     r"(|operators?|launch sites?|launch positions?|control points?|antennas?|starlinks?|repeater)\b)"),
  infantry = paste0(r"(\b(infantry|infantrymen|soldiers?|troops|personnel|servicem[ae]n|assault groups?|assault teams?)",
                    r"(|stormtroopers?|storm troopers?|trench(es)?|dugouts?|positions?|fortifications?|bunkers?|foxholes?)",
                    r"(|firing points?|strong ?points?|strongholds?|observation posts?|houses?|buildings?|basements?)",
                    r"(|motorcycl\w*|motorbikes?|buggy|buggies|atvs?|men|group|squad|retreating|pow|prisoners?)\b)"))
KW <- vapply(KW, u_re, "")
STRIKE <- u_re(paste0(r"(\b(hit|hits|hitting|struck|strikes?|striking|(air|fpv-?|drone-?)strikes?|destroy(ed|s|ing)?)",
  r"(|damag(ed|es|ing)|shell(ed|s|ing)|attack(ed|s|ing)?|bomb(ed|s|ing)|target(ed|s|ing))",
  r"(|eliminat(ed|es|ing)|knock(ed|s)? out|burn(ing|ed|t|s)|abandoned|captured|disabled|ambush(ed|es)?)",
  r"(|drop(s|ped|ping)? (on|onto|grenades?|munitions?)|neutrali[sz](ed|es)|wrecked|blown up|blow(s)? up)",
  r"(|explod(ed|es|ing)|explosion|detonat\w*|engag(ed|es|ing)|kill(ed|s|ing)?|wound(ed|s)|strafing)",
  r"(|on fire|set ablaze|ablaze|lost|loss|losses|downed|shot down)\b)"))
FIRE <- u_re(paste0(r"(\b(firing|fires|fired|fire|launch(es|ed|ing)?|salvos?|shoots|shooting|in action|working|operat(ing|es))",
  r"(|deploy(ed|s|ing)|position(ed)? of|camouflaged|hidden|parked|spotted|moving|movement)\b)"))
DRONE <- u_re(paste0(r"(\b(drones?|fpvs?|fpv-\w+|uavs?|lancets?|quadcopters?|bomber drones?|mavics?|baba yaga|molniya|zala)",
  r"(|orlan|kamikaze|loitering|shahed|geran|dropped|drops|drop|grenade drops?|vampire drone|heavy bomber)\b)"))
BY <- u_re(r"(\s(by|from)\s)")
# Case-insensitive matching treats dotless i (U+0131) and dotted I (U+0130) as i; PCRE does not, so such
# matches run on a copy with those two letters replaced (one character each, so positions are unchanged).
fold <- function(x) chartr("\u0131\u0130", "iI", x)
rx <- function(p, x) grepl(p, fold(x), perl = TRUE, ignore.case = TRUE)

category <- function(phrase) {
  out <- rep("other", length(phrase))
  for (k in CATS[-7]) {
    todo <- out == "other"
    out[todo][rx(KW[[k]], phrase[todo])] <- k
  }
  out
}

classify <- function(text) {                    # returns data.frame(cat, role, obj)
  n <- length(text)
  cat <- category(text); role <- rep("object", n); obj <- text
  role[rx(FIRE, text)] <- "shooter"
  m <- regexpr(STRIKE, fold(text), perl = TRUE, ignore.case = TRUE)
  for (i in which(m > 0)) {
    t <- text[i]
    ms <- m[i]; me <- ms + attr(m, "match.length")[i] - 1           # 1-based first and last character of the verb
    before <- substr(t, 1, ms - 1)
    after <- substr(t, me + 1, nchar(t))
    b <- regexpr(BY, fold(after), perl = TRUE, ignore.case = TRUE)
    role[i] <- "target"
    if (b > 0) {
      head <- substr(t, 1, me + b - 1)                                # text up to the start of " by "
      if (category(head) != "other") {
        cb <- category(before)
        cat[i] <- if (cb != "other") cb else category(head); obj[i] <- head
        next
      }
    }
    ca <- category(after)
    if (ca != "other") { cat[i] <- ca; obj[i] <- after; next }
    cb <- category(before)
    if (cb != "other" && !rx(DRONE, before)) { cat[i] <- cb; obj[i] <- before; next }
    cat[i] <- "other"; obj[i] <- after
  }
  data.frame(cat = cat, role = role, obj = substr(obj, 1, 200))
}

# ------------------------------------------------------------------ main
if (sys.nframe() == 0L || isTRUE(getOption("kmz.run"))) {
  t0 <- Sys.time()
  need(OWL_ARCHIVE_DIR, "Ukraine Control Map archive folder")
  files <- list.files(OWL_ARCHIVE_DIR, "\\.kmz$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  files <- files[order(tolower(files))]
  m <- regmatches(basename(files), regexec("^(\\d{6})_(\\d{4})\\.kmz$", basename(files)))
  ok <- lengths(m) == 3 & file.size(files) > 0
  ok[ok] <- vapply(files[ok], function(f) !inherits(try(utils::unzip(f, list = TRUE), silent = TRUE), "try-error"), TRUE)
  snaps <- data.frame(path = files[ok], date = format(as.Date(vapply(m[ok], `[`, "", 2), "%y%m%d")),
                      hhmm = vapply(m[ok], `[`, "", 3))
  snaps <- snaps[order(snaps$date, snaps$hhmm, tolower(snaps$path)), ]
  snaps <- snaps[!duplicated(snaps$date, fromLast = TRUE), ]                # last export of each day
  snaps$archive <- !duplicated(substr(snaps$date, 1, 7)) | seq_len(nrow(snaps)) == nrow(snaps)
  cat("snapshots", nrow(snaps), "\n")

  cl <- parallel::makeCluster(min(8, parallel::detectCores() - 1))
  on.exit(parallel::stopCluster(cl), add = TRUE)
  parallel::clusterEvalQ(cl, suppressPackageStartupMessages(library(xml2)))
  parallel::clusterExport(cl, c("WS", "u_re", "ws_strip", "na0", "first_match", "group1", "LATIN1", "LEGACY",
                                "SEMI", "CP1252", "CHARREF", "unknown_refs", "charref", "html_unescape", "NS", "P10", "NUM_RX",
                                "split_num", "parse_coord", "two_prod", "round4",
                                "CURRENT", "URL", "BR", "CODE_RX", "read_snapshot"))
  seen <- NULL; unknown <- character(0); slow <- 0
  chunks <- split(seq_len(nrow(snaps)), ceiling(seq_len(nrow(snaps)) / 32))
  for (ch in chunks) {
    res <- parallel::clusterMap(cl, read_snapshot, snaps$path[ch], snaps$date[ch], snaps$archive[ch],
                                SIMPLIFY = FALSE, .scheduling = "dynamic")
    unknown <- c(unknown, unlist(lapply(res, `[[`, "unknown")))
    slow <- slow + sum(vapply(res, `[[`, 0, "slow"))
    rows <- do.call(rbind, lapply(res, `[[`, "rows"))                  # snapshot order, then document order
    if (is.null(rows)) next
    newk <- !(rows$key %in% seen$key) & !duplicated(rows$key)
    seen <- rbind(seen, rows[newk, ])
    k <- match(rows$key, seen$key)
    seen$arch[unique(k[!rows$arch])] <- FALSE                            # seen at least once in a current folder
    fill <- which(rows$de != "" & seen$de[k] == "")
    fill <- fill[!duplicated(k[fill])]                                   # first later non-empty description
    seen$de[k[fill]] <- rows$de[fill]
    cat(sprintf("  to %s: %s points (%.0f s)\n", snaps$date[max(ch)], format(nrow(seen), big.mark = ","),
                as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  }
  if (length(unknown)) cat("named references not decoded (check against HTML5):", unique(unknown), "\n")
  if (slow > 0) cat(slow, "coordinates with more than 15 digits read with as.numeric\n")

  fs <- as.Date(seen$dstr)
  pd <- lapply(seq_len(nrow(seen)), function(j) if (seen$tok[j] != "") parse_date(seen$tok[j], fs[j]) else list(fs[j], 2L))
  gd <- do.call(c, lapply(pd, `[[`, 1))
  text <- clean(seen$de)
  cl3 <- classify(text)
  pts <- data.frame(i = seq_len(nrow(seen)) - 1L, day = as.integer(gd - DAY0), first_seen = as.integer(fs - DAY0),
                    lon = seen$lon, lat = seen$lat, x = seen$lon * KX, y = seen$lat * KY, side = seen$side,
                    prec = vapply(pd, `[[`, 0L, 2), archive_only = seen$arch, code = seen$code,
                    cat = match(cl3$cat, CATS) - 1L, role = match(cl3$role, c("target", "shooter", "object")) - 1L,
                    drone = rx(DRONE, text), name = seen$nm, text = text, obj = cl3$obj, url = seen$url)
  saveRDS(pts, intermediate("archive_points.rds"))
  cat(sprintf("points %s, in 2023-2024 %s; done in %.0f s\n", format(nrow(pts), big.mark = ","),
              format(sum(pts$day >= 0 & pts$day <= 730), big.mark = ","),
              as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}
