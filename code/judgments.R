# One judgment table for the archive points that pass the keyword screen. Each point gets two judgments:
#   C       from reading its description: artillery, not artillery or cannot tell;
#   C_code  after shelling and cannot-tell descriptions were re-read together with the archive's side code: when
#           the code is the firing side the point is the firing position (artillery); when it is the side being hit,
#           the point is the target (not artillery); when the text cannot tell which side fired, C stands.
# The reading results are inputs in data-raw/judgments/: they come from reading the descriptions (Claude, checked by
# the author on a sample) and cannot be recomputed. This file only joins them to the points, by description text and
# side code. Sourced by sample_lib.R.
#
# data-raw/judgments/
#   descriptions.csv           the distinct screened descriptions (tid, text); those read in an earlier batch (batch 0)
#                              carry that reading
#   readings/batch_NN.csv      the readings of the other descriptions, by tid
#   side_code/line_batch_NN.csv  re-reading with the side code, one line per description and side code
#   side_code/openings.csv     re-reading decisions that apply to every description starting with the opening
#   read_with_code.csv         descriptions read together with their side code from the start
#   spot_check.csv             the spot check: Claude's and the author's reading of 50 screened descriptions
# "keep" in a re-reading means the first reading stands.

# Descriptions that had to be re-read with the side code: cannot-tell ones, and not-artillery ones that describe
# shelling (case-insensitive; see fold() in 01_extract_kmz.R for the dotless i).
WEAP <- paste0(r"{(artiller\w*|howitzers?|mortars?|mlrs|himars|gmlrs|grads?|uragan|smerch|tornado|bm-?21|bm-?27|m777|krab}",
               r"{|caesar|d-?30|msta\w*|spgs?|archer|pion|giatsint\w*|akatsiya|gvozdika|2s\d+)}")
SHELLING <- paste0("(*UCP)", WEAP,
                   r"{[^.;]{0,60}?\b(shells?|shelled|shelling|fires? (at|on|upon)|firing (at|on)|strikes?|struck}",
                   r"{|strike on|hits?|targets?|pounds?|destroys?|attacks?)\b|\bshell(s|ed|ing)\b}",
                   r"{|under (artillery|mortar|mlrs) fire|(by|with) (artiller\w*|mortars?|himars|mlrs|grads?|howitzers?|gmlrs)\b}")
shelling <- function(text) grepl(SHELLING, chartr("ıİ", "iI", text), perl = TRUE, ignore.case = TRUE)
KEEP <- "keep"
LABELS <- c(ART, NOT_ART, CANT_TELL)

read_all <- function(pattern) do.call(rbind, lapply(sort(Sys.glob(pattern)), read_csv_chr))

# Reading results, one list element per kind:
#   desc    one row per distinct description: text, C
#   pairs   description + side code read together (text, side, C_code, reread)
#   heads   description openings with a re-reading decision
read_judgments <- function(dir = JUDGMENTS_DIR) {
  need(file.path(dir, "descriptions.csv"), "reading results")
  lst <- read_csv_chr(file.path(dir, "descriptions.csv"))
  bat <- read_all(file.path(dir, "readings", "batch_*.csv"))
  stopifnot(!anyDuplicated(bat$tid), all(bat$tid %in% lst$tid[lst$batch != "0"]))
  C <- ifelse(lst$batch == "0", lst$earlier_reading, bat$reading[match(lst$tid, bat$tid)])
  stopifnot(!anyNA(C), all(C %in% LABELS), !anyDuplicated(lst$text))
  desc <- data.frame(text = lst$text, C = C)

  line <- read_all(file.path(dir, "side_code", "line_batch_*.csv"))
  line$C_code <- ifelse(line$decision == KEEP, line$first_reading, line$decision)
  ex <- read_csv_chr(file.path(dir, "read_with_code.csv"))
  both <- intersect(ex$text, desc$text)                      # a description in both lists must have one reading
  stopifnot(all(ex$reading[match(both, ex$text)] == desc$C[match(both, desc$text)]))
  desc <- rbind(desc, unique(data.frame(text = ex$text, C = ex$reading))[!ex$text %in% desc$text, ])
  stopifnot(!anyDuplicated(desc$text))
  pairs <- unique(rbind(data.frame(text = line$text, side = line$code, C_code = line$C_code, reread = TRUE),
                        data.frame(text = ex$text, side = ex$code, C_code = ex$reading_with_code,
                                   reread = ex$reread_with_code == "1")))
  stopifnot(!anyDuplicated(pairs[, c("text", "side")]), all(pairs$C_code %in% LABELS))

  heads <- read_csv_chr(file.path(dir, "side_code", "openings.csv"))
  list(desc = desc, pairs = pairs, heads = data.frame(head = heads$opening, decision = heads$decision))
}

# Judgments for points with description `text` and side code `side` ("RU" / "UA").
judge_points <- function(text, side, jr = read_judgments()) {
  C <- jr$desc$C[match(text, jr$desc$text)]
  if (anyNA(C)) stop(sum(is.na(C)), " screened points have no reading of their description")
  reread <- C == CANT_TELL | (C == NOT_ART & shelling(text))
  m <- match(paste(text, side, sep = "\r"), paste(jr$pairs$text, jr$pairs$side, sep = "\r"))
  pair <- jr$pairs$C_code[m]
  head <- vapply(text, function(t) {                                  # decision for a description opening
    k <- which(startsWith(t, jr$heads$head))
    if (length(k) > 1) stop("two re-reading decisions match: ", substr(t, 1, 60))
    if (length(k)) jr$heads$decision[k] else NA_character_
  }, "", USE.NAMES = FALSE)
  head <- ifelse(!is.na(head) & head == KEEP, C, head)
  C_code <- ifelse(!is.na(pair), pair, ifelse(reread & !is.na(head), head, C))
  # re-read: in the scope above, or read with the side code by hand (a few shelling texts the regex misses)
  data.frame(C = C, C_code = C_code, reread = C != ART & (reread | (!is.na(m) & jr$pairs$reread[m])))
}

# Spot check: the author's reading of 50 screened descriptions against Claude's (after the side-code re-reading).
spot_check <- function(dir = JUDGMENTS_DIR) {
  s <- read_csv_chr(file.path(dir, "spot_check.csv"))
  list(n = nrow(s), agree = sum(s$author == s$claude))
}
