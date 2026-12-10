# Shared by the robustness scripts: paths, and the test exactly as in ../../index.qmd.
# as_sets(), set_gaps(), reshuffle() and lower_bound() are copied verbatim from the chunk "test-functions";
# run_test() is the loop of the chunk "run-test": set.seed(20261126), then Russian reshuffles, Russian blocks,
# Ukrainian reshuffles, Ukrainian blocks. Only the block labels can be changed (item 7).

CODE_DIR <- ".."
DATA <- file.path("..", "..", "data")
RESULTS <- "results"
dir.create(RESULTS, showWarnings = FALSE)

# ---- verbatim from index.qmd
B <- 999

# One row per set: column 1 is the record, columns 2 to 6 are its random points (NA if fewer than five).
as_sets <- function(d) {
  d <- d[order(d$set, d$role != "record"), ]
  column <- ave(d$set, d$set, FUN = seq_along)
  sets <- matrix(NA_real_, length(unique(d$set)), 6)
  sets[cbind(match(d$set, unique(d$set)), column)] <- d$tree
  sets
}

# Gap of every set when the point in column pick[i] of set i plays the artillery record.
set_gaps <- function(sets, pick) {
  x <- sets[cbind(seq_len(nrow(sets)), pick)]
  x - (rowSums(sets, na.rm = TRUE) - x) / (rowSums(!is.na(sets)) - 1)
}

# Within-set reshuffles: in each, one point of every set is picked at random to play the record.
reshuffle <- function(sets) {
  n_points <- rowSums(!is.na(sets))
  replicate(B, mean(set_gaps(sets, pmin(floor(runif(nrow(sets)) * n_points) + 1, n_points))))
}

# Block bootstrap: blocks are 10 km cells by calendar month; one-sided 95% lower bound.
lower_bound <- function(gap, block) {
  total <- as.vector(tapply(gap, block, sum))
  n <- as.vector(tapply(gap, block, length))
  w <- rmultinom(B, length(n), rep(1, length(n)))
  quantile(colSums(w * total) / colSums(w * n), .05, names = FALSE)
}
# ---- end of the verbatim part

block_10km_month <- function(record) paste(floor(record$x_km / 10), floor(record$y_km / 10), record$month)

# points: one row per point with set, side, role ("record"/"random"), tree (0/1 or a share), x_km, y_km, month
run_test <- function(points, version, block = block_10km_month) {
  set.seed(20261126)    # order: Russian reshuffles, Russian blocks, Ukrainian reshuffles, Ukrainian blocks
  results <- NULL
  for (side in c("Russian", "Ukrainian")) {
    d <- points[points$side == side, ]
    sets <- as_sets(d)
    record <- d[d$role == "record", ]
    record <- record[order(record$set), ]
    gap <- set_gaps(sets, rep(1, nrow(sets)))                  # column 1: the real record
    null <- reshuffle(sets)
    blocks <- block(record)
    bound <- lower_bound(gap, blocks)
    count <- sum(null >= mean(gap) - 1e-12)                    # reshuffles at least as large as the observed gap
    results <- rbind(results, data.frame(
      version = version, sample = side, sets = nrow(sets), sets_with_5 = sum(rowSums(!is.na(sets)) == 6),
      random_points = sum(d$role == "random"),
      record_share = 100 * mean(sets[, 1]), random_share = 100 * mean(d$tree[d$role == "random"]),
      gap = 100 * mean(gap), lower_bound = 100 * bound, largest_reshuffle = 100 * max(null),
      as_large = count, p = (count + 1) / (B + 1),
      blocks = length(unique(blocks)), sets_per_block = nrow(sets) / length(unique(blocks))))
  }
  results
}

# the report's data with the stored pixel value, as in index.qmd
report_points <- function() {
  points <- read.csv(file.path(DATA, "matched_sets.csv"))
  points$tree <- points$on_tree
  points
}

show <- function(res) {
  print(transform(res[, c("version", "sample", "sets", "sets_with_5", "record_share", "random_share", "gap",
                          "lower_bound", "largest_reshuffle", "p", "sets_per_block")],
                  record_share = round(record_share, 1), random_share = round(random_share, 1), gap = round(gap, 1),
                  lower_bound = round(lower_bound, 1), largest_reshuffle = round(largest_reshuffle, 1),
                  sets_per_block = round(sets_per_block, 2)), row.names = FALSE)
}
