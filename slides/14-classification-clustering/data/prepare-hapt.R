# Build the data files used in 14-classification-clustering.qmd from the
# UCI "Smartphone-Based Recognition of Human Activities and Postural
# Transitions" data set (Reyes-Ortiz, Oneto, Sama, Parra and Anguita),
# https://archive.ics.uci.edu/dataset/341, CC BY 4.0.
#
# Usage: Rscript prepare-hapt.R /path/to/unzipped/HAPT
# Writes hapt-windows.rds and hapt-raw.rds next to this script.

args <- commandArgs(trailingOnly = TRUE)
src  <- if (length(args)) args[1] else "HAPT"
out  <- if (length(args) > 1) args[2] else "."
raw  <- file.path(src, "RawData")

acts <- c("Walking", "Upstairs", "Downstairs", "Sitting", "Standing", "Lying")
labs <- read.table(file.path(raw, "labels.txt"),
                   col.names = c("exp", "user", "act", "start", "end"))
labs <- labs[labs$act <= 6, ]

files <- list.files(raw, pattern = "^acc_exp", full.names = TRUE)
read_acc <- function(f) {
  a <- as.matrix(read.table(f))
  colnames(a) <- c("x", "y", "z")
  a
}
acc <- lapply(files, read_acc)
ids <- regmatches(basename(files), gregexpr("[0-9]+", basename(files)))
names(acc) <- sapply(ids, function(v) as.integer(v[1]))

# non-overlapping 2.56-second windows (128 samples) inside each labeled segment
w <- 128
win_info <- list(); win_x <- list(); win_y <- list(); win_z <- list()
for (i in seq_len(nrow(labs))) {
  r <- labs[i, ]
  a <- acc[[as.character(r$exp)]]
  starts <- seq(r$start, r$end - w + 1, by = w)
  if (!length(starts)) next
  idx <- outer(starts, 0:(w - 1), "+")
  win_info[[i]] <- data.frame(exp = r$exp, user = r$user,
                              activity = acts[r$act], start = starts)
  win_x[[i]] <- matrix(a[idx, "x"], ncol = w)
  win_y[[i]] <- matrix(a[idx, "y"], ncol = w)
  win_z[[i]] <- matrix(a[idx, "z"], ncol = w)
}
info <- do.call(rbind, win_info)
info$activity <- factor(info$activity, levels = acts)
o <- order(info$exp, info$start)
info <- info[o, ]
X <- do.call(rbind, win_x)[o, ]; Y <- do.call(rbind, win_y)[o, ]
Z <- do.call(rbind, win_z)[o, ]
rownames(info) <- NULL

# store in milli-g as integers to keep the file small
to_int <- function(m) { storage.mode(m) <- "double"; m <- round(1000 * m); storage.mode(m) <- "integer"; m }
saveRDS(list(info = info, x = to_int(X), y = to_int(Y), z = to_int(Z)),
        file.path(out, "hapt-windows.rds"), compress = "xz")

# full raw recordings for two experiments, with a per-sample label
keep <- c(1, 45)
rawlist <- lapply(keep, function(e) {
  a <- acc[[as.character(e)]]
  lab <- rep(NA_character_, nrow(a))
  le <- labs[labs$exp == e, ]
  for (j in seq_len(nrow(le))) lab[le$start[j]:le$end[j]] <- acts[le$act[j]]
  data.frame(exp = e, user = unique(labs$user[labs$exp == e]),
             t = (seq_len(nrow(a)) - 1) / 50,
             x = a[, "x"], y = a[, "y"], z = a[, "z"],
             activity = factor(lab, levels = acts))
})
saveRDS(do.call(rbind, rawlist), file.path(out, "hapt-raw.rds"), compress = "xz")
