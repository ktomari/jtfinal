here::i_am("data-raw/internal_data.R")
library(here)
library(readr)

p <- here::here("data-raw", "data")
# Load data.
dat <- list.files(
  p,
  pattern = "\\.csv$",
  full.names = TRUE)
file_names <- basename(dat)

# Checksum ----
# read md5 from readme file.
readme <- readLines(file.path(p, "ReadMe.md"))

# isolate hashes
md5 <- readme[grepl(
  pattern = "^md5",
  x = readme,
  ignore.case = TRUE,
  perl = TRUE
)] |>
  gsub(
    pattern = "\\s$",
    replacement = "",
    x = _,
  ) |>
  gsub(
    pattern = "md5\\-",
    replacement = "",
    x = _
  ) |>
  strsplit(
    x = _,
    split = "\\s",
    perl = TRUE
  )

# clean
md5 <- lapply(
  X = md5,
  FUN = \(x) x[2]
) |>
  setNames(nm = lapply(X = md5, FUN = \(x) x[1]))

# Check hashes
chk <- vapply(
  X = 1:length(md5),
  FUN = function(i){
    hash <- digest::digest(
      object = file.path(p, names(md5)[i]),
      algo = "md5",
      file = TRUE
    )
    identical(hash, md5[[i]])
  },
  FUN.VALUE = logical(1)
) |>
  all()

# check all files accounted.
chk2 <- vapply(
  X = file_names,
  FUN = \(x) x %in% names(md5),
  FUN.VALUE = logical(1)
) |>
  all()

# error test
stopifnot(chk)
stopifnot(chk2)  # if chk2 fails, its possibly because of extraneous files.

message("Checksum OK")

# read data
dat <- lapply(
  X = dat,
  FUN = readr::read_csv
) |>
  setNames(
    nm = file_names |>
      gsub(
        pattern = "\\.csv",
        replacement = "",
        x = _,
        perl = TRUE
      )
  )

save(
  dat,
  file = here::here("sysdata.rda")
)

rm(p, chk, chk2, dat, md5, readme, file_names)
