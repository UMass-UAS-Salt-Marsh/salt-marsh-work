# Source project functions for tests, since this isn't an installed
# package. testthat runs every helper-*.R file in this directory
# before the test files, with the working directory set to this
# directory rather than the project root, so R/ is located via
# here::here() rather than a relative path.
r_dir <- here::here("R")
invisible(lapply(list.files(r_dir, pattern = "\\.[Rr]$", full.names = TRUE),
                 source))
