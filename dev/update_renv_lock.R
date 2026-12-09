# Writes renv.lock: the exact versions of the packages that the app uses.
#
# The lock is made from the packages that are installed on this computer, so run
# it after the tests passed with the versions that you want to deploy. Run it
# from the root of the project:
#
#   install.packages("renv")   # once
#   source("dev/update_renv_lock.R")
#
# What goes into the lock:
#   * the packages in Imports of DESCRIPTION, and everything they depend on
#   * with `dev = TRUE` the packages in Suggests (testthat), so the tests can be
#     run with the locked versions as well
# It does not switch the project to renv: there is no .Rprofile and no project
# library, your usual R setup is not changed. The lock is only a record that a
# server (or a Docker image) can restore with renv::restore().

renv::snapshot(
  project = ".",
  lockfile = "renv.lock",
  type = "explicit",
  dev = TRUE,
  prompt = FALSE
)
