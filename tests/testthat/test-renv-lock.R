# renv.lock pins the versions of the packages that the app is deployed with (see
# dev/update_renv_lock.R). A dependency that is added to DESCRIPTION without
# updating the lock would be installed in whatever version is the newest on the
# day of the deployment, so the lock has to follow DESCRIPTION.

root <- test_path("..", "..")

# The packages that DESCRIPTION asks for, with the version they need (or NA)
description_packages <- function(field) {
  description <- read.dcf(file.path(root, "DESCRIPTION"), fields = field)[1, 1]
  if (is.na(description)) {
    return(data.frame(package = character(), minimum = character()))
  }

  entries <- trimws(strsplit(description, ",")[[1]])
  entries <- entries[nzchar(entries)]
  data.frame(
    package = sub("\\s*\\(.*$", "", entries),
    minimum = ifelse(
      grepl("\\(>=", entries),
      sub("^.*\\(>=\\s*([^)]+)\\).*$", "\\1", entries),
      NA_character_
    )
  )
}

test_that("renv.lock pins every package that the app imports", {
  skip_if_not(
    file.exists(file.path(root, "renv.lock")) && file.exists(file.path(root, "DESCRIPTION")),
    "renv.lock is not part of the installed package"
  )

  locked <- jsonlite::fromJSON(file.path(root, "renv.lock"), simplifyVector = FALSE)$Packages
  expect_gt(length(locked), 30)

  # Packages that come with R are not part of the lock
  base_packages <- rownames(utils::installed.packages(priority = c("base", "recommended")))
  wanted <- description_packages("Imports")
  wanted <- wanted[!wanted$package %in% base_packages, ]
  expect_gt(nrow(wanted), 10)

  missing <- setdiff(wanted$package, names(locked))
  expect(
    length(missing) == 0,
    paste0(
      "These packages are in Imports of DESCRIPTION but not in renv.lock:\n",
      paste0("  - ", missing, collapse = "\n"),
      "\nRun source(\"dev/update_renv_lock.R\") to update the lock."
    )
  )

  # The tests can be run with the locked versions only if testthat is locked too
  expect_true("testthat" %in% names(locked))

  # The locked version has to be one that DESCRIPTION accepts
  too_old <- character()
  for (i in which(!is.na(wanted$minimum) & wanted$package %in% names(locked))) {
    version <- locked[[wanted$package[i]]]$Version
    if (package_version(version) < package_version(wanted$minimum[i])) {
      too_old <- c(too_old, sprintf("%s %s (DESCRIPTION needs >= %s)", wanted$package[i], version, wanted$minimum[i]))
    }
  }
  expect(
    length(too_old) == 0,
    paste0("renv.lock has versions that are older than DESCRIPTION allows:\n", paste0("  - ", too_old, collapse = "\n"))
  )
})

test_that("renv.lock only holds packages from a repository", {
  skip_if_not(file.exists(file.path(root, "renv.lock")), "renv.lock is not part of the installed package")

  locked <- jsonlite::fromJSON(file.path(root, "renv.lock"), simplifyVector = FALSE)$Packages
  sources <- vapply(locked, function(package) package$Source, character(1))

  # A package that was installed from a local folder, or from a branch of a
  # repository, can not be restored on another computer by name and version
  not_from_repository <- names(sources)[sources != "Repository"]
  expect(
    length(not_from_repository) == 0,
    paste0(
      "These packages in renv.lock do not come from a repository (CRAN):\n",
      paste0("  - ", not_from_repository, " (", sources[not_from_repository], ")", collapse = "\n")
    )
  )
})
