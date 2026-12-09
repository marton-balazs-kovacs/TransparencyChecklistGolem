# Packages that the app needs without calling them from its own code.
#
# Declaring the import makes R CMD check, and anyone who reads the code, see why
# the package is in DESCRIPTION, and it makes sure that the package is installed
# and loads when the app starts instead of failing later.
#
# markdown: shiny::includeMarkdown() calls it to show the preview of a Word or RTF
# report, but shiny only suggests the package, it does not install it.
#
# pkgload: app.R starts the app with pkgload::load_all(), so pkgload has to be
# installed wherever the app is deployed from the source.
#
#' @importFrom markdown markdownToHTML
#' @importFrom pkgload load_all
#' @noRd
NULL
