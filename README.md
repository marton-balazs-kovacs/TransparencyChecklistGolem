
<!-- README.md is generated from README.Rmd. Please edit that file -->

# Transparency Checklist

<!-- badges: start -->
<!-- badges: end -->

This is a public repository of the consensus-based transparency
checklist developed by Aczel, et al. (2019).

### What is the Transparency Checklist?

The Transparency Checklist is a comprehensive checklist that researchers
can use to improve and document the transparency of their research. This
checklist was developed for social and behavioral scientists who conduct
and report confirmatory research on primary data. Nevertheless, several
of the checklist items may also be relevant for other approaches and
disciplines.

### Where to find the Transparency Checklist?

The transparency checklist is available online at
<http://www.shinyapps.org/apps/TransparencyChecklist/>. The short
version of the checklist is available at
<http://www.shinyapps.org/apps/ShortTransparencyChecklist/>.

### How to use it?

- The checklist refers to a single study of interest.
- Please respond to each checklist item. If necessary, you can provide
  an explanation at the end of each section.
- When the question refers to your manuscript, this includes all
  supplementary materials and appendices that are relevant to the study
  of interest.
- After all the questions have been answered, you can generate a
  transparency report for your study by pressing the button labeled
  GENERATE REPORT at the bottom of the page.
- Save your transparency report on your computer. Note that after you
  download your report, your responses on the checklist will not be
  saved by our webpage.
- Upload your transparency report to a public repository.

### What does this repository contain?

The repository contains code for the shiny applications in a form of an
R package. You can install the development version of the package like
so:

``` r
install.packages("remotes")
remotes::install_github("marton-balazs-kovacs/TransparencyChecklistGolem")
```

To run the shiny applications on your computer run the following command
after the installation. Use the `short_checklist` argument to start
either the short version of the transparency checklist
(`short_checklist = TRUE`) or the full version
(`short_checklist = FALSE`).

``` r
TransparencyChecklistGolem::run_app(short_checklist = FALSE)
```

The repository also contains the translations of the transparency
checklist in the `inst/app/www/translations.json` document. If you would
like to provide a new translation please contact
<marton.balazs.kovacs@gmail.com>.

This code is based on the work of Simon Kucharsky
<https://github.com/BalazsAczel/TransparencyChecklist>.

### Feedback

Feedback and recommendations for an update of the checklist can be
provided here: <https://forms.gle/raN7q1ucpov5sX316> or on this
repository using the [issues
page](https://github.com/BalazsAczel/TransparencyChecklist/issues).

### Citation

You can cite the Transparency Checklist as follows:

Aczel, B., Szaszi, B., Sarafoglou, A. Kekecs, Z., Kucharský, Š.,
Benjamin, D., … & Wagenmakers, E.-J. (2019). A consensus-based
transparency checklist. *Nature Human Behavior*, 1–3.
[doi:10.1038/s41562-019-0772-6](https://doi.org/10.1038/s41562-019-0772-6)

BibTeX entry:

    @article{Aczel2019,
      doi = {10.1038/s41562-019-0772-6},
      url = {https://doi.org/10.1038/s41562-019-0772-6},
      year = {2019},
      month = dec,
      publisher = {Springer Science and Business Media {LLC}},
      author = {Balazs Aczel and Barnabas Szaszi and Alexandra Sarafoglou and Zoltan Kekecs and {\v{S}}imon Kucharsk{\'{y}} and Daniel Benjamin and Christopher D. Chambers and Agneta Fisher and Andrew Gelman and Morton A. Gernsbacher and John P. Ioannidis and Eric Johnson and Kai Jonas and Stavroula Kousta and Scott O. Lilienfeld and D. Stephen Lindsay and Candice C. Morey and Marcus Monaf{\`{o}} and Benjamin R. Newell and Harold Pashler and David R. Shanks and Daniel J. Simons and Jelte M. Wicherts and Dolores Albarracin and Nicole D. Anderson and John Antonakis and Hal R. Arkes and Mitja D. Back and George C. Banks and Christopher Beevers and Andrew A. Bennett and Wiebke Bleidorn and Ty W. Boyer and Cristina Cacciari and Alice S. Carter and Joseph Cesario and Charles Clifton and Ron{\'{a}}n M. Conroy and Mike Cortese and Fiammetta Cosci and Nelson Cowan and Jarret Crawford and Eveline A. Crone and John Curtin and Randall Engle and Simon Farrell and Pasco Fearon and Mark Fichman and Willem Frankenhuis and Alexandra M. Freund and M. Gareth Gaskell and Roger Giner-Sorolla and Don P. Green and Robert L. Greene and Lisa L. Harlow and Fernando Hoces de la Guardia and Derek Isaacowitz and Janet Kolodner and Debra Lieberman and Gordon D. Logan and Wendy B. Mendes and Lea Moersdorf and Brendan Nyhan and Jeffrey Pollack and Christopher Sullivan and Simine Vazire and Eric-Jan Wagenmakers},
      title = {A consensus-based transparency checklist},
      journal = {Nature Human Behaviour}
    }

### Translations

The translations for the Transparency Checklist are stored in
`inst/app/www/translations.json`, which is the source of truth. They
were originally collected in Google spreadsheets, but the spreadsheets
are not used any more (see the note at the top of
`data-raw/translations.R`). The translations are transformed to the
format of the i18n package. They are part of the app: the app reads the
bundled files (`inst/app/www/i18n_locales.json` and
`inst/app/www/language_list.json`) and does not download anything when it
starts. To include new translations in the app or update existing
translations do the following steps:

- Edit `inst/app/www/translations.json` directly. Add a new translation
  or modify an existing one. Every language needs a translation for every
  text, a blank cell is not accepted by the tests. If a language prefers
  the English word, type the English word into the cell.
- The English text of a row is the key that the app uses to find its
  translations, without the semicolons (the browser can not handle a
  semicolon in a key; the text that is shown keeps it). If you change an
  English text, change the same text in the code or in
  `inst/app/www/questions.json` as well.
- If you are adding a new language, add a cell for it to every row and to
  the `languages` list of `translations.json` (the first row holds the
  name of each language written in that language). Add the name of the
  language and a short ISO language code to the
  `inst/app/www/language_codes.json` file. The language has to have the
  same name (for example “Hebrew”) in the `languages` list, in every row
  of `translations.json` and in `language_codes.json`, because the code
  of a language is looked up by its name. The order of the languages
  does not matter. The script in the next step stops with a message if a
  language is missing or spelled differently somewhere.
- Run the code in the `data-raw/transform_json.R` file to transform the
  translations into an acceptable format for the i18n package that
  handles the translations. The `inst/app/www/i18n_locales.json` and the
  `inst/app/www/language_list.json` files should contain the changes you
  made at the end of the process. Do not edit these two files by hand,
  they are overwritten every time the code is run.
- Run the tests with `testthat::test_local()`. They check that every
  language has a translation for every text, and that every text that the
  app translates has a key in the translation file. If a translation is
  missing anyway, the app does not stop: the browser and the report show
  the English text, and the report also writes a warning to the server
  log. The tests treat every such gap as a failure.
- Commit the changes on a new branch, push it, and open a pull request.
- The translations are part of the app, so a deployed app gets the
  modifications only when it is updated to a version that includes them.
  Apps that are already deployed do not change.

### Tests and deployment

The tests run on GitHub for every pull request and every push to the
master branch (`.github/workflows/ci.yml`). To run them locally use
`testthat::test_local()`. Among other things, they check that every text
that the app translates has a translation in every language, that the
generated translation files match `inst/app/www/translations.json`, that
`R/sysdata.rda` matches the question files, and that the report can be
generated in Word, RTF, and HTML format. The tests do not need an
internet connection. The PDF output is compiled by xelatex and needs
fonts that are installed on the computer, so the PDF test is skipped on
GitHub. It runs on your computer if `xelatex` (for example from
`tinytex::install_tinytex()`) and the FreeSerif font (on Linux Mint or
Ubuntu: `sudo apt install fonts-freefont-ttf`) are installed, and
renders the report in six languages with different scripts.

Protect the master branch in the settings of the GitHub repository:
require a pull request and require the `check` status to pass before
merging.

Before deploying a new version:

- Make sure that the tests passed on the master branch.
- Run `testthat::test_local()` on your computer with xelatex and the
  FreeSerif font installed, and check that the PDF test was not skipped.
- Start the app, answer the first item of the preregistration section
  with “Yes” so that the conditional items are shown, and generate the
  report in all four formats.
- Change the language in the app and check that the texts change.
- Update every copy of the app that is deployed, because the translations
  are part of the deployed version.
- Raise `Version` in `DESCRIPTION`, commit, and tag the release (for
  example `git tag v0.1.0`). The version is shown at the bottom of the
  About window and in the message that the app gives when a report can
  not be created, so a deployed copy can be told from an older one.
- If you updated packages, update `renv.lock` as well (see below).

### Package versions

The versions of the packages that the app uses are fixed in `renv.lock`,
together with the version of R, as they were when the tests passed.
Without it, an app that is installed or deployed on a new day gets the
newest version of every package, and one of them can change how the app
behaves.

- On a server or in a Docker image, install exactly these versions with
  `renv::restore()` (run `install.packages("renv")` first).
  `rsconnect::deployApp()` (to shinyapps.io or Posit Connect) reads
  `renv.lock` when it is next to `app.R`, and with its default setting
  (`dependencyResolution = "strict"`) it stops with an error if the
  packages that are installed on the computer that deploys are not the
  locked ones. So deploy from a computer whose packages match the lock,
  for example after `renv::restore()`. This is how the rsconnect
  documentation describes it, check it with the first deployment.
- The lock only records the versions. The project does not use renv for
  development: there is no project library, and nothing changes in how
  you work.
- The tests on GitHub install the newest versions of the packages and do
  not use the lock, so a pull request shows if a new version of a
  package breaks the app, before the lock is updated.
- To update the lock: update the packages in your normal library, run
  `testthat::test_local()` and the checks above, then run
  `source("dev/update_renv_lock.R")` and commit `renv.lock`. A test
  fails if a package is added to `DESCRIPTION` without being in the
  lock.
