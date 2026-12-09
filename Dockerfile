# Image of the Transparency Checklist app.
#
#   docker build -t transparency-checklist .
#   docker run --rm -p 3838:3838 transparency-checklist
#
# The app is then at http://localhost:3838. To serve the short checklist, add
# `-e SHORT_CHECKLIST=true` to the run command.

# The R version is the one in renv.lock. This image installs the packages from
# Posit Package Manager as binaries, so the build does not compile them.
FROM rocker/r-ver:4.6.2

# pandoc and the libraries of the R packages (libcurl is for RCurl, libuv for fs).
# The PDF report is compiled by xelatex (lualatex for the languages written from
# right to left) and needs the FreeSerif font and the
# Noto CJK fonts named in R/render_document.R, and the TeX packages for the
# Chinese (ctex) and the other languages of the translations.
RUN apt-get update \
 && apt-get install -y --no-install-recommends \
      pandoc \
      curl libcurl4-openssl-dev libssl-dev libxml2-dev libuv1-dev \
      texlive-xetex texlive-luatex texlive-latex-recommended texlive-fonts-recommended \
      texlive-lang-chinese texlive-lang-cjk texlive-lang-other \
      texlive-lang-cyrillic texlive-lang-greek texlive-lang-arabic \
      lmodern fonts-freefont-ttf fonts-noto-cjk \
 && rm -rf /var/lib/apt/lists/*

# The packages, in the versions of renv.lock. This layer is rebuilt only when the
# lock changes. The repository of the lock (CRAN, as source) is replaced by the
# one of this image (binaries).
WORKDIR /build
COPY renv.lock renv.lock
ENV RENV_CONFIG_REPOS_OVERRIDE=https://p3m.dev/cran/__linux__/resolute/latest
RUN Rscript -e 'install.packages("renv"); renv::restore(lockfile = "renv.lock", library = .libPaths()[1], prompt = FALSE)'

# The app, installed as a package
COPY . /build/app
RUN R CMD INSTALL /build/app && rm -rf /build

# Run as a user without privileges
RUN useradd --create-home app
USER app
WORKDIR /home/app

EXPOSE 3838
ENV SHORT_CHECKLIST=false
CMD ["Rscript", "-e", "TransparencyChecklistGolem::run_app(short_checklist = tolower(Sys.getenv('SHORT_CHECKLIST')) == 'true', options = list(host = '0.0.0.0', port = 3838))"]
