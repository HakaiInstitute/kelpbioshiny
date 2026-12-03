# syntax=docker/dockerfile:1
# The app's image, built by scripts/deploy-azure.R. The GitHub token, which
# lifts GitHub's rate limit on installs from GitHub, is a build secret, so no
# layer keeps it.
#
# It is built in two stages, so the image the app runs in is small and starts
# quickly from zero: the build stage compiles R packages on rocker/r-ver, with
# its compilers and headers; the app stage copies R and the installed packages
# onto plain Ubuntu, with only the system libraries they load.
ARG R_VERSION=4.6.2
FROM rocker/r-ver:${R_VERSION} AS build

# The main commits of kelpbio and kelpbiodata, which the DESCRIPTION's Remotes
# install: a new commit on either rebuilds the dependency layer, and the build
# stops if main has moved on since deploy-azure.R read it.
ARG KELPBIO_SHA
ARG KELPBIODATA_SHA

ENV PKG_SYSREQS=true

RUN Rscript -e 'install.packages("pak")'

# The dependencies go in a layer of their own, so a change to the app's code
# does not recompile kelpbio's Stan models.
COPY DESCRIPTION /src/DESCRIPTION
RUN --mount=type=secret,id=github_pat \
  test -n "$KELPBIO_SHA" && test -n "$KELPBIODATA_SHA" && \
  GITHUB_PAT="$(cat /run/secrets/github_pat)" Rscript - <<'EOF'
pak::pkg_install(c("deps::/src", "knitr", "rmarkdown"), ask = FALSE)
pak::cache_clean()
for (pkg in c("kelpbio", "kelpbiodata")) {
  installed <- utils::packageDescription(pkg)$RemoteSha
  expected <- Sys.getenv(paste0(toupper(pkg), "_SHA"))
  if (!identical(installed, expected)) {
    stop(pkg, " installed at ", installed, ", not ", expected, ".", call. = FALSE)
  }
}
EOF

# The Help pages show kelpbio's articles from its installed doc/ folder, which
# an install from GitHub leaves out: they are rendered here from kelpbio's
# source at the same commit, with the kelpbio just installed.
RUN --mount=type=secret,id=github_pat \
  apt-get update && apt-get install -y --no-install-recommends pandoc && \
  GITHUB_PAT="$(cat /run/secrets/github_pat)" Rscript - <<'EOF'
tarball <- tempfile(fileext = ".tar.gz")
download.file(
  paste0("https://api.github.com/repos/HakaiInstitute/kelpbio/tarball/", Sys.getenv("KELPBIO_SHA")),
  tarball,
  headers = c(Authorization = paste("Bearer", Sys.getenv("GITHUB_PAT"))),
  quiet = TRUE
)
src <- tempfile()
untar(tarball, exdir = src)
vignettes <- file.path(list.files(src, full.names = TRUE), "vignettes")
doc <- file.path(system.file(package = "kelpbio"), "doc")
dir.create(doc, showWarnings = FALSE)
for (rmd in list.files(vignettes, "[.]Rmd$", full.names = TRUE)) {
  rmarkdown::render(rmd, output_dir = doc, quiet = TRUE)
}
unlink(c(tarball, src), recursive = TRUE)
EOF

# What the app does not need at run time is removed: pak, the C++ headers
# that only compiling needs (BH and RcppEigen, which no package imports), and
# the debug symbols in compiled code, most of the size of kelpbio's models.
RUN Rscript -e 'remove.packages(c("pak", "BH", "RcppEigen"))' && \
  find /usr/local/lib/R -name '*.so' -exec strip --strip-debug {} +

COPY . /src
RUN R CMD INSTALL --no-docs --no-multiarch /src && rm -rf /src

# The Ubuntu packages that hold the system libraries R and its packages link
# to, for the app stage to install. tcltk is left out, as the app does not use
# it and it would bring in X11.
RUN find /usr/local/lib/R /usr/local/bin -type f \
    \( -name '*.so' -o -name '*.so.*' -o -perm -u+x \) -not -path '*/tcltk/*' \
    -exec ldd {} + 2>/dev/null | \
  awk '$2 == "=>" && $3 ~ /^\// { print $3 }' | sort -u | \
  while read -r lib; do \
    dpkg -S "$lib" 2>/dev/null || dpkg -S "$(realpath "$lib")" 2>/dev/null || true; \
  done | cut -d: -f1 | sort -u > /runtime-packages && \
  test -s /runtime-packages && cat /runtime-packages

# The same Ubuntu release as rocker/r-ver, so the libraries match those R and
# the packages were built against.
FROM ubuntu:26.04

ENV R_HOME=/usr/local/lib/R TZ=Etc/UTC LANG=en_US.UTF-8

# Nimbus Sans is the sans-serif font the figures use, as on rocker/r-ver.
COPY --from=build /runtime-packages /tmp/runtime-packages
RUN apt-get update && \
  apt-get install -y --no-install-recommends \
    $(cat /tmp/runtime-packages) ca-certificates locales tzdata fontconfig \
    fonts-urw-base35 && \
  sed -i '/^# *en_US.UTF-8 UTF-8/s/^# *//' /etc/locale.gen && locale-gen && \
  rm -rf /var/lib/apt/lists/* /tmp/runtime-packages

COPY --from=build /usr/local/lib/R /usr/local/lib/R
COPY --from=build /usr/local/bin/R /usr/local/bin/Rscript /usr/local/bin/

RUN useradd --create-home app
USER app
WORKDIR /home/app

# Two fit daemons, so a second user's fit starts at once rather than waiting
# for the first; a session idle for 30 minutes ends, so a forgotten browser tab
# does not keep the server running; errors show users a generic message, not R's.
EXPOSE 3838
CMD ["Rscript", "-e", "options(kelpbioshiny.daemons = 2, kelpbioshiny.idle_minutes = 30, shiny.sanitize.errors = TRUE);shiny::runApp(kelpbioshiny::run_app(), host = '0.0.0.0', port = 3838, launch.browser = FALSE)"]
