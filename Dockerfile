# Base image: match this to your local R version (R.version.string)
FROM rocker/shiny:4.6.1
LABEL description="QuaNTA docker build for SciLifeLab Serve"

# Setting up shiny-server pathing
RUN echo "APP_ROOT=/srv/shiny-server" >> /usr/local/lib/R/etc/Renviron.site && \
    echo "R_BOX_PATH=/srv/shiny-server" >> /usr/local/lib/R/etc/Renviron.site

# Set by Docker buildx for each target platform (e.g. amd64, arm64);
# matches Quarto's linux-<arch>.deb naming. Defaults to amd64 (what Serve runs on)
# in case the build doesn't set it.
ARG TARGETARCH=amd64

# Set the working directory
WORKDIR /proj
COPY /app/envs/SumExp_0.2.1.tar.gz /tmp/SumExp_0.2.1.tar.gz
COPY /app/envs/Lato/ /usr/local/share/fonts/Lato/

# General updates (curl and cmake added: curl for renv downloads, cmake for nloptr; xz-utils to
# unpack TinyTeX, a .tar.xz file)
RUN apt-get update && \
    apt-get upgrade -y && \
    apt-get install -y git curl cmake xz-utils libxml2-dev libmagick++-dev libssl-dev libharfbuzz-dev libfribidi-dev && \
    apt-get clean && \
    rm -rf /var/lib/apt/lists/*

# Refresh the font cache so the Lato fonts are found
RUN fc-cache -f

# Install Quarto (apt-get instead of gdebi, in case gdebi isn't in the base image). A fixed version,
# so that every build renders the reports the same way; update it deliberately (and test the
# reports), e.g. to the version used locally (`quarto --version`).
ARG QUARTO_VERSION=1.8.25
RUN wget -O quarto-linux.deb \
      https://github.com/quarto-dev/quarto-cli/releases/download/v${QUARTO_VERSION}/quarto-${QUARTO_VERSION}-linux-${TARGETARCH}.deb && \
    apt-get update && \
    apt-get install -y ./quarto-linux.deb && \
    rm quarto-linux.deb && \
    rm -rf /var/lib/apt/lists/*

# Install the required packages
# Recreate the R environment using renv package, skipping the local SumExp package
RUN Rscript -e 'install.packages(c("renv"))'
COPY /renv.lock /srv/shiny-server/renv.lock
RUN Rscript -e 'setwd("/srv/shiny-server/"); renv::restore(exclude = "SumExp")'

# Install the local SumExp package after its dependencies are in place
RUN Rscript -e 'install.packages("/tmp/SumExp_0.2.1.tar.gz", repos = NULL, type = "source")'

# Copy the app files (scripts, data, etc.)
RUN rm -rf /srv/shiny-server/*
COPY /app/ /srv/shiny-server/

# The user `shiny` with UID 999, as SciLifeLab Serve expects for Shiny apps (plain `sh`: Docker
# runs RUN lines with /bin/sh). Another user with UID 999 is removed; an existing `shiny` user
# gets UID 999 (usermod also updates the owner of its home directory).
RUN set -e; \
    other="$(getent passwd 999 | cut -d: -f1)"; \
    if [ -n "$other" ] && [ "$other" != "shiny" ]; then userdel "$other"; fi; \
    if id -u shiny >/dev/null 2>&1; then \
        if [ "$(id -u shiny)" != "999" ]; then usermod -u 999 shiny; fi; \
    else \
        useradd -u 999 -m -s /bin/bash shiny; \
    fi; \
    mkdir -p /home/shiny; \
    chown -R shiny:shiny /home/shiny /srv/shiny-server/ /var/lib/shiny-server/ /var/log/shiny-server/

# Other settings
USER shiny

# TinyTeX for the PDF (external) report. Installed as `shiny`, the user that runs the app: installed
# as root it would end up in /root/.TinyTeX, which `shiny` cannot use. Then render a test document
# with the same PDF settings as the external report, so that all the LaTeX packages it needs are
# installed now (at build time) and never downloaded at runtime.
# A fixed version, downloaded from its release file: `quarto install tinytex` asks GitHub's API for
# the latest version, which fails on GitHub Actions when the API's rate limit for the shared build
# machines is reached ("403 - Forbidden"); downloading a release file does not use the API. The same
# bundle as Quarto installs ("TinyTeX"), in the same place (~/.TinyTeX), where Quarto finds it.
# Update it deliberately: https://github.com/rstudio/tinytex-releases/releases
# One fixed CTAN mirror for the whole build: "ctan" (mirror.ctan.org) sends every request to a
# random mirror, and once tlmgr has updated itself from an up-to-date one, an older mirror is
# refused ("Remote database ... seems to be older than the local installation"). The first of the
# mirrors below that tlmgr can update itself from is kept (the redirector as the last resort); the
# LaTeX packages of the smoke test then come from that same mirror.
ARG TINYTEX_VERSION=v2026.11
RUN set -e; \
    case "${TARGETARCH}" in \
      amd64) tt_arch=x86_64; tt_bin=x86_64-linux ;; \
      arm64) tt_arch=arm64; tt_bin=aarch64-linux ;; \
      *) echo "Unsupported architecture: ${TARGETARCH}"; exit 1 ;; \
    esac; \
    cd /tmp; \
    wget -nv -O tinytex.tar.xz \
      "https://github.com/rstudio/tinytex-releases/releases/download/${TINYTEX_VERSION}/TinyTeX-linux-${tt_arch}-${TINYTEX_VERSION}.tar.xz"; \
    tar -xJf tinytex.tar.xz -C "$HOME"; \
    rm tinytex.tar.xz; \
    test -x "$HOME/.TinyTeX/bin/${tt_bin}/tlmgr"; \
    mkdir -p "$HOME/bin"; \
    "$HOME/.TinyTeX/bin/${tt_bin}/tlmgr" option sys_bin "$HOME/bin"; \
    "$HOME/.TinyTeX/bin/${tt_bin}/tlmgr" path add; \
    ok=""; \
    for repo in https://mirrors.mit.edu/CTAN/systems/texlive/tlnet \
                https://ctan.math.illinois.edu/systems/texlive/tlnet \
                https://mirrors.rit.edu/CTAN/systems/texlive/tlnet \
                ctan; do \
      if "$HOME/.TinyTeX/bin/${tt_bin}/tlmgr" option repository "$repo" && \
         "$HOME/.TinyTeX/bin/${tt_bin}/tlmgr" update --self; then ok="$repo"; break; fi; \
      echo "CTAN mirror failed: $repo"; \
    done; \
    test -n "$ok"; \
    echo "CTAN mirror used: $ok"
ENV PATH="/home/shiny/bin:${PATH}"
COPY --chown=shiny:shiny docker/latex-smoketest.qmd /tmp/latex-smoketest/latex-smoketest.qmd
# Up to 3 tries (on the mirror chosen above): a download that breaks off now and then
RUN cd /tmp/latex-smoketest && \
    for i in 1 2 3; do \
      quarto render latex-smoketest.qmd --to pdf && break; \
      [ "$i" -lt 3 ] && echo "Smoke test failed, retrying ($i/3)" && sleep 30; \
    done && \
    test -s latex-smoketest.pdf && \
    rm -rf /tmp/latex-smoketest

# The name and tag of this image (from the GitHub workflow), for the "Run locally" instructions of
# the app (R/gdprNotice.R). Last, as it changes with every build: the layers above stay cached
ARG QUANTA_IMAGE=""
RUN echo "$QUANTA_IMAGE" > /srv/shiny-server/quanta_image.txt

EXPOSE 3838

CMD ["/usr/bin/shiny-server"]