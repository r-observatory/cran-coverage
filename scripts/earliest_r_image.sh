#!/bin/bash
# Puts into Debian 5 what the earliest releases of R are built and tested with. Run once, inside the image that
# config.R names as EARLIEST_R_BASE_IMAGE, by the image job of .github/workflows/earliest-r.yml. What is in it then is
# kept as one file, so that the measuring needs neither Debian's archive nor a network.
#
# Debian's signatures of that time have run out, so apt can't check them. The packages come from archive.debian.org
# over https, through scripts/debian_archive_proxy.py on the host, as apt of 2009 can't speak today's https itself.
set -eu
export DEBIAN_FRONTEND=noninteractive
printf 'Acquire::Check-Valid-Until "false";\nAcquire::http::Pipeline-Depth "0";\n' > /etc/apt/apt.conf.d/99archive
for i in 1 2 3; do if apt-get update; then break; fi; sleep $((i * 10)); done
packages=(
  build-essential gfortran perl bison file autotools-dev less zip unzip locales procps
  libncurses5-dev libreadline5-dev zlib1g-dev libbz2-dev libpcre3-dev libicu-dev
  libx11-dev libxt-dev libxmu-dev x11proto-core-dev libpng12-dev libjpeg62-dev libtiff4-dev libcairo2-dev
  libpango1.0-dev tcl8.4-dev tk8.4-dev xvfb xauth xfonts-base
  # For R's help pages as text: nroff -ms needs its macros, and R 0.63 to 0.90.1 stop making the examples without them.
  groff
  # For R's tests that make a PDF.
  texinfo texlive-latex-base texlive-latex-recommended texlive-latex-extra texlive-fonts-recommended)
apt-get install -y --force-yes --no-install-recommends "${packages[@]}"
localedef -i en_US -f UTF-8 en_US.UTF-8
# R's old scripts are written for a sh that is bash.
ln -sf bash /bin/sh
apt-get clean
# What is in it, for the release, beside the image.
dpkg-query -W -f '${Package} ${Version}\n' > /packages.txt
