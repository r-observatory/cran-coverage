#!/usr/bin/env bash
# System tools a runner needs before it measures anything. Whatever a test suite
# uses without declaring it has to be here: otherwise its result depends on
# whether an earlier package on the same runner happened to install it.
set -euo pipefail

apt-get update -qq || true
export DEBIAN_FRONTEND=noninteractive

# The toolchain covr needs to compile the target from source. R packages come
# from the pinned PPM snapshot, not apt, so their binaries match this exact R.
tools=(git curl gh jq pkg-config libcurl4-openssl-dev libssl-dev libxml2-dev)

# On CRAN's own machines, so tests use them without saying so: pandoc
# (urlchecker), msgfmt (pkgload), and a TeX with more than the basics. Many
# packages bring in Ubuntu's small `texlive`, after which LaTeX tests no longer
# skip themselves but fail for want of tikz (knitr) or lmodern (rmarkdown).
tools+=(pandoc gettext texlive texlive-latex-extra lmodern)

# The float package's binary and rsparse's build link to OpenBLAS by name.
tools+=(libopenblas-pthread-dev)

apt-get install -y --no-install-recommends "${tools[@]}"

# Installing OpenBLAS makes it R's BLAS too, and results of linear algebra
# differ a little between the two. Keep R on the reference BLAS the image came
# with, whatever a later package's system libraries bring in.
multiarch=$(dpkg-architecture -qDEB_HOST_MULTIARCH)
for lib in blas lapack; do
  for link in "lib$lib.so.3" "lib$lib.so"; do
    update-alternatives --set "$link-$multiarch" "/usr/lib/$multiarch/$lib/$link"
  done
done
Rscript -e '
  blas <- extSoftVersion()[["BLAS"]]
  cat("BLAS:", blas, "\n")
  if (grepl("openblas", blas)) quit(status = 1)
'
