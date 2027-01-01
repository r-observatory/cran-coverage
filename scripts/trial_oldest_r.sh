#!/bin/bash
# Not for main. The steps of the trial of R 0.49 to 2.15.3, run inside a Debian of that time:
#   trial_oldest_r.sh packages|build|examples|tests
# /w/src has R's unpacked source, /w/out takes what is kept. The environment gives R_V and IMG, and REC=build or yes
# for R's recommended packages, built only or checked too. bash 3.2, no timeout and no nproc: these are systems of 2009 to 2013.
set -u
V=$R_V; B=/w/src; O=/w/out
IFS=. read -r a b c <<< "${V%%[-a-z]*}"; N=$((a * 10000 + b * 100 + ${c:-0}))
export PATH=/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin HOME=/root DISPLAY=:99 TZ=Europe/Vienna DEBIAN_FRONTEND=noninteractive
if [ "$N" -ge 20100 ]; then export LANG=en_US.UTF-8; else export LANG=C; fi
if [ "$N" -ge 10000 ]; then quiet=--vanilla; else quiet=--no-save; fi
# R 0.60 and 0.61 end at once, with code 0, without these two.
case $V in 0.6[01]*) quiet='-nosave -norestore' ;; esac
say() { echo "$1|$V|$IMG|$2"; }

# limit <seconds> <command...>: ends the command and all it started when the time is over, with code 124.
limit() {
  local t=$1 p w code; shift
  rm -f /tmp/over
  setsid "$@" < /dev/null & p=$!
  ( sleep "$t"; touch /tmp/over; kill -TERM -$p; sleep 5; kill -KILL -$p ) > /dev/null 2>&1 & w=$!
  wait $p; code=$?
  pkill -P $w > /dev/null 2>&1; kill $w > /dev/null 2>&1; wait $w 2> /dev/null
  if [ -e /tmp/over ]; then code=124; fi
  return $code
}
# timed <name> <seconds> <log> <command...>
timed() {
  local name=$1 t=$2 log=$3 start=$SECONDS code; shift 3
  limit "$t" "$@" >> "$log" 2>&1; code=$?
  say TIME "$name|$((SECONDS - start)) s|exit $code"
  return $code
}
# gcov's text for every object, one after the other, so that no report of a header overwrites another's.
count() {
  local start=$SECONDS g d
  find $B -name '*.gcno' | grep -v -e conftest -e /standalone/ -e /Recommended/ -e "^$B/tests/" | sort > /tmp/objects
  while read -r g; do
    d=${g%/*}
    ( cd "$d" && rm -f ./*.gcov && gcov -p "${g##*/}" > /dev/null 2>> $O/gcov-messages-$1.txt
      echo "@@OBJ ${d#$B/}"; cat ./*.gcov 2> /dev/null; rm -f ./*.gcov )
  done < /tmp/objects | gzip > $O/gcov-$1.txt.gz
  say TIME "gcov $1|$((SECONDS - start)) s|$(wc -l < /tmp/objects) objects, $(find $B -name '*.gcda' | wc -l) with counts"
}
forget() { find $B -name '*.gcda' -print0 | xargs -0 rm -f; }
# goon <folder> <file.R> <out>: the file once more, and R goes on after an error.
goon() { ( cd "$1" && { echo 'options(error = expression(NULL))'; cat "$2"; } > /tmp/goon.R && $B/bin/R $quiet < /tmp/goon.R > "$3" 2>&1 ); }
# bypage <file-Ex.R>: each help page's examples in an R of their own, after the file's common beginning, so that a page
# that fails or crashes costs only itself. Prints how many there are and how many ended well.
bypage() {
  rm -rf /w/pages; mkdir -p /w/pages && cd /w/pages || return
  awk '/^### \* |^##+--- >>>/ {n++} {print > sprintf("p%04d.part", n)}' "$1"
  local f all=0 ok=0
  for f in p*.part; do
    [ $f = p0000.part ] && [ -e p0001.part ] && continue
    cat p0000.part $f 2> /dev/null > page.R; all=$((all + 1))
    if $B/bin/R $quiet < page.R > page.Rout 2>&1; then ok=$((ok + 1)); else echo "$1 $f $?: $(grep -m1 -E '^### \*|^##+---' $f) $(why page.Rout)" >> $O/pages-failed.log; fi
  done
  echo "$ok of $all pages ended well"
  if [ $all -lt 2 ]; then grep -n '^##' "$1" | head -12 >> $O/pages-failed.log; fi
}
why() { grep -a -n -m1 -A2 -E '^Error|Execution halted|[Ss]egfault|Alarm clock' "$1" | tr '\n' ' ' | cut -c1-260; }

case $1 in
packages)
  printf 'Acquire::Check-Valid-Until "false";\nAcquire::http::Pipeline-Depth "0";\n' > /etc/apt/apt.conf.d/99old
  cat /etc/apt/sources.list
  for i in 1 2 3; do apt-get update > $O/apt.log 2>&1 && break; sleep 10; done
  core="build-essential gfortran perl bison file autotools-dev texinfo groff-base less zip unzip locales procps
    libncurses5-dev libx11-dev libxt-dev libxmu-dev x11proto-core-dev zlib1g-dev libbz2-dev libpcre3-dev xvfb xauth xfonts-base"
  case $IMG in
    lenny*) if [ "$N" -ge 10200 ]; then core="$core libreadline5-dev"; fi; more="valgrind tcl8.4-dev tk8.4-dev libpng12-dev libjpeg62-dev libtiff4-dev libcairo2-dev libpango1.0-dev libicu-dev" ;;
    squeeze*) core="$core libreadline-dev"; more="tcl8.5-dev tk8.5-dev libpng12-dev libjpeg62-dev libtiff4-dev libcairo2-dev libpango1.0-dev libicu-dev liblzma-dev" ;;
    *) core="$core libreadline-dev"; more="tcl8.5-dev tk8.5-dev libpng12-dev libjpeg8-dev libtiff5-dev libcairo2-dev libpango1.0-dev libicu-dev liblzma-dev" ;;
  esac
  apt-get install -y --force-yes --no-install-recommends $core >> $O/apt.log 2>&1 || { tail -n 30 $O/apt.log; say STOP "packages"; exit 1; }
  for p in $more; do apt-get install -y --force-yes --no-install-recommends $p >> $O/apt.log 2>&1 || say NOTE "no package $p"; done
  localedef -i en_US -f UTF-8 en_US.UTF-8
  grep -c -i 'not be authenticated\|NO_PUBKEY\|KEYEXPIRED' $O/apt.log
  ln -sf bash /bin/sh
  # gcov only once configure is done: its .gcno files make old ones take .gcno for the suffix of programs.
  flags="-O0 -w -D_Xconst=const"
  if [ "$N" -lt 20000 ]; then flags="$flags -rdynamic -fPIC"; fi
  for n in gcc g++ gfortran; do printf '#!/bin/bash\nif [ -e /tmp/with-gcov ]; then set -- "$@" --coverage; fi\nPATH=/usr/bin:/bin exec /usr/bin/%s "$@" %s\n' $n "$flags" > /usr/local/bin/$n; chmod +x /usr/local/bin/$n; done
  ln -sf gcc /usr/local/bin/cc; ln -sf g++ /usr/local/bin/c++
  if [ "$N" -lt 20000 ]; then for n in f77 g77; do ln -sf gfortran /usr/local/bin/$n; done; fi
  # R before 0.65 links its packages with ld, without -shared, as it doesn't know this system.
  if [ "$N" -lt 6500 ]; then
    printf '#!/bin/bash\nPATH=/usr/bin:/bin exec /usr/bin/gcc -shared --coverage -fPIC "$@"\n' > /usr/local/bin/ld; chmod +x /usr/local/bin/ld
    apt-get install -y --force-yes --no-install-recommends gdb >> $O/apt.log 2>&1
  fi
  # R before 1.2.0 asks perl -v for its version and knows only the text of Perl up to 5.005.
  if [ "$N" -lt 10200 ]; then
    printf '#!/bin/bash\nif [ "$*" = -v ]; then echo; echo "This is perl, version 5.005_03 built for i386-linux"; echo; exit; fi\nexec /usr/bin/perl "$@"\n' > /usr/local/bin/perl
    chmod +x /usr/local/bin/perl
  fi
  say SYSTEM "$(gcc --version | head -1), $(gcov --version | head -1), $(uname -m), $(getconf LONG_BIT) bit, glibc $(getconf GNU_LIBC_VERSION)"
  ;;

build)
  cd $B || exit 1
  if [ "$N" -lt 20000 ]; then
    for f in $(find . -name config.guess -o -name config.sub); do cp "/usr/share/misc/${f##*/}" "$f"; say CHANGE "$f from autotools-dev"; done
  fi
  if [ "$N" -lt 20000 ]; then for f in $(grep -rlE '__setfpucw\(_FPU_[A-Z]*\);' src); do
    sed -i 's/__setfpucw(\(_FPU_[A-Z]*\));/{ fpu_control_t cw = \1; _FPU_SETCW(cw); }/' "$f"; say CHANGE "$f: __setfpucw() is _FPU_SETCW()"
  done; fi
  for f in $(grep -rlE '#x ## "_"|"\." ## SHLIBEXT' --include='*.h' --include='*.in' --include='*.h.in' .); do
    sed -i 's/#x ## "_"/#x "_"/; s/"\." ## SHLIBEXT/"." SHLIBEXT/' "$f"; say CHANGE "$f: no ## before a string"
  done
  for f in $(grep -rl '#ifdef _ZLIB_H' src/include src/main); do
    sed -i 's/#ifdef _ZLIB_H/#if defined(_ZLIB_H) || defined(ZLIB_H)/' "$f"; say CHANGE "$f: also knows zlib 1.2 by its header"
  done
  if [ "$N" -lt 6500 ]; then
    for f in $(find src -name '*.c' | xargs perl /w/trial_multiline_strings.pl | sed 's/: /:/'); do say CHANGE "$f strings over the end of a line"; done
  fi
  opt=""
  if [ "$REC" = no ]; then opt="$opt --without-recommended-packages"; fi
  if [ "$N" -lt 10200 ]; then opt="$opt --without-readline"; export PATH=$PATH:.; fi
  for n in tcl tk; do s=$(find /usr/lib -name ${n}Config.sh | head -1); if [ -n "$s" ]; then opt="$opt --with-$n-config=$s"; fi; done
  if [ "$N" -ge 20000 ]; then export F77=gfortran FC=gfortran; jobs=-j4; else jobs=; fi
  say NOTE "configure$opt"
  timed configure 900 $O/configure.log ./configure $opt || { tail -n 30 $O/configure.log; say STOP "configure: $(grep -a -i 'error' $O/configure.log | tail -1)"; exit 1; }
  touch /tmp/with-gcov
  grep -a -i 'R is now configured' -A 22 $O/configure.log
  if [ "$N" -lt 10200 ]; then grep -n -B3 -A3 'perl version is at least' configure; grep -a perl $O/configure.log; fi
  if ! timed make 3000 $O/make.log make $jobs; then
    if [ -n "$jobs" ]; then timed "make again" 1800 $O/make.log make; fi
  fi
  printf 'x <- lm(dist ~ speed, data = cars)\nprint(x)\nprint(version)\n' > /tmp/start.R
  if [ "$N" -lt 10000 ]; then echo 'print(version)' > /tmp/start.R; elif [ "$N" -lt 20000 ]; then sed -i '1i data(cars)' /tmp/start.R; fi
  $B/bin/R $quiet < /tmp/start.R > $O/start.log 2>&1; code=$?
  tail -n 24 $O/start.log
  if [ $code -ne 0 ]; then
    grep -a -nE 'error:|undefined reference|\*\*\*|Error' $O/make.log | head -20; tail -n 20 $O/make.log $O/start.log
    R_HOME=$B valgrind $B/bin/R.bin --vanilla < /tmp/start.R 2>&1 | head -n 60
    say STOP "make: $(grep -a -E 'error:|undefined reference|\*\*\*' $O/make.log | head -1)"; exit 1
  fi
  say BUILT yes
  if [ "$N" -lt 6500 ]; then
    find . -name '*eda*' | head -12; grep -n 'eda.so\|mva.so' $O/make.log | head
    echo 'postscript("/tmp/x.ps"); plot(1:3); print(2)' > /tmp/ps.R
    RHOME=$B R_HOME=$B gdb -batch -ex 'run --no-save < /tmp/ps.R' -ex bt $B/bin/R.binary 2>&1 | tail -n 25
  fi
  if [ "$N" -ge 20000 ]; then alarm=900; else alarm=120; fi
  # Each R that a check starts is ended after a time, 15 minutes or 2, so that one that hangs costs no more than itself.
  for f in bin/exec/R bin/R.bin bin/R.binary; do
    if [ -f $f ]; then
      mv $f $f.real
      printf '#!/bin/sh\nexec perl -e '"'"'alarm shift; exec {$ARGV[0]} @ARGV'"'"' %s "$0.real" "$@"\n' $alarm > $f; chmod +x $f; touch -r $f.real $f
      say NOTE "time limit around $f"; break
    fi
  done
  forget
  echo "--- what this release has to test with"
  ls tests tests/Examples etc 2> /dev/null | tr '\n' ' '; echo
  ls -d src/library/*/tests src/library/*/src 2> /dev/null | tr '\n' ' '; echo
  ls src src/main | tr '\n' ' '; echo
  for f in tests/Makefile tests/Makefile.common tests/Examples/Makefile Makefile; do
    if [ -f $f ]; then echo "--- goals of $f"; grep -nE -A12 '^(test|check)[A-Za-z_-]*:|^\.R|^[a-z-]*(tests|src|out)[a-z-]* *=' $f | cut -c1-170 | head -230; fi
  done
  ;;

examples)
  log=$O/examples.log; export TEST_MC_CORES=4
  if grep -qs '^test-Examples:' $B/tests/Makefile $B/tests/Makefile.common; then
    cd $B/tests && timed examples 2400 $log make -k test-Examples
    grep -a -vE '^(make|  *collecting|  *Extracting)' $log | tail -n 40
    count E
    for s in $B/tests/Examples/*-Ex.R; do
      p=${s##*/}; p=${p%-Ex.R}
      # Old releases leave the output of a failing run under its usual name, and only make's log tells.
      r=$B/tests/Examples/$p-Ex.Rout
      if [ -e $r ] && ! grep -a -q "\[$p-Ex.Rout\] \(Error\|Alarm\|Segm\)" $log; then say EXAMPLES "$p|ok"; continue; fi
      if [ -e $r.fail ]; then r=$r.fail; fi
      say EXAMPLES "$p|stopped|$(why $r 2> /dev/null)|$(tail -n 3 $r 2> /dev/null | tr '\n' ' ' | cut -c1-200)"
      start=$SECONDS; got=$(bypage $B/tests/Examples/$p-Ex.R)
      say EXAMPLES "$p|once more, page by page|$got, $((SECONDS - start)) s"
    done
    count E2
    cat $O/pages-failed.log 2> /dev/null | cut -c1-260 | head -60
  else
    # Up to R 0.61 the goal is the main Makefile's, or comes from a file that it includes.
    if make -C $B -n test-Examples > /dev/null 2>&1; then
      mkdir -p $B/etc/Examples-test
      cd $B && timed "examples in one go" 1200 $log make -k test-Examples
      tail -n 12 $log $B/etc/Examples-test/All-Ex.out
      count E; forget
    fi
    all=$(find $B -name 'All-Ex*.R' | head -1); find $B -name '*All-Ex*'
    say NOTE "no goal test-Examples; pages of ${all:-nothing}"
    if [ -n "$all" ]; then
      start=$SECONDS; got=$(bypage "$all"); say TIME "examples page by page|$((SECONDS - start)) s|$got"
      count E2
      cut -c1-200 $O/pages-failed.log 2> /dev/null | head -50
    fi
  fi
  forget
  ;;

tests)
  log=$O/tests.log; export TEST_MC_CORES=4
  cd $B/tests 2> /dev/null || { say NOTE "no folder tests"; exit 0; }
  # What check-all runs, without the examples, the internet and the packages' checks. R before 2.0 or so has no such
  # list: then every goal test-..., without the checks of the help pages and those under gctorture().
  devel=$(echo 'print-devel-tests: ; @echo $(all-devel-tests)' | make -s -f Makefile -f - print-devel-tests 2> /dev/null)
  if [ -n "$devel" ]; then
    goals="test-Specific test-Reg"; for g in $devel; do [ $g = Packages ] || goals="$goals test-$g"; done
  else
    goals=$(cat Makefile Makefile.common 2> /dev/null | sed -n 's/^\(test-[A-Za-z0-9_-]*\):.*/\1/p' | sort -u |
      grep -v -i -E '^test-(Examples|Internet|all|Packages|Recommended|Base|Specific-|Gct|Vgct|codoc|undoc|FF|Doc|S3)' | tr '\n' ' ')
  fi
  # R 0.60 to 0.64 or so has one list of files and no goal for it.
  if [ -z "${goals// /}" ]; then goals=$(echo 'print-out: ; @echo $(TESTout)' | make -s -f Makefile -f - print-out 2> /dev/null); fi
  say NOTE "goals: $goals"
  for g in $goals; do
    timed "$g" 2400 $log make -k $g && continue
    # It has two halves, and a failure in the first one keeps make from the second.
    if [ $g = test-Specific ] && grep -qs '^test-Specific-sloppy:' Makefile; then timed "$g-sloppy" 1200 $log make -k $g-sloppy; fi
  done
  # The tests in the packages' own folders, as tools::testInstalledPackage() runs them.
  for d in $B/src/library/*/tests; do
    [ -d "$d" ] || continue
    p=${d%/tests}; p=${p##*/}; rm -rf /w/own/$p; mkdir -p /w/own; cp -r "$d" /w/own/$p; cd /w/own/$p
    for f in *.R; do
      [ -e "$f" ] || continue
      start=$SECONDS; $B/bin/R $quiet < "$f" > "${f%.R}.Rout" 2>&1; code=$?
      say OWN "$p/$f|exit $code|$((SECONDS - start)) s"
      if [ $code -ne 0 ]; then mv "${f%.R}.Rout" "${f%.R}.Rout.fail"; fi
    done
  done
  if [ "$REC" = yes ]; then
    cd $B/tests
    timed "check-recommended" 5400 $log make -k check-recommended \
      R3='R_LIBS_USER=NULL $(top_builddir)/bin/R CMD check --no-examples --no-manual'
  fi
  grep -a -E '\*\*\*|Error [0-9]|Alarm clock' $log | sort | uniq -c | sort -rn | head -40
  count T
  for f in $(grep -a -o '\*\*\* \[[A-Za-z0-9_.-]*[.]Rout\]' $log | sed 's/.*\[//; s/\]//' | sort -u); do
    if [ -e $B/tests/$f ] && [ ! -e $B/tests/$f.fail ]; then cp $B/tests/$f $B/tests/$f.fail; fi
  done
  for f in $(find $B/tests /w/own -name '*.Rout.fail' 2> /dev/null | grep -v /Examples/); do
    say FAIL "${f#$B/}|$(why $f)|$(tail -n 4 $f | tr '\n' ' ' | cut -c1-240)"
    s=${f%.Rout.fail}.R; if [ ! -e "$s" ]; then s=$(echo ${f%.Rout.fail}.[Rr]*); fi
    if [ -e "$s" ]; then
      start=$SECONDS; goon "${s%/*}" "${s##*/}" /tmp/goon.out; code=$?
      say FAIL "${f#$B/}|once more, going on after errors|exit $code, $((SECONDS - start)) s, $(grep -a -c '^Error' /tmp/goon.out) errors"
    fi
  done
  count T2
  ;;
esac
