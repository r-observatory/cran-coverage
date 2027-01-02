#!/bin/bash
# The steps that measure one of the earliest releases of R, run inside Debian 5 by .github/workflows/earliest-r.yml:
#   earliest_r.sh build | examples | tests | recommended | packages
# /w holds scripts/, src/, which is R's unpacked source and the place it is built in, and out/, which takes what is
# kept. R_VERSION is the release. This leaves in out/:
#   gcov-<run>.txt.gz  gcov's counts after the run: start (R starts, calculates once and ends), examples, tests, and
#                      recommended (the tests and the checks of R's recommended packages together)
#   counts-<run>       with R_CODE=1, in place of gcov's: the numbers of the counters that scripts/r_code.R has put into R's
#                      own R code, after the same runs, and after packages (recommended and the checks of R's own packages
#                      together). R is then built without gcov.
#   names.tsv          with R_CODE=1, what each package has once R is built: package, name, for a function the numbers of the
#                      counters in it, and how many lines its code has, 0 for one that only hands on to a method
#   facts.tsv          what scripts/earliest_r.R needs besides: a kind, a name and a value on each line
#   steps.tsv          each step's name, seconds and exit code
#   failed/, *.log     the output of what failed, and the logs
# The programs are of 2009: bash 3.2, and no timeout.
set -u
R_CODE=${R_CODE:-}
V=$R_VERSION; B=/w/src; O=/w/out
IFS=. read -r a b c <<< "${V%%-*}"; N=$((a * 10000 + b * 100 + ${c:-0}))
# before <release>: is R_VERSION older than that one?
before() { local x y z; IFS=. read -r x y z <<< "$1"; [ "$N" -lt $((x * 10000 + y * 100 + ${z:-0})) ]; }

export PATH=/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin HOME=/root DISPLAY=:99 TZ=Europe/Vienna
if before 2.1.0; then export LANG=C; else export LANG=en_US.UTF-8; fi
if before 1.0.0; then quiet=--no-save; else quiet=--vanilla; fi
# R 0.60 and 0.61 end at once, with code 0, without these two.
case $V in 0.6[01]*) quiet='-nosave -norestore' ;; esac

fact() { printf '%s\t%s\t%s\n' "$1" "$2" "$3" | tee -a $O/facts.tsv; }
stop() { echo "::error::R $V: $1" >&2; exit 1; }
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
  echo "$name $((SECONDS - start)) $code" | tee -a $O/steps.tsv
  return $code
}
# count <run>: gcov's counts for every object of the build, those that were never loaded too. One object after the
# other, so that no report of a header overwrites another's. Of each report this keeps the source file's name and, for
# the lines that hold code, the count and the line's number.
count() {
  local start=$SECONDS g d
  if [ -n "$R_CODE" ]; then cp /w/counts/now "$O/counts-$1"; return; fi
  find $B -name '*.gcno' | grep -v -e conftest -e /standalone/ -e /Recommended/ -e "^$B/tests/" | sort > /tmp/objects
  while read -r g; do
    d=${g%/*}
    ( cd "$d" && rm -f ./*.gcov && gcov -p "${g##*/}" > /dev/null 2>> $O/gcov.log
      echo "@@OBJ ${d#$B/}"; cat ./*.gcov 2> /dev/null; rm -f ./*.gcov )
  done < /tmp/objects | LC_ALL=C sed -n -e '/^@@OBJ /p' -e '/^ *-: *0:Source:/p' -e 's/^\( *[0-9#=][^:]*: *[0-9]*:\).*/\1/p' |
    gzip > "$O/gcov-$1.txt.gz"
  echo "gcov-$1 $((SECONDS - start)) 0" | tee -a $O/steps.tsv
  echo "$(wc -l < /tmp/objects) objects, $(find $B -name '*.gcda' | wc -l) with counts"
}
forget() {
  if [ -n "$R_CODE" ]; then
    dd if=/dev/zero of=/w/counts/now bs="$(stat -c %s /w/counts/now)" count=1 conv=notrunc 2> /dev/null
  else
    find $B -name '*.gcda' -print0 | xargs -0 rm -f
  fi
}
# whole <name> <test.R> <its output>: R can leave out a part of a test and end with code 0, when the test starts a program that
# reads it instead. R writes out all that it reads after the prompt, so that those lines are missing then. This notes it when the
# test's last line is, with the last lines that are there, or when 50 are in a row, of the lines that the test has only once. In
# the output that R saved of its own tests, from 0.63 to 2.15.3, no more than 12 are.
whole() {
  local last
  last=$(LC_ALL=C grep -a '[^[:space:]]' "$2" | tail -n 1 | tr -d '\r')
  if [ -z "$last" ]; then return; fi
  if LC_ALL=C grep -a -q -F -e "> $last" -e "+ $last" "$3"; then
    last=$(LC_ALL=C awk '
      { sub(/\r$/, ""); sub(/[ \t]+$/, "") }
      FNR == 1 { file++ }
      file == 1 { if ($0 ~ /^[>+] /) said[substr($0, 3)] = 1; next }
      !/[^ \t]/ { next }
      file == 2 { times[$0]++; next }
      times[$0] > 1 { next }
      $0 in said { n = 0; next }
      { if (!n++) from = $0; if (n > most) { most = n; first = from } }
      END { if (most >= 50) print most " lines in a row, from " first " on" }' "$3" "$2" "$2" | tr '\t' ' ' | cut -c1-200)
    if [ -n "$last" ]; then fact cut-short "$1" "$last"; fi
    return
  fi
  fact cut-short "$1" "after $(LC_ALL=C sed -n 's/^[>+] \(.*[^[:space:]]\).*/\1/p' "$3" | tail -n 5 | tr '\t' ' ' | LC_ALL=C awk '{ printf "%s%s", s, $0; s = "; " }' | cut -c1-200)"
}
why() { LC_ALL=C grep -a -m1 -A2 -E '^Error|Execution halted|[Ss]egfault|Alarm clock' "$1" | tr '\n\t' '  ' | cut -c1-260; }
# The line that begins a help page in the files that R makes of its examples.
page='^### \* [^<]|^##+--- >>>'
# bypage <package> <package-Ex.R>: each help page's examples in an R of their own, so that a page that fails or crashes
# costs only itself. A page ended well if R ended with code 0 after the page's last line. R 0.49 says that it halts at
# an error, and goes on. It says so in the common beginning of all pages already, as its PostScript device doesn't start:
# such a page ended well if nothing more failed.
bypage() {
  local f all=0 ok=0 begun=0 code start=$SECONDS
  rm -rf /w/pages; mkdir -p /w/pages/run
  perl /w/scripts/earliest_r_pages.pl "$2" /w/pages || stop "could not cut $2 into pages"
  cd /w/pages/run || exit 1
  if before 0.50; then begun=$(perl -ne 'last if /^##+--- >>>/; print' "$2" | $B/bin/R $quiet 2>&1 | grep -a -c 'Execution halted'); fi
  for f in ../p*.R; do
    [ -e "$f" ] || continue
    all=$((all + 1)); rm -f page.end
    $B/bin/R $quiet < "$f" > page.Rout 2>&1; code=$?
    if [ $code -eq 0 ] && [ -e page.end ] && [ "$(grep -a -c 'Execution halted' page.Rout)" -eq "$begun" ]; then ok=$((ok + 1)); else
      cp page.Rout "$O/failed/$1-$(basename "$f" .R).Rout"
      LC_ALL=C awk -v n="$begun" 'n > 0 { if (/Execution halted/) n--; next } 1' page.Rout > page.own
      echo "$1, exit $code: $(grep -m1 -E "$page" "$f") $(why page.own)" | tee -a $O/pages-failed.log | cut -c1-300
    fi
  done
  if [ $all -eq 0 ]; then stop "no help page with examples in $2"; fi
  fact pages "$1" "$ok of $all"
  echo "pages-$1 $((SECONDS - start)) 0" | tee -a $O/steps.tsv
}

stop_build() {
  LC_ALL=C grep -a -n -B3 -E 'error:|^Error|undefined reference|[*][*][*]' $O/make.log | head -n 60; tail -n 20 $O/start.log 2> /dev/null
  stop "$1"
}

# The names that each package has once R is built, and the counters in the function of that name: covr counts the functions
# that are there then, and not those that only the build used. Written for the oldest R too.
functions_there() {
  local p
  cat > /tmp/names.R <<'EOF'
for (p in scan("/tmp/package", what = "")) {
  space <- FALSE
  if (p == "base") pos <- length(search())
  else {
    library(p, character.only = TRUE)
    if (exists("loadedNamespaces")) space <- !is.na(match(p, loadedNamespaces()))
    pos <- match(paste("package:", p, sep = ""), search())
    if (is.na(pos)) pos <- match(paste("library:", p, sep = ""), search())
  }
  if (space || !is.na(pos)) {
    if (space) at <- ls(asNamespace(p), all.names = TRUE)
    else at <- ls(pos = pos, all.names = TRUE)
    cat(paste("@@NAME", p, at), file = "/tmp/names", sep = "\n", append = TRUE)
    for (n in at) {
      if (space) f <- get(n, envir = asNamespace(p))
      else f <- get(n, pos = pos)
      if (is.function(f) && !is.null(body(f))) cat(paste("@@NAME", p, n), deparse(body(f)), file = "/tmp/names", sep = "\n", append = TRUE)
    }
  }
}
cat("all names\n")
EOF
  rm -f /tmp/names
  while read -r p; do
    # R 0.49 doesn't build its packages eda and mva.
    if before 0.50 && [ "$p" != base ]; then continue; fi
    echo "$p" > /tmp/package
    limit 300 bash -c "$B/bin/R $quiet < /tmp/names.R"
  done < /w/packages.txt > $O/names.log 2>&1
  perl -ne 'chomp; if (/^\@\@NAME (\S+) (.*)/) { $n = "$1\t$2"; $of{$n} ||= []; next } $lines{$n}++; $on{$n} = 1 if /\b(standardGeneric|UseMethod)\(/;
    push @{$of{$n}}, $1 while /\.COUNT\(([0-9.e+]+)\)/g; END { print "$_\t@{$of{$_}}\t", $on{$_} ? 0 : $lines{$_} || 0, "\n" for sort keys %of }' /tmp/names > $O/names.tsv
  echo "names: $(cut -f1 $O/names.tsv | sort | uniq -c | tr -s ' \n' ' ') of $(grep -c '^all names' $O/names.log) packages"
}

# Two of R's tests look at R's own functions, and stop at one with a counter or at .COUNT itself. They now leave these out.
tests_know_counters() {
  local f=$B/tests/primitives.R c=$B/src/library/compiler/tests/basics.R
  # From 2.5.0 on: all primitives, by name.
  if [ -f $f ]; then
    perl -pi -e 's/^ff <- \K(ls\("package:base", all.names=TRUE\))$/setdiff($1, ".COUNT")/; s/^ff4 <- \K(names\(methods:::?[.]BasicFunsList\))$/setdiff($1, ".COUNT")/' $f
    if [ "$(grep -c '^ff4* <- setdiff(.*".COUNT")$' $f)" != 2 ]; then stop "tests/primitives.R is not as expected"; fi
  fi
  # 2.13.0 to 2.15.3: functions of stats that do no more than call C.
  if [ -f $c ] && before 3.0.0; then
    perl -pi -e 's/^ *compiler:::is\.simpleInternal\(\Kget\(f, "package:stats"\)(?=\)+$)/local({ g <- get(f, "package:stats"); if (identical(body(g)[[2]][[1]], as.name(".COUNT"))) body(g) <- body(g)[-2]; g })/' $c
    if ! grep -q 'body(g)\[-2\]' $c; then stop "compiler's basics.R is not as expected"; fi
  fi
}

build() {
  local f n s inline opt='' jobs='' flags='-O0 -w -D_Xconst=const' alarm
  mkdir -p $O/failed; : > $O/facts.tsv; : > $O/steps.tsv
  cd $B || exit 1
  ( perl /w/scripts/earliest_r_source.pl "$V" $B || touch /tmp/refused ) > /tmp/changes 2>&1
  if [ -e /tmp/refused ]; then cat /tmp/changes; stop "its source is not as expected"; fi
  while IFS=$'\t' read -r f s; do fact change "$f" "$s"; done < /tmp/changes
  if before 2.0.0; then
    for f in $(find . -name config.guess -o -name config.sub); do
      cp "/usr/share/misc/${f##*/}" "$f"; fact change "${f#./}" "Debian's own, which knows amd64"
    done
    if [ "$V" = 0.62 ]; then fact change tests/Examples "of R 0.62.1, as its own archive has no folder tests"; fi
    # It compiles mva with a header that it has, but not in the folder where it looks.
    if [ "$V" = 0.50-a4 ]; then mkdir -p include; cp src/include/f2c.h include/; fact change include/f2c.h "a copy of its own src/include/f2c.h"; fi
    flags="$flags -rdynamic -fPIC"
    for n in f77 g77; do ln -sf gfortran /usr/local/bin/$n; done
  else
    jobs=-j4; export F77=gfortran FC=gfortran
  fi
  # gcov only once configure is done: its .gcno files make old ones take .gcno for the suffix of programs.
  for n in gcc g++ gfortran; do
    # R 2.3.0 to 2.4.1 ask for C99 and mean gcc's own "extern inline", which gcc 4.3 no longer takes in C99.
    if [ $n = gcc ] && ! before 2.3.0 && before 2.5.0; then inline=' -fgnu89-inline'; else inline=''; fi
    printf '#!/bin/bash\nif [ -e /tmp/with-gcov ]; then set -- "$@" --coverage; fi\nPATH=/usr/bin:/bin exec /usr/bin/%s "$@" %s\n' \
      $n "$flags$inline" > /usr/local/bin/$n; chmod +x /usr/local/bin/$n
  done
  ln -sf gcc /usr/local/bin/cc; ln -sf g++ /usr/local/bin/c++
  # R before 0.65 links its packages with ld and no -shared on a system that it doesn't know, and they don't load.
  if before 0.65; then
    printf '#!/bin/bash\nPATH=/usr/bin:/bin exec /usr/bin/gcc -shared %s -fPIC "$@"\n' "$([ -n "$R_CODE" ] || echo --coverage)" > /usr/local/bin/ld; chmod +x /usr/local/bin/ld
  fi
  # R before 1.2.0 asks perl -v for its version and knows only the text of Perl up to 5.005. Without Perl it makes no examples.
  if before 1.2.0; then
    printf '#!/bin/bash\nif [ "$*" = -v ]; then echo; echo "This is perl, version 5.005_03 built for i386-linux"; echo; exit; fi\nexec /usr/bin/perl "$@"\n' > /usr/local/bin/perl
    chmod +x /usr/local/bin/perl
    export PATH=$PATH:.
  fi
  # Up to 1.2.2 it declares a function of readline in another way than readline 5, and up to 0.63 or so it takes
  # readline without being asked.
  if before 1.2.3; then
    opt='--without-readline'; dpkg --purge libreadline5-dev > /dev/null || stop "could not take readline away"
  fi
  # Up to 1.4.1 it looks for Tk's headers in a folder of Tk's own. Debian has them in Tcl's.
  if before 1.5.0; then ln -s tcl8.4 /usr/include/tk8.4; fi
  # 1.1 and 1.1.1 try Tk's headers without the folder of Tcl's, and 1.1 finds the two's settings only in /usr/lib.
  case $V in 1.1*)
    export CPATH=/usr/include/tcl8.4
    for n in tcl tk; do ln -s ${n}8.4/${n}Config.sh /usr/lib/${n}Config.sh; done ;;
  esac
  # From 1.6.0 on R's recommended packages are in the same archive. R's own examples use MASS and others.
  if before 1.6.0; then opt="$opt --without-recommended-packages"; fi
  for n in tcl tk; do s=$(find /usr/lib -name ${n}Config.sh | head -1); opt="$opt --with-$n-config=$s"; done
  fact system compiler "$(gcc --version | head -1)"
  fact system gcov "$(gcov --version | head -1)"
  fact system locale "$LANG"
  fact system image "$IMAGE_SHA256"

  echo "configure$opt"
  timed configure 900 $O/configure.log ./configure $opt || { tail -n 30 $O/configure.log; stop "configure failed"; }
  if [ -z "$R_CODE" ]; then touch /tmp/with-gcov; fi
  # The makefiles of that time are not all made for several jobs. What such a make could not do is then done by one.
  timed make 2400 $O/make.log make $jobs || { [ -n "$jobs" ] && timed make-again 1200 $O/make.log make; } || stop_build "make failed"

  # R must have calculated, not only ended with code 0.
  forget
  printf 'cat("R did", 6 * 7, "\\n")\nv <- version\ncat("This is R", v$major, v$minor, "\\n")\n' > /tmp/start.R
  limit 120 bash -c "$B/bin/R $quiet < /tmp/start.R" > $O/start.log 2>&1
  if ! grep -q '^R did 42' $O/start.log; then stop_build "it was not built, or does nothing"; fi
  # Old makefiles go on after a package that did not compile.
  if [ -z "$jobs" ] && LC_ALL=C grep -a -q '[*][*][*] \[.*[.]s\{0,1\}o\]' $O/make.log; then stop_build "a part of it was not compiled"; fi
  fact system version "$(sed -n 's/^This is R \([^ ]*\) \([^ ]*\).*/\1.\2/p' $O/start.log)"
  count start
  if [ -n "$R_CODE" ]; then functions_there; tests_know_counters; fi
  # Each R that a check starts is ended after a time, 15 minutes or 2, so that one that hangs costs no more than itself.
  if before 2.0.0; then alarm=120; else alarm=900; fi
  for f in bin/exec/R bin/R.bin bin/R.binary; do
    if [ -f $f ]; then
      # Not beside it: each file in bin/exec is an architecture to R 2.x.
      mv $f /w/R.real
      printf '#!/bin/sh\nexec perl -e '"'"'alarm shift; exec {$ARGV[0]} @ARGV'"'"' %s /w/R.real "$@"\n' $alarm > $f
      chmod +x $f; touch -r /w/R.real $f; break
    fi
  done
  forget
}

examples() {
  local log=$O/examples.log s p r last reason
  if grep -qs '^test-Examples:' $B/tests/Makefile $B/tests/Makefile.common; then
    cd $B/tests && timed examples 2400 $log make -k test-Examples
    grep -a -vE '^(make|  *collecting|  *Extracting)' $log | tail -n 30
  elif [ "$V" = 0.62 ]; then
    cd $B/tests/Examples && timed examples 2400 $log make -k test-Examples
    tail -n 12 $log
  else
    # Up to R 0.61 the goal is the main Makefile's.
    mkdir -p $B/etc/Examples-test
    cd $B && timed examples 1200 $log make -k test-Examples
    tail -n 12 $log
  fi
  # Up to R 0.62 there is one file, All-Ex.R, and it has the help pages of base alone. R 0.49 says that it halts at an
  # error, goes on, and ends with code 0.
  for s in $(find $B/tests/Examples $B/etc/Examples-test -name '*-Ex.R' 2> /dev/null | sort); do
    p=${s##*/}; p=${p%-Ex.R}; if [ "$p" = All ]; then p=base; fi
    # Old releases leave the output of a run that failed under its usual name, and only make's log tells.
    r=${s%.R}.Rout; if [ ! -e $r ] && [ -e ${s%.R}.out ]; then r=${s%.R}.out; fi
    # R 0.61 can end in the middle with code 0. It writes out all that it reads after the prompt, and the line that begins
    # the last help page is then missing, or has a + for a prompt, as part of a text that began long before.
    last=$(grep -E "$page" "$s" | tail -n 1)
    if [ -e $r ] && LC_ALL=C grep -a -q -F -e "> $last" $r &&
      ! LC_ALL=C grep -a -q "\[[^]]*${r##*/}\] \(Error\|Alarm\|Segm\|Abort\)" $log &&
      ! { before 0.50 && grep -q 'Execution halted' $log; }; then
      fact examples "$p" ok; continue
    fi
    if [ -e $r.fail ]; then r=$r.fail; fi
    reason=$(why $r 2> /dev/null)
    fact examples "$p" "stopped: ${reason:-before its last help page}"
    cp $r "$O/failed/$p-Ex.Rout.fail" 2> /dev/null
    bypage "$p" "$s"
  done
  if ! grep -q '^examples' $O/facts.tsv; then stop "no examples were run"; fi
  count examples
  forget
}

tests() {
  local log=$O/tests.log devel goals g d f p r code
  export TEST_MC_CORES=4
  if ! cd $B/tests 2> /dev/null || ! ls ./*.R > /dev/null 2>&1; then fact tests all none; return; fi
  # What check-all runs, without the examples, the internet and the packages' checks. R before 1.7 has no such list:
  # then every goal test-..., without the checks of the help pages.
  devel=$(echo 'print-devel-tests: ; @echo $(all-devel-tests)' | make -s -f Makefile -f - print-devel-tests 2> /dev/null)
  if [ -n "$devel" ]; then
    goals='test-Specific test-Reg'; for g in $devel; do [ $g = Packages ] || goals="$goals test-$g"; done
  else
    goals=$(cat Makefile Makefile.common 2> /dev/null | sed -n 's/^\(test-[A-Za-z0-9_-]*\):.*/\1/p' | sort -u |
      grep -v -i -E '^test-(Examples|Internet|all|Packages|Recommended|Base|Specific-|Gct|Vgct|codoc|undoc|FF|Doc|S3)' | tr '\n' ' ')
  fi
  # R 0.62 to 0.64 has one list of files and no goal for it.
  if [ -z "${goals// /}" ]; then goals=$(echo 'print-out: ; @echo $(TESTout)' | make -s -f Makefile -f - print-out 2> /dev/null); fi
  if [ -z "${goals// /}" ]; then stop "it has a folder tests, and no goal to run them by"; fi
  fact tests all "$goals"
  # Of a test that make makes itself it keeps the text, for whole().
  echo '.PRECIOUS: %.R' > /tmp/keep.mk; export MAKEFILES=/tmp/keep.mk
  for g in $goals; do
    timed "$g" 2400 $log make -k $g && continue
    # It has two halves, and a failure in the first one keeps make from the second.
    if [ $g = test-Specific ] && grep -qs '^test-Specific-sloppy:' Makefile Makefile.common; then
      timed "$g-sloppy" 1200 $log make -k $g-sloppy
    fi
  done
  # Old releases leave the output of a test that failed under its usual name. A newer make names its makefile first.
  for f in $( (LC_ALL=C grep -a -o '\*\*\* \[\([^] ]*: \)\{0,1\}[A-Za-z0-9_.-]*[.]Rout\]' $log | sed 's/.*[[ ]//; s/\]//'
               ls | sed -n 's/[.]Rout[.]fail$/.Rout/p') | sort -u); do
    r=$f; if [ -e $f.fail ]; then r=$f.fail; fi
    fact failed "tests/${f%.Rout}" "$(why $r 2> /dev/null)"
    cp $r "$O/failed/$f.fail" 2> /dev/null
  done
  unset MAKEFILES
  for f in *.Rout; do
    p=${f%.Rout}
    if [ -e "$f" ] && [ -e "$p.R" ] && ! grep -q "^failed	tests/$p	" $O/facts.tsv; then whole "tests/$p" "$p.R" "$f"; fi
  done
  # The tests in the packages' own folders, as R CMD check runs them.
  for d in $B/src/library/*/tests; do
    [ -d "$d" ] || continue
    p=${d%/tests}; p=${p##*/}; rm -rf "/w/own/$p"; mkdir -p /w/own; cp -r "$d" "/w/own/$p"; cd "/w/own/$p" || exit 1
    for f in *.R; do
      [ -e "$f" ] || continue
      timed "$p/$f" 900 $log bash -c "$B/bin/R $quiet < '$f' > '${f%.R}.Rout' 2>&1"; code=$?
      if [ $code -ne 0 ]; then
        fact own-failed "$p" "$f: $(why "${f%.R}.Rout")"
        cp "${f%.R}.Rout" "$O/failed/$p-${f%.R}.Rout.fail"
      else whole "$p/$f" "$f" "${f%.R}.Rout"; fi
    done
  done
  count tests
}

# R's checks of its recommended packages, without their examples, on top of the tests' counts.
recommended() {
  local log=$O/recommended.log f p no
  if before 2.0.0; then echo "not for R before 2.0.0"; return; fi
  export TEST_MC_CORES=4 _R_CHECK_FORCE_SUGGESTS_=FALSE R_LIBS=$B/library R_RD4PDF=times,hyper
  no='--install=skip --no-examples'
  if $B/bin/R CMD check --help | grep -q -e --no-manual; then no="$no --no-manual"; else no="$no --no-latex"; fi
  mkdir -p /w/recommended && cd /w/recommended || exit 1
  for f in $B/src/library/Recommended/*.tgz; do
    p=${f##*/}; p=${p%.tgz}
    rm -rf "$p"; gzip -dc "$f" | tar -xf -
    timed "check-$p" 900 $log $B/bin/R CMD check $no --library=$B/library "$p"
  done
  for f in $(find /w/recommended -name '*.Rout.fail'); do
    f=${f#/w/recommended/}; fact recommended-failed "${f%%.Rcheck*}" "$(why "/w/recommended/$f")"
  done
  count recommended
}

# With R_CODE=1, the checks of R's own packages, without their examples, on top of the rest, as base-r.yml runs them for R
# 3.0.0 and later. They run much of tools.
packages() {
  local log=$O/packages.log p no='--install=skip --no-examples'
  if before 2.0.0; then echo "not for R before 2.0.0"; return; fi
  export TEST_MC_CORES=4 R_RD4PDF=times,hyper
  if $B/bin/R CMD check --help | grep -q -e --no-manual; then no="$no --no-manual"; else no="$no --no-latex"; fi
  mkdir -p /w/packages && cd /w/packages || exit 1
  while read -r p; do timed "check-$p" 1200 $log $B/bin/R CMD check $no "$B/src/library/$p"; done < /w/packages.txt
  count packages
}

case $1 in build|examples|tests|recommended|packages) "$1" ;; *) stop "no step $1" ;; esac
