# Changes the unpacked source of an early release of R where Debian 5 needs it, and prints each file it changed and why:
#   perl scripts/earliest_r_source.pl <release> <folder>
# The releases that need a change are those of the 89 whose source has the text and is compiled with it. Every file is
# looked at first: if one doesn't have its text as often as it should, this stops and changes none. A change only lets old
# code build or run on a newer system, or gives R more memory. What is R's own fault stays, and is measured as it shipped.
# No change adds or takes a line, so none moves what gcov counts. It runs in the container, which has Perl and no R.
# config.guess and config.sub are replaced by scripts/earliest_r.sh.
use strict;
use warnings;

# A release as one number: 0.50-a4 is 5000, 1.4.1 is 10401.
sub number { my ($a, $b, $c) = $_[0] =~ /^(\d+)\.(\d+)(?:\.(\d+))?/; 10000 * $a + 100 * $b + ($c || 0) }

# Each: the file, the first and the last release that needs it, the text or a pattern, what takes its place, why, and how
# often it is there, once if nothing is said.
my $fpu = 'the floating point mode is set by the macro of glibc 2.1, as the function of glibc 2.0 is gone';
my $paste = 'gcc 4 does not paste a name and a string together';
my $int = 'it takes the int that R hands over as int, where a long is longer than that';
my $modreg = 'src/library/modreg/src';
# R before 1.2.0 has a fixed memory, and clears it when it is full. Its C code of that time doesn't protect all that it still
# needs, so an object is lost at a time that depends on all that ran before, and examples and tests end early by chance.
# With this much it hardly ever clears its memory. R 1.0.0 takes 20 million cells at most, and its tests ask for twice what
# it starts with. From 0.50 to 0.62.4 the makefiles give the run of the examples 4 or 6 MB, which would undo it there.
my $memory = 'R has 10 million cells and 500 MB, as its memory does not grow and it loses objects when it clears it';
my $keeps = 'the examples keep the 500 MB, in place of the 4 or 6 that this gives them';
my @changes = (
  (map { ['src/unix/system.c', '0.49', '0.63.2', "__setfpucw($_);", "{ fpu_control_t cw = $_; _FPU_SETCW(cw); }", $fpu] }
    '_FPU_IEEE', '_FPU_DEFAULT'),
  ['src/include/Platform.h.in', '0.49', '0.64.2', '#x ## "_"', '#x "_"', $paste],
  ['src/include/Platform.h.in', '0.64', '0.64.2', '"." ## SHLIBEXT', '"." SHLIBEXT', $paste],
  (map { ['src/include/Rconfig.h.in', '0.65', '0.90.1', @$_, $paste], ['src/include/config.h.in', '0.99', '1.1.1', @$_, $paste] }
    ['#x ## "_"', '#x "_"'], ['"." ## SHLIBEXT', '"." SHLIBEXT']),
  ['src/include/Defn.h', '1.2', '1.2', '#x ## "_"', '#x "_"', $paste],
  ['src/include/Defn.h', '1.2', '1.2', '"." ## SHLIB_EXT', '"." SHLIB_EXT', $paste],
  ['src/include/Defn.h', '0.49', '1.1.1', qr/#define[ \t]+R_NSIZE[ \t]+\K\d+/, '10000000', $memory],
  ['src/include/Defn.h', '0.49', '1.1.1', qr/#define[ \t]+R_VSIZE[ \t]+\K\d+/, '500000000', $memory],
  ['Makefile.in', '0.50-a1', '0.50-a1', '$$R -v 4 <', '$$R <', $keeps],
  ['etc/Makefile', '0.50-a4', '0.50-a4', '$(R) -v 4 <', '$(R) <', $keeps],
  ['etc/Makefile-test-Ex', '0.60', '0.61.3', '$(R) -v 4 -nosave', '$(R) -nosave', $keeps],
  ['tests/Examples/Makefile', '0.62', '0.62.4', '$(R) -v 6 <', '$(R) <', $keeps],
  ['src/main/gram.c', '0.50-a1', '0.50-a1', 'extern char *malloc(), *realloc();', 'extern void *malloc(), *realloc();',
   'the parser that yacc wrote declares malloc() as the system does'],
  ['src/main/bind.c', '0.63.2', '0.63.2', 'EnsureString', 'BindEnsureString',
   'its own EnsureString() has another name than the one that the headers declare', 5],
  ['src/graphics/graphics.c', '0.61.2', '0.61.3', "<=0;\\t\\t(ns,nu)=(%d,%d);\n", "<=0;\\t\\t(ns,nu)=(%d,%d);\\n\\\n",
   'gcc 4 takes no string that goes on over the end of a line'],
  # Since Perl 5.10 \k begins a name in a pattern, and is no k. This file then doesn't load, and R 1.4.0 to 1.6.2 make
  # their lists of help pages, the CONTENTS files, with it. They were empty, and the examples that read one failed.
  ['share/perl/R/Rdtools.pm', '1.4', '1.6.2', '"\\\\keyword\{datasets\}"', '"keyword\{datasets\}"',
   'Perl 5.10 reads the pattern as older ones did'],
  ['src/include/Rconnections.h', '1.7.0', '1.7.1', '#ifdef _ZLIB_H', '#if defined(_ZLIB_H) || defined(ZLIB_H)',
   'it also knows zlib 1.2 by its header'],
  # Two releases have Fortran that g77 took and gfortran does not.
  (map { ["$modreg/$$_[0].f", '0.63', '0.63', "\n&     ", "\n     &", 'a line goes on by & in the sixth column, not the first', $$_[1]] }
    ['qsbart', 7], ['sbart', 12], ['sgram', 11], ['sinerp', 3], ['sslvrg', 9], ['stxwx', 1]),
  ["$modreg/bvalue.f", '0.64', '0.64', "\n\f\n", "\n\n", 'a line with a page break alone is empty'],
  # These were written for computers with 32 bits, where an int, a long and a pointer are of one length. With 64 the
  # examples of loess() and nls() end R. Later releases have the same changes.
  (map { [$$_[0], $$_[1], $$_[2], qr/\blong\b/, 'int', $int, $$_[3]] }
    ["$modreg/loessc.c", '0.63', '0.63.1', 19], ["$modreg/loessc.c", '0.63.2', '0.63.3', 67],
    ["$modreg/ksmooth.c", '0.63', '0.63.3', 2], ['src/appl/loglin.c', '0.63.2', '0.63.3', 47],
    ['src/library/lqs/src/lqs.c', '0.63.3', '0.63.3', 26], ['src/appl/chisqsim.c', '0.65', '0.65', 19]),
  ['src/main/dotcode.c', '0.64', '0.90.1', 'typedef int (*DL_FUNC)();', 'typedef void * (*DL_FUNC)();',
   'what a function of .Call and .External hands back is a pointer, not cut to an int']);

my ($release, $root) = @ARGV;
my $n = number($release);
my (%text, %why, @wrong);
for my $change (@changes) {
  my ($file, $first, $last, $from, $to, $why, $times) = @$change;
  next if $n < number($first) || $n > number($last) || ($first eq $last && $release ne $first);
  if (!exists $text{$file}) {
    if (!-e "$root/$file") { push @wrong, "R $release\'s source has no $file"; next }
    open my $in, '<:raw', "$root/$file" or die "$file: $!\n";
    local $/;
    $text{$file} = <$in>;
  }
  my $pattern = ref $from ? $from : qr/\Q$from\E/;
  my $found = () = $text{$file} =~ /$pattern/g;
  if ($found != ($times || 1)) {
    push @wrong, "R $release\'s $file has '" . join(' ', split ' ', $from) . "' $found times, not " . ($times || 1);
  } else {
    $text{$file} =~ s/$pattern/$to/g;
    push @{$why{$file}}, $why;
  }
}
die join("\n", @wrong), "\n" if @wrong;
for my $file (sort keys %why) {
  open my $out, '>:raw', "$root/$file" or die "$file: $!\n";
  print $out $text{$file};
  close $out or die "$file: $!\n";
  my %said;
  print "$file\t$_\n" for grep { !$said{$_}++ } @{$why{$file}};
}
