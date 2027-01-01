# Changes the unpacked source of an early release of R where Debian 5 needs it, and prints each file it changed and why:
#   perl scripts/earliest_r_source.pl <release> <folder>
# Every file is looked at first. If one has the text to change more or less often than it should, or has it in a release
# where it shouldn't, this stops and changes none. No change adds or takes a line, so none moves what gcov counts.
# It runs in the container, which has Perl and no R. config.guess and config.sub are replaced by scripts/earliest_r.sh.
use strict;
use warnings;

# A release as one number: 0.50-a4 is 5000, 1.4.1 is 10401.
sub number { my ($a, $b, $c) = $_[0] =~ /^(\d+)\.(\d+)(?:\.(\d+))?/; 10000 * $a + 100 * $b + ($c || 0) }

# Each: the file, the first and the last release that needs it, the text, what takes its place, and why.
my @changes;
my $fpu = 'the floating point mode is set by glibc 2.1\'s macro, as the function of glibc 2.0 is gone';
for my $mode ('_FPU_IEEE', '_FPU_DEFAULT') {
  my @text = ("__setfpucw($mode);", "{ fpu_control_t cw = $mode; _FPU_SETCW(cw); }");
  push @changes, ['src/unix/system.c', '0.49', '0.64.2', @text, $fpu], ['src/unix/sys-unix.c', '0.65', '1.9.1', @text, $fpu];
}
my $paste = 'gcc 4 does not paste a name and a string together';
push @changes,
  ['src/include/Platform.h.in', '0.49', '0.64.2', '#x ## "_"', '#x "_"', $paste],
  ['src/include/Rconfig.h.in', '0.65', '0.90.1', '#x ## "_"', '#x "_"', $paste],
  ['src/include/config.h.in', '0.99', '1.1.1', '#x ## "_"', '#x "_"', $paste],
  # A fault of R 0.49 itself. It stops at the first character without a code in its own font files, so that no
  # PostScript device starts, and R's run of the examples begins with one. R 0.50 reads on, by this same change.
  ['src/unix/PostScript.c', '0.49', '0.49', 'if(nchar < 0) return 0;', 'if(nchar < 0) return 1;',
   'the PostScript device starts, as in R 0.50'],
  ['src/graphics/graphics.c', '0.61.3', '0.61.3', "<=0;\\t\\t(ns,nu)=(%d,%d);\n", "<=0;\\t\\t(ns,nu)=(%d,%d);\\n\\\n",
   'gcc 4 takes no string that goes on over the end of a line'],
  # Since Perl 5.10 \k begins a name in a pattern, and is no k. This file then doesn't load, and R 1.4.0 to 1.6.2 make
  # their lists of help pages, the CONTENTS files, with it. They were empty, and the examples that read one failed.
  ['share/perl/R/Rdtools.pm', '1.3', '1.9.1', '"\\\\keyword\\{datasets\\}"', '"keyword\\{datasets\\}"',
   'Perl 5.10 reads the pattern as older ones did'],
  ['src/include/Rconnections.h', '1.7.0', '1.7.1', '#ifdef _ZLIB_H', '#if defined(_ZLIB_H) || defined(ZLIB_H)',
   'it also knows zlib 1.2 by its header'];

my ($release, $root) = @ARGV;
my $n = number($release);
my (%text, %why, @wrong);
for my $change (@changes) {
  my ($file, $first, $last, $from, $to, $why) = @$change;
  my $times = $n >= number($first) && $n <= number($last) ? 1 : 0;
  if (!exists $text{$file}) {
    if (!-e "$root/$file") { push @wrong, "R $release\'s source has no $file" if $times; next }
    open my $in, '<:raw', "$root/$file" or die "$file: $!\n";
    local $/;
    $text{$file} = <$in>;
  }
  my $found = () = $text{$file} =~ /\Q$from\E/g;
  if ($found != $times) {
    push @wrong, "R $release\'s $file has '" . join(' ', split ' ', $from) . "' $found times, not $times";
  } elsif ($found) {
    $text{$file} =~ s/\Q$from\E/$to/;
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
