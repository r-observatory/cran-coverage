# Cuts a package's examples, a file <package>-Ex.R that R's own makefiles made, into its help pages:
#   perl scripts/earliest_r_pages.pl <package-Ex.R> <folder>
# Each page becomes a file p0001.R and so on, with the file's common beginning before it and a last line that writes the
# file page.end, so that a page that stops, or an R that ends early without a word, can be told. Pages without code are
# left out. R 1.6 or so and later name the beginning and the end like pages, as <HEADER> and <FOOTER>.
use strict;
use warnings;

my ($file, $folder) = @ARGV;
open my $in, '<:raw', $file or die "$file: $!\n";
my @lines = grep { !/^(dev\.off\(\);\s*)?quit\('no'\)\s*$/ } <$in>;
my $title = (grep { /^### \* (?!<(HEADER|FOOTER)>)/ } @lines) ? qr/^### \* (?!<HEADER>)/ : qr/^##+--- >>>/;

my @parts = ('');
for (@lines) {
  last if /^### \* <FOOTER>/;
  push @parts, '' if /$title/;
  $parts[-1] .= $_;
}
my $beginning = shift @parts;
my $n = 0;
for my $page (grep { /^[^#\n]*[^#\s]/m } @parts) {
  open my $out, '>:raw', sprintf('%s/p%04d.R', $folder, ++$n) or die "$folder: $!\n";
  print $out $beginning, $page, qq{cat("ended\\n", file = "page.end")\n};
  close $out or die "$folder: $!\n";
}
