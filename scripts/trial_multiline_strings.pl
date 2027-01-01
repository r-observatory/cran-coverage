# Not for main. C of 1998 has strings that go on over the end of a line, which gcc takes up to 3.2. Puts \n\ at the end
# of such a line, so that the string and the number of lines stay. Prints the files it changed.
use strict; use warnings;
for my $path (@ARGV) {
  open my $in, '<', $path or die; local $/; my $c = <$in>; close $in;
  my ($out, $changed) = ('', 0);
  while ($c =~ /\G(\/\*.*?\*\/|'(?:\\.|[^'\\\n])*'|"(?:\\.|[^"\\])*"|^[ \t]*#[ \t]*(?:error|warning)[^\n]*|.)/gsm) {
    my $piece = $1;
    if ($piece =~ /^"/ && $piece =~ /(?<!\\)\n/) { $piece =~ s/(?<!\\)\n/\\n\\\n/g; $changed++ }
    $out .= $piece;
  }
  next unless $changed;
  open my $w, '>', $path or die; print $w $out; close $w;
  print "$path: $changed\n";
}
