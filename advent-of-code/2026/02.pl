use strict;
use warnings;

use v5.28;
use experimental qw(signatures);

my @letters = qw(r o y g b v);
my %val = map { $letters[$_] => $_ } keys @letters;

my @paths = <ARGV>;
close *ARGV;

for my $path (@paths) {
  chomp $path;
  my @path = split //, $path;
  my $sum = 0;
  my $pos = 0;
  for my $letter (@path) {
    my $val = $val{$letter};
    my $distance = $pos < $val ? $val - $pos : $val + 6 - $pos;
    # say "$letter means a distance of $distance";
    $sum += $distance;
    $pos = $val;
  }
  say "$path: $sum";
}

my %memo;
sub best($depth, $start, %counts) {
  return 0 unless %counts;
  my $key = join($;, $start, map { $_ => $counts{$_} } grep { exists $counts{$_} } @letters);
  if (!exists $memo{$key}) {
    my $best = 0;
    for my $letter (@letters) {
      next unless exists $counts{$letter};
      my $val = $val{$letter};
      my $distance = $start < $val ? $val - $start : $val + 6 - $start;
      # say '' . (' 'x$depth) . "$letter: $distance $counts{$letter}";
      my $total = $distance + (6*($counts{$letter}-1)) + best($depth + 1, $val, %counts{grep { $_ ne $letter } keys %counts});
      # say '' . (' 'x$depth) . "$letter: $total";
      $best = $total if $total > $best;
    }
    $memo{$key} = $best;
  }
  return $memo{$key};
}

for my $path (@paths) {
  my %counts;
  $counts{$_}++ for split //, $path;
  say "$path: " . best(0, 0, %counts);
}
