use strict;
use warnings;

use v5.28;
use experimental qw(signatures);

use List::Util qw(min max);

my @map = map {chomp; [map { $_ eq '#' ? 1 : 0 } split //] } <ARGV>;
close *ARGV;

my $count = 0;
for my $r (0 .. $#map) {
  my $row = $map[$r];
  my $h = @{$row};
  my $mh = $#map - $r;
  for my $c (0 .. $h-1) {
    next unless $row->[$c];
    my $mw = $h - $c - 1;
    my $md = min($mh, $mw);
    for my $distance (1 .. $md) {
      next unless $map[$r][$c + $distance];
      next unless $map[$r+$distance][$c];
      next unless $map[$r+$distance][$c + $distance];
      ++$count;
    }
  }
}

say $count;

my $count2 = 0;
for my $r (0 .. $#map) {
  my $row = $map[$r];
  my $w = @{$row};
  my $mh = $#map - $r;
  for my $c (0 .. $w-1) {
    next unless $row->[$c];
    my $mw = $w - $c - 1;
    for my $distance (1 .. $mh) {
      for my $part (0 .. $distance - 1) {
        last if $part > $c;
        my $main = $distance - $part;
        next if $c + $main >= $w;
        next unless $map[$r+$part][$c + $main];
        next unless $map[$r+$main][$c-$part];
        next unless $map[$r+$distance][$c - $part + $main];
        ++$count2;
      }
    }
  }
}

say $count2;
