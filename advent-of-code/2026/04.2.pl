use strict;
use warnings;

use v5.28;
use experimental qw(signatures);

use List::Util qw(sum0);

chomp(my @patterns = <ARGV>);close *ARGV;

sub solve($pattern) {
  my @letters = split(//, $pattern);
 ll:
  for my $length (1 .. (scalar @letters)) {
    for my $i (0 .. $length - 1) {
      my $c = $letters[$i];
      for (my $j = $i + $length; $j < @letters; $j += $length) {
        if ($c eq '?') {
          $c = $letters[$j];
        } elsif ($letters[$j] ne '?' && $letters[$j] ne $c) {
          next ll;
        }
      }
    }
    # say "$pattern: $length";
    return $length;
  }
  die 'Assertion failed.'
}

my $total = sum0 map { solve($_) } @patterns;
say $total;

my $mega = solve(join('', @patterns));
say $mega;
