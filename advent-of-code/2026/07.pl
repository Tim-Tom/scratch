use strict;
use warnings;

use v5.28;
use experimental qw(signatures);

my %vars;

sub resolve($var) {
  if ('CODE' eq ref $vars{$var}) {
    $vars{$var} = $vars{$var}->();
  }
  return $vars{$var};
}

while(<ARGV>) {
  die unless /^(\w+) is (?:at (\d+,\d+)|([+-]\d+,[+-]\d+) from (\w+)|between (\w+) and (\w+))$/;
  my $label = $1;
  if (length $2) {
    my $coord = $2;
    my ($x, $y) = split(/,/, $coord);
    $vars{$label} = [$x, $y];
  } elsif (length $3) {
    my ($offset, $l) = ($3, $4);
    my ($dx, $dy) = grep { length } split(/[+,]+/, $offset);
    $vars{$label} = sub {
      my ($x, $y) = resolve($l)->@*;
      return [$x+$dx, $y+$dy];
    };
  } elsif (length $5) {
    my ($l1, $l2) = ($5, $6);
    $vars{$label} = sub {
      my ($x1, $y1) = resolve($l1)->@*;
      my ($x2, $y2) = resolve($l2)->@*;
      return [($x1+$x2)/2, ($y1+$y2)/2];
    };
  } else {
    die "???";
  }
}
close *ARGV;

my ($x, $y) = resolve('SHOVEL')->@*;
say "$x,$y";
