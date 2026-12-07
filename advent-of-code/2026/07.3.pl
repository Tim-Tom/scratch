use strict;
use warnings;

use v5.44;
use experimental qw(signatures);

use Data::Printer;

use POSIX qw(lround);
use PDL;
use PDL::LinearAlgebra;

my %vars;

my (@eqX, @eqY);

while(<ARGV>) {
  die unless /^(\w+) is (?:at (\d+,\d+)|([+-]\d+,[+-]\d+) from (\w+)|between (\w+) and (\w+))$/;
  my $label = $1;
  $vars{$label} //= (scalar keys %vars)-1;
  if (length $2) {
    my $coord = $2;
    my ($x, $y) = split(/,/, $coord);
    push(@eqX, [1, $label, $x]);
    push(@eqY, [1, $label, $y]);
  } elsif (length $3) {
    my ($offset, $l) = ($3, $4);
    my ($dx, $dy) = grep { length } split(/[+,]+/, $offset);
    $vars{$l} //= (scalar keys %vars)-1; # L = l + dx # L - l = dx
    push(@eqX, [1, $label, -1, $l, $dx]);
    push(@eqY, [1, $label, -1, $l, $dy]);
  } elsif (length $5) {
    my ($l1, $l2) = ($5, $6);
    $vars{$l1} //= (scalar keys %vars)-1;
    $vars{$l2} //= (scalar keys %vars)-1;
    push(@eqX, [2, $label, -1, $l1, -1, $l2, 0]); # 2L - l1 - l2 = 0
    push(@eqY, [2, $label, -1, $l1, -1, $l2, 0]); # 2L - l1 - l2 = 0
  } else {
    die "???";
  }
}
close *ARGV;

die unless @eqX == @eqY;

my @X = map { [(0, ) x (1+scalar keys %vars)] } keys @eqX;
my @Y = map { [(0, ) x (1+scalar keys %vars)] } keys @eqY;

for my $i (keys @eqX) {
  my @x = $eqX[$i]->@*;
  my @y = $eqY[$i]->@*;
  die unless @x == @y;
  die unless @x % 2 == 1;
  for (my $j = 0; $j < $#x; $j += 2) {
    my ($xc, $xl) = @x[$j,$j+1];
    my ($yc, $yl) = @y[$j,$j+1];
    $X[$i][$vars{$xl}] = $xc;
    $Y[$i][$vars{$yl}] = $yc;
  }
  $X[$i][-1] = $x[-1];
  $Y[$i][-1] = $y[-1];
}

sub solve ($rows) {
  my $M = pdl($rows);
  my $A = $M->slice('0:-2')->sever;
  my $b = $M->slice('-1')->sever;
  return mllsy($A, $b)->flat;
}

my $x = solve(\@X);
my $y = solve(\@Y);

for my $var (qw(SHOVEL X)) {
  my $i = $vars{$var} // die "no variable $var";
  say "$var = ", lround($x->at($i)), ",", lround($y->at($i));
}
