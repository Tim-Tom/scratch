use strict;
use warnings;

use v5.28;
use experimental qw(signatures);

use Data::Printer;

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

sub rref {
  my ($in, $tol) = @_;
  $tol //= 1e-9;
  my $rows = @$in;
  return ($in, []) unless $rows;
  my $cols = @{$in->[0]};
  my $lead = 0;
  my @pivots;
  for (my $row = 0; $row < $rows && $lead < $cols; ) {
    my $piv = $row;
    my $best = abs($in->[$row][$lead]);
    for my $r ($row + 1 .. $rows - 1) {
      my $v = abs($in->[$r][$lead]);
      if ($v > $best) { $best = $v; $piv = $r }
    }
    if ($best <= $tol) { $lead++; next }
    @$in[$row, $piv] = @$in[$piv, $row] if $piv != $row;
    my $div = $in->[$row][$lead];
    $in->[$row][$_] /= $div for $lead .. $cols - 1;
    for my $r (0 .. $rows - 1) {
      next if $r == $row;
      my $f = $in->[$r][$lead];
      next if abs($f) <= $tol;
      $in->[$r][$_] -= $f * $in->[$row][$_] for $lead .. $cols - 1;
    }
    push @pivots, $lead++;
    $row++;
  }
  for my $r (@$in) {
    $_ = 0 for grep { abs($_) <= $tol } @$r;
  }
  return @pivots;
}

my @xp = rref(\@X);
my %xpr = map { $xp[$_] => $_ } keys @xp;
my @yp = rref(\@Y);
my %ypr = map { $yp[$_] => $_ } keys @yp;

for my $var (qw(SHOVEL X)) {
  my $i = $vars{$var};
  my $xpr = $xpr{$i};
  my $ypr = $ypr{$i};
  if (!defined $xpr) { say "$var is free"; next }
  if (!defined $xpr) { say "$var is free"; next }
  my $x = $X[$xpr][-1];
  my $y = $Y[$ypr][-1];
  say "$var = $x,$y";
}
