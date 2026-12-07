use strict;
use warnings;

use v5.28;
use experimental qw(signatures);

use Data::Printer;

my %graph;

while(<ARGV>) {
  chomp;
  my ($from, @to) = split /[-,]/;
  for my $to (@to) {
    push($graph{$from}->@*, $to);
    push($graph{$to}->@*, $from);
  }
}
close *ARGV;

# my $start;
# my $start = 4;
# my $start = 597;
my $start = 1224;
# my $start = 772;
{
  my %counts;
  for my $label (sort { $a <=> $b } keys %graph) {
    my $node = $graph{$label};
    splice($node->@*, 0, scalar $node->@*, sort { $a <=> $b } $node->@*);
    if (!defined $start && scalar $node->@* == 2) {
      $start = $label;
    }
    ++$counts{scalar $node->@*}
  }
  die "Key mismatch" unless "2 3 4" eq join(' ', sort { $a <=> $b } keys %counts);
  die "Corner mismatch" unless $counts{2} == 4;
}

my %placed = ($start => [0, 0]);
my @placed;
my @grid;
$grid[0][0] = $start;
{
  my ($right, $down) = reverse $graph{$start}->@*;
  $grid[0][1] = $right;
  $grid[1][0] = $down;
  $placed{$right} = [0, 1];
  $placed{$down}  = [1, 0];
  say "Placing $right at 0 1";
  say "Placing $down at 1 0";
  push(@placed, [0, 1], [1, 0]);
}
my $h = 41;
my $w = 41;
#my $h = 3;
#my $w = 3;
while(my $loc = shift @placed) {
  my ($r, $c) = $loc->@*;
  my $label = $grid[$r][$c];
  die if ref $label;
  my @graph_n = grep { !$placed{$_} } $graph{$label}->@*;
  next unless @graph_n;
  say "Checking $r,$c=$label";
  my @grid_n = grep { $_->[0] >= 0 && $_->[0] < $h && $_->[1] >= 0 && $_->[1] < $w } ([$r-1, $c], [$r+1, $c], [$r, $c-1], [$r, $c+1]);
  my @free_n = grep { !defined $grid[$_->[0]][$_->[1]] || ref $grid[$_->[0]][$_->[1]] } @grid_n;
  die np(@grid_n) . np(@graph_n) if @free_n != @graph_n;
  my %avail = map { $_ => 1 } @graph_n;
  for my $loc_n (@free_n) {
    my ($rl, $cl) = $loc_n->@*;
    if (!defined $grid[$rl][$cl]) {
      $grid[$rl][$cl] = [@graph_n];
    } else {
      $grid[$rl][$cl] = [grep { $avail{$_} } $grid[$rl][$cl]->@*];
    }
    die if $grid[$rl][$cl]->@* == 0;
    if ($grid[$rl][$cl]->@* == 1) {
      my $val = $grid[$rl][$cl][0];
      $grid[$rl][$cl] = $val;
      $placed{$val} = [$rl, $cl];
      say "Placing $val at $rl $cl";
      push(@placed, grep { $_->[0] >= 0 && $_->[0] < $h && $_->[1] >= 0 && $_->[1] <= $w && defined $grid[$_->[0]][$_->[1]] && !ref $grid[$_->[0]][$_->[1]] } ([$rl, $cl], [$rl-1, $cl], [$rl+1, $cl], [$rl, $cl-1], [$rl, $cl+1]));
      delete $avail{$val};
      @graph_n = grep { $_ != $val } @graph_n;
    }
  }
}

for my $r (0 .. $h-1) {
  say join(' - ', $grid[$r]->@*);
}
say '---';
say $grid[$h/2][$w/2];
say '---';
say join(',', $placed{1}->@*);
say join(',', $placed{2}->@*);
say join(',', $placed{3}->@*);

my ($r1,$c1) = $placed{1}->@*;
my ($r2,$c2) = $placed{2}->@*;
my ($r3,$c3) = $placed{3}->@*;

my ($R1, $C1) = (47,30);
my ($R2, $C2) = (29,59);
my ($R3, $C3) = (56,35);

my ($r12, $c12) = ($r1-$r2, $c1-$c2);
my ($R12, $C12) = ($R1-$R2, $C1-$C2);

say '---';
say "$r12, $c12";
say "$R12, $C12";

my ($r13, $c13) = ($r1-$r3, $c1-$c3);
my ($R13, $C13) = ($R1-$R3, $C1-$C3);

say '---';
say "$r13, $c13";
say "$R13, $C13";

my ($r23, $c23) = ($r2-$r3, $c2-$c3);
my ($R23, $C23) = ($R2-$R3, $C2-$C3);

say '---';
say "$r23, $c23";
say "$R23, $C23";

my ($R22, $C22) = ($r2-$r1+$R1, $c2-$c1+$C1);
say '---';
say "$r2, $c2";
say "$R2, $C2 = $R22, $C22";

my ($r2026,$c2026) = $placed{2026}->@*;
my ($R2026,$C2026) = ($r2026-$r1+$R1, $c2026-$c1+$C1);

say "---";
say "$r2026, $c2026";
say "$R2026, $C2026";
