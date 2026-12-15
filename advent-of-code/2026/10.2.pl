use strict;
use warnings;

use v5.44;
use experimental qw(signatures);
use Data::Printer;

use List::Util qw(pairmap max all);
use Heap::Fibonacci;

my $NORTH = 0;
my $SOUTH = 1;
my $WEST  = 2;
my $EAST  = 3;

my @regions = map { chomp; chomp; [map { [split //] } split /\n/] }do { local $/ = "\n\n"; <ARGV>; }; close *ARGV;

package HeapElement {
  use Heap::Elem;
  our @ISA = qw(Heap::Elem);
  sub cmp {
    my ($self, $other) = @_;
    return $self->val->{cost} <=> $other->val->{cost};
  }
};

my $part1 = 1;
my $part2 = 1;
for my $region (@regions) {
  my %graph;
  my @start;
  my @terminal;
  my $height = $region->@*;
  my $width = $region->[0]->@*;
  my $hm = $height - 1;
  my $wm = $width - 1;
  for my $r (1 .. $hm-1) {
    for my $c (1 .. $wm-1) {
      next if $region->[$r][$c] eq '#';
      my $node = $graph{join($;, $r,$c)} = { row => $r, col => $c, cell => $region->[$r][$c], start => 0, terminal => 0, neighbors => [], dirs => [(undef, ) x 4]};
      if ($region->[$r][$c] eq '@') {
        $node->{start} = 1;
        push(@start, $node);
      } elsif ($region->[$r][$c] eq 'S') {
        $node->{terminal} = 1;
        $node->{distance} = 0;
        push(@terminal, $node);
      }
      for my $pos ([$r-1, $c, $NORTH], [$r, $c-1, $WEST]) {
        my ($nr, $nc, $type) = $pos->@*;
        my $neighbor = $graph{join($;,$nr,$nc)} or next;
        push($node->{neighbors}->@*, $neighbor);
        $node->{dirs}[$type] = $neighbor;
        push($neighbor->{neighbors}->@*, $node);
        $neighbor->{dirs}[$type | 1] = $node;
      }
    }
  }
  my $total_steps = 0;
  for my $terminal (@terminal) {
    my @visit = ($terminal);
  visit:
    for (my $i = 0; $i < @visit; ++$i) {
      my $node = $visit[$i];
      for my $neighbor ($node->{neighbors}->@*) {
        next if exists $neighbor->{distance};
        $neighbor->{distance} = $node->{distance} + 1;
        if ($neighbor->{start}) {
          $total_steps += $neighbor->{distance};
        }
        push(@visit, $neighbor);
      }
    }
  }
  $part1 *= $total_steps;
  my %seen;
  my $heap = Heap::Fibonacci->new;
  $heap->add(HeapElement->new({nodes => \@start, steps => 0, cost => 0}));
 step:
  while(defined(my $elem = $heap->extract_top())) {
    my $val = $elem->val;
    my @nodes = $val->{nodes}->@*;
    my $steps = $val->{steps} + 1;
    for my $dir (0 .. 3) {
      my @next = map { $_->{dirs}[$dir] // $_ } @nodes;
      if (all { $_->{terminal} } @next) {
        say $steps;
        $part2 *= $steps;
        last step;
      }
      my $key = join(',', map { $_->@{qw(row col)} } @next);
      next if exists $seen{$key} && $seen{$key} <= $val->{steps}+1;
      $seen{$key} = $val->{steps}+1;
      my $estimate = max map { $_->{distance} } @next;
      $heap->add(HeapElement->new(steps => $steps, cost => $steps + $estimate, nodes => \@next));
    }
  }
}
say "Part1: $part1";
say "Part2: $part2";
