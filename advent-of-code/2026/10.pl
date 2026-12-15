use strict;
use warnings;

use v5.44;
use experimental qw(signatures);
use Data::Printer;

my @regions = map { chomp; chomp; [map { [split //] } split /\n/] }do { local $/ = "\n\n"; <ARGV>; }; close *ARGV;

my $product = 1;
for my $region (@regions) {
  my %graph;
  my @start;
  my $height = $region->@*;
  my $width = $region->[0]->@*;
  my $hm = $height - 1;
  my $wm = $width - 1;
  for my $r (1 .. $hm-1) {
    for my $c (1 .. $wm-1) {
      next if $region->[$r][$c] eq '#';
      my $node = $graph{join($;, $r,$c)} = { row => $r, col => $c, cell => $region->[$r][$c], traversable => 1, start => 0, terminal => 0, neighbors => []};
      if ($region->[$r][$c] eq '@') {
        push(@start, $node);
        $node->{start} = 1;
        $node->{distance} = 0;
      } elsif ($region->[$r][$c] eq 'S') {
        $node->{terminal} = 1;
      }
      for my $pos ([$r-1, $c], [$r, $c-1]) {
        my ($nr, $nc) = $pos->@*;
        my $neighbor = $graph{join($;,$nr,$nc)} or next;
        push($neighbor->{neighbors}->@*, $node);
        push($node->{neighbors}->@*, $neighbor);
      }
    }
  }
  my $total_steps = 0;
  for my $start (@start) {
    my @visit = ($start);
  visit:
    for (my $i = 0; $i < @visit; ++$i) {
      my $node = $visit[$i];
      for my $neighbor ($node->{neighbors}->@*) {
        next if exists $neighbor->{distance};
        $neighbor->{distance} = $node->{distance} + 1;
        if ($neighbor->{terminal}) {
          $total_steps += $neighbor->{distance};
          last visit;
        }
        push(@visit, $neighbor);
      }
    }
  }
  $product *= $total_steps;
}
say $product;
