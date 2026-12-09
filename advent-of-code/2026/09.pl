use strict;
use warnings;

use v5.44;
use experimental qw(signatures);
use Data::Printer;

use List::Util qw(pairmap);
use Carp qw(carp confess);

my $NORTH = 1;
my $SOUTH = 2;
my $EAST  = 4;
my $WEST  = 8;
my $HORZ  = $EAST | $WEST;
my $VERT  = $NORTH | $SOUTH;
my $FCORN = $SOUTH | $EAST;
my $SCORN = $SOUTH | $WEST;
my $LCORN = $NORTH | $EAST;
my $JCORN = $NORTH | $WEST;
my $ALL   = $NORTH | $SOUTH | $EAST | $WEST;

my %to_display = (
  0 => '#',
  $HORZ => '-',
  $VERT => '|',
  $FCORN => 'F',
  $SCORN => '7',
  $LCORN => 'L',
  $JCORN => 'J',
 );

my %cost = (
  $VERT => 2,
  $HORZ => 3,
  $FCORN => 5,
  $SCORN => 7,
  $LCORN => 11,
  $JCORN => 13,
);

my %to_bitmap = ('.' => $ALL, pairmap { $b => $a } %to_display);

sub popcount($bitmap) {
  return unpack('%b8', pack('C', $bitmap));
}

sub to_node($display) {
  my $available = $to_bitmap{$display};
  my $required    = $available == $ALL ? 0 : $available;
  return {
    available   => $available,
    required    => $required,
   };
}


sub to_display($node) {
  return $to_display{$node->{available}} // '.';
}

my @grid = map {chomp; [map { to_node($_) } '#', (split //), '#'] } <ARGV>; close *ARGV;

my $h = @grid+1;
my $hm = $h-1;
my $w = $grid[0]->@*-1;
my $wm = $w-1;
unshift(@grid, [map { to_node('#') } 0 .. $wm]);
push(@grid, [map { to_node('#') } 0 .. $wm]);

my @constrainable;

for my $r (1 .. $hm) {
  for my $c (1 .. $wm) {
    my $node = $grid[$r][$c];
    $node->{row} = $r;
    $node->{col} = $c;
    if ($node->{available} == $ALL) {
      $node->{available} &= ~$NORTH if $r == 1;
      $node->{available} &= ~$SOUTH if $r == $hm;
      $node->{available} &= ~$WEST if $c == 1;
      $node->{available} &= ~$EAST if $c == $wm;
      if (popcount($node->{available}) == 2) {
        push(@constrainable, $node);
        $node->{required} = $node->{available};
      }
    } else {
      die "$r, $c" if $r == 1 && $node->{available} & $NORTH;
      die if $r == $hm && $node->{available} & $SOUTH;
      die if $c == 1 && $node->{available} & $WEST;
      die if $c == $wm && $node->{available} & $EAST;
      push(@constrainable, $node);
    }
  }
}

sub req($node, $dir) {
  return 0 if $node->{required} & $dir;
  $node->{required} |= $dir;
  return 1;
}
sub unavail($node, $dir) {
  return 0 if !($node->{available} & $dir);
  $node->{available} &= ~$dir;
  return 1;
}

while(my $node = shift @constrainable) {
  my @affected;
  my ($north, $south, $east, $west) = map { $grid[$node->{row} + $_->[0]][$node->{col} + $_->[1]] } ([-1, 0], [1, 0], [0, 1], [0, -1]);
  if ($node->{required} == $HORZ) {
    push(@affected, $north)  if unavail($north, $SOUTH);
    push(@affected, $south) if unavail($south, $NORTH);
    push(@affected, $east)   if req($east, $WEST);
    push(@affected, $west)   if req($west, $EAST);
  } elsif ($node->{required} == $VERT) {
    push(@affected, $north) if req($north, $SOUTH);
    push(@affected, $south) if req($south, $NORTH);
    push(@affected, $east)  if unavail($east, $WEST);
    push(@affected, $west)  if unavail($west, $EAST);
  } elsif ($node->{required} == $FCORN) {
    push(@affected, $north) if unavail($north, $SOUTH);
    push(@affected, $south) if req($south, $NORTH);
    push(@affected, $east)  if req($east, $WEST);
    push(@affected, $west)  if unavail($west, $EAST);
  } elsif ($node->{required} == $SCORN) {
    push(@affected, $north) if unavail($north, $SOUTH);
    push(@affected, $south) if req($south, $NORTH);
    push(@affected, $east)  if unavail($east, $WEST);
    push(@affected, $west)  if req($west, $EAST);
  } elsif ($node->{required} == $LCORN) {
    push(@affected, $north) if req($north, $SOUTH);
    push(@affected, $south) if unavail($south, $NORTH);
    push(@affected, $east)  if req($east, $WEST);
    push(@affected, $west)  if unavail($west, $EAST);
  } elsif ($node->{required} == $JCORN) {
    push(@affected, $north) if req($north, $SOUTH);
    push(@affected, $south) if unavail($south, $NORTH);
    push(@affected, $east)  if unavail($east, $WEST);
    push(@affected, $west)  if req($west, $EAST);
  } elsif ($node->{required} == 0) {
    push(@affected, $north) if unavail($north, $SOUTH);
    push(@affected, $south) if unavail($south, $NORTH);
    push(@affected, $east)  if unavail($east, $WEST);
    push(@affected, $west)  if unavail($west, $EAST);
  }
  for my $node (@affected) {
    if (popcount($node->{available}) == 2) {
      $node->{required} = $node->{available};
      push(@constrainable, $node);
    } elsif (popcount($node->{required}) == 2) {
      $node->{available} = $node->{required};
      push(@constrainable, $node);
    }
  }
}

my $cost = 0;
for my $r (1 .. $hm) {
  say join('', map { to_display($_) } $grid[$r]->@[1 .. $wm]);
  for my $c (1 .. $wm) {
    $cost += ($cost{$grid[$r][$c]->{required}} // 0) * (1 + ($r-1) + ($c-1)*1000);
  }
}
say $cost;
