use strict;
use warnings;

use v5.28;
use experimental qw(signatures);

use List::Util qw(all uniq);

my %vars;
my %rels;

my %between;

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
    push($rels{$l}->@*, [[], $label, sub { my ($x, $y) = $vars{$l}->@*; return [$x+$dx, $y+$dy] }]);
    push($rels{$label}->@*, [[], $l, sub { my ($x, $y) = $vars{$label}->@*; return [$x-$dx, $y-$dy] }]);
  } elsif (length $5) {
    my ($l1, $l2) = ($5, $6);
    push($between{join('-', sort { $a cmp $b } $l1, $l2)}->@*, $label);
    push($between{join('-', sort { $a cmp $b } $label, $l1)}->@*, $l2);
    push($between{join('-', sort { $a cmp $b } $label, $l2)}->@*, $l1);
    my $l12 = sub {
        my ($x1, $y1) = $vars{$l1}->@*;
        my ($x2, $y2) = $vars{$l2}->@*;
        return [($x1+$x2)/2, ($y1+$y2)/2];
    };
    my $ll1 = sub {
        my ($x, $y) = $vars{$label}->@*;
        my ($x1, $y1) = $vars{$l1}->@*;
        return [2*$x-$x1, 2*$y-$y1];
    };
    my $ll2 = sub {
        my ($x, $y) = $vars{$label}->@*;
        my ($x2, $y2) = $vars{$l2}->@*;
        return [2*$x-$x2, 2*$y-$y2];
    };
    push($rels{$l1}->@*,    [[$l2], $label, $l12]);
    push($rels{$l2}->@*,    [[$l1], $label, $l12]);
    push($rels{$l1}->@*,    [[$label], $l2, $ll1]);
    push($rels{$l2}->@*,    [[$label], $l1, $ll2]);
    push($rels{$label}->@*, [[$l1],    $l2, $ll1]);
    push($rels{$label}->@*, [[$l2],    $l1, $ll2]);
  } else {
    die "???";
  }
}
close *ARGV;

use Data::Printer;
p($rels{'HCQS'});

p(%between);

for my $between (sort { $a cmp $b } keys %between) {
  my @equal = uniq sort { $a cmp $b } $between{$between}->@*;
  next unless @equal > 1;
  say join(' ', @equal);
  for my $i (0 .. $#equal-1) {
    my $l1 = $equal[$i];
    for my $j ($i+1 .. $#equal) {
      my $l2 = $equal[$j];
      push($rels{$l1}->@*, [[], $l2, sub { return [$vars{$l1}->@*] }]);
      push($rels{$l2}->@*, [[], $l1, sub { return [$vars{$l2}->@*] }]);
    }
  }
}

p($rels{'HCQS'});

my @solved = sort { $a cmp $b } keys %vars;

while(my $solved = shift @solved) {
  for my $rel ($rels{$solved}->@*) {
    my ($deps, $gives, $solve) = $rel->@*;
    next if exists $vars{$gives};
    next unless all { exists $vars{$_} } $deps->@*;
    $vars{$gives} = $solve->();
    say "$solved results in $gives = $vars{$gives}->@*";
    push(@solved, $gives);
  }
}

say "graph A {";
for my $label (sort {$a cmp $b } keys %rels) {
  if (exists $vars{$label}) {
    say "    node [shape=box]; $label;";
  } else {
    say "    node [shape=ellipse]; $label;";
  }
  for my $rel ($rels{$label}->@*) {
    my ($deps, $gives, $solve) = $rel->@*;
    for my $dep ($deps->@*) {
      if ($label le $dep) {
        say "    $label -- $dep;";
      } else {
        say "    $dep -- $label;";
      }
    }
    if ($label le $gives) {
      say "    $label -- $gives;";
    } else {
      say "    $gives -- $label;";
    }
  }
}
say "}";

my ($x, $y) = $vars{SHOVEL}->@*;
say "$x,$y";

my ($x2, $y2) = $vars{X}->@*;
say "$x2, $y2";

