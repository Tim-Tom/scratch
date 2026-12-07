use strict;
use warnings;

use v5.28;
use experimental qw(signatures);

use List::Util qw(sum0);

my %buttons;

sub buttonify {
  if (/^\d+$/) {
    my $digit = $_;
    return sub($val) { $val == 0 ? $digit : $val . $digit }
  } elsif (/^\*/) {
    my $term = 0+substr($_, 1);
    return sub($val) { $val * $term }
  } elsif (/^\//) {
    my $divisor = 0+substr($_, 1);
    return sub($val) { int ($val / $divisor) }
  } elsif (/^(\d+)->(\d+)$/) {
    my ($from, $to) = ($1, $2);
    return sub($val) { $val =~ s/$from/$to/gr }
  } elsif ($_ eq 'oct') {
    return sub($val) { sprintf '%o', $val };
  } elsif ($_ eq 'bksp') {
    return sub($val) { substr($val, 0, -1) || 0 }
  } else {
    die "Unknown button: $_";
  }
}

my @buttons = map buttonify, grep { length } map { split /[\s\[\]]+/ } <ARGV>;
close *ARGV;

my %visited = (0 => 0);

my @last = (0);

for my $round (1 .. 1e6) {
  my @visited = splice(@last, 0, scalar @last);
  for my $visited (@visited) {
    for my $button (@buttons) {
      my $result = $button->($visited);
      if (length $result <= 4 && !exists $visited{$result}) {
        $visited{$result} = $round;
        push(@last, $result);
      }
    }
  }
  if ($round == 3) {
    say 'max 3: ' . sum0 keys %visited;
  }
  last if @last == 0;
}

say 'final: ' . sum0 keys %visited;
