use strict;
use warnings;

use v5.44;
use experimental qw(signatures);

use POSIX qw(floor);

use Data::Printer;

my ($password, $start, $length) = map { /:\s+(.*)/ } <ARGV>;
close *ARGV;

$start += 100_000_000_000_000;

my $target = $start + $length;

my $word = '';
my $round = 1;
for my $i ($start-1 .. $target-2) {
  my @lineage = ($i);
  for (my $j = 0; $j < @lineage; ++$j) {
    my $start = $lineage[$j];
    my $target_length = $start + 1 - length $password;
    if ($target_length > 0) {
      my $target_round = floor((1 + sqrt(8*$target_length-1))/2);
      my $floor = (length $password) + $target_round*($target_round-1) / 2;
      my $cap = $floor + $target_round;
      my $idx = $cap - $start - 2;
      my $real = $target_round + $idx;
      push(@lineage, $real);
    }
  }
  say "$i: " . substr($password, $lineage[-1], 1) . ": " . join(' ', @lineage);
  $word .= substr($password, $lineage[-1], 1);
}
say $word;
