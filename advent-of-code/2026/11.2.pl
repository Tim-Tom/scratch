use strict;
use warnings;

use v5.44;
use experimental qw(signatures);

no warnings 'recursion';

use List::Util qw(uniq);

my @lines = <ARGV>; close *ARGV;

# part 1
{
  my $source = join(';', @lines);

  $source =~ s/acc/\$acc/g;

  my $acc = 2026;
  eval $source;
  say "Part 1: $acc";
}

my @operations = map { [/^acc = (acc|-?\d+) ([+-]) (acc|-?\d+)(?: if acc ([<>]) (-?\d+))?$/] } @lines;

my %ops = (
  # the acc number such that ### - acc = result
  '-' => sub($const, $acc, $result) { $const - $result },
  # the acc number such that acc + ### = result
  '+' => sub($acc, $const, $result) { $result - $const },
 );
my %cond = (
  '<' => sub ($acc, $limit) { $acc < $limit },
  '>' => sub ($acc, $limit) { $acc > $limit }
);

sub possible($result, $i) {
  say $result if $i == -1;
  return 1 if $i == -1;
  my ($left, $op, $right, $condition, $limit) = $operations[$i]->@*;
  if ($condition) {
    my $acc = $ops{$op}->($left, $right, $result);
    my $sum = 0;
    if (!$cond{$condition}->($result, $limit)) {
      $sum += possible($result, $i-1);
    }
    if ($cond{$condition}->($acc, $limit)) {
      $sum += possible($acc, $i-1);
    }
    if ($sum >= 1_000_000) {
      die "Too many";
    }
    return $sum;
  } else {
    return possible($ops{$op}->($left, $right, $result), $i-1);
  }
}

say possible(2026, $#operations);

