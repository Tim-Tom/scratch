use strict;
use warnings;

use v5.44;
use experimental qw(signatures);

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


my @possibilities = (2026);

for my $i (reverse keys @operations) {
  my $operation = $operations[$i];
  my ($left, $op, $right, $condition, $limit) = $operation->@*;
  if ($condition) {
    my @next;
    for my $result (@possibilities) {
      my $acc = $ops{$op}->($left, $right, $result);
      if (!$cond{$condition}->($result, $limit)) {
        # If it would not have fired to do nothing, add it
        push(@next, $result);
      }
      if ($cond{$condition}->($acc, $limit)) {
        push(@next, $acc);
      }
    }
    @possibilities = uniq @next;
  } else {
    @possibilities = map { $ops{$op}->($left, $right, $_) } @possibilities;
  }
  say $i . ': ' . scalar @possibilities;
}

say join(' ', sort { $a <=> $b } @possibilities);
say scalar @possibilities;
