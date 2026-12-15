use strict;
use warnings;

use v5.44;

my @nums = (-100 .. 100);

my $RANGE = 600;
my $MAX = $RANGE*2;

=pod

plus_less: + <

gap if negative, double if positive. range is offset sized @ pivot, no-op if 0

sum = limit + offset

if offset < 0:
    -inf .. sum-1: 1
    sum .. limit-1: 0
    limit .. inf: 1

if offset = 0:
    -inf .. inf: 1

if offset > 0:
    -inf .. limit - 1: 1
    limit .. sum-1: 2
    sum .. inf: 1

ans + -100 if ans <  -25 1 [-600 - -126] 0 [-125 -  -26] 1 [ -25 -  600]: -125
ans +  -75 if ans <  -25 1 [-600 - -101] 0 [-100 -  -26] 1 [ -25 -  600]: -100
ans +  -50 if ans <  -25 1 [-600 -  -76] 0 [ -75 -  -26] 1 [ -25 -  600]: -75
ans +  -25 if ans <  -25 1 [-600 -  -51] 0 [ -50 -  -26] 1 [ -25 -  600]: -50
ans +    0 if ans <  -25 1 [-600 -  600]: -25
ans +   25 if ans <  -25 1 [-600 -  -26] 2 [ -25 -   -1] 1 [   0 -  600]: 0
ans +   50 if ans <  -25 1 [-600 -  -26] 2 [ -25 -   24] 1 [  25 -  600]: 25
ans +   75 if ans <  -25 1 [-600 -  -26] 2 [ -25 -   49] 1 [  50 -  600]: 50
ans +  100 if ans <  -25 1 [-600 -  -26] 2 [ -25 -   74] 1 [  75 -  600]: 75

ans + -100 if ans <   25 1 [-600 -  -76] 0 [ -75 -   24] 1 [  25 -  600]: -75
ans +  -75 if ans <   25 1 [-600 -  -51] 0 [ -50 -   24] 1 [  25 -  600]: -50
ans +  -50 if ans <   25 1 [-600 -  -26] 0 [ -25 -   24] 1 [  25 -  600]: -25
ans +  -25 if ans <   25 1 [-600 -   -1] 0 [   0 -   24] 1 [  25 -  600]: 0
ans +    0 if ans <   25 1 [-600 -  600]: 25
ans +   25 if ans <   25 1 [-600 -   24] 2 [  25 -   49] 1 [  50 -  600]: 50
ans +   50 if ans <   25 1 [-600 -   24] 2 [  25 -   74] 1 [  75 -  600]: 75
ans +   75 if ans <   25 1 [-600 -   24] 2 [  25 -   99] 1 [ 100 -  600]: 100
ans +  100 if ans <   25 1 [-600 -   24] 2 [  25 -  124] 1 [ 125 -  600]: 125



plus_more: + >

double if negative, gap if positive. range if offset sized @ pivot

sum = limit + offset

if offset < 0:
    -inf .. sum: 1
    sum+1 .. limit: 2
    limit+1 .. inf: 1

if offset = 0:
    -inf .. inf: 1

if offset > 0:
    -inf .. limit: 1
    limit+1 .. sum: 0
    sum+1 .. inf: 1

ans + -100 if ans >  -25 1 [-600 - -125] 2 [-124 -  -25] 1 [ -24 -  600]: -125
ans +  -75 if ans >  -25 1 [-600 - -100] 2 [ -99 -  -25] 1 [ -24 -  600]: -100
ans +  -50 if ans >  -25 1 [-600 -  -75] 2 [ -74 -  -25] 1 [ -24 -  600]: -75
ans +  -25 if ans >  -25 1 [-600 -  -50] 2 [ -49 -  -25] 1 [ -24 -  600]: -50
ans +    0 if ans >  -25 1 [-600 -  600]: -25
ans +   25 if ans >  -25 1 [-600 -  -25] 0 [ -24 -    0] 1 [   1 -  600]: 0
ans +   50 if ans >  -25 1 [-600 -  -25] 0 [ -24 -   25] 1 [  26 -  600]: 25
ans +   75 if ans >  -25 1 [-600 -  -25] 0 [ -24 -   50] 1 [  51 -  600]: 50
ans +  100 if ans >  -25 1 [-600 -  -25] 0 [ -24 -   75] 1 [  76 -  600]: 75

sub_less - <

diff: limit - offset

if diff < offset:
    -inf .. diff: 0
    diff+1 ..  offset: 1
    offset+1 .. inf: 2

if diff == offset:
    -inf .. offset-1: 0
    offset .. offset: 1
    offset+1 .. inf: 2

if diff > offset:
    -inf .. offset-1: 0
    offset .. diff: 1
    diff+1 .. inf: 2


-100 - ans if ans <  -25 0 [-600 -  -75] 1 [ -74 -  -26] 2 [ -25 -  600] : -75
 -75 - ans if ans <  -25 0 [-600 -  -50] 1 [ -49 -  -26] 2 [ -25 -  600] : -50
 -50 - ans if ans <  -25 0 [-600 -  -26] 1 [ -25 -  -25] 2 [ -24 -  600] : -25
 -25 - ans if ans <  -25 0 [-600 -  -26] 1 [ -25 -    0] 2 [   1 -  600] : 0
   0 - ans if ans <  -25 0 [-600 -  -26] 1 [ -25 -   25] 2 [  26 -  600] : 25
  25 - ans if ans <  -25 0 [-600 -  -26] 1 [ -25 -   50] 2 [  51 -  600] : 50
  50 - ans if ans <  -25 0 [-600 -  -26] 1 [ -25 -   75] 2 [  76 -  600] : 75
  75 - ans if ans <  -25 0 [-600 -  -26] 1 [ -25 -  100] 2 [ 101 -  600] : 100
 100 - ans if ans <  -25 0 [-600 -  -26] 1 [ -25 -  125] 2 [ 126 -  600] : 125

-100 - ans if ans <   25 0 [-600 - -125] 1 [-124 -   24] 2 [  25 -  600]: -125
 -75 - ans if ans <   25 0 [-600 - -100] 1 [ -99 -   24] 2 [  25 -  600]: -100
 -50 - ans if ans <   25 0 [-600 -  -75] 1 [ -74 -   24] 2 [  25 -  600]: -75
 -25 - ans if ans <   25 0 [-600 -  -50] 1 [ -49 -   24] 2 [  25 -  600]: -50
   0 - ans if ans <   25 0 [-600 -  -25] 1 [ -24 -   24] 2 [  25 -  600]: -25
  25 - ans if ans <   25 0 [-600 -    0] 1 [   1 -   24] 2 [  25 -  600]: 0
  50 - ans if ans <   25 0 [-600 -   24] 1 [  25 -   25] 2 [  26 -  600]: 25
  75 - ans if ans <   25 0 [-600 -   24] 1 [  25 -   50] 2 [  51 -  600]: 50
 100 - ans if ans <   25 0 [-600 -   24] 1 [  25 -   75] 2 [  76 -  600]: 75

sub_more - >

diff: limit - offset

if diff < offset:
    -inf .. diff-1: 2
    diff ..  offset: 1
    offset+1 .. inf: 0

if diff == offset:
    -inf .. offset-1: 2
    offset .. offset: 1
    offset+1 .. inf: 0

if diff > offset:
    -inf .. offset: 2
    offset+1 .. diff-1: 1
    diff .. inf: 0

-100 - ans if ans >  -25 2 [-600 -  -76] 1 [ -75 -  -25] 0 [ -24 -  600]: -75
 -75 - ans if ans >  -25 2 [-600 -  -51] 1 [ -50 -  -25] 0 [ -24 -  600]: -50
 -50 - ans if ans >  -25 2 [-600 -  -26] 1 [ -25 -  -25] 0 [ -24 -  600]: -25
 -25 - ans if ans >  -25 2 [-600 -  -25] 1 [ -24 -   -1] 0 [   0 -  600]: 0
   0 - ans if ans >  -25 2 [-600 -  -25] 1 [ -24 -   24] 0 [  25 -  600]: 25
  25 - ans if ans >  -25 2 [-600 -  -25] 1 [ -24 -   49] 0 [  50 -  600]: 50
  50 - ans if ans >  -25 2 [-600 -  -25] 1 [ -24 -   74] 0 [  75 -  600]: 75
  75 - ans if ans >  -25 2 [-600 -  -25] 1 [ -24 -   99] 0 [ 100 -  600]: 100
 100 - ans if ans >  -25 2 [-600 -  -25] 1 [ -24 -  124] 0 [ 125 -  600]: 125

-100 - ans if ans >   25 2 [-600 - -126] 1 [-125 -   25] 0 [  26 -  600]: -125
 -75 - ans if ans >   25 2 [-600 - -101] 1 [-100 -   25] 0 [  26 -  600]: -100
 -50 - ans if ans >   25 2 [-600 -  -76] 1 [ -75 -   25] 0 [  26 -  600]: -75
 -25 - ans if ans >   25 2 [-600 -  -51] 1 [ -50 -   25] 0 [  26 -  600]: -50
   0 - ans if ans >   25 2 [-600 -  -26] 1 [ -25 -   25] 0 [  26 -  600]: -25
  25 - ans if ans >   25 2 [-600 -   -1] 1 [   0 -   25] 0 [  26 -  600]: 0
  50 - ans if ans >   25 2 [-600 -   24] 1 [  25 -   25] 0 [  26 -  600]: 25
  75 - ans if ans >   25 2 [-600 -   25] 1 [  26 -   49] 0 [  50 -  600]: 50
 100 - ans if ans >   25 2 [-600 -   25] 1 [  26 -   74] 0 [  75 -  600]: 75

=cut

my (@simple, @plus_less, @plus_more, @sub_less, @sub_more);
for my $limit (@nums) {
  for my $offset (@nums) {
    if ($limit == $nums[-1]) {
      push(@simple, ["ans + $offset", sub { $_ + $offset}, [[1, -$RANGE, $RANGE]]]);
      push(@simple, ["$offset - ans", sub { $offset - $_}, [[1, -$RANGE, $RANGE]]]);
    }
    my $sum = $limit + $offset;
    my $diff = $offset - $limit;
    if ($offset < 0) {
      push(@plus_less, [sprintf('ans + %4d if ans < %4d', $offset, $limit), sub { $_ < $limit ? $_ + $offset : $_ }, [
        [1, -$RANGE, $sum-1],
        [0, $sum, $limit-1],
        [1, $limit, $RANGE]
       ]]);
      push(@plus_more, [sprintf('ans + %4d if ans > %4d', $offset, $limit), sub { $_ > $limit ? $_ + $offset : $_ }, [
        [1, -$RANGE, $sum],
        [2, $sum+1, $limit],
        [1, $limit+1, $RANGE]
       ]]);
    }
    elsif ($offset == 0) {
      push(@plus_less, [sprintf('ans + %4d if ans < %4d', $offset, $limit), sub { $_ < $limit ? $_ + $offset : $_ }, [[1, -$RANGE, $RANGE]]]);
      push(@plus_more, [sprintf('ans + %4d if ans > %4d', $offset, $limit), sub { $_ > $limit ? $_ + $offset : $_ }, [[1, -$RANGE, $RANGE]]]);
    }
    else {
      push(@plus_less, [sprintf('ans + %4d if ans < %4d', $offset, $limit), sub { $_ < $limit ? $_ + $offset : $_ }, [
        [1, -$RANGE, $limit-1],
        [2, $limit, $sum-1],
        [1, $sum, $RANGE]
       ]]);
      push(@plus_more, [sprintf('ans + %4d if ans > %4d', $offset, $limit), sub { $_ > $limit ? $_ + $offset : $_ }, [
        [1, -$RANGE, $limit],
        [0, $limit+1, $sum],
        [1, $sum+1, $RANGE]
       ]]);
    }
    if ($diff == $limit) {
      push(@sub_less, [sprintf('%4d - ans if ans < %4d', $offset, $limit), sub { $_ < $limit ? $offset - $_ : $_ }, [
        [0, -$RANGE, $limit-1],
        [1, $limit, $limit],
        [2, $limit+1, $RANGE],
       ]]);
      push(@sub_more, [sprintf('%4d - ans if ans > %4d', $offset, $limit), sub { $_ > $limit ? $offset - $_ : $_ }, [
        [2, -$RANGE, $limit-1],
        [1, $limit, $limit],
        [0, $limit+1, $RANGE],
       ]]);
    } elsif ($diff == $limit - 1) {
      push(@sub_less, [sprintf('%4d - ans if ans < %4d', $offset, $limit), sub { $_ < $limit ? $offset - $_ : $_ }, [
        [0, -$RANGE, $limit-1],
        [2, $limit, $RANGE],
       ]]);
      push(@sub_more, [sprintf('%4d - ans if ans > %4d', $offset, $limit), sub { $_ > $limit ? $offset - $_ : $_ }, [
        [2, -$RANGE, $diff-1],
        [1, $diff, $limit],
        [0, $limit+1, $RANGE],
       ]]);
    } elsif ($diff == $limit + 1) {
      push(@sub_less, [sprintf('%4d - ans if ans < %4d', $offset, $limit), sub { $_ < $limit ? $offset - $_ : $_ }, [
        [0, -$RANGE, $limit-1],
        [1, $limit, $diff],
        [2, $diff+1, $RANGE],
       ]]);
      push(@sub_more, [sprintf('%4d - ans if ans > %4d', $offset, $limit), sub { $_ > $limit ? $offset - $_ : $_ }, [
        [2, -$RANGE, $limit],
        [0, $limit+1, $RANGE],
       ]]);
    } elsif ($diff < $limit) {
      push(@sub_less, [sprintf('%4d - ans if ans < %4d', $offset, $limit), sub { $_ < $limit ? $offset - $_ : $_ }, [
        [0, -$RANGE, $diff],
        [1, $diff + 1, $limit-1],
        [2, $limit, $RANGE],
       ]]);
      push(@sub_more, [sprintf('%4d - ans if ans > %4d', $offset, $limit), sub { $_ > $limit ? $offset - $_ : $_ }, [
        [2, -$RANGE, $diff-1],
        [1, $diff, $limit],
        [0, $limit+1, $RANGE],
       ]]);
    } else {
      push(@sub_less, [sprintf('%4d - ans if ans < %4d', $offset, $limit), sub { $_ < $limit ? $offset - $_ : $_ }, [
        [0, -$RANGE, $limit-1],
        [1, $limit, $diff],
        [2, $diff+1, $RANGE],
       ]]);
      push(@sub_more, [sprintf('%4d - ans if ans > %4d', $offset, $limit), sub { $_ > $limit ? $offset - $_ : $_ }, [
        [2, -$RANGE, $limit],
        [1, $limit+1, $diff-1],
        [0, $diff, $RANGE],
       ]]);
    }
  }
  push(@plus_less, []);
  push(@plus_more, []);
  push(@sub_less, []);
  push(@sub_more, []);
}

my @formulas = (@simple, @plus_less, @plus_more, @sub_less, @sub_more);

for my $formula (@formulas) {
  my ($label, $op, $predict) = $formula->@*;
  if (!defined $label) {
    # say '';
    next;
  }
  die $label unless $predict;
  my %counts;
  for ( -$MAX .. $MAX) {
    ++$counts{$op->()};
  }
  my $last;
  my @sequence = ();
  for (-$RANGE .. $RANGE) {
    my $count = $counts{$_} // 0;
    if (!defined $last) {
      push(@sequence, [$count, $_, undef]);
      $last = $count;
    }
    if ($last != $count) {
      $sequence[-1][2] = $_ - 1;
      push(@sequence, [$count, $_, undef]);
      $last = $count;
    }
  }
  $sequence[-1][2] = $RANGE;
  if (@sequence != $predict->@*) {
    say "$label " . join(' ', map { sprintf '%d [%4d - %4d]', $_->@* } @sequence);
    say "$label " . join(' ', map { sprintf '%d [%4d - %4d]', $_->@* } $predict->@*);
    die "$label: size incorrect";
  }
  for my $i (keys @sequence) {
    if (join(' ', $sequence[$i]->@*) ne join(' ', $predict->[$i]->@*)) {
      say "$label " . join(' ', map { sprintf '%d [%4d - %4d]', $_->@* } @sequence);
      say "$label " . join(' ', map { sprintf '%d [%4d - %4d]', $_->@* } $predict->@*);
      die "$label: $i incorrect";
    }
  }
}
