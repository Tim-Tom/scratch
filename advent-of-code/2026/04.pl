use strict;
use warnings;

use v5.28;
use experimental qw(signatures);

use List::Util qw(uniq sum0);

chomp(my @patterns = <ARGV>);close *ARGV;

sub try_it($haystack, @pattern) {
  for my $i (keys $haystack->@*) {
    next if $haystack->[$i] eq '?';
    return 0 if $haystack->[$i] ne $pattern[$i % scalar @pattern];
  }
  say join('', $haystack->@*) . ' matched by ' . join('', @pattern);
  return 1;
}

sub try_all($length, $letters, $haystack, @pattern) {
  return try_it($haystack, @pattern) if @pattern == $length;
  my $c = $haystack->[scalar @pattern];
  if ($c eq '?') {
    for my $l ($letters->@*) {
      if (try_all($length, $letters, $haystack, @pattern, $l)) {
        return 1;
      }
    }
    return 0;
  } else {
    return try_all($length, $letters, $haystack, @pattern, $c);
  }
}

sub solve($pattern) {
  my @letters = split(//, $pattern);
  my @used = uniq grep { $_ ne '?' } @letters;
  if (@used == 0) {
    say "$pattern: 1";
    return 1;
  }
  else {
    for my $length ((scalar @used) .. (scalar @letters)) {
      if (try_all($length, \@used, \@letters)) {
        say "$pattern: $length";
        return $length;
      }
    }
  }
}

my $total = sum0 map { solve($_) } @patterns;
say $total;

my $mega = solve(join('', @patterns));
say $mega;
