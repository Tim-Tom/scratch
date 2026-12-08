use strict;
use warnings;

use v5.44;
use experimental qw(signatures);

use Data::Printer;

my ($password, $start, $length) = map { /:\s+(.*)/ } <ARGV>;
close *ARGV;

my $target = $start + $length;

my $round = 1;
while (length $password < $target) {
  say "Step $round";
  say $password;
  say((' 'x($round-1)) . ('^' x $round) . ' 'x((length $password)-2*$round+1) . ('v' x $round));
  $password = $password . reverse substr($password, $round-1, $round);
  say $password;
  say '';
  ++$round;
}

say substr($password, $start-1, $length);
