use strict;
use warnings;

use v5.28;

use List::Util qw(product);

chomp(my @ids = <ARGV>); close *ARGV;

my %prob;
$prob{$_}++ for @ids;
my @uniq = sort { $prob{$b} <=> $prob{$a} } keys %prob;
say product @uniq[0 .. 2];
say product @uniq[-3 .. -1];
