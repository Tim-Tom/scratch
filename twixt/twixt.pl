use strict;
use warnings;

use v5.24;

use List::Util qw(uniq);

use File::Slurp qw(read_file);

use JSON::XS qw(decode_json);

sub akey {
  return join('', sort { $a cmp $b } split(//, $_[0]));
}


my %anagrams;
my %compounds;
my %verbs;
my %homophones;

open(my $words, '<:encoding(utf-8)', 'twixt-words.txt');

my @words;
while(<$words>) {
  s/[^a-zA-Z]//g;
  $_ = lc;
  push(@words, $_);
  push($anagrams{akey($_)}->@*, $_);
}
close $words;

{
  my $homophones = decode_json(scalar read_file('homophones.json'));
  for my $group ($homophones->{groups}->@*) {
    my @group = $group->@*;
    my @keys = keys @group;
    for my $i (@keys) {
      push($homophones{$group[$i]}->@*, @group[grep { $_ != $i } @keys]);
    }
  }
}

{
  my $compounds = decode_json(scalar read_file('compounds.json'));
  for my $pair ($compounds->{compounds}->@*) {
    die if $pair->@* != 2;
    my ($left, $right) = $pair->@*;
    push($compounds{$left}->@*, $right);
    push($compounds{$right}->@*, $left);
  }
}

{
  my $regular = decode_json(scalar read_file('regular-verbs.json'));
  for my $base ($regular->{verbs}->@*) {
    my @forms;
    if (substr($base, -1, 1) eq 'e') {
      @forms = ($base, $base . 's', $base . 'd', substr($base, 0, -1) . 'ing');
    } else {
      # This is wrong.
      @forms = ($base, $base . 's', $base . 'ed', $base . 'ing');
    }
    my @keys = keys @forms;
    for my $i (@keys) {
      push($verbs{$forms[$i]}->@*, @forms[grep { $_ != $i } @keys]);
    }
  }
}
{
  my $irregular = decode_json(scalar read_file('irregular-verbs.json'));
  for my $verb ($irregular->{verbs}->@*) {
    my @forms = grep { defined } values $verb->%*;
    my @keys = keys @forms;
    for my $i (@keys) {
      push($verbs{$forms[$i]}->@*, @forms[grep { $_ != $i } @keys]);
    }
  }
}

if (($ARGV[0] // '') eq '-solve') {
  die unless @ARGV == 3;
  my ($start, $goal) = @ARGV[1,2];

  my @search = ([$start]);

  while(my $search = shift @search) {
    my $word = $search->[-1];
    my $depth = $search->@*;
    if ($word eq $goal) {
      say join(' ', $search->@*);
    }
    elsif ($depth < 5) {
      my %skip = map { $_ => 1 } $search->@*;
      my @next = (grep { !$skip{$_}++ }
                    ($anagrams{akey($word)} // [])->@*,
                  ($compounds{$word} // [])->@*,
                  ($verbs{$word} // [])->@*,
                  ($homophones{$word} // [])->@*,
                 );
      push(@search, map { [$search->@*, $_] } @next);
    }
  }
} else {

  for my $word (@ARGV) {
    say "$word";
    say "\tAnagrams: " .   join(' ', grep { $_ ne $word } ($anagrams{akey($word)} // [])->@*);
    say "\tCompounds: " .  join(' ', grep { $_ ne $word } ($compounds{$word} // [])->@*);
    say "\tVerbs: " .      join(' ', grep { $_ ne $word } ($verbs{$word} // [])->@*);
    say "\tHomophones: " . join(' ', grep { $_ ne $word } ($homophones{$word} // [])->@*);
  }
}
