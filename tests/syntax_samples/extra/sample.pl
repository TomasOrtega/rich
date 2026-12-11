#!/usr/bin/perl
use strict;
use warnings;

# Count words
my %count;
while (my $line = <STDIN>) {
    chomp $line;
    $count{lc $_}++ for split /\s+/, $line;
}
foreach my $w (sort { $count{$b} <=> $count{$a} } keys %count) {
    printf "%-10s %d\n", $w, $count{$w};
}
my @list = (1..5);
print "Sum: ", eval { my $s = 0; $s += $_ for @list; $s }, "\n";
