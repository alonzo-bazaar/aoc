#!/usr/bin/env perl
use strict;
use warnings;
use List::Util('any');

# the example input
# my $input = '[9] [*9] [/2] [1->9] [oct] [bksp]';
my $input = do {
    open(A, '<', 'input') or die "lol";
    local $/; my $l = <A>; close(A);
    $l =~ s/(^\s*|\s*$)//g;
    $l;
};
print "($input)\n";
my @buttons = do { $input =~ s/\[|\]//gi;  split(/\s+/, $input) };

# https://stackoverflow.com/questions/7651/how-do-i-remove-duplicate-items-from-an-array-in-perl
# https://perldoc.perl.org/perlfaq4#How-can-I-remove-duplicate-elements-from-a-list-or-array%3f
sub uniq {
    my %h = map {$_, 1} @_;
    return keys(%h);
}

sub process_button {
    my ($orig, $button) = @_;
    my $acc = $orig; # copy because regex is destructive

    # just the number
    if ($button =~ qr'^[0-9]+$') {
        return ($acc eq '0') ? $button : $acc . $button; }
    # multiply by times a number
    if ($button =~ qr'^\*([0-9]+)$') {
        return int($acc*$1); }
    # divide by a number
    if ($button =~ qr'^/([0-9]+)$') {
        return int($acc/$1); }

    # replace numbers number
    if ($button =~ qr'^([0-9]+)->([0-9]+)$' ) {
        my ($s, $d) = ($1, $2); # I think s/// overwrites $1 and $2
        $acc =~ s/$s/$d/g;
        return $acc; }

    # bare operators
    if ($button eq 'oct')  {
        return sprintf '%o', $acc; }
    if ($button eq 'bksp') {
        return ($acc =~ /^[0-9]$/) ? '0' : substr($acc, 0, -1); }
}

my @curr = ( 0 );
my @next = map { my $v = $_;
                 map { process_button ($v, $_) } @buttons; } @curr;
@next = uniq(@next);

my @all = (@curr, @next);

# I don't know why but this seems to reach a fixed point without stopping
# like
# I'll set max_iter to 10 and it gives me n, and has reached max_iter
# then I set max_iter t0 11, it reaches max_iter, but still gives n
# same for 12, 13, and shit
# and this fixed point is the answer
# but I don't really know why the answer is always that fixed point
# even without the thing stopping, perhaps there's some identity function
# button combination that leads to the @next never quite being made of
# just all huge numbers

# I think a way to make this programmatic would just be to look for a
# fixed point in $#all lol

# (also it would probably be faster to make @all a hash, but eh)
my $max_iter = 17;
my $iter_count = 0;
do {
    $iter_count += 1;

    @curr = @next;
    @curr = uniq(@curr);

    @next = map { my $v = $_;
                  map { process_button ($v, $_) } @buttons; } @curr;
    @next = grep { $_ < 10000 } @next;
    @next = uniq(@next);

    @all  = uniq(@all, @next);
} while (($iter_count < $max_iter) and (any {$_ < 1000} @next));
# if all in next have 4 or more digits then we know we should stop
# ie, if all in next >= 1000
# this means we continue while any in next < 1000
# (ie: still have 3 digit numbers in our search space we can advance)


print "$iter_count\n";
# print "[" . (join ', ', @next) . "]\n";
# print "[" . (join ', ', @all) . "]\n";

my $acc = 0;
foreach(@all) { $acc += $_ }
print $acc;
