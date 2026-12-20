#!/usr/bin/perl
# usage: limit.pl SECONDS MEGABYTES cmd...
# Runs the command in its own process group and kills the group if it runs
# longer than the seconds or its processes together hold more resident
# memory than the megabytes. Prints "KILLED: ..." on stderr and stdout then,
# and when the command dies of a signal (a crash).
use strict;
use POSIX ":sys_wait_h";
use Time::HiRes qw(sleep time);
my ($secs, $mb, @cmd) = @ARGV;
my $pid = fork();
die "fork: $!" unless defined $pid;
if ($pid == 0) { setpgrp(0, 0); exec @cmd; exit 127; }
my $start = time;
while (1) {
  my $r = waitpid($pid, WNOHANG);
  if ($r == $pid) {
    # (a crash is said, as a kill is: a signal's number isn't in the exit status)
    if ($? & 127) { my $sig = $? & 127; print STDERR "KILLED: died of signal $sig: @cmd\n"; print "KILLED: died of signal $sig\n"; exit(128 + $sig); }
    exit($? >> 8);
  }
  my $why;
  $why = "ran longer than $secs s" if time - $start > $secs;
  unless ($why) {
    my $kb = 0;
    for (`ps -o pgid=,rss= -ax`) { my ($g, $rss) = split; $kb += $rss if $g == $pid; }
    $why = "held more than $mb MB" if $kb > $mb * 1024;
  }
  if ($why) {
    kill 'KILL', -$pid;
    waitpid($pid, 0);
    print STDERR "KILLED: $why: @cmd\n";
    print "KILLED: $why\n";
    exit 124;
  }
  sleep 0.25;
}
