# Makes a program the first of a process group, and then becomes it.
setpgrp(0, 0);
my $program = $$;
if (!fork) {
  exit if fork;
  close STDIN; close STDOUT; close STDERR;
  sleep 1 while kill 0, $program;
  kill 'KILL', -$program;
  exit;
}
wait;
exec { $ARGV[0] } @ARGV;
exit 127;
