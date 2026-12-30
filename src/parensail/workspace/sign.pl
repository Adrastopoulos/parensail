#!/usr/bin/perl
# Git calls this as ssh-keygen. The core holds the key and signs only commits and tags.
use strict;
use Digest::SHA 'sha256_hex';
use Fcntl ':flock';
use MIME::Base64;

exec '/usr/bin/ssh-keygen', @ARGV unless $ARGV[1] eq 'sign';

sub contents { local $/; open(my $in, '<:raw', $_[0]) or return ''; scalar <$in> }

my ($directory) = $0 =~ m{(.*)/};
my $file = $ARGV[-1];
my $object = contents($file);
my $signature = "$directory/" . sha256_hex($object);
# The core reads objects of up to 1 MiB.
if (length($object) <= 1048576 && open(my $requests, '+<', "$directory/requests")) {
  # Commands that commit at the same time share the pipe.
  flock($requests, LOCK_EX);
  $requests->autoflush(1);
  print $requests encode_base64($object, ''), "\n";
  close $requests;
  for (1 .. 3000) { last if -e $signature; select(undef, undef, undef, 0.02) }
}
if (-s $signature) {
  open(my $out, '>:raw', "$file.sig") or die;
  print $out contents($signature);
  exit 0;
}
unlink "$file.sig";
print STDERR "Parensail could not sign this commit with your key.\n";
exit 1;
