#!/home/martyn/bin/bash

pkgs_inetutils=$(dirname $( dirname $( realpath $(type -p hostname) )))

for f in $( find proto/ -type f -name \*.hs ); do
  t=src/"${f#proto/}"
  perl -plE "s{__inetutils__}{$pkgs_inetutils}g" "$f" > "$t"
done
