prove.exe run exits with the command's code and says how it ended. The
times and sizes vary from run to run: keep the status only.

  $ status() { sed -n 's/^[^:]*: wall .* maxrss [0-9]*MB //p'; }
  $ ./prove.exe run 10 0 ok true 2>&1 | status
  rc 0
  $ ./prove.exe run 10 0 no false 2>out; echo $?; status <out
  1
  rc 1

The seconds are those of CPU its group spends, which a loaded machine does
not stretch as it does the wall time: a command that waits past them runs to
its end.

  $ ./prove.exe run 1 0 nap sh -c 'sleep 2; echo woke' 2>out; echo $?; status <out
  woke
  0
  rc 0

A command whose group spends more CPU than its seconds is killed, with all it
started: here the CPU is spent by a child of the command.

  $ ./prove.exe run 1 0 spin sh -c 'while :; do :; done & wait' 2>out; echo $?; status <out
  124
  timeout

A command whose group holds more megabytes than the bound is killed, with
all it started: here awk holds a string of 256 MB, over a bound of 100.

  $ ./prove.exe run 60 100 grow awk 'BEGIN { s = "x"; for (i = 0; i < 28; i++) s = s s; system("sleep 30") }' 2>out; echo $?
  125
  $ sed -n 's/.*\(memory: \)[0-9]*MB, \(over 100MB\)$/\1N MB, \2/p' out
  memory: N MB, over 100MB

The share of each of 4 commands at a time is less than that of 1.

  $ one=$(./prove.exe share 1); four=$(./prove.exe share 4); [ "$four" -lt "$one" ] && [ "$four" -gt 0 ] && echo ok
  ok
