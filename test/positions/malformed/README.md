# Malformed gcg corpus

Every `*.gcg` here must be read and walked by `libquackle_test --mode=gcgcorpus`
without taking the process down. That is the whole assertion: not what the
reader makes of a file, just that reading it is survivable.

Drop a file in and you are done. The lever names each file on stderr and prints
one fixed line to stdout, and the regression driver compares stdout only, so a
new file needs no golden re-recording. A file that kills the process stops that
line from being printed, which fails `gcgcorpus`.

This is where a minimized fuzzer crasher goes. For an assertion about *what* the
reader does with a particular shape of input -- refused outright, or read up to
the bad line -- use `--mode=gcgfiles` instead, which spells the expected answer
out in `test/testharness.cpp`. The two levers also reach the reader by different
routes: `gcgfiles` feeds it a `QTextStream` over a `QString`, while this corpus
goes through `GCGIO::read(const QString &filename, int)`, and so through `QFile`
and the stream's codec.

The files here started as the crashers behind the gcg hardening commits, so a
regression in any of them is a repeat, not a new bug. See `SECURITY.md` for what
counts as a security bug and what to do with a finding.
