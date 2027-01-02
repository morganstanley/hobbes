# Checking the shared-memory queue's protocol

A producer and its reader wait for each other with a shared word and a futex
(`writer::next`, `writer::push`, `reader::next` and `reader::pop` in
`include/hobbes/storage.H`). Get the order of two steps wrong and a wake-up is
lost, perhaps once in a million runs. `check-queue.py` has
[ESBMC](https://github.com/esbmc/esbmc) go through every order of those steps,
for a few values and a few switches between the two threads.

**Run it by hand when you change that code.** It is not part of CI.

```bash
scripts/esbmc/check-queue.py --long path/to/esbmc
```

Without `--long` it takes about a minute on four cores, and leaves out the one
case where the writer finds the queue full and waits. With it, about four
minutes. It was written with ESBMC 9.0.2.

It checks that each value arrives once and in order, and that neither side is
left asleep. Each case also has to show that both sides can get to the end
within its limits, since a pass says nothing about what it never reached. Then
it makes four mistakes in the code, and each must be caught.

## What a pass means

No order of steps goes wrong within the limits that it prints. It is not a
proof for longer runs or more switches, and:

- The `writer` and `reader` classes are taken from `storage.H` as they are,
  but for their constructors and destructors. If that fails because the code
  has changed shape, fix the script.
- The futex, the atomic exchanges and the spin are stand-ins
  (`queue_model.h`). Memory is sequentially consistent, so this says nothing
  about ARM's ordering. Waits have no timeout.
- Both sides are honest. A peer that stores anything it likes is what
  `fuzz/fuzz_queue_peer.C` is for.
- `--no-por` stays. ESBMC's partial-order reduction missed a lost wake-up that
  was there.
