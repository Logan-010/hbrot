# hbrot

Experimental Haskell rewrite of [mbrot](https://github.com/Logan-010/mbrot).

It's 2.47-3.0x slower, uses roughly 3.4-6.6x as much memory, and the binary size
is roughly 3.47x larger. So don't use this, use mbrot. I just wrote this in
learning Haskell. It's mostly pure aside from image IO and multithreading. The
actual derivative bailout algorithom is completely pure.

:p
