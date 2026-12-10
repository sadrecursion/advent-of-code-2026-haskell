# Advent of Code 2026 - Haskell

This repository documents my journy of learning Haskell from scratch through
Advent of Code.

The goal is not only to solve each challenge, but also to explore functional
programming and with different algorithms.

AI is occasionally used as a learning resource for explanations, code reviews
and exploring alternative approaches.

## Summary

- **Day 01** - The challenge itself was fairly straightforward, but implementing
  the solution in Haskell was surprisingly difficult, mainly because I wasn't
  familiar with the built-in functions and how to use them.

- **Day 02** - This was fun. I came up with a working solution and used AI to
  refactor it into more idiomatic Haskell. I also struggled to derive the
  modular arithmetic formulas, so AI helped me with those as well.

- **Day 03** - This was a hard one. I got Part 1 working and used AI to
  explore faster approaches.

  - **Part 1** - My original solution checks pairs of columns. With AI's help,
    I explored two alternatives: checking pairs of rows and using bitsets
    to test multiple columns at once.

  - **Part 2** - I worked out how to find the other two corners of a rotated
    square by turning the vector between two adjacent corners by 90 degrees.
    AI helped me implement this approach using a set and showed me how to
    generalize the bitset solution from Part 1.
