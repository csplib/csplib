---
Title:    Latin Squares of Minimum Imbalance
Proposer: Nazeeh Abdul-Hadi
Category:
    - Design and configuration
    - Combinatorial mathematics
---

## Specification

For a Latin square of order n, the imbalance measures how unevenly symbols are distributed between adjacent cells (definition as in Xia, Gomes, Selman and Szeider, cite{xia2026imbalance}). Find a Latin square of order n with minimum imbalance. For n ≡ 1 (mod 3) the lower bound is 4n(n−1)/9.

## Known results

Attainment at every eligible order up to 52 is due to Xia, Gomes, Selman and Szeider, arXiv:2603.08322, Theorem 6; orders through 79 use Trlstanc's permutations and order 85 uses retiredrats' permutation. An unrefereed preprint adds certificates at orders 82 and 97, extending attainment to every eligible order up to 85, and to 97. These certificates are Lean-verified. First open order: 88.

## Data

Instances: n = 88, 91, 94 (open); n ≤ 85 and 97 with certificates.

## References

Xia, Gomes, Selman, Szeider, arXiv:2603.08322. Abdul-Hadi, Latin Squares of Small Imbalance (unrefereed): https://github.com/nazeeh111/open-mathematics/blob/9e370f9007efd167b4b3524d967d9963dfd6dd23/problems/30-latin-square-imbalance/imbalance.pdf
