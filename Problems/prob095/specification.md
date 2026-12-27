---
Title:    Helly-Gap Decision Region Determination
Proposer: Aleksei Voskresenskii
Category:
    - Combinatorial mathematics
    - Planning Problems
---

## Problem Description

Classical optimal decision-tree construction cite{hyafil1976constructing} requires identifying an unknown world state $\theta \in \Theta$ uniquely from paid binary tests. In **Decision Region Determination (DRD)** cite{javdani2014near,voskresenskii2026drd}, the goal is instead to certify *any single safe action* $a \in \mathcal{A}$, where each action $a$ is valid across an overlapping subset (hyperedge) $U_a \subseteq \Theta$ of states.

**Helly-Gap Decision Region Determination** cite{voskresenskii2026monograph,voskresenskii2026sufficiencybench} focuses on the combinatorially hard regime where the safe-action hypergraph $\mathcal{H} = \{U_a\}_{a \in \mathcal{A}}$ violates the Helly property: **every pair of states $\theta \neq \theta'$ shares at least one common safe action** (so the pairwise conflict graph $G_{\mathrm{pair}}$ has zero edges, $E_{\mathrm{pair}} = \varnothing$), yet no single action covers $\Theta$ globally ($\bigcap_{\theta \in \Theta} \{a : \theta \in U_a\} = \varnothing$). Standard pairwise conflict heuristics and Shannon state-identification greedy splits incur $+62\%$ to $+342\%$ excess query cost on these instances because pairwise conflict counts vanish while higher-order obstructions force multi-step disambiguation.

Canonical families include:

1. **Kneser Sufficiency Hypergraphs** $K_{\mathrm{suff}}(2k+1, k)$ (`A01`–`A03`): world states are $k$-subsets of $\{0, \dots, 2k\}$, action $a_i$ is safe whenever $i \notin \theta$, and query $q_i$ tests whether $i \in \theta$. Every pair of $k$-subsets misses at least one element of a $(2k+1)$-set ($E_{\mathrm{pair}} = \varnothing$), yet chromatic/transversal obstructions force non-trivial query trees.
2. **Finite Projective Plane Coverings** $\mathrm{PG}(2, q)$ (`A04`–`A06` for $q \in \{2, 3, 4\}$): points and lines form self-dual non-Helly sufficiency systems with empty pairwise conflict graphs and growing chromatic number.
3. **Entropy-Inverted Action-Run Chains and Weighted Safe Fallbacks** (`A07`–`A09`): instances where higher Shannon state entropy admits strictly cheaper safe-action certification, or where a paid universal fallback action competes against multi-step query trees.

## Formal Specification

An instance consists of:

- A finite set of states $\Theta = \{0, 1, \dots, n - 1\}$ with positive exact rational prior probabilities $p_0, \dots, p_{n-1} \in \mathbb{Q}_{>0}$ summing to $1$.
- A finite set of actions $\mathcal{A}$, where each action $a \in \mathcal{A}$ specifies a safe region $U_a \subseteq \Theta$ and a non-negative rational execution cost $c^{\mathrm{act}}_a \in \mathbb{Q}_{\ge 0}$, such that $\bigcup_{a \in \mathcal{A}} U_a = \Theta$.
- A finite set of binary queries $\mathcal{Q}$, where each query $q \in \mathcal{Q}$ specifies its positive response subset $S_q \subseteq \Theta$ and a positive rational test cost $c_q \in \mathbb{Q}_{>0}$.

A valid solution is a finite rooted binary decision tree $T$ whose internal nodes are labelled by queries $q \in \mathcal{Q}$ and whose leaves $\ell \in L(T)$ are labelled by actions $a(\ell) \in \mathcal{A}$. Letting $R(\ell) \subseteq \Theta$ denote the subset of states routed to leaf $\ell$, the **action-sufficiency constraint** requires

$$R(\ell) \subseteq U_{a(\ell)} \quad \text{for every reachable leaf } \ell \in L(T) \text{ with } R(\ell) \neq \varnothing.$$

For each state $\theta \in \Theta$, let $Q(T, \theta)$ be the sum of query costs along the unique root-to-leaf path followed by $\theta$, and let $\ell(T, \theta)$ be its terminal leaf. Under `expected_cost` mode (all nine `A01`–`A09` instances), the objective to **minimise** in exact rational arithmetic is:

$$\mathrm{Cost}(T) = \sum_{\theta \in \Theta} p_\theta \Bigl( Q(T, \theta) + c^{\mathrm{act}}_{a(\ell(T, \theta))} \Bigr).$$

Floating-point approximations are disallowed: every candidate tree is audited in arbitrary-precision rationals (`fractions.Fraction`).

## 0-1 Constraint / MIP Formulation

Over a bounded binary tree template of maximum depth $D$ with internal nodes $V_{\mathrm{int}}$ and leaves $L$:

- Binary decision variables $z_{v, q} \in \{0, 1\}$ select at most one query $q \in \mathcal{Q}$ at internal node $v \in V_{\mathrm{int}}$ (or early termination), and $y_{\ell, a} \in \{0, 1\}$ selects one action $a \in \mathcal{A}$ at leaf $\ell \in L$ ($\sum_{a \in \mathcal{A}} y_{\ell, a} = 1$).
- Path-reachability variables $r_{\theta, \ell} \in \{0, 1\}$ track whether state $\theta$ reaches leaf $\ell$ consistently with all ancestor yes/no query choices.
- The sufficiency constraint enforces pure safe-hyperedge coverage at every leaf:
  $$r_{\theta, \ell} \le \sum_{a \in \mathcal{A} : \theta \in U_a} y_{\ell, a} \quad \forall \theta \in \Theta,\; \forall \ell \in L.$$

Because $|\Theta|$ reaches $126$ on `A03` ($K_{\mathrm{suff}}(9, 4)$) and symmetry groups ($S_9$, $\mathrm{PGL}(3, q)$) act simultaneously on states, actions, and queries, symmetry-breaking CP-SAT, MIP branch-and-price, and pseudo-Boolean (`VeriPB`) solvers are particularly well suited.

## Benchmark Instances and Open Challenges

The `data/` directory provides nine cryptographically sealed exact-rational JSON instances (`A01`–`A09`) from **SufficiencyBench v1.0** cite{voskresenskii2026sufficiencybench}. Six instances (`A01`, `A04`, `A05`, `A07`, `A08`, `A09`) have matching upper and lower bounds, while **three instances remain open primal-dual challenges** (`A02` at $11/7$ vs. lower bound $4/3$; `A03` at $209/126$ vs. $4/3$; `A06` at $58/21$ vs. $32/21$). Baseline witness trees and the standalone rational verifier are provided in `results/` and `models/`.
