#!/usr/bin/env python3
"""Exact-rational certificate verifier for Helly-Gap Decision Region Determination (CSPLib prob095).

Requires only the Python 3 standard library (`fractions.Fraction`). Floating-point
tolerances are strictly prohibited.
"""
from __future__ import annotations

import json
import pathlib
import sys
from fractions import Fraction
from typing import Any


def F(val: Any) -> Fraction:
    if isinstance(val, (Fraction, int)):
        return Fraction(val)
    if isinstance(val, str):
        return Fraction(val)
    if isinstance(val, list) and len(val) == 2:
        return Fraction(int(val[0]), int(val[1]))
    raise ValueError(f"Non-exact rational value rejected: {val!r}")


def verify_instance(inst: dict[str, Any], cert: dict[str, Any]) -> Fraction:
    n = int(inst["num_states"])
    priors = [F(x) for x in inst["priors"]]
    if len(priors) != n or sum(priors) != Fraction(1, 1) or any(p <= 0 for p in priors):
        raise ValueError("Invalid rational priors")
    safe_edges = {a["id"]: set(a["covers"]) for a in inst["safe_actions"]}
    action_costs = {a["id"]: F(a["cost"]) for a in inst["safe_actions"]}
    queries = {q["id"]: (set(q["yes_set"]), F(q["cost"])) for q in inst["queries"]}
    nodes = {nd["node_id"]: nd for nd in cert["tree_nodes"]}

    def eval_node(nid: str, active: set[int], seen: set[str]) -> tuple[Fraction, Fraction]:
        if nid in seen or nid not in nodes:
            raise ValueError(f"Invalid or cyclic tree node {nid!r}")
        nd = nodes[nid]
        seen2 = seen | {nid}
        mass = sum((priors[s] for s in active), Fraction(0, 1))
        if nd["kind"] == "leaf":
            aid = nd["action_id"]
            if aid not in safe_edges or not active.issubset(safe_edges[aid]):
                raise ValueError(f"Unsafe action {aid!r} at leaf {nid!r}")
            ac = action_costs[aid]
            return mass * ac, ac
        if nd["kind"] == "query":
            qid = nd["query_id"]
            yes_set, qcost = queries[qid]
            act_y, act_n = active & yes_set, active - yes_set
            exp_total = mass * qcost
            wc_branches = []
            if act_y:
                ey, wy = eval_node(nd["yes_child"], act_y, seen2)
                exp_total += ey
                wc_branches.append(qcost + wy)
            if act_n:
                en, wn = eval_node(nd["no_child"], act_n, seen2)
                exp_total += en
                wc_branches.append(qcost + wn)
            return exp_total, (max(wc_branches) if wc_branches else qcost)
        raise ValueError(f"Unknown node kind {nd['kind']!r}")

    exp_cost, wc_cost = eval_node(cert["root_id"], set(range(n)), set())
    val = exp_cost if inst["objective_mode"] == "expected_cost" else wc_cost
    if val != F(cert["claimed_objective"]):
        raise ValueError(f"Objective mismatch: {val} != {cert['claimed_objective']}")
    return val


def main() -> None:
    prob_dir = pathlib.Path(__file__).resolve().parents[1]
    certs = json.loads((prob_dir / "results" / "baseline_certificates.json").read_text(encoding="utf-8"))
    for inst_path in sorted((prob_dir / "data").glob("A*.json")):
        inst = json.loads(inst_path.read_text(encoding="utf-8"))
        iid = inst["instance_id"]
        val = verify_instance(inst, certs[iid])
        print(f"[PASS] {iid}: exact_objective = {val} ({float(val):.6f})")


if __name__ == "__main__":
    main()
