# Extraction output-tree budget

Equality saturation stores expressions compactly in an e-graph. The selected representative is acyclic because each supported extraction cost is strictly greater than each selected child. Nevertheless output tree size may grow exponentially when children are shared: a chain of binary pairs of depth \(d\) has \(d+1\) selected e-classes but \(2^{d+1}-1\) tree nodes. AST depth and latency objectives are not a memory-allocation budget.

Before materializing the selected expression, find its reachable classes, process them in increasing finalized cost, and compute \(S(c)=1+\sum_i S(child_i)\), counting every child occurrence. Abort as soon as a reachable count exceeds the positive dynamic configuration \*extraction-output-node-limit\* (default 1,000,000 nodes). This is a bound on the chosen representative, not a search for a different equal-cost, smaller tree. It costs O(V+E+V log V) over reachable selected classes and child occurrences and stores O(V); it does not allocate the expanded tree before deciding. Existing recursion depth is a separate constraint.

The native regression checks exact sizes 1,3,7,...,511 under AST depth; an output limit of 100 rejects a 511-node expansion in advance, and a compact 40-level shared fixture is rejected without expanding it. No throughput claim is made.
