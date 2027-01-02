# Minimum-cost extraction from cyclic equality graphs

Athanor's extraction boundary is a finite e-graph after rebuild, not an
unbounded search through all semantically equivalent programs. The
implementation is in [`src/egraph/extract.lisp`](../src/egraph/extract.lisp).
It selects a concrete expression under one of four positive cost models,
checks the size of its expanded tree, then materializes it. The following
arguments describe this implementation and its limits.

## Cost recurrence and termination

Let C be an e-class and n an e-node with canonical child classes
c1,...,ck. A leaf has no child cost. For AST size, the node cost is
one plus the sum of child costs. For AST depth, it is one plus the
maximum child cost (one for a leaf). The latency and GPU objectives
add a positive operator-specific cost to the sum of child costs.
These latter weights are configured estimates, not measured clock cycles.

Define D(C) as the minimum cost over the finite derivation trees rooted
at C. A tree with a repeated class along a root-to-leaf path can replace
the outer occurrence by the inner derivation of that same class.
All four objectives are monotone in each child and strictly exceed each
child. Repeating this operation cannot increase the cost and removes
nodes. Therefore whenever a finite optimum exists, there is an optimum
with no repeated class along a path, of height at most V for V classes.

`compute-extraction-costs` initializes each class to the finite sentinel
1e12, with no representative. A pass scans every node whose children
already have finite costs and decreases its class cost if the candidate
is smaller. Each recorded cost below the sentinel is achieved by some
finite derivation; no scan can invent a smaller unattainable value.
After k complete passes all derivations of height at most k are covered,
regardless of hash-table iteration order: the previous pass's values
are upper bounds for the necessary children. Mutating costs in place can
only help. The V-height bound establishes cost convergence within V
passes for derivations whose actual cost is below the sentinel; the code
allows at most 2V passes and exits early when nothing changes.

There is no guarantee for a valid minimum at or above 1e12; it is
represented identically to an unreachable class. Nor does the recurrence
certify the semantic soundness of supplied rewrite rules or guarantee
global optimality beyond the current e-graph. For constant-fold
analysis, extraction explicitly rebuilds and rejects contradictory
constant facts before selecting a term.

## Deterministic selection and the selected DAG

After relaxation, the code sorts finite classes by cost, using numeric
class identifier only to break equal-cost processing order. Every selected
optimal node has children of strictly smaller cost, independent of
whether its class participates in cycles in the original e-graph. The
ascending order therefore supplies finalized child keys and excludes
selected cycles without traversing an ancestor stack.

For equal-cost candidate nodes, use the printed operator followed by the
ordered child structural keys. The ordering is lexicographic, with a
shorter equal-prefix child list preceding a longer list. A key is an
immutable DAG of cons cells; it does not contain a copied expanded tree.
Under additive objectives each chosen child has minimum cost, so this
compositional tie-break chooses among locally minimum-cost derivations.
Under the max-based AST-depth objective it still selects a deterministic
minimum-depth result but does not promise the globally lexicographically
smallest tree among every minimum-depth variant: a nonminimal shallow
child can remain below a dominating deep sibling and tie the root depth.
This distinction is intentional and should not be hidden by an
unqualified canonicalization claim.

## Exact lexicographic comparison of shared keys

`extraction-key-order` returns -1, 0 or 1 plus a diagnostic count of
uncached key-pair visits. Its work stack contains three kinds of tasks:

1. Compare two keys. Identity or a previously proved-equal identity pair
   requires no descent. Otherwise compare operator strings. If different,
   that result settles the ordering. If equal, schedule a remember task
   after a child-list comparison.
2. Compare ordered child-list suffixes. If one list ends first, its key
   is smaller. If neither ends, schedule the suffix comparison beneath
   the next child comparison, preserving depth-first left-to-right order.
3. Remember an equal identity pair only after all child comparisons and
   suffix checks have returned without a difference.

By induction on key height, a successful child comparison is equality
only if the corresponding unfolded subtree strings and arities match.
The remember task therefore cannot mark a merely visited or partially
checked pair equal. Memoized equality skips only comparisons that would
return zero. A first difference ends the entire traversal because every
preceding position has already been proved equal. This establishes
equivalence to ordinary recursive lexicographic comparison of expanded
finite trees, without actually materializing them.

For one comparison, let P be the distinct nonidentical identity pairs
examined and A the sum of aligned child-list lengths examined at those
pairs. Excluding operator string lengths and hash-table implementation
cost, the work is O(P+A) expected with O(P+A) worst-case pending tasks
and memo storage bounded by O(P). Counting P alone would omit scanning
very wide child lists. A comparison of two structurally equal shared
binary chains can visit O(depth) pairs instead of expanding a number of
tree occurrences exponential in depth. This is a local bound for a single
pair comparison, not a claim that every extraction is globally linear.

## Cost and allocation bounds are different

The chosen key DAG can be small while the output tree is large. The
[separate output-size certificate](extraction-output-bound.md) traverses
only reachable selected representatives, counting each child occurrence
even when it refers to the same class. It rejects before materialization
when the configured positive node budget is exceeded. On a successful
certificate the iterative materializer visits each expanded occurrence
once, restoring argument order on its result stack and producing
independent mutable list occurrences.

Let M be total scanned e-nodes and E total child occurrences across
them. Cost relaxation takes O(V(M+E)) worst-case scans under the
height bound, ignoring canonical-class lookup and integer arithmetic.
Sorting finite classes takes O(V log V); canonical tie selection adds
the sum of the actual key comparison costs, not a fixed constant.
Checking the selected reachable graph costs O(Vr+Er+Vr log Vr), then
materialization costs O(N) for the accepted expanded node count N.
No claim is made that saturation itself is polynomial or that all
phases are stack safe.

## Reproducible evidence

Run the native suite as described in the [README](../README.md).
The extraction suite includes exact shared-tree sizes, deterministic
small lexicographic controls and deep unary inputs inspected iteratively.
The bounded shared-prefix comparison fixture at depth 26 completes
with 29 distinct uncached pair visits; a depth-12,000 comparison
also produces the exact expected order. Earlier output controls
check that a depth-40 shared graph is rejected before allocating the
expanded output and that repeated children become separate AST
occurrences. These establish the stated scoped contracts, not a
production wall-clock speedup or exhaustive proof of every rewrite.
