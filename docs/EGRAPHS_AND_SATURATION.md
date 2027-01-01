# Equality Saturation and E-Graph Kernel

Equality saturation is a program optimization technique that circumvents the destructive nature of traditional term rewriting. In classical compilers, applying an optimization rewrite rule (such as replacing $x \times 2$ with $x \ll 1$) permanently discards the original expression. If a later optimization pass requires the original multiplication structure to enable loop vectorization or constant factoring, the opportunity is permanently lost (the phase ordering problem).

Athanor solves this by evaluating all rewrites simultaneously into a compact data structure called an Equivalence Graph (E-Graph).

## 1. Mathematical Formalism

An E-Graph $\mathcal{G} = (\mathcal{C}, \mathcal{U}, \mathcal{H})$ consists of:
1. A set of equivalence classes $\mathcal{C} = \{c_1, c_2, \dots, c_m\}$.
2. A disjoint-set union-find partition $\mathcal{U}$ mapping each element $i \in \mathbb{N}$ to its canonical root class identifier $\text{find}(i) \in \mathcal{C}$.
3. A hash-consing map $\mathcal{H}: \text{ENode} \to \mathcal{C}$ mapping canonical equivalence nodes to equivalence classes.

An **equivalence node** (e-node) $n = f(c_1, c_2, \dots, c_k)$ represents an operator or terminal $f$ whose arguments are equivalence class identifiers $c_i \in \mathcal{C}$ rather than raw AST terms.

An **equivalence class** (e-class) $c = \{n_1, n_2, \dots, n_p\}$ represents a set of e-nodes that are provably equivalent under the equational theory.

### Congruence Invariant
The fundamental invariant of an E-Graph is congruence closure:
$$\forall f, \quad \left( \bigwedge_{i=1}^k c_i \equiv c'_i \right) \implies f(c_1, \dots, c_k) \equiv f(c'_1, \dots, c'_k)$$
If two e-nodes have identical operators and pairwise equivalent children, their containing equivalence classes must be merged.

## 2. Deferred Rebuilding Architecture

In traditional congruence closure algorithms (such as Nelson-Oppen or Downey-Sethi-Tarjan), restoring congruence closure eagerly after every individual union operation incurs high overhead.

Athanor adopts the deferred rebuilding strategy pioneered by Willsey et al.:
1. **Read-Only Matching Phase**: Rewrite rules match against the e-graph in its current canonical state, queuing required equality unions in a match list.
2. **Batch Union Phase**: Queued unions are enacted in the disjoint-set structure, recording modified classes into an upward repair worklist.
3. **Rebuilding Phase (`egraph-rebuild`)**: The worklist is drained. For each modified class:
   - Canonical child pointers of all referencing parent e-nodes are updated.
   - Hash-consing tables are refreshed.
   - Congruent parent e-nodes are detected and their classes merged recursively until a fixed point is reached.

```mermaid
sequenceDiagram
    participant Driver as Saturation Loop
    participant Matcher as Pattern Matcher
    participant EGraph as E-Graph State
    participant UF as Union-Find
    participant Rebuilder as Invariant Rebuilder

    Driver->>Matcher: Find all rule matches
    Matcher->>EGraph: Query e-classes & e-nodes
    EGraph-->>Matcher: Active matches list
    Matcher-->>Driver: Return queued substitutions
    loop For each match (LHS ~> RHS)
        Driver->>EGraph: Apply RHS substitution
        Driver->>UF: Merge LHS class with RHS class
    end
    Driver->>Rebuilder: Invoke egraph-rebuild
    Rebuilder->>UF: Canonicalize parent pointers
    Rebuilder->>EGraph: Deduplicate congruent nodes
    Rebuilder-->>Driver: Congruence closure restored
```

## 3. E-Class Analyses and Lattices

An E-Class Analysis decorates every equivalence class with domain-specific metadata drawn from a semi-lattice $(L, \sqcup, \top, \bot)$.

The protocol defines three core generic operations:
- `analysis-make(analysis, enode, egraph)`: Compute initial lattice element for a newly allocated e-node based on operator semantics and child class data.
- `analysis-join(analysis, data1, data2)`: Join operator $\sqcup$ merging analysis data when two equivalence classes are unified.
- `analysis-modify(analysis, eclass, egraph)`: Analysis hook that may perform semantic constant propagation, class mergers, or trigger conditional rewrites.

### Constant Folding Analysis
Athanor implements compile-time arithmetic constant propagation as a first-class analysis pass:
- If all arguments to an arithmetic operator e-node are known constants, `analysis-make` evaluates the operation immediately in Common Lisp.
- `analysis-modify` injects the evaluated literal node into the equivalence class, guaranteeing that constant folding occurs monotonically without requiring separate AST traversal passes.

## 4. AST Extraction Under Cost Models

Once the e-graph has reached saturation (no new equivalence unions discovered) or hit iteration/node limits, an optimal concrete AST is extracted using dynamic programming:

$$\text{Cost}(c) = \min_{n \in c} \left( \text{NodeCost}(n) + \sum_{c_i \in \text{children}(n)} \text{Cost}(c_i) \right)$$

Athanor provides four standard cost models:
1. `:ast-size`: Minimizes total syntactic node count (favoring compact mathematical terms).
2. `:ast-depth`: Minimizes AST tree depth (maximizing parallel evaluation opportunities).
3. `:latency`: Minimizes hardware execution latency in CPU clock cycles based on elementary operator execution profiles (shifts = 1 cycle, multiply = 3 cycles, divide = 15 cycles, transcendentals = 30 cycles, tensor matmul = 100 cycles, fused BLAS GEMM = 50 cycles).
4. `:gpu-fused`: Penalizes memory roundtrips between un-fused array kernels, favoring composite BLAS and fused elementwise operations.

### Analysis closure under existing parent dependencies

A newly allocated class is dirty when an analysis is installed, even if no
rewrite has yet merged any classes. Its modification hook can materialize a
literal representative. When two classes are merged, parents of both former
classes become dirty: a previously unknown operand may now have a known
constant. For a dirty canonical class, re-evaluate each representative from
its canonical child facts and join with the prior fact, then run the
modification hook. A changed fact queues its reverse dependencies. Rebuild
continues through the structural hash collisions and analysis worklist
until both are empty.

For the constant-folding fragment with consistent equalities, each class
moves from unknown to a known value at most once before class unions; each
such fact wakes its direct parents, including already-existing parents.
Shared child occurrences retain their multiplicity in the arithmetic
operation while the reverse dependency can be deduplicated. This is an
analysis fixed-point guarantee for the tested fragment, not a proof that
arbitrary user-defined equations, partial arithmetic, or floating-point
rewrites are mathematically sound. Division by zero remains unknown.

The native regression covers initial literal materialization without
rewrite merges, 33 independently computed signed integer substitutions
through two existing parent levels, and a 20-stage shared-child chain
whose values double from 1 to 2^20. It checks canonical structural and
reverse indexes after propagation, plus the undefined division control.
No timing or complete abstract-interpretation convergence claim is made.
