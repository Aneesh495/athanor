# Exact finite rational jets

Standalone Common Lisp study of formal series Q[t]/(t^(n+1)), with an explicit
known order 0..256. It does not evaluate arbitrary expressions or alter
Athanor's existing synthesis, optimization, code generation or numerical
runtime. Native rational coefficients remain exact, and immutable snapshots
preserve the finite mathematical value.

Run `sbcl --script math/test-finite-jet.lisp`. The independent finite oracle
enumerates all 125 coefficient vectors over {-2,-1,0,1,2} and all 15,625
ordered products. Reciprocal uses a coefficient recurrence, power uses
repeated squaring, and a derivative explicitly loses one known coefficient.
Unknown coefficients are rejected, not silently interpreted as zero.

## Higher-order construction and witnesses

Composition requires a zero inner constant, because omitted outer
coefficients could otherwise affect known powers. Reversion requires nonzero
linear term and order 1..32; both inverse compositions are checked and the
independent Lagrange coefficient formula validates 100 finite examples.
Taylor translation is only for a fully supplied finite polynomial, not an
unknown truncated series. A normalized finite Padé approximation solves an
exact rational system, rejects singular/nonunique cases and checks every
coefficient of the residual through the declared order. It does not assert
equality outside that finite coefficient range.

## Detached replay and isolated source

```sh
sbcl --script math/jet-cli.lisp demo-reversion > reversion.txt
sbcl --script math/jet-cli.lisp demo-pade > pade.txt
sbcl --script math/jet-cli.lisp verify reversion.txt
sbcl --script math/jet-cli.lisp verify pade.txt
python3 tools/package_finite_jet_study.py finite-jet-study.tar
```

Canonical bounded text includes exact rational coefficients and witnesses. It
does not invoke a Lisp reader on the input. Replaying verifies the supplied
finite identities, not external provenance. The independent hard acceptance
checks the order-32 Catalan reversion, diagonal 16/16 exponential Padé against
the closed-form rational coefficients, and all 257 binomial coefficients of
(1+t)^256. Observed times are reported, not thresholds.

The isolated deterministic USTAR contains the standalone mathematical files,
original license and this guide. It runs tests and both detached CLI receipts
out of the original checkout on native SBCL. No external dependencies beyond
the Common Lisp implementation are required for this artifact.
