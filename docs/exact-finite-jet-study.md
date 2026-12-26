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
