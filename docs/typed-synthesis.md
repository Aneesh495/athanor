# Typed observational equivalence in bottom-up synthesis

The grammar is a context-free set of productions A -> op(A1,...,Ak),
where A denotes a nonterminal (a syntactic language, not a runtime
Common Lisp type). A term is a valid result only if it has a derivation
from the selected start symbol, which defaults to the arithmetic
grammar's expr nonterminal.

For a fixed finite list of input environments E, associate each term t
with the ordered evaluation signature (eval(t,e) for e in E). Inside a
single nonterminal, two terms of the same signature can share a sample
representative when the supported pure operators are extensional on these
observations. However, identical signatures do not imply that a term
belongs to a different nonterminal's language. The pruning key must
therefore include the nonterminal. Otherwise a terminal useful in the
left operand language can suppress the only terminal derivable in the
right operand language, which loses valid parent derivations.

The synthesizer stores one observational-equivalence table and one bank
of terms per nonterminal. Terminal productions seed their own banks.
For depth d, each production enumerates child tuples using completed
banks from prior depths; novel signatures are staged with the actual
left-hand side and committed after the full level. The first retained
representative has no greater derivation depth than a later equivalent
representative in that nonterminal. Only a start-symbol representative is
eligible to satisfy the final examples. The algorithm does not claim
minimum weighted cost: it still enumerates by bounded derivation depth.

Numeric signatures are compared structurally with Common Lisp EQUAL
over a list of observations. In particular, integer 1 and floating
1.0 are not collapsed: an integer-only operation such as ASH distinguishes
them. EQUALP on the earlier vector key ignored this type distinction.

For example, seed -> 2, middle -> lognot(seed), expr -> abs(middle)
admits (abs (lognot 2)) at depth three. A bank that incorrectly files
middle terms under expr cannot construct that derivation. The native test
suite checks this and a finite family with literals 0 through 4, two
nonterminals with identical observations, a non-start terminal that happens
to satisfy the examples, an explicit alternate start symbol, and integer
versus floating operand controls. The existing finite arithmetic and
CEGIS tests still run. This preserves grammar-level sample completeness
within the bounded pure evaluator, not a proof of unrestricted program
equivalence or unbounded search; Cartesian products may remain exponential.
