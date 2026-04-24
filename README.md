# Bracketing (Scala)

A uni assignment comparing recursive vs dynamic programming solutions to a bracketing problem. Written locally and uploaded here.

## The problem

You have a string of letters (A, B, C) and a binary operation table. You need to figure out if you can bracket the string (like `(A(BB))A`) to produce a target value, and how many ways you can do it.

The operation table:

|   | A | B | C |
|---|---|---|---|
| **A** | B | B | A |
| **B** | C | B | A |
| **C** | A | C | C |

## Approaches

| Flag | What it does | Complexity |
|---|---|---|
| `-PossibleRec` | Recursive — can it bracket to each value? | O(7ⁿ) |
| `-NumberRec` | Recursive — how many ways? | O(7ⁿ) |
| `-TabulatePoss` | DP version of PossibleRec | O(n³) |
| `-TabulateWays` | DP version of NumberRec | O(n³) |

The DP version is way faster — the recursive one took about 80 seconds on a 12-char input, DP did it in under 9.

Note: `-TabulateWays` overflows an Int for inputs longer than ~20 characters (the counts grow like Catalan numbers).

## Running

```bash
scala brack.scala -PossibleRec ABBA
scala brack.scala -NumberRec ABBA
scala brack.scala -TabulatePoss ABBA
scala brack.scala -TabulateWays ABBA
```
