# cxdef1 handoff

Compared: 3/11 numbered items. Equal: 3. Fixed: 0 runtime behaviors. Left: 8.

Items 1–3 no longer differ on the refreshed prebuilt runtime; focused GNU `.gnu` and parity rows pass. Item 3 covers wide-image counted literal search, its adjacent success and ordinary-table cases, and a wrong-type error.

Next: item 4, `regexp-class-pattern-cache`. Reproduce the 20-entry cache behavior, inspect `nlre` cache code against GNU `search.c:compile_pattern`, then fix or split the cache key/lifetime change into measured steps.

Callgrind is available; the earlier `measure-ir.sh` attempt failed because `gelc` GUI `.elc` sidecars were missing. Refreshed setup also logs a `memcheck` startup warning.
