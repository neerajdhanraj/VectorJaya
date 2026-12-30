# VectorJaya 2.0.0

- Fixed row-wise (`vectorized = FALSE`) evaluation, which stopped with
  "'seq_len(n)' is not a function" for single- and multi-objective problems
  and for lists of constraint functions, and also failed with `parallel = TRUE`.
- Released under the MIT License.
- Introduces `jaya()` as the main interface for unconstrained, penalty-based,
  feasibility-first, and hybrid single-objective optimization.
- Adds population-level objective and constraint evaluation.
- Adds `jaya_multi()` for vectorized multi-objective optimization and
  non-dominated archive management.
- Adds `jaya_asktell()` for external simulation and experimental workflows.
- Adds clipping and reflection bound repair, optional problem-specific repair,
  equality tolerances, violation scaling, and best-feasible preservation.
- Includes the 20 single-objective benchmark definitions, two multi-objective
  examples, and three constrained case studies used in the accompanying work.
