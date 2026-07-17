# Twenty single-objective benchmark functions used in the VectorJaya study.
# Each row-wise function receives a numeric vector. `vectorized` receives a
# matrix and returns one value per row.

vectorjaya_benchmarks <- function(dimension = 10L) {
  dimension <- as.integer(dimension)
  if (dimension < 2L) {
    stop("`dimension` must be at least 2.")
  }

  make_case <- function(name, family, lower, upper, rowwise, vectorized) {
    list(
      name = name,
      family = family,
      n_var = length(lower),
      lower = lower,
      upper = upper,
      rowwise = rowwise,
      vectorized = vectorized
    )
  }

  d <- dimension
  cases <- list(
    make_case(
      "Sphere", "Smooth/unimodal", rep(-5, d), rep(5, d),
      function(x) sum(x^2),
      function(X) rowSums(X^2)
    ),
    make_case(
      "High-conditioned ellipsoid", "Smooth/unimodal",
      rep(-3, d), rep(3, d),
      function(x) sum(10^(6 * (seq_along(x) - 1) /
                             (length(x) - 1)) * x^2),
      function(X) {
        w <- 10^(6 * (seq_len(ncol(X)) - 1) / (ncol(X) - 1))
        rowSums(sweep(X^2, 2, w, `*`))
      }
    ),
    make_case(
      "Sum squares", "Smooth/unimodal", rep(-5, d), rep(5, d),
      function(x) sum(seq_along(x) * x^2),
      function(X) rowSums(sweep(X^2, 2, seq_len(ncol(X)), `*`))
    ),
    make_case(
      "Zakharov", "Smooth/unimodal", rep(-5, d), rep(5, d),
      function(x) {
        s <- sum(0.5 * seq_along(x) * x)
        sum(x^2) + s^2 + s^4
      },
      function(X) {
        s <- as.numeric(X %*% (0.5 * seq_len(ncol(X))))
        rowSums(X^2) + s^2 + s^4
      }
    ),
    make_case(
      "Rosenbrock", "Smooth/unimodal", rep(-2, d), rep(2, d),
      function(x) sum(100 * (x[-1] - x[-length(x)]^2)^2 +
                        (1 - x[-length(x)])^2),
      function(X) {
        rowSums(100 * (X[, -1, drop = FALSE] -
                         X[, -ncol(X), drop = FALSE]^2)^2 +
                  (1 - X[, -ncol(X), drop = FALSE])^2)
      }
    ),
    make_case(
      "Dixon-Price", "Smooth/unimodal", rep(-3, d), rep(3, d),
      function(x) {
        (x[1] - 1)^2 +
          sum(seq.int(2, length(x)) *
                (2 * x[-1]^2 - x[-length(x)])^2)
      },
      function(X) {
        first <- (X[, 1] - 1)^2
        rest <- sweep(
          (2 * X[, -1, drop = FALSE]^2 -
             X[, -ncol(X), drop = FALSE])^2,
          2, seq.int(2, ncol(X)), `*`
        )
        first + rowSums(rest)
      }
    ),
    make_case(
      "Bent cigar", "Smooth/unimodal", rep(-3, d), rep(3, d),
      function(x) x[1]^2 + 1e6 * sum(x[-1]^2),
      function(X) X[, 1]^2 + 1e6 * rowSums(X[, -1, drop = FALSE]^2)
    ),
    make_case(
      "Discus", "Smooth/unimodal", rep(-3, d), rep(3, d),
      function(x) 1e6 * x[1]^2 + sum(x[-1]^2),
      function(X) 1e6 * X[, 1]^2 + rowSums(X[, -1, drop = FALSE]^2)
    ),
    make_case(
      "Rastrigin", "Multimodal regular",
      rep(-5.12, d), rep(5.12, d),
      function(x) 10 * length(x) + sum(x^2 - 10 * cos(2 * pi * x)),
      function(X) 10 * ncol(X) +
        rowSums(X^2 - 10 * cos(2 * pi * X))
    ),
    make_case(
      "Ackley", "Multimodal regular", rep(-5, d), rep(5, d),
      function(x) {
        -20 * exp(-0.2 * sqrt(mean(x^2))) -
          exp(mean(cos(2 * pi * x))) + 20 + exp(1)
      },
      function(X) {
        -20 * exp(-0.2 * sqrt(rowMeans(X^2))) -
          exp(rowMeans(cos(2 * pi * X))) + 20 + exp(1)
      }
    ),
    make_case(
      "Griewank", "Multimodal regular", rep(-20, d), rep(20, d),
      function(x) 1 + sum(x^2) / 4000 -
        prod(cos(x / sqrt(seq_along(x)))),
      function(X) 1 + rowSums(X^2) / 4000 -
        apply(cos(sweep(X, 2, sqrt(seq_len(ncol(X))), `/`)), 1, prod)
    ),
    make_case(
      "Schwefel", "Multimodal regular", rep(-500, d), rep(500, d),
      function(x) 418.9829 * length(x) -
        sum(x * sin(sqrt(abs(x)))),
      function(X) 418.9829 * ncol(X) -
        rowSums(X * sin(sqrt(abs(X))))
    ),
    make_case(
      "Levy", "Multimodal regular", rep(-10, d), rep(10, d),
      function(x) {
        w <- 1 + (x - 1) / 4
        sin(pi * w[1])^2 +
          sum((w[-length(w)] - 1)^2 *
                (1 + 10 * sin(pi * w[-length(w)] + 1)^2)) +
          (w[length(w)] - 1)^2 *
            (1 + sin(2 * pi * w[length(w)])^2)
      },
      function(X) {
        W <- 1 + (X - 1) / 4
        first <- sin(pi * W[, 1])^2
        middle <- rowSums(
          (W[, -ncol(W), drop = FALSE] - 1)^2 *
            (1 + 10 * sin(pi * W[, -ncol(W), drop = FALSE] + 1)^2)
        )
        last <- (W[, ncol(W)] - 1)^2 *
          (1 + sin(2 * pi * W[, ncol(W)])^2)
        first + middle + last
      }
    ),
    make_case(
      "Styblinski-Tang", "Multimodal regular", rep(-5, d), rep(5, d),
      function(x) 0.5 * sum(x^4 - 16 * x^2 + 5 * x),
      function(X) 0.5 * rowSums(X^4 - 16 * X^2 + 5 * X)
    ),
    make_case(
      "Alpine-1", "Multimodal regular", rep(-10, d), rep(10, d),
      function(x) sum(abs(x * sin(x) + 0.1 * x)),
      function(X) rowSums(abs(X * sin(X) + 0.1 * X))
    ),
    make_case(
      "Weierstrass", "Multimodal regular", rep(-0.5, d), rep(0.5, d),
      function(x) {
        a <- 0.5
        b <- 3
        k <- 0:20
        sum(vapply(x, function(z) {
          sum(a^k * cos(2 * pi * b^k * (z + 0.5)))
        }, numeric(1))) -
          length(x) * sum(a^k * cos(pi * b^k))
      },
      function(X) {
        a <- 0.5
        b <- 3
        k <- 0:20
        out <- numeric(nrow(X))
        for (kk in k) {
          out <- out + rowSums(
            a^kk * cos(2 * pi * b^kk * (X + 0.5))
          )
        }
        out - ncol(X) * sum(a^k * cos(pi * b^k))
      }
    ),
    make_case(
      "Schaffer F7", "Multimodal regular", c(-100, -100), c(100, 100),
      function(x) {
        s <- sqrt(x[1]^2 + x[2]^2)
        sqrt(s) * (sin(50 * s^0.2)^2 + 1)
      },
      function(X) {
        s <- sqrt(X[, 1]^2 + X[, 2]^2)
        sqrt(s) * (sin(50 * s^0.2)^2 + 1)
      }
    ),
    make_case(
      "Michalewicz", "Rugged/deceptive", rep(0, d), rep(pi, d),
      function(x) -sum(sin(x) *
        sin(seq_along(x) * x^2 / pi)^(20)),
      function(X) -rowSums(sin(X) *
        sin(sweep(X^2, 2, seq_len(ncol(X)), `*`) / pi)^20)
    ),
    make_case(
      "Eggholder", "Rugged/deceptive",
      c(-512, -512), c(512, 512),
      function(x) {
        -(x[2] + 47) * sin(sqrt(abs(x[1] / 2 + x[2] + 47))) -
          x[1] * sin(sqrt(abs(x[1] - x[2] - 47)))
      },
      function(X) {
        -(X[, 2] + 47) *
          sin(sqrt(abs(X[, 1] / 2 + X[, 2] + 47))) -
          X[, 1] * sin(sqrt(abs(X[, 1] - X[, 2] - 47)))
      }
    ),
    make_case(
      "Holder table", "Rugged/deceptive", c(-10, -10), c(10, 10),
      function(x) -abs(sin(x[1]) * cos(x[2]) *
        exp(abs(1 - sqrt(sum(x^2)) / pi))),
      function(X) -abs(sin(X[, 1]) * cos(X[, 2]) *
        exp(abs(1 - sqrt(rowSums(X^2)) / pi)))
    )
  )

  names(cases) <- vapply(cases, `[[`, character(1), "name")
  cases
}
