# The fast algorithms are compared against straightforward reference implementations

test_that("compare_ranks matches the pairwise definition", {
    naive <- function(x, y) {
        res <- c(concordant = 0, discordant = 0, ties = 0, left = 0, right = 0)
        for (i in seq_along(x)) {
            for (j in seq_along(x)) {
                if (i >= j) next
                dx <- sign(x[i] - x[j])
                dy <- sign(y[i] - y[j])
                type <- if (dx != 0 && dx == dy) {
                    "concordant"
                } else if (dx != 0 && dy != 0) {
                    "discordant"
                } else if (dx == 0 && dy == 0) {
                    "ties"
                } else if (dx == 0) {
                    "left"
                } else {
                    "right"
                }
                res[type] <- res[type] + 1
            }
        }
        as.list(res)
    }
    set.seed(1)
    for (r in seq_len(100)) {
        n <- sample(0:30, 1)
        x <- sample(1:5, n, replace = TRUE)
        y <- if (r %% 2 == 0) sample(1:5, n, replace = TRUE) else x + stats::rnorm(n)
        expect_equal(compare_ranks(x, y), naive(x, y))
    }
})

test_that("positional_dominance matches the row-wise definition", {
    naive <- function(A, map, benefit) {
        n <- nrow(A)
        if (!benefit) A <- -A
        if (map) A <- t(apply(A, 1, sort, decreasing = !benefit))
        D <- matrix(0L, n, n)
        for (i in seq_len(n)) {
            for (j in seq_len(n)) {
                if (i == j) next
                cols <- if (map) seq_len(ncol(A)) else seq_len(n)[-c(i, j)]
                D[i, j] <- as.integer(all(A[i, cols] <= A[j, cols]))
            }
        }
        D
    }
    set.seed(2)
    for (r in seq_len(20)) {
        n <- sample(2:12, 1)
        A <- matrix(sample(0:3, n * n, replace = TRUE), n, n)
        for (map in c(FALSE, TRUE)) {
            for (benefit in c(FALSE, TRUE)) {
                expect_equal(positional_dominance(A, map = map, benefit = benefit), naive(A, map, benefit))
            }
        }
    }
    B <- matrix(sample(0:3, 6 * 4, replace = TRUE), 6, 4)
    expect_equal(positional_dominance(B, type = "two-mode", map = TRUE), naive(B, TRUE, TRUE))
})

test_that("majorization_gap matches the definition of corrected degrees", {
    naive_gap <- function(deg) {
        n <- length(deg)
        d <- sort(deg, decreasing = TRUE)
        cor <- vapply(seq_len(n), function(k) {
            sum(d[seq_len(k - 1)] >= (k - 1)) + sum(d[seq_len(n) > k] >= k)
        }, numeric(1))
        gap <- cor - d
        0.5 * sum(gap[gap >= 0])
    }
    set.seed(3)
    for (r in seq_len(30)) {
        g <- igraph::sample_gnp(sample(2:40, 1), stats::runif(1, 0.05, 0.6))
        comps <- igraph::components(g)
        expected <- sum(vapply(seq_len(comps$no), function(i) {
            naive_gap(igraph::degree(igraph::induced_subgraph(g, comps$membership == i)))
        }, numeric(1)))
        expect_equal(suppressWarnings(majorization_gap(g, norm = FALSE)), expected)
    }
})

test_that("swan_combinatory loss sequences match repeated vertex deletion", {
    set.seed(4)
    g <- igraph::sample_gnp(40, 0.06)
    tot <- connected_pairs(g)
    naive_loss <- function(ord) {
        vapply(seq_along(ord), function(i) {
            tot - connected_pairs(igraph::delete_vertices(g, ord[seq_len(i)]))
        }, numeric(1))
    }
    adj <- lapply(igraph::as_adj_list(g), function(x) as.integer(x) - 1L)
    for (r in seq_len(10)) {
        ord <- sample(igraph::vcount(g))
        expect_equal(connectivityLoss(adj, ord - 1L, tot), naive_loss(ord))
    }
    res <- swan_combinatory(g, 2)
    expect_equal(res[, 2], naive_loss(rev(order(igraph::betweenness(g)))) / tot)
    expect_equal(res[, 3], naive_loss(rev(order(igraph::degree(g)))) / tot)
})

test_that("network flow dependencies match pairwise maximum flows", {
    naive_flows <- function(g) {
        n <- igraph::vcount(g)
        flow <- matrix(0, n, n)
        for (s in seq_len(n)) {
            for (t in seq_len(n)) {
                if (s != t) flow[s, t] <- igraph::max_flow(g, s, t)$value
            }
        }
        flow
    }
    set.seed(5)
    for (r in seq_len(20)) {
        g <- igraph::sample_gnp(sample(1:14, 1), stats::runif(1, 0.1, 0.7))
        expect_equal(pair_flows(g), naive_flows(g))
    }
    g <- igraph::make_graph("Zachary")
    expect_equal(pair_flows(g), naive_flows(g))
})
