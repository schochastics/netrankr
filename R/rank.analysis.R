#' @title Probabilistic centrality rankings
#' @description  Performs a complete and exact rank analysis of a given partial ranking.
#' This includes rank probabilities, relative rank probabilities and expected ranks.
#'
#' @importFrom Rcpp evalCpp
#' @useDynLib netrankr, .registration = TRUE
#'
#' @param P A partial ranking as matrix object calculated with [neighborhood_inclusion]
#'    or [positional_dominance].
#' @param only.results Logical. return only results (default) or additionally
#'     the ideal tree and lattice if \code{FALSE}.
#' @param verbose Logical. should diagnostics be printed. Defaults to \code{FALSE}.
#' @param force Logical. If \code{FALSE} (default), stops the analysis if the partial
#'     ranking has more than 40 elements and less than 0.4 comparable pairs.
#'     Only change if you know what you are doing.
#' @details The function derives rank probabilities from a given partial ranking
#' (for instance returned by [neighborhood_inclusion] or [positional_dominance]). This includes the
#' calculation of expected ranks, (relative) rank probabilities and the number of possible rankings.
#'  Note that the set of rankings grows exponentially in the number of elements and the exact
#'  calculation becomes infeasible quite quickly and approximations need to be used.
#'  See `vignette("benchmarks")` for guidelines and [approx_rank_relative],
#'  [approx_rank_expected], and [mcmc_rank_prob] for approximative methods.
#' @return
#' \item{lin.ext}{Number of possible rankings that extend `P`.}
#' \item{mse}{Array giving the equivalence classes of `P`.}
#' \item{rank.prob}{Matrix containing rank probabilities: \code{rank.prob[u,k]} is the probability that u has rank k.}
#' \item{relative.rank}{Matrix containing relative rank probabilities: \code{relative.rank[u,v]} is the probability that u is ranked lower than v.}
#' \item{expected.rank}{Expected ranks of nodes in any centrality ranking.}
#' \item{rank.spread}{Standard deviation of the ranking probabilities.}
#' \item{topo.order}{Random ranking used to build the lattice of ideals (if \code{only.results = FALSE}).}
#' \item{tree}{Adjacency list (incoming) of the tree of ideals (if \code{only.results = FALSE}).}
#' \item{lattice}{Adjacency list (incoming) of the lattice of ideals (if \code{only.results = FALSE}).}
#' \item{ideals}{List of order ideals (if \code{only.results = FALSE}).}
#' In all cases, higher numerical ranks imply a higher position in the ranking. That is,
#' the lowest ranked node has rank 1.
#' @author David Schoch, Julian Müller
#' @references De Loof, K. 2009. Efficient computation of rank probabilities in posets.
#' *Phd thesis*, Ghent University.
#'
#' De Loof, K., De Meyer, H. and De Baets, B., 2006. Exploiting the
#' lattice of ideals representation of a poset. *Fundamenta Informaticae*, 71(2,3):309-321.
#'
#' @seealso [approx_rank_relative], [approx_rank_expected], [mcmc_rank_prob]
#' @examples
#' P <- matrix(c(0, 0, 1, 1, 1, 0, 0, 0, 1, 0, 0, 0, 0, 0, 1, rep(0, 10)), 5, 5, byrow = TRUE)
#' P
#' res <- exact_rank_prob(P)
#'
#' # a warning is displayed if only one ranking is possible
#' tg <- threshold_graph(20, 0.2)
#' P <- neighborhood_inclusion(tg)
#' res <- exact_rank_prob(P)
#' @export
exact_rank_prob <- function(P, only.results = TRUE, verbose = FALSE, force = FALSE) {
    P <- check_partial_order(P)
    # exact_rank_prob only works with small matrices, so a dense matrix is fine
    P <- as.matrix(P)
    if (is.null(rownames(P)) && is.null(colnames(P))) {
        rownames(P) <- colnames(P) <- paste0("V", seq_len(nrow(P)))
    }
    node_names <- rownames(P)
    n_full <- nrow(P)
    # Equivalence classes ------------------------------------------------
    reduced <- collapse_mse(P)
    MSE <- reduced$mse

    # check for linear order ---------------------------------------------
    comp_pairs <- comparable_pairs(reduced$P)
    if (comp_pairs == 1) {
        warning("P is already a ranking.\nExpected Ranks correspond to the only possible ranking.")
        expected <- rank(colSums(P), ties.method = "max")
        rank_prob <- matrix(0, n_full, n_full)
        rank_prob[cbind(seq_len(n_full), expected)] <- 1
        relative <- P
        relative[relative == t(relative)] <- 0
        return(new_netrankr_full(
            lin.ext = 1, mse = MSE, rank.prob = rank_prob, relative.rank = relative,
            expected.rank = expected, rank.spread = rep(0, n_full), node_names = node_names
        ))
    }

    P <- reduced$P
    nElem <- nrow(P)
    # sanity check if applicable ------------------------------------------------
    if (nElem > 40 && comp_pairs < 0.4 && !force) {
        stop("Input data too big. Use approximations or set `force=TRUE` if you know what you are doing")
    }
    # Prepare Data structures---------------------
    topo.order <- as.vector(igraph::topo_sort(igraph::graph_from_adjacency_matrix(P, "directed")))
    P <- P[topo.order, topo.order]
    # (0-based) predecessors and successors of each element
    ImPred <- lapply(seq_len(nElem), function(j) which(P[, j] == 1, useNames = FALSE) - 1)
    ImSucc <- lapply(seq_len(nElem), function(i) which(P[i, ] == 1, useNames = FALSE) - 1)

    report <- function(...) {
        if (verbose) print(paste(...))
    }
    report("building tree of ideals")
    tree <- treeOfIdeals(ImPred)
    nIdeals <- length(tree$label)
    report("tree of ideals built")
    Ek <- lapply(0:(nElem - 1), function(x) {
        which(tree$label == x) - 1
    })
    report("building lattice of Ideals")
    latofI <- LatticeOfIdeals(tree$child, tree$parent, Ek, nElem, nIdeals)
    report("lattice of ideals built")
    ideallist <- listingIdeals(ImSucc, nElem, nIdeals)
    report("ideals listed")
    report("No of ideals:", nIdeals)
    report("Calculating Rank Probabilities")
    res <- rankprobs(latofI, ideallist, nElem, nIdeals)
    report("No. of possible Rankings: ", res$linext)

    rp <- res$rp[order(topo.order), ]
    mrp <- res$mrp[order(topo.order), order(topo.order)]
    expected <- c(rp %*% seq_len(nElem))
    rank.spread <- sqrt(rowSums(outer(expected, seq_len(nElem), function(e, r) (r - e)^2) * rp))

    # Insert equivalent nodes again ----
    out <- new_netrankr_full(
        lin.ext = res$linext,
        mse = MSE,
        rank.prob = rp[MSE, , drop = FALSE],
        relative.rank = t(mrp[MSE, MSE, drop = FALSE]),
        expected.rank = expand_expected_relative(t(mrp), MSE),
        rank.spread = rank.spread[MSE],
        node_names = node_names
    )
    if (!only.results) {
        out$topo.order <- topo.order
        out$tree <- tree
        out$lattice <- latofI
        out$ideals <- ideallist
    }
    out
}

# assembles a netrankr_full object and names its components after the nodes
new_netrankr_full <- function(lin.ext, mse, rank.prob, relative.rank, expected.rank,
                              rank.spread, node_names) {
    dimnames(rank.prob) <- list(node_names, seq_len(ncol(rank.prob)))
    dimnames(relative.rank) <- list(node_names, node_names)
    names(expected.rank) <- names(rank.spread) <- node_names
    res <- list(
        lin.ext = lin.ext,
        mse = mse,
        rank.prob = rank.prob,
        relative.rank = relative.rank,
        expected.rank = expected.rank,
        rank.spread = rank.spread,
        topo.order = NULL,
        tree = NULL,
        lattice = NULL,
        ideals = NULL
    )
    class(res) <- "netrankr_full"
    res
}
