# Mock data ----


#' Simulate one continuous variable from descriptive statistics
#'
#' When the three quartiles are available, values are drawn by piecewise
#' interpolation through the quantile ladder
#' \code{(0, .25, .5, .75, 1) -> (min, p25, p50, p75, max)} (inverse-CDF
#' sampling). The positive part is interpolated in log space (locally
#' log-normal) because farm-level variables are strongly right-skewed. Exact
#' zero shares implied by the quartiles are preserved. If only mean, sd, min
#' and max are available, a moment-matched gamma (non-negative variables) or a
#' normal distribution is used. In all cases positive values are finally
#' rescaled so that the sample mean matches \code{mean}, then clipped to
#' \code{[min, max]}.
#'
#' @param n Number of values to draw.
#' @param mean,sd,min,max Reported descriptive statistics (same unit as the
#'   variable).
#' @param p25,p50,p75 Reported quartiles (same unit), or \code{NA}.
#' @param p_nonzero Share of non-zero values (0-1), or \code{NA}. Only used
#'   when the quartiles are missing and \code{min == 0}: values are zero with
#'   probability \code{1 - p_nonzero} (the lowest uniform scores) and the
#'   positive part is a gamma matched to the conditional moments
#'   \code{mean / p_nonzero} and \code{(sd^2 + mean^2) / p_nonzero - (mean / p_nonzero)^2}.
#' @param u Optional vector of \code{n} uniform scores in (0, 1). When
#'   supplied, values are obtained by inverse-CDF transformation of \code{u}
#'   (monotone in \code{u}), so that dependence between variables can be
#'   imposed through a copula. When \code{NULL}, independent draws are used.
#' @return Numeric vector of length \code{n}.
#' @noRd
.h_sim_continuous <- function(n, mean, sd, min, max,
                              p25 = NA_real_, p50 = NA_real_, p75 = NA_real_,
                              u = NULL, p_nonzero = NA_real_) {
    if (n == 0) {
        return(numeric(0))
    }
    if (!is.finite(mean) || !is.finite(min) || !is.finite(max)) {
        return(rep(NA_real_, n))
    }
    if (!is.finite(sd) || sd <= 0 || max <= min) {
        return(rep(min(max(mean, min), max), n))
    }

    u_given <- !is.null(u)
    if (u_given) u <- pmin(pmax(u, 1e-9), 1 - 1e-9) else u <- runif(n)

    if (all(is.finite(c(p25, p50, p75)))) {
        probs <- c(0, 0.25, 0.5, 0.75, 1)
        values <- cummax(c(min, p25, p50, p75, max))
        pos <- values > 0

        if (min >= 0 && sum(pos) >= 2) {
            first_pos <- which(pos)[1]
            out <- numeric(n)
            below <- rep(FALSE, n)
            if (first_pos > 1) {
                below <- u <= probs[first_pos]
                if (any(below)) {
                    out[below] <- approx(probs[seq_len(first_pos)], values[seq_len(first_pos)],
                        xout = u[below], rule = 2
                    )$y
                }
            }
            if (any(!below)) {
                out[!below] <- exp(approx(probs[pos], log(values[pos]),
                    xout = u[!below], rule = 2
                )$y)
            }
        } else if (min >= 0 && sum(pos) == 1 && mean > 0) {
            # Zero-inflated: exponential tail above the last zero quantile
            z <- max(probs[!pos])
            f <- 1 - z
            out <- numeric(n)
            tail_idx <- u > z
            if (any(tail_idx)) {
                v <- (u[tail_idx] - z) / f
                out[tail_idx] <- -(mean / f) * log(1 - pmin(v, 1 - 1e-9))
            }
        } else {
            out <- approx(probs, values, xout = u, rule = 2)$y
        }
    } else if (is.finite(p_nonzero) && p_nonzero < 1 && min == 0 && mean > 0) {
        # Zero-inflated gamma: the lowest scores give the zeros
        out <- numeric(n)
        if (p_nonzero > 0) {
            m_pos <- mean / p_nonzero
            v_pos <- (sd^2 + mean^2) / p_nonzero - m_pos^2
            pos <- u > 1 - p_nonzero
            if (any(pos)) {
                if (v_pos > 0) {
                    v <- pmin(pmax((u[pos] - (1 - p_nonzero)) / p_nonzero, 1e-9), 1 - 1e-9)
                    out[pos] <- qgamma(v, shape = m_pos^2 / v_pos, scale = v_pos / m_pos)
                } else {
                    out[pos] <- m_pos
                }
            }
        }
    } else if (min >= 0 && mean > min) {
        m <- mean - min
        out <- min + if (u_given) {
            qgamma(u, shape = (m / sd)^2, scale = sd^2 / m)
        } else {
            rgamma(n, shape = (m / sd)^2, scale = sd^2 / m)
        }
    } else {
        out <- if (u_given) qnorm(u, mean = mean, sd = sd) else rnorm(n, mean = mean, sd = sd)
    }

    # Match the reported mean, then enforce the reported range. With quartiles,
    # only the upper tail (above p75) is rescaled so the quartiles are preserved.
    cur <- base::mean(out)
    if (all(is.finite(c(p25, p50, p75))) && min >= 0 && any(out > p75)) {
        tail_idx <- out > p75
        excess <- sum(out[tail_idx] - p75)
        k <- (mean * n - sum(out[!tail_idx]) - sum(tail_idx) * p75) / excess
        out[tail_idx] <- p75 + max(k, 0) * (out[tail_idx] - p75)
    } else if (min >= 0) {
        if (cur > 0 && mean > 0) out <- out * (mean / cur)
    } else {
        out <- out + (mean - cur)
    }
    pmin(pmax(out, min), max)
}


#' Generate mock FADN data from descriptive statistics
#'
#' Handles three cases:
#'   1. General stats (no grouping) -> one block of n rows
#'   2. Stats grouped by one or more factors (e.g., farm_type, country)
#'      -> generates rows per group proportionally or with explicit counts
#'
#' @param n Total number of rows to generate.
#' @param continuous_stats Data.frame with columns: variable, mean, sd, min, max,
#'   optionally the quartiles p25, p50, p75 (used to reproduce the shape and
#'   the zero share of the distribution), optionally \code{p_nonzero}
#'   (share of non-zero values, 0-1, used for a zero-inflated gamma when
#'   the quartiles are missing), and optionally grouping columns
#'   (e.g., farm_type, country).
#' @param categorical_stats Data.frame with columns: variable, level, count,
#'   and optionally the same grouping columns.
#' @param group_cols Character vector of column names used for grouping
#'   (e.g., c("farm_type", "country")). NULL = no grouping.
#' @param group_weights Named list or data.frame defining how to split n across
#'   groups. If NULL, rows are split equally across groups.
#'   As data.frame: must contain group_cols + a "weight" or "count" column.
#' @param seed Random seed.
#' @return A data.frame.
h_generate_mock_data <- function(n = 500,
                                 continuous_stats = NULL,
                                 categorical_stats = NULL,
                                 group_cols = NULL,
                                 group_weights = NULL,
                                 seed = 42) {
    set.seed(seed)


    # --- Helper: generate one block (no grouping) ---
    generate_block <- function(n_block, cont_stats, cat_stats) {
        block <- data.frame(row_id = seq_len(n_block))

        # Continuous variables
        if (!is.null(cont_stats) && nrow(cont_stats) > 0) {
            for (i in seq_len(nrow(cont_stats))) {
                v <- cont_stats$variable[i]
                get <- function(col, default = NA_real_) {
                    if (col %in% names(cont_stats)) as.numeric(cont_stats[[col]][i]) else default
                }
                block[[v]] <- .h_sim_continuous(
                    n_block,
                    mean = get("mean"), sd = get("sd"),
                    min = get("min", -Inf), max = get("max", Inf),
                    p25 = get("p25"), p50 = get("p50"), p75 = get("p75"),
                    p_nonzero = get("p_nonzero")
                )
            }
        }

        # Categorical variables
        if (!is.null(cat_stats) && nrow(cat_stats) > 0) {
            vars <- unique(cat_stats$variable)
            for (v in vars) {
                sub <- cat_stats[cat_stats$variable == v, ]
                probs <- as.numeric(sub$count) / sum(as.numeric(sub$count))
                block[[v]] <- sample(sub$level, size = n_block, replace = TRUE, prob = probs)
            }
        }

        block$row_id <- NULL
        return(block)
    }


    # ========================================================
    # CASE 1: No grouping - general stats
    # ========================================================
    if (is.null(group_cols)) {
        return(generate_block(n, continuous_stats, categorical_stats))
    }

    # ========================================================
    # CASE 2: Grouped stats (e.g., by farm_type, country)
    # ========================================================

    # Identify unique groups from the stats themselves
    ref_stats <- if (!is.null(continuous_stats)) continuous_stats else categorical_stats
    groups_df <- unique(ref_stats[, group_cols, drop = FALSE])
    n_groups <- nrow(groups_df)

    # Determine how many rows per group
    if (is.null(group_weights)) {
        # Equal split
        base_n <- n %/% n_groups
        leftover <- n %% n_groups
        group_ns <- rep(base_n, n_groups)
        if (leftover > 0) group_ns[seq_len(leftover)] <- group_ns[seq_len(leftover)] + 1
    } else if (is.data.frame(group_weights)) {
        # Merge weights onto groups_df
        weight_col <- intersect(c("count", "weight", "n"), names(group_weights))
        if (length(weight_col) == 0) stop("group_weights must have a 'weight', 'count', or 'n' column.")
        key <- function(d) do.call(paste, c(unname(as.list(d[group_cols])), sep = "\r"))
        w <- as.numeric(group_weights[[weight_col[1]]])[match(key(groups_df), key(group_weights))]
        w[is.na(w)] <- 0
        group_ns <- round(w / sum(w) * n)
        # Adjust rounding to hit exactly n
        diff <- n - sum(group_ns)
        if (diff != 0) {
            idx <- sample(seq_len(n_groups), abs(diff))
            group_ns[idx] <- group_ns[idx] + sign(diff)
        }
    } else {
        stop("group_weights must be NULL or a data.frame.")
    }

    # Generate per group
    blocks <- vector("list", n_groups)

    for (g in seq_len(n_groups)) {
        if (group_ns[g] <= 0) next

        # Build filter mask for this group
        grp_vals <- groups_df[g, , drop = FALSE]

        # Filter continuous stats for this group
        cont_g <- NULL
        if (!is.null(continuous_stats)) {
            mask <- rep(TRUE, nrow(continuous_stats))
            for (gc in group_cols) {
                mask <- mask & (continuous_stats[[gc]] == grp_vals[[gc]])
            }
            cont_g <- continuous_stats[mask, , drop = FALSE]
        }

        # Filter categorical stats for this group
        cat_g <- NULL
        if (!is.null(categorical_stats)) {
            mask <- rep(TRUE, nrow(categorical_stats))
            for (gc in group_cols) {
                mask <- mask & (categorical_stats[[gc]] == grp_vals[[gc]])
            }
            cat_g <- categorical_stats[mask, , drop = FALSE]
        }

        block <- generate_block(group_ns[g], cont_g, cat_g)

        # Add group columns
        for (gc in group_cols) {
            block[[gc]] <- grp_vals[[gc]]
        }

        blocks[[g]] <- block
    }

    result <- do.call(rbind, blocks)
    rownames(result) <- NULL

    # Move group columns to front
    result <- result[, c(group_cols, setdiff(names(result), group_cols))]

    return(result)
}


#' Resolve a per-variable dependence parameter
#'
#' @param x \code{NULL}, an unnamed scalar (applied to every variable), or a
#'   named numeric vector (names = variables, optional element
#'   \code{".default"} used for unlisted variables). Non-finite values are
#'   ignored.
#' @param vars Character vector of variable names.
#' @param default Value used when \code{x} gives no information.
#' @return Named numeric vector along \code{vars}.
#' @noRd
.h_dep_param <- function(x, vars, default = 0) {
    out <- stats::setNames(rep(default, length(vars)), vars)
    if (is.null(x) || length(x) == 0) {
        return(out)
    }
    if (is.null(names(x))) {
        if (is.finite(x[1])) out[] <- x[1]
        return(out)
    }
    if (".default" %in% names(x) && is.finite(x[[".default"]])) out[] <- x[[".default"]]
    hit <- intersect(names(x), vars)
    hit <- hit[is.finite(x[hit])]
    out[hit] <- x[hit]
    out
}


#' Product family of FADN variable names (e.g. "CWHTC_TA" -> "CWHTC")
#' @noRd
.h_var_family <- function(v) sub("_[^_]+$", "", sub("_X$", "", v))


#' Factorise a correlation matrix for Gaussian-copula sampling
#'
#' Negative eigenvalues (pairwise estimates need not be positive definite)
#' are clipped and the factor is rescaled to give a unit diagonal. Also
#' returns the first principal component, used as the latent farm-size score.
#' @noRd
.h_cor_factor <- function(R) {
    e <- eigen(R, symmetric = TRUE)
    A <- e$vectors %*% diag(sqrt(pmax(e$values, 1e-6)), nrow(R))
    A <- A / sqrt(rowSums(A^2))
    v1 <- e$vectors[, 1]
    if (sum(v1) < 0) v1 <- -v1
    list(vars = colnames(R), A = A, v1 = v1, s_scale = sqrt(sum((t(A) %*% v1)^2)))
}


#' Draw latent standard-normal scores with a farm-like dependence structure
#'
#' Core variables (those in \code{dep$cor_core}) follow a Gaussian copula with
#' that correlation matrix; the latent size score \code{S} is their first
#' principal component. Every other variable \code{v} is
#' \code{lambda_v S + sqrt(1 - lambda_v^2) (sqrt(r) G_family + sqrt(1 - r) e_v)}
#' with \code{lambda_v = dep$size_loading}, \code{r = dep$family_cor}, a
#' family factor \code{G} shared by variables of the same family
#' (\code{dep$family}, default \code{.h_var_family()}) and idiosyncratic noise.
#'
#' @param n Number of units.
#' @param vars Continuous variable names.
#' @param dep Dependence list (see \code{h_generate_mock_panel()}).
#' @param S Optional size score of length \code{n} (used when there are no
#'   core variables, e.g. for child-table rows inheriting their farm's size).
#' @return List with \code{Z} (n x length(vars) matrix) and \code{S}.
#' @noRd
.h_mock_latent <- function(n, vars, dep, S = NULL) {
    Z <- matrix(0, n, length(vars), dimnames = list(NULL, vars))
    fac <- dep[[".factor"]]
    core <- if (!is.null(fac)) intersect(fac$vars, vars) else character(0)
    if (length(core) > 0) {
        Zc <- matrix(rnorm(n * length(fac$vars)), n, length(fac$vars)) %*% t(fac$A)
        colnames(Zc) <- fac$vars
        Z[, core] <- Zc[, core]
        S <- as.numeric(Zc %*% fac$v1) / fac$s_scale
    } else if (is.null(S)) {
        S <- rnorm(n)
    }

    other <- setdiff(vars, core)
    if (length(other) > 0 && n > 0) {
        lam <- pmax(pmin(.h_dep_param(dep[["size_loading"]], other, 0), 0.99), -0.99)
        r <- dep[["family_cor"]]
        r <- if (is.null(r) || !is.finite(r[1])) 0 else min(max(r[1], 0), 0.99)
        fam <- dep[["family"]]
        fam <- if (is.null(fam)) {
            .h_var_family(other)
        } else if (is.null(names(fam))) {
            rep(fam[1], length(other))
        } else {
            ifelse(other %in% names(fam), unname(fam[other]), .h_var_family(other))
        }
        ufam <- unique(fam)
        G <- matrix(rnorm(n * length(ufam)), n, dimnames = list(NULL, ufam))
        E <- matrix(rnorm(n * length(other)), n, length(other))
        idio <- sqrt(r) * G[, fam, drop = FALSE] + sqrt(1 - r) * E
        Z[, other] <- outer(S, lam) + sweep(idio, 2, sqrt(1 - lam^2), `*`)
    }
    list(Z = Z, S = S)
}


#' Draw a categorical variable from level counts
#'
#' If \code{loading} is finite and levels are numeric, the variable is treated
#' as ordinal and driven by the size score (latent threshold model).
#' @noRd
.h_draw_cat <- function(n, sub, S = NULL, loading = NA_real_) {
    if (n == 0 || nrow(sub) == 0) {
        return(rep(NA_character_, n))
    }
    lev <- as.character(sub$level)
    p <- as.numeric(sub$count)
    p <- p / sum(p)
    num <- suppressWarnings(as.numeric(lev))
    if (is.finite(loading) && !is.null(S) && !anyNA(num)) {
        o <- order(num)
        loading <- min(max(loading, -0.99), 0.99)
        u <- pnorm(loading * S + sqrt(1 - loading^2) * rnorm(n))
        return(lev[o][pmin(findInterval(u, cumsum(p[o])) + 1L, length(lev))])
    }
    sample(lev, n, replace = TRUE, prob = p)
}


#' Adjust categorical copy probability for chance matches on redraw
#' @noRd
.h_cat_copy_probability <- function(p_same, cat_stats) {
    for (v in names(p_same)) {
        counts <- as.numeric(cat_stats$count[cat_stats$variable == v])
        counts <- counts[is.finite(counts) & counts > 0]
        if (length(counts) == 0) next
        probs <- counts / sum(counts)
        chance <- sum(probs^2)
        target <- min(max(p_same[[v]], 0), 1)
        p_same[[v]] <- if (chance >= 1) 0 else max((target - chance) / (1 - chance), 0)
    }
    p_same
}


#' Derive nested classifications (e.g. NUTS2 from NUTS3) from a lookup
#' @noRd
.h_apply_cat_lookup <- function(cats, cat_lookup, cat_stats) {
    if (is.null(cat_lookup) || nrow(cat_lookup) == 0) {
        return(cats)
    }
    for (tv in unique(cat_lookup$to_var)) {
        lk <- cat_lookup[cat_lookup$to_var == tv, , drop = FALSE]
        fv <- lk$from_var[1]
        if (!tv %in% names(cats) || !fv %in% names(cats)) next
        val <- as.character(lk$to_level)[match(cats[[fv]], as.character(lk$from_level))]
        miss <- is.na(val)
        if (any(miss)) {
            val[miss] <- .h_draw_cat(sum(miss), cat_stats[cat_stats$variable == tv, , drop = FALSE])
        }
        cats[[tv]] <- val
    }
    cats
}


#' Generate a mock FADN panel (farms followed over several years)
#'
#' Extends \code{h_generate_mock_data()} with (1) dependence between variables
#' and (2) a rotating panel reproducing national FADN sampling plans, in which
#' most farms stay in the sample from one year to the next.
#'
#' Marginal distributions are those of \code{h_generate_mock_data()} (same
#' descriptive statistics, same per-group/per-year mean matching). Values are
#' obtained by inverse-CDF transformation of latent normal scores built by
#' \code{.h_mock_latent()} (Gaussian copula on core variables, latent farm-size
#' score and product-family factors for the others).
#'
#' Panel dynamics, for each group and year after the first: each farm stays
#' in the sample with probability \code{retention}; leaving farms are
#' replaced by new farms so that the group size stays constant. Latent scores
#' of staying farms follow a stationary AR(1) process
#' \code{z_t = rho z_{t-1} + sqrt(1 - rho^2) eta_t} (per-variable
#' \code{autocorr}, \code{size_autocorr} for the size score). Categorical
#' variables keep their previous level with probability
#' \code{cat_persistence}, and nested classifications are re-derived from
#' \code{cat_lookup} so that they stay consistent (e.g. NUTS2 inside NUTS1).
#' Group membership (e.g. \code{TF8 x COUNTRY}) is kept fixed for each farm.
#'
#' @param n Number of farms per year (all groups together).
#' @param years Integer vector of simulated years.
#' @param continuous_stats,categorical_stats,group_cols,group_weights As in
#'   \code{h_generate_mock_data()}.
#' @param dependence Either one dependence list applied to every group, or a
#'   named list of such lists, named by the values of \code{dependence_by}.
#'   A dependence list may contain (all optional, all dimensionless):
#'   \describe{
#'     \item{retention}{Probability (0-1) that a farm in the sample in year
#'       t is still in it in year t+1. Default 0 (independent cross-sections).}
#'     \item{cor_core}{Correlation matrix (with dimnames) of the latent normal
#'       scores of core continuous variables.}
#'     \item{size_loading}{Correlation of non-core variables with the size
#'       score (scalar, or named vector with optional \code{.default}).}
#'     \item{family_cor}{Latent correlation shared by non-core variables of
#'       the same family (scalar in [0, 1)).}
#'     \item{family}{Optional family of each variable (named character
#'       vector, or one string putting all variables in the same family).}
#'     \item{autocorr}{Year-to-year correlation of latent scores (scalar or
#'       named vector).}
#'     \item{size_autocorr}{Year-to-year correlation of the size score.}
#'     \item{cat_persistence}{Probability (0-1) of keeping the previous level
#'       of a categorical variable (scalar or named vector).}
#'     \item{ordinal_loading}{Named vector: categorical variables with numeric
#'       ordered levels (e.g. economic size class \code{SIZC}) driven by the
#'       size score, with this latent correlation.}
#'   }
#' @param dependence_by Name of the column of \code{group_cols} used to pick
#'   the dependence list (e.g. \code{"COUNTRY"}), or \code{NULL}.
#' @param cat_lookup Optional data.frame with columns \code{from_var},
#'   \code{from_level}, \code{to_var}, \code{to_level} describing nested
#'   classifications, applied in row order.
#' @param id_prefix Prefix of generated farm identifiers.
#' @param id_col,year_col Names of the identifier and year columns.
#' @param seed Random seed.
#' @return A data.frame with one row per farm and year (variables in the
#'   units of the descriptive statistics), plus \code{id_col} and
#'   \code{year_col}. Attribute \code{"latent"}: data.frame
#'   (\code{id_col}, \code{year_col}, \code{.size}) giving the latent
#'   standard-normal size score of each farm-year, used by
#'   \code{h_generate_mock_child_panel()}.
#' @keywords internal
h_generate_mock_panel <- function(n,
                                  years,
                                  continuous_stats = NULL,
                                  categorical_stats = NULL,
                                  group_cols = NULL,
                                  group_weights = NULL,
                                  dependence = NULL,
                                  dependence_by = NULL,
                                  cat_lookup = NULL,
                                  id_prefix = "FARM_",
                                  id_col = "ID",
                                  year_col = "YEAR",
                                  seed = 42) {
    set.seed(seed)
    years <- sort(unique(years))

    no_group <- is.null(group_cols)
    if (no_group) {
        group_cols <- ".group"
        if (!is.null(continuous_stats)) continuous_stats$.group <- 1
        if (!is.null(categorical_stats)) categorical_stats$.group <- 1
    }

    ref_stats <- if (!is.null(continuous_stats)) continuous_stats else categorical_stats
    groups_df <- unique(as.data.frame(ref_stats)[, group_cols, drop = FALSE])
    n_groups <- nrow(groups_df)
    grp_key <- function(d) do.call(paste, c(unname(as.list(d[group_cols])), sep = "\r"))

    if (is.null(group_weights)) {
        w <- rep(1, n_groups)
    } else {
        weight_col <- intersect(c("count", "weight", "n"), names(group_weights))
        if (length(weight_col) == 0) stop("group_weights must have a 'weight', 'count', or 'n' column.")
        w <- as.numeric(group_weights[[weight_col[1]]])[match(grp_key(groups_df), grp_key(group_weights))]
        w[is.na(w)] <- 0
    }
    group_ns <- round(w / sum(w) * n)
    diff <- n - sum(group_ns)
    if (diff != 0) {
        idx <- sample(which(w > 0), abs(diff), replace = abs(diff) > sum(w > 0))
        for (i in idx) group_ns[i] <- max(group_ns[i] + sign(diff), 0)
    }

    get_dep <- function(g) {
        dep <- if (is.null(dependence_by)) {
            dependence
        } else {
            dependence[[as.character(groups_df[[dependence_by]][g])]]
        }
        if (is.null(dep)) dep <- list()
        if (!is.null(dep[["cor_core"]]) && is.null(dep[[".factor"]])) dep[[".factor"]] <- .h_cor_factor(dep[["cor_core"]])
        dep
    }
    scalar <- function(x, default) if (is.null(x) || !is.finite(x[1])) default else x[1]

    next_id <- 0L
    blocks <- list()
    latent <- list()

    for (g in seq_len(n_groups)) {
        ng <- group_ns[g]
        if (ng <= 0) next
        grp_vals <- groups_df[g, , drop = FALSE]
        in_group <- function(st) {
            if (is.null(st)) {
                return(NULL)
            }
            mask <- rep(TRUE, nrow(st))
            for (gc in group_cols) mask <- mask & (st[[gc]] == grp_vals[[gc]])
            as.data.frame(st[mask, , drop = FALSE])
        }
        cont_g <- in_group(continuous_stats)
        cat_g <- in_group(categorical_stats)
        cvars <- if (is.null(cont_g)) character(0) else cont_g$variable
        catvars <- if (is.null(cat_g)) character(0) else unique(cat_g$variable)

        dep <- get_dep(g)
        retention <- min(max(scalar(dep[["retention"]], 0), 0), 1)
        rho <- pmin(pmax(.h_dep_param(dep[["autocorr"]], cvars, 0), 0), 0.999)
        rho_s <- min(max(scalar(dep[["size_autocorr"]], 0), 0), 0.999)
        p_same <- .h_dep_param(dep[["cat_persistence"]], catvars, 0)
        p_same <- .h_cat_copy_probability(p_same, cat_g)
        ord <- .h_dep_param(dep[["ordinal_loading"]], catvars, NA_real_)

        state <- NULL
        for (yr in years) {
            keep <- if (is.null(state)) logical(0) else runif(length(state$ids)) < retention
            n_keep <- sum(keep)
            n_new <- ng - n_keep

            fresh <- .h_mock_latent(n_new, cvars, dep)
            if (n_keep > 0) {
                inn <- .h_mock_latent(n_keep, cvars, dep)
                Zk <- sweep(state$Z[keep, , drop = FALSE], 2, rho, `*`) +
                    sweep(inn$Z, 2, sqrt(1 - rho^2), `*`)
                Sk <- rho_s * state$S[keep] + sqrt(1 - rho_s^2) * inn$S
            } else {
                Zk <- fresh$Z[0, , drop = FALSE]
                Sk <- numeric(0)
            }
            Z <- rbind(Zk, fresh$Z)
            S <- c(Sk, fresh$S)
            ids <- c(if (n_keep > 0) state$ids[keep] else integer(0), next_id + seq_len(n_new))
            next_id <- next_id + n_new

            cats <- list()
            for (v in catvars) {
                val <- .h_draw_cat(ng, cat_g[cat_g$variable == v, , drop = FALSE], S, ord[[v]])
                if (n_keep > 0 && !is.null(state$cats[[v]])) {
                    prev <- state$cats[[v]][keep]
                    stay <- !is.na(prev) & runif(n_keep) < p_same[[v]]
                    val[seq_len(n_keep)][stay] <- prev[stay]
                }
                cats[[v]] <- val
            }
            cats <- .h_apply_cat_lookup(cats, cat_lookup, cat_g)

            block <- data.frame(row.names = seq_len(ng))
            for (i in seq_along(cvars)) {
                get <- function(col, default = NA_real_) {
                    if (col %in% names(cont_g)) as.numeric(cont_g[[col]][i]) else default
                }
                block[[cvars[i]]] <- .h_sim_continuous(
                    ng,
                    mean = get("mean"), sd = get("sd"),
                    min = get("min", -Inf), max = get("max", Inf),
                    p25 = get("p25"), p50 = get("p50"), p75 = get("p75"),
                    p_nonzero = get("p_nonzero"),
                    u = pnorm(Z[, cvars[i]])
                )
            }
            for (v in catvars) block[[v]] <- cats[[v]]
            for (gc in group_cols) block[[gc]] <- grp_vals[[gc]]
            block[[".id"]] <- ids
            block[[year_col]] <- yr

            blocks[[length(blocks) + 1L]] <- block
            latent[[length(latent) + 1L]] <- data.frame(.id = ids, year = yr, .size = S)
            state <- list(ids = ids, Z = Z, S = S, cats = cats)
        }
    }

    result <- do.call(rbind, blocks)
    rownames(result) <- NULL
    width <- nchar(next_id) + 1
    fmt_id <- function(i) paste0(id_prefix, formatC(i, width = width, flag = "0"))
    result[[id_col]] <- fmt_id(result$.id)
    result$.id <- NULL
    if (no_group) {
        result$.group <- NULL
        group_cols <- character(0)
    }
    result <- result[, c(
        group_cols, setdiff(names(result), c(group_cols, id_col, year_col)),
        id_col, year_col
    )]

    lat <- do.call(rbind, latent)
    lat <- data.frame(fmt_id(lat$.id), lat$year, lat$.size)
    names(lat) <- c(id_col, year_col, ".size")
    attr(result, "latent") <- lat
    result
}


#' Generate a mock child table (several rows per farm) following a farm panel
#'
#' For national FADN formats storing crops, animals or products as several
#' rows per farm (e.g. French RICA \code{veg}, \code{ani}, \code{pan}
#' tables). Rows belong to a farm of \code{parent_latent} and live as long as
#' that farm stays in the sample: rows of staying farms are carried over
#' (AR(1) on latent scores, categorical persistence), new farms receive new
#' rows. The latent score of every row loads on its farm's size score, so
#' that bigger farms have larger areas, herds and outputs in every table.
#'
#' @param parent_latent data.frame with \code{parent_id_col}, \code{year_col}
#'   and \code{.size}, as returned in \code{attr(x, "latent")} by
#'   \code{h_generate_mock_panel()}.
#' @param rows_per_parent Mean number of rows per farm (dimensionless).
#' @param continuous_stats,categorical_stats Ungrouped descriptive statistics
#'   of the table, as in \code{h_generate_mock_data()}.
#' @param dependence Dependence list (see \code{h_generate_mock_panel()};
#'   \code{retention} and \code{cor_core} are not used). By default all
#'   variables of a row belong to one family, so that e.g. area and
#'   production of a crop row are correlated through \code{family_cor}.
#' @param parent_id_col,year_col Names of the farm identifier and year columns.
#' @param min_one_row If \code{TRUE}, every farm gets at least one row
#'   (otherwise rows are assigned to a subset of farms when
#'   \code{rows_per_parent < 1}). Farms receive rows with probability
#'   increasing with their size score.
#' @param seed Random seed.
#' @return A data.frame with \code{parent_id_col}, \code{year_col} and the
#'   simulated variables (units of the descriptive statistics).
#' @keywords internal
h_generate_mock_child_panel <- function(parent_latent,
                                        rows_per_parent,
                                        continuous_stats = NULL,
                                        categorical_stats = NULL,
                                        dependence = NULL,
                                        parent_id_col = "ID",
                                        year_col = "YEAR",
                                        min_one_row = rows_per_parent >= 1,
                                        seed = 42) {
    set.seed(seed)
    dep <- if (is.null(dependence)) list() else dependence
    dep[[".factor"]] <- NULL
    if (is.null(dep[["family"]])) dep[["family"]] <- ".row"
    cont <- if (is.null(continuous_stats)) NULL else as.data.frame(continuous_stats)
    catst <- if (is.null(categorical_stats)) NULL else as.data.frame(categorical_stats)
    cvars <- if (is.null(cont)) character(0) else cont$variable
    catvars <- if (is.null(catst)) character(0) else unique(catst$variable)
    rho <- pmin(pmax(.h_dep_param(dep[["autocorr"]], cvars, 0), 0), 0.999)
    p_same <- .h_dep_param(dep[["cat_persistence"]], catvars, 0)
    if (!is.null(catst)) p_same <- .h_cat_copy_probability(p_same, catst)
    lam_rows <- .h_dep_param(dep[["size_loading"]], ".rows", 0)[[1]]

    years <- sort(unique(parent_latent[[year_col]]))
    state <- NULL
    blocks <- list()
    for (yr in years) {
        par <- parent_latent[parent_latent[[year_col]] == yr, , drop = FALSE]
        S_par <- stats::setNames(par$.size, par[[parent_id_col]])

        keep <- if (is.null(state)) logical(0) else state$parent %in% names(S_par)
        n_keep <- sum(keep)
        new_par <- setdiff(names(S_par), state$parents)
        n_new_rows <- round(rows_per_parent * length(new_par))
        new_rows_par <- character(0)
        if (length(new_par) > 0 && n_new_rows > 0) {
            w <- exp(lam_rows * S_par[new_par])
            new_rows_par <- if (min_one_row && n_new_rows >= length(new_par)) {
                c(new_par, new_par[sample.int(length(new_par), n_new_rows - length(new_par),
                    replace = TRUE, prob = w
                )])
            } else {
                new_par[sample.int(length(new_par), min(n_new_rows, length(new_par)), prob = w)]
            }
        }

        fresh <- .h_mock_latent(length(new_rows_par), cvars, dep, S = unname(S_par[new_rows_par]))
        if (n_keep > 0) {
            kept_par <- state$parent[keep]
            inn <- .h_mock_latent(n_keep, cvars, dep, S = unname(S_par[kept_par]))
            Zk <- sweep(state$Z[keep, , drop = FALSE], 2, rho, `*`) +
                sweep(inn$Z, 2, sqrt(1 - rho^2), `*`)
        } else {
            kept_par <- character(0)
            Zk <- fresh$Z[0, , drop = FALSE]
        }
        Z <- rbind(Zk, fresh$Z)
        parent <- c(kept_par, new_rows_par)
        n_rows <- length(parent)

        cats <- list()
        for (v in catvars) {
            val <- .h_draw_cat(n_rows, catst[catst$variable == v, , drop = FALSE])
            if (n_keep > 0 && !is.null(state$cats[[v]])) {
                prev <- state$cats[[v]][keep]
                stay <- !is.na(prev) & runif(n_keep) < p_same[[v]]
                val[seq_len(n_keep)][stay] <- prev[stay]
            }
            cats[[v]] <- val
        }

        block <- data.frame(parent, rep(yr, n_rows), stringsAsFactors = FALSE)
        names(block) <- c(parent_id_col, year_col)
        for (i in seq_along(cvars)) {
            get <- function(col, default = NA_real_) {
                if (col %in% names(cont)) as.numeric(cont[[col]][i]) else default
            }
            block[[cvars[i]]] <- .h_sim_continuous(
                n_rows,
                mean = get("mean"), sd = get("sd"),
                min = get("min", -Inf), max = get("max", Inf),
                p25 = get("p25"), p50 = get("p50"), p75 = get("p75"),
                p_nonzero = get("p_nonzero"),
                u = pnorm(Z[, cvars[i]])
            )
        }
        for (v in catvars) block[[v]] <- cats[[v]]

        blocks[[length(blocks) + 1L]] <- block
        state <- list(parent = parent, parents = names(S_par), Z = Z, cats = cats)
    }
    result <- do.call(rbind, blocks)
    rownames(result) <- NULL
    result
}


#' Summarise FADN records for mock-data generation
#'
#' Numeric variables are summarised as continuous unless explicitly listed in
#' \code{categorical}. Other variable types are treated as categorical.
#' Statistics are calculated separately for each combination of
#' \code{group_cols}, which can include YEAR for representative cross-sections.
#' Supplying farm and year identifiers also estimates panel retention,
#' autocorrelation and categorical persistence for use by
#' \code{h_generate_mock_fadn()}.
#'
#' @details
#' By default, sparse groups and distributions are removed or suppressed based
#' on distinct farm counts. These controls do not guarantee anonymity or
#' differential privacy. The descriptive-only mode has no disclosure controls:
#' use it locally and obtain approval before sharing its results.
#'
#' @param data FADN data.frame with one row per observational unit.
#' @param variables Variables to retain and summarise. Defaults to all columns
#'   except grouping and panel identifier columns.
#' @param categorical Numeric variables that should be treated as categorical.
#'   Character, factor and logical variables are always categorical.
#' @param group_cols Optional columns defining representative groups, such as
#'   \code{c("COUNTRY", "YEAR")}. Missing group values are allowed only in
#'   descriptive-only mode.
#' @param id_col,year_col Farm identifier and optional year columns. Supply
#'   id_col to count distinct farms (defaults to ID when present), except in
#'   descriptive-only mode; supply
#'   year_col as well to estimate panel dependence. Identifiers cannot be
#'   summarised or used as groups.
#' @param min_farms Minimum distinct farms per released group or statistic,
#'   at least 3. In the default mode, sparse distributions are suppressed;
#'   observed extremes and quartiles are not released. Ignored in
#'   descriptive-only mode.
#' @param area_links Optional named character vector mapping dependent
#'   variables to area variables. Crop-family links to selected continuous
#'   _A or _TA columns are inferred automatically; explicit links override them.
#'   Must be NULL in descriptive-only mode.
#' @param compute_correlations If TRUE (default), estimate correlations
#'   between continuous variables. If FALSE, skip these calculations;
#'   panel retention and temporal dependence are still estimated when
#'   \code{year_col} is supplied. Ignored in descriptive-only mode.
#' @param descriptive_only If TRUE, return observed descriptive statistics
#'   without disclosure controls, correlations or panel calculations. No farm
#'   identifier is required. Numeric statistics exclude non-finite values and
#'   include sums and, separately, statistics excluding zeros; categorical
#'   counts include a missing-value level when present. The result cannot be
#'   used with \code{h_generate_mock_fadn()}. Defaults to FALSE.
#' @return An object containing continuous and categorical statistics, group
#'   weights, variable types and (when available) estimated panel dependence.
#'   In descriptive-only mode, a list of continuous and categorical statistics.
#' @import stats
#' @export
h_summarise_fadn <- function(data,
                             variables = NULL,
                             categorical = NULL,
                             group_cols = NULL,
                             id_col = NULL,
                             year_col = NULL,
                             min_farms = 3L,
                             area_links = NULL,
                             compute_correlations = TRUE,
                             descriptive_only = FALSE) {
    data <- as.data.frame(data)
    if (nrow(data) == 0) stop("data must contain at least one row.")
    if (anyDuplicated(names(data))) stop("data must have unique column names.")
    if (!is.logical(compute_correlations) || length(compute_correlations) != 1L ||
        is.na(compute_correlations)) {
        stop("compute_correlations must be TRUE or FALSE.")
    }
    if (!is.logical(descriptive_only) || length(descriptive_only) != 1L ||
        is.na(descriptive_only)) {
        stop("descriptive_only must be TRUE or FALSE.")
    }

    if (!descriptive_only &&
        (length(min_farms) != 1L || !is.finite(min_farms) ||
         min_farms < 3 || min_farms != as.integer(min_farms))) {
        stop("min_farms must be an integer of at least 3.")
    }
    if (is.null(id_col) && "ID" %in% names(data)) id_col <- "ID"
    if ((!descriptive_only && is.null(id_col)) ||
        (!is.null(id_col) && (length(id_col) != 1L || !id_col %in% names(data)))) {
        stop("Supply id_col to count distinct farms, even for cross-sections.")
    }
    if (!is.null(year_col) &&
        (length(year_col) != 1L || !year_col %in% names(data) ||
         (!is.null(id_col) && year_col == id_col))) {
        stop("year_col must name a column different from id_col.")
    }
    if (!descriptive_only && anyNA(data[[id_col]])) stop("id_col cannot contain missing values.")
    farm_count <- function(idx) length(unique(data[[id_col]][idx]))
    safe_cell <- function(idx, universe) {
        if (farm_count(idx) < min_farms) return(FALSE)
        if (length(idx) == length(universe)) return(TRUE)
        farm_count(setdiff(universe, idx)) >= min_farms
    }
    if (is.null(group_cols)) group_cols <- character(0)
    if (!is.character(group_cols) || any(!group_cols %in% names(data))) {
        stop("Every group_cols entry must name a column in data.")
    }
    if (!descriptive_only && anyNA(data[group_cols])) {
        stop("Grouping columns cannot contain missing values.")
    }
    for (gc in group_cols) {
        x <- data[[gc]]
        if (is.object(x)) x <- as.character(x)
        if (!is.atomic(x)) stop("Grouping columns must be atomic vectors.")
        attributes(x) <- NULL
        data[[gc]] <- x
    }

    identifier_cols <- unique(c(id_col, grep(
        "(^ID$|(^|_)(ID|IDENTIFIER|FARM_ID|HOLDING_ID)($|_))",
        names(data), value = TRUE, ignore.case = TRUE
    )))
    if (length(intersect(group_cols, identifier_cols))) {
        stop("Identifier columns cannot be grouping columns.")
    }
    excluded <- c(group_cols, identifier_cols, year_col)
    if (is.null(variables)) variables <- setdiff(names(data), excluded)
    if (!is.character(variables) || length(variables) == 0 ||
        anyDuplicated(variables) || any(!variables %in% names(data))) {
        stop("variables must contain unique column names present in data.")
    }
    if (length(intersect(variables, group_cols))) {
        stop("Grouping columns are included in the output automatically; do not list them in variables.")
    }
    if (length(intersect(variables, c(identifier_cols, year_col)))) {
        stop("Identifier columns cannot also be summarised variables.")
    }
    if (!is.null(id_col) && id_col %in% group_cols) {
        stop("id_col cannot also be a grouping column.")
    }
    if (!is.null(categorical) &&
        (!is.character(categorical) || any(!categorical %in% variables))) {
        stop("categorical must be a subset of variables.")
    }

    categorical_vars <- if (is.null(categorical)) {
        variables[!vapply(data[variables], is.numeric, logical(1))]
    } else {
        unique(c(categorical, variables[
            !vapply(data[variables], is.numeric, logical(1))
        ]))
    }
    continuous_vars <- setdiff(variables, categorical_vars)
    if (any(!vapply(data[continuous_vars], is.numeric, logical(1)))) {
        stop("Continuous variables must be numeric.")
    }
    if (descriptive_only && !is.null(area_links)) {
        stop("area_links is only used for mock-data generation.")
    }
    if (!descriptive_only) {
        inferred_links <- character(0)
        for (v in grep("^C.+_(PRQ|SQ|SV|TO|FUV)$", continuous_vars, value = TRUE)) {
            areas <- intersect(paste0(.h_var_family(v), c("_A", "_TA")), continuous_vars)
            if (length(areas)) inferred_links[v] <- areas[1]
        }
        if (is.null(area_links) || length(area_links) == 0L) {
            area_links <- character(0)
        } else if (!is.character(area_links) ||
                   is.null(names(area_links)) ||
                   anyNA(area_links) || anyNA(names(area_links)) ||
                   any(!nzchar(names(area_links))) ||
                   anyDuplicated(names(area_links))) {
            stop("area_links must be a named character vector: dependent = area.")
        } else {
            inferred_links[names(area_links)] <- area_links
        }
        area_links <- inferred_links
        if (length(area_links) > 0 &&
            any(!c(names(area_links), unname(area_links)) %in% continuous_vars)) {
            stop("Include every dependent variable and its linked area in continuous variables.")
        }
        if (any(names(area_links) %in% unname(area_links))) {
            stop("area_links cannot contain chains or cycles.")
        }
    }

    group_key <- function(x, cols) {
        if (length(cols) == 0) return(rep(".all", nrow(x)))
        parts <- lapply(x[cols], function(v) {
            v <- as.character(v)
            paste0(nchar(v, type = "bytes"), ":", v)
        })
        do.call(paste, c(parts, sep = "\r"))
    }
    group_keys <- group_key(data, group_cols)
    groups <- if (length(group_cols) == 0) {
        data.frame(.all = 1L)[, FALSE, drop = FALSE]
    } else {
        unique(data[group_cols])
    }
    row_keys <- if (length(group_cols) == 0) ".all" else group_key(groups, group_cols)
    group_index <- match(group_keys, row_keys)
    keep_group <- if (descriptive_only) rep(TRUE, nrow(groups)) else {
        vapply(seq_len(nrow(groups)), function(g) {
            farm_count(which(group_index == g)) >= min_farms
        }, logical(1))
    }
    suppressed <- which(!keep_group[group_index])
    if (length(suppressed) && farm_count(suppressed) < min_farms && any(keep_group)) {
        candidates <- which(keep_group)
        sizes <- vapply(candidates, function(g) farm_count(which(group_index == g)), integer(1))
        keep_group[candidates[which.min(sizes)]] <- FALSE
    }
    if (!any(keep_group)) stop("No groups meet the distinct-farm disclosure threshold.")
    if (any(!keep_group)) warning("Small groups and any required complementary group were suppressed.", call. = FALSE)
    retained <- keep_group[group_index]
    data <- data[retained, unique(c(group_cols, id_col, year_col, variables)), drop = FALSE]
    data[] <- lapply(data, function(x) if (is.factor(x)) as.character(x) else x)
    groups <- groups[keep_group, , drop = FALSE]
    groups[] <- lapply(groups, function(x) if (is.factor(x)) as.character(x) else x)
    rownames(groups) <- NULL
    group_index <- match(group_index[retained], which(keep_group))
    group_rows <- split(seq_len(nrow(data)), group_index)
    suppressed_stats <- FALSE

    empty_stats <- function(extra) {
        out <- data.frame(matrix(nrow = 0, ncol = length(group_cols) + length(extra)))
        names(out) <- c(group_cols, extra)
        out
    }
    cont_rows <- list()
    cat_rows <- list()
    for (g in seq_len(nrow(groups))) {
        idx <- group_rows[[g]]
        d <- data[idx, , drop = FALSE]
        group_values <- if (length(group_cols)) groups[g, , drop = FALSE] else data.frame()
        rownames(group_values) <- NULL

        for (v in continuous_vars) {
            x <- d[[v]]
            ok <- !is.na(x) & is.finite(x)
            safe <- descriptive_only || safe_cell(idx[ok], idx)
            if (!descriptive_only && safe && any(x[ok] != 0)) {
                safe <- safe_cell(idx[ok & x != 0], idx[ok])
            }
            if (!safe) suppressed_stats <- TRUE
            values <- x[ok]
            if (!safe) values <- numeric(0)
            nonzero_values <- values[values != 0]
            m <- if (length(values)) mean(values) else NA_real_
            s <- if (length(values) > 1) stats::sd(values) else NA_real_
            q <- if (descriptive_only && length(values)) {
                stats::quantile(values, c(0, .25, .5, .75, 1), names = FALSE)
            } else rep(NA_real_, 5)
            nonzero_mean <- if (descriptive_only && length(nonzero_values)) {
                mean(nonzero_values)
            } else NA_real_
            nonzero_sd <- if (descriptive_only && length(nonzero_values) > 1) {
                stats::sd(nonzero_values)
            } else NA_real_
            nonzero_q <- if (descriptive_only && length(nonzero_values)) {
                stats::quantile(nonzero_values, c(0, .25, .5, .75, 1), names = FALSE)
            } else rep(NA_real_, 5)
            row <- data.frame(
                variable = v,
                mean = m,
                sd = s,
                min = if (descriptive_only) q[1] else if (length(values) &&
                    all(values >= 0)) 0 else m - 3 * s,
                p25 = q[2], p50 = q[3], p75 = q[4],
                max = if (descriptive_only) q[5] else m + 3 * s,
                sum = if (descriptive_only && length(values)) sum(values) else NA_real_,
                mean_no_zeros = nonzero_mean,
                sd_no_zeros = nonzero_sd,
                min_no_zeros = nonzero_q[1],
                p25_no_zeros = nonzero_q[2],
                p50_no_zeros = nonzero_q[3],
                p75_no_zeros = nonzero_q[4],
                max_no_zeros = nonzero_q[5],
                sum_no_zeros = if (descriptive_only) sum(nonzero_values) else NA_real_,
                n_no_zeros = if (descriptive_only) length(nonzero_values) else NA_integer_,
                p_nonzero = if (length(values)) mean(values != 0) else NA_real_,
                n = if (safe) length(values) else NA_integer_,
                missing_rate = if (safe) mean(!is.finite(x)) else 1,
                stringsAsFactors = FALSE
            )
            if (length(group_cols)) row <- cbind(group_values, row)
            cont_rows[[length(cont_rows) + 1L]] <- row
        }

        for (v in categorical_vars) {
            x <- as.character(d[[v]])
            levels <- unique(x[!is.na(x)])
            safe <- if (descriptive_only || length(levels) == 0) TRUE else {
                # Count distinct farms per level and in its complement, even
                # when the same farm appears in several levels or is missing.
                farm <- match(d[[id_col]], d[[id_col]])
                farm_levels <- unique(data.frame(farm = farm, level = match(x, levels)))
                levels_per_farm <- tabulate(farm_levels$farm, nbins = nrow(d))
                level_farms <- tabulate(farm_levels$level, nbins = length(levels))
                exclusive_farms <- tabulate(
                    farm_levels$level[levels_per_farm[farm_levels$farm] == 1L],
                    nbins = length(levels)
                )
                complement_farms <- length(unique(farm)) - exclusive_farms
                safe_cell(idx[!is.na(x)], idx) &&
                    all(level_farms >= min_farms) &&
                    all(complement_farms == 0L | complement_farms >= min_farms)
            }
            if (!safe) suppressed_stats <- TRUE
            if (length(levels) == 0 || !safe) {
                levels <- NA_character_
                counts <- nrow(d)
                missing_rate <- 1
            } else {
                counts <- tabulate(match(x[!is.na(x)], levels), nbins = length(levels))
                missing_rate <- mean(is.na(x))
                if (descriptive_only && anyNA(x)) {
                    levels <- c(levels, NA_character_)
                    counts <- c(counts, sum(is.na(x)))
                }
            }
            row <- data.frame(
                variable = v, level = levels, count = counts,
                n = if (safe) sum(!is.na(x)) else NA_integer_,
                missing_rate = missing_rate,
                stringsAsFactors = FALSE
            )
            if (length(group_cols)) row <- cbind(group_values, row)
            cat_rows[[length(cat_rows) + 1L]] <- row
        }
    }
    continuous_stats <- if (length(cont_rows)) {
        do.call(rbind, cont_rows)
    } else {
        empty_stats(c("variable", "mean", "sd", "min", "p25", "p50",
                      "p75", "max", "sum", "mean_no_zeros", "sd_no_zeros",
                      "min_no_zeros", "p25_no_zeros", "p50_no_zeros",
                      "p75_no_zeros", "max_no_zeros", "sum_no_zeros",
                      "n_no_zeros", "p_nonzero", "n", "missing_rate"))
    }
    categorical_stats <- if (length(cat_rows)) {
        do.call(rbind, cat_rows)
    } else {
        empty_stats(c("variable", "level", "count", "n", "missing_rate"))
    }
    if (descriptive_only) {
        warning("Descriptive statistics have no disclosure controls; do not share without approval.",
                call. = FALSE)
        return(list(continuous_stats = continuous_stats,
                    categorical_stats = categorical_stats))
    }
    if (suppressed_stats) {
        warning("Sparse variable distributions were suppressed; generated values will be NA.", call. = FALSE)
    }
    group_weights <- if (length(group_cols)) {
        counts <- tabulate(group_index, nbins = nrow(groups))
        cbind(groups, count = counts)
    } else {
        data.frame(count = nrow(data))
    }

    panel_dependence <- NULL
    panel_years <- NULL
    n_per_year <- NULL
    normal_scores <- function(x) {
        out <- rep(NA_real_, length(x))
        ok <- is.finite(x)
        if (sum(ok) > 1) {
            out[ok] <- stats::qnorm((rank(x[ok], ties.method = "average") - .5) / sum(ok))
        }
        out
    }
    cor_core <- NULL
    if (length(continuous_vars) && (compute_correlations || !is.null(year_col))) {
        released <- matrix(is.finite(continuous_stats$mean),
                           nrow = length(continuous_vars), ncol = nrow(groups))
    }
    if (length(continuous_vars) && compute_correlations) {
        z <- matrix(NA_real_, nrow(data), length(continuous_vars),
                    dimnames = list(NULL, continuous_vars))
        for (i in seq_along(continuous_vars)) {
            v <- continuous_vars[i]
            for (g in seq_len(nrow(groups))) {
                idx <- group_rows[[g]]
                if (released[i, g]) {
                    z[idx, v] <- normal_scores(data[[v]][idx])
                }
            }
        }
        cor_core <- diag(length(continuous_vars))
        dimnames(cor_core) <- list(continuous_vars, continuous_vars)
        varying <- which(vapply(seq_along(continuous_vars), function(i) {
            s <- stats::sd(z[, i], na.rm = TRUE)
            is.finite(s) && s > 0
        }, logical(1)))
        if (length(varying) > 1L) {
            scores <- z[, varying, drop = FALSE]
            # Pairwise correlations can have zero variance on their shared rows.
            correlations <- suppressWarnings(stats::cor(scores, use = "pairwise.complete.obs"))
            correlations[!is.finite(correlations)] <- 0

            # Variables with the same missingness share every disclosure check.
            patterns <- vapply(seq_along(varying), function(i) {
                paste(which(!is.finite(scores[, i])), collapse = ",")
            }, character(1))
            pattern_groups <- split(seq_along(varying), match(patterns, unique(patterns)))
            universe <- seq_len(nrow(data))
            for (i in seq_along(pattern_groups)) {
                a <- pattern_groups[[i]]
                for (j in seq_len(i)) {
                    b <- pattern_groups[[j]]
                    if (i == j && length(a) == 1L) next
                    ok <- which(is.finite(scores[, a[1]]) & is.finite(scores[, b[1]]))
                    if (!safe_cell(ok, universe)) {
                        correlations[a, b] <- 0
                        correlations[b, a] <- 0
                    }
                }
            }
            diag(correlations) <- 1
            cor_core[varying, varying] <- correlations
        }
    }
    if (!is.null(year_col)) {
        if (!is.numeric(data[[year_col]]) || anyNA(data[[year_col]]) ||
            any(!is.finite(data[[year_col]]))) {
            stop("year_col must contain non-missing numeric years.")
        }
        if (anyNA(data[[id_col]])) stop("id_col cannot contain missing values.")
        panel_key <- group_key(data, c(group_cols, id_col, year_col))
        if (anyDuplicated(panel_key)) {
            stop("Panel data must have at most one row per group, farm and year.")
        }
        panel_years <- sort(unique(data[[year_col]]))
        year_safe <- vapply(panel_years, function(yr) {
            safe_cell(which(data[[year_col]] == yr), seq_len(nrow(data)))
        }, logical(1))
        if (!all(year_safe)) {
            stop("Each panel year and its complement must meet min_farms; use coarser groups or remove sparse years.")
        }
        n_per_year <- stats::median(as.numeric(table(data[[year_col]])))
        next_data <- data
        next_data[[year_col]] <- next_data[[year_col]] - 1
        next_index <- match(panel_key, group_key(next_data, c(group_cols, id_col, year_col)))
        eligible <- which((data[[year_col]] + 1) %in% panel_years)
        transitions <- eligible[!is.na(next_index[eligible])]
        retention <- if (length(eligible) &&
                         safe_cell(transitions, eligible)) {
            length(transitions) / length(eligible)
        } else {
            NA_real_
        }

        autocorr <- stats::setNames(rep(NA_real_, length(continuous_vars)),
                                    continuous_vars)
        cat_persistence <- stats::setNames(rep(NA_real_, length(categorical_vars)),
                                           categorical_vars)
        if (length(transitions)) {
            for (i in seq_along(continuous_vars)) {
                v <- continuous_vars[i]
                temporal_scores <- rep(NA_real_, nrow(data))
                available <- is.finite(data[[v]]) & released[i, group_index]
                for (yr in panel_years) {
                    at <- which(data[[year_col]] == yr & available)
                    temporal_scores[at] <- normal_scores(data[[v]][at])
                }
                a <- temporal_scores[transitions]
                b <- temporal_scores[next_index[transitions]]
                ok <- is.finite(a) & is.finite(b)
                if (safe_cell(transitions[ok], eligible) &&
                    stats::sd(a[ok]) > 0 && stats::sd(b[ok]) > 0) {
                    autocorr[[v]] <- stats::cor(a[ok], b[ok])
                }
            }
            for (v in categorical_vars) {
                a <- as.character(data[[v]][transitions])
                b <- as.character(data[[v]][next_index[transitions]])
                ok <- !is.na(a) & !is.na(b)
                released <- categorical_stats$variable == v
                if (all(categorical_stats$missing_rate[released] < 1) &&
                    safe_cell(transitions[ok], eligible) &&
                    safe_cell(transitions[ok & a == b], transitions[ok])) {
                    cat_persistence[[v]] <- mean(a[ok] == b[ok])
                }
            }
        }
        panel_dependence <- list(
            retention = retention,
            cor_core = cor_core,
            autocorr = autocorr,
            cat_persistence = cat_persistence
        )
    }

    structure(list(
        continuous_stats = continuous_stats,
        categorical_stats = categorical_stats,
        group_cols = group_cols,
        group_weights = group_weights,
        variables = variables,
        continuous_vars = continuous_vars,
        categorical_vars = categorical_vars,
        id_col = id_col,
        year_col = year_col,
        years = panel_years,
        n = nrow(data),
        n_per_year = n_per_year,
        panel_dependence = panel_dependence,
        dependence = list(cor_core = cor_core),
        min_farms = min_farms,
        area_links = area_links
    ), class = "fadn_mock_summary")
}


#' Generate mock FADN data from \code{h_summarise_fadn()}
#'
#' The output is a data.frame with one row per record (or farm-year in panel
#' mode), selected variables, representative grouping columns, and an ID
#' column. Panel mode requires farm and year identifiers in the summary.
#'
#' @param summary Result of \code{h_summarise_fadn()}.
#' @param variables Variables from the summary to include.
#' @param n Number of records, or farms per year in panel mode. Defaults to the
#'   retained source data size (or rounded median farms per year for a panel).
#' @param panel If TRUE, generate a rotating panel over \code{years}.
#' @param years Years to generate in panel mode. Defaults to years in source.
#' @param group_weights Optional data.frame specifying group allocations with
#'   a \code{count}, \code{weight} or \code{n} column. Each observed group is
#'   allocated at least one record.
#' @param dependence Optional dependence list overriding the aggregate
#'   dependence estimated by \code{h_summarise_fadn()}, in either mode.
#' @param id_col,year_col Output identifier and year column names.
#' @param id_prefix Prefix used for generated farm identifiers.
#' @param seed Random seed.
#' @return A data.frame suitable for the flat EU-FADN mock format.
#' @export
h_generate_mock_fadn <- function(summary,
                                 variables = summary$variables,
                                 n = NULL,
                                 panel = FALSE,
                                 years = NULL,
                                 group_weights = NULL,
                                 dependence = NULL,
                                 id_col = summary$id_col,
                                 year_col = summary$year_col,
                                 id_prefix = "FARM_",
                                 seed = 42) {
    if (!inherits(summary, "fadn_mock_summary")) {
        stop("summary must be returned by h_summarise_fadn().")
    }
    if (!is.character(variables) || length(variables) == 0 ||
        anyDuplicated(variables) || any(!variables %in% summary$variables)) {
        stop("variables must be a non-empty subset of summary$variables.")
    }
    links <- summary$area_links
    if (is.null(links) || length(links) == 0L) {
        links <- character(0)
    } else {
        links <- links[names(links) %in% variables]
    }
    if (any(!unname(links) %in% variables)) {
        stop("Selected dependent variables require their linked area variables.")
    }
    group_cols <- summary$group_cols
    if (panel && (is.null(summary$id_col) || is.null(summary$year_col))) {
        stop("Panel generation requires id_col and year_col in the summary.")
    }
    if (panel && year_col %in% group_cols) {
        stop("For panel generation, leave year_col out of group_cols; use years for panel coverage.")
    }
    if (is.null(id_col) || length(id_col) != 1 || !nzchar(id_col)) id_col <- "ID"
    if (is.null(year_col) || length(year_col) != 1 || !nzchar(year_col)) year_col <- "YEAR"
    if (id_col == year_col) stop("id_col and year_col must be different.")
    if (panel && year_col %in% variables) {
        stop("year_col cannot also be a selected variable.")
    }
    if (id_col %in% c(group_cols, variables)) {
        stop("id_col cannot also be a grouping or selected variable.")
    }

    continuous_stats <- summary$continuous_stats[
        summary$continuous_stats$variable %in% variables, , drop = FALSE
    ]
    categorical_stats <- summary$categorical_stats[
        summary$categorical_stats$variable %in% variables, , drop = FALSE
    ]
    if (nrow(continuous_stats) + nrow(categorical_stats) == 0) {
        stop("No statistics are available for the selected variables.")
    }

    weights <- group_weights
    if (is.null(weights)) weights <- summary$group_weights
    if (length(group_cols)) {
        if (!is.data.frame(weights) || any(!group_cols %in% names(weights))) {
            stop("group_weights must include every grouping column.")
        }
        weight_col <- intersect(c("count", "weight", "n"), names(weights))
        if (!length(weight_col)) {
            stop("group_weights must include a 'count', 'weight' or 'n' column.")
        }
        key <- function(x) do.call(paste, c(lapply(x[group_cols], as.character), sep = "\r"))
        group_key <- key(summary$group_weights)
        supplied_key <- key(weights)
        if (anyDuplicated(supplied_key) || any(!group_key %in% supplied_key) ||
            any(!supplied_key %in% group_key)) {
            stop("group_weights must contain exactly one row for every summarised group.")
        }
        raw_weights <- as.numeric(weights[[weight_col[1]]])[
            match(group_key, supplied_key)
        ]
        if (any(!is.finite(raw_weights)) || any(raw_weights < 0) ||
            sum(raw_weights) <= 0) {
            stop("Group weights must be finite, non-negative and have a positive sum.")
        }
        positive <- which(raw_weights > 0)
        if (is.null(n)) {
            n <- if (panel) round(summary$n_per_year) else summary$n
        }
        if (length(n) != 1 || !is.finite(n) || n < length(positive) ||
            n != as.integer(n)) {
            stop("n must be an integer large enough to include every positive-weight group.")
        }
        allocation <- numeric(length(raw_weights))
        allocation[positive] <- 1
        remaining <- as.integer(n) - length(positive)
        if (remaining > 0) {
            exact <- remaining * raw_weights[positive] / sum(raw_weights[positive])
            allocation[positive] <- allocation[positive] + floor(exact)
            remainder <- as.integer(n) - sum(allocation)
            if (remainder > 0) {
                order_remainder <- order(exact - floor(exact), decreasing = TRUE)
                allocation[positive[order_remainder[seq_len(remainder)]]] <-
                    allocation[positive[order_remainder[seq_len(remainder)]]] + 1
            }
        }
        weights <- summary$group_weights[group_cols]
        weights$count <- allocation
    } else {
        if (!is.null(group_weights)) {
            stop("group_weights can only be used when the summary has group_cols.")
        }
        if (is.null(n)) n <- if (panel) round(summary$n_per_year) else summary$n
        if (length(n) != 1 || !is.finite(n) || n < 1 || n != as.integer(n)) {
            stop("n must be a positive integer.")
        }
    }

    if (panel) {
        if (is.null(years)) years <- summary$years
        if (is.null(years) || length(years) == 0 ||
            anyNA(years) || any(!is.finite(years))) {
            stop("Supply finite years for panel generation.")
        }
        dep <- if (is.null(dependence)) summary$panel_dependence else dependence
        out <- h_generate_mock_panel(
            n = as.integer(n), years = years,
            continuous_stats = if (nrow(continuous_stats)) continuous_stats else NULL,
            categorical_stats = if (nrow(categorical_stats)) categorical_stats else NULL,
            group_cols = if (length(group_cols)) group_cols else NULL,
            group_weights = if (length(group_cols)) weights else NULL,
            dependence = dep, id_col = id_col, year_col = year_col,
            id_prefix = id_prefix, seed = seed
        )
        attr(out, "latent") <- NULL
    } else {
        dep <- if (is.null(dependence)) summary$dependence else dependence
        temporary <- function(name) {
            while (name %in% c(group_cols, variables)) name <- paste0(name, "_")
            name
        }
        temporary_id <- temporary(".mock_id")
        temporary_year <- temporary(".mock_year")
        out <- h_generate_mock_panel(
            n = as.integer(n), years = 1L,
            continuous_stats = if (nrow(continuous_stats)) continuous_stats else NULL,
            categorical_stats = if (nrow(categorical_stats)) categorical_stats else NULL,
            group_cols = if (length(group_cols)) group_cols else NULL,
            group_weights = if (length(group_cols)) weights else NULL,
            dependence = dep, id_col = temporary_id, year_col = temporary_year,
            seed = seed
        )
        out[[temporary_id]] <- NULL
        out[[temporary_year]] <- NULL
        attr(out, "latent") <- NULL
        out[[id_col]] <- paste0(id_prefix, formatC(seq_len(nrow(out)),
                                                   width = max(4, nchar(nrow(out))), flag = "0"))
        output_year <- if (year_col %in% names(out)) year_col else character(0)
        out <- out[, c(setdiff(group_cols, output_year),
                       setdiff(names(out), c(group_cols, id_col, output_year)),
                       id_col, output_year), drop = FALSE]
    }

    stats <- rbind(
        if (nrow(continuous_stats)) continuous_stats[
            c(group_cols, "variable", "missing_rate")
        ] else NULL,
        if (nrow(categorical_stats)) categorical_stats[
            c(group_cols, "variable", "missing_rate")
        ] else NULL
    )
    rownames(stats) <- NULL
    data_key <- if (length(group_cols)) {
        do.call(paste, c(lapply(out[group_cols], as.character), sep = "\r"))
    } else {
        rep(".all", nrow(out))
    }
    for (v in variables) {
        v_stats <- stats[stats$variable == v, , drop = FALSE]
        if (!nrow(v_stats)) next
        stats_key <- if (length(group_cols)) {
            do.call(paste, c(lapply(v_stats[group_cols], as.character), sep = "\r"))
        } else {
            rep(".all", nrow(v_stats))
        }
        missing_rate <- as.numeric(v_stats$missing_rate[match(data_key, stats_key)])
        missing <- which(is.finite(missing_rate) & runif(nrow(out)) < missing_rate)
        if (length(missing)) out[[v]][missing] <- NA
    }
    for (v in names(links)) {
        area <- out[[links[[v]]]]
        out[[v]][!is.na(area) & area <= 0 & !is.na(out[[v]])] <- 0
        out[[v]][is.na(area)] <- NA_real_
    }
    out
}
