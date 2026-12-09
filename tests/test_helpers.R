library(mockFADN)

expect_error <- function(expr, pattern) {
    error <- tryCatch({ force(expr); NULL }, error = identity)
    stopifnot(inherits(error, "error"), grepl(pattern, conditionMessage(error)))
}
expect_warning <- function(expr, pattern) {
    messages <- character(0)
    value <- withCallingHandlers(expr, warning = function(w) {
        messages <<- c(messages, conditionMessage(w))
        invokeRestart("muffleWarning")
    })
    stopifnot(any(grepl(pattern, messages)))
    value
}

d <- data.frame(
    ID = paste0("CONFIDENTIAL_FARM_", seq_len(24)),
    COUNTRY = rep(c("A", "B"), each = 12),
    CWHTC_A = rep(c(rep(0, 6), 1:6), 2),
    CWHTC_PRQ = rep(c(rep(0, 6), 1:6 * 4), 2),
    SIZE = seq_len(24),
    SIZE_COPY = seq_len(24) * 2,
    ORGANIC = rep(c("yes", "no"), 12)
)
rownames(d) <- d$ID
attr(d$COUNTRY, "private_metadata") <- d$ID
s <- h_summarise_fadn(d, group_cols = "COUNTRY")
stopifnot(
    !any(vapply(d$ID, function(id) any(grepl(id, capture.output(dput(s)), fixed = TRUE)), logical(1))),
    !any(c("ID") %in% s$variables),
    all(s$group_weights$count >= 3),
    all(is.na(s$continuous_stats$p25)),
    all(is.na(s$continuous_stats$p50)),
    all(is.na(s$continuous_stats$p75)),
    s$area_links[["CWHTC_PRQ"]] == "CWHTC_A"
)
m <- h_generate_mock_fadn(s, n = 1000, seed = 12)
stopifnot(
    nrow(m) == 1000, !anyDuplicated(m$ID), !any(m$ID %in% d$ID),
    any(m$CWHTC_A == 0), any(m$CWHTC_PRQ > 0),
    all(m$CWHTC_PRQ[m$CWHTC_A == 0] == 0),
    cor(m$SIZE, m$SIZE_COPY, method = "spearman") > .98,
    identical(m, h_generate_mock_fadn(s, n = 1000, seed = 12))
)
simple <- h_summarise_fadn(d, group_cols = "COUNTRY", compute_correlations = FALSE)
simple_mock <- h_generate_mock_fadn(simple, n = 1000, seed = 12)
stopifnot(
    identical(simple$continuous_stats, s$continuous_stats),
    identical(simple$categorical_stats, s$categorical_stats),
    identical(simple$group_weights, s$group_weights),
    is.null(simple$dependence$cor_core),
    nrow(simple_mock) == 1000,
    all(vapply(split(simple_mock, simple_mock$COUNTRY), function(x) {
        abs(cor(x$SIZE, x$SIZE_COPY)) < .1
    }, logical(1))),
    all(simple_mock$CWHTC_PRQ[simple_mock$CWHTC_A == 0] == 0),
    identical(s, h_summarise_fadn(d, group_cols = "COUNTRY",
                                   compute_correlations = TRUE))
)
expect_error(h_summarise_fadn(d, compute_correlations = NA), "compute_correlations")
expect_error(h_summarise_fadn(d, compute_correlations = 1), "compute_correlations")
expect_error(h_summarise_fadn(d, compute_correlations = c(TRUE, FALSE)), "compute_correlations")
expect_error(h_summarise_fadn(d, descriptive_only = NA), "descriptive_only")
expect_error(h_generate_mock_fadn(s, variables = "CWHTC_PRQ"), "linked area")
quantity_only <- h_summarise_fadn(d, variables = "CWHTC_PRQ")
stopifnot(length(quantity_only$area_links) == 0,
          nrow(h_generate_mock_fadn(quantity_only, n = 20)) == 20)
expect_error(h_summarise_fadn(d, variables = "CWHTC_PRQ",
                              area_links = c(CWHTC_PRQ = "CWHTC_A")), "linked area")
expect_error(h_summarise_fadn(d, variables = "ID"), "Identifier")
expect_error(h_summarise_fadn(d, group_cols = "ID"), "Identifier")
expect_error(h_summarise_fadn(d, min_farms = 2), "at least 3")
expect_error(h_summarise_fadn(d[names(d) != "ID"]), "id_col")
expect_error(h_generate_mock_fadn(s, panel = TRUE, years = 2020:2021), "year_col")

observations <- data.frame(
    COUNTRY = c("A", "A", "A", "B"),
    YEAR = c(2020, 2020, 2020, 2021),
    value = c(1, 2, NA, 10),
    other = c(NA_real_, NA_real_, Inf, 10),
    category = c("a", NA, "b", NA)
)
observed <- expect_warning(
    h_summarise_fadn(observations, group_cols = c("COUNTRY", "YEAR"),
                     descriptive_only = TRUE),
    "no disclosure controls"
)
a <- observed$continuous_stats[
    observed$continuous_stats$COUNTRY == "A" & observed$continuous_stats$variable == "value", ]
b <- observed$continuous_stats[
    observed$continuous_stats$COUNTRY == "B" & observed$continuous_stats$variable == "value", ]
missing_numeric <- observed$continuous_stats[
    observed$continuous_stats$COUNTRY == "A" & observed$continuous_stats$variable == "other", ]
a_categories <- observed$categorical_stats[observed$categorical_stats$COUNTRY == "A", ]
b_categories <- observed$categorical_stats[observed$categorical_stats$COUNTRY == "B", ]
stopifnot(
    a$mean == 1.5, abs(a$sd - sd(c(1, 2))) < 1e-12,
    a$min == 1, a$p25 == 1.25, a$p50 == 1.5, a$p75 == 1.75, a$max == 2,
    a$n == 2, abs(a$missing_rate - 1 / 3) < 1e-12,
    b$min == 10, b$p50 == 10, b$max == 10, is.na(b$sd),
    missing_numeric$n == 0, is.na(missing_numeric$mean),
    is.na(missing_numeric$min), missing_numeric$missing_rate == 1,
    identical(a_categories$level, c("a", "b", NA_character_)),
    all(a_categories$count == 1), all(a_categories$n == 2),
    is.na(b_categories$level), b_categories$count == 1, b_categories$n == 0
)
zero_summary <- expect_warning(
    h_summarise_fadn(
        data.frame(value = c(0, 0, 2, 4, NA_real_, Inf),
                   all_zero = c(0, 0, 0, 0, 0, Inf)),
        descriptive_only = TRUE
    ),
    "no disclosure controls"
)
value_stats <- zero_summary$continuous_stats[
    zero_summary$continuous_stats$variable == "value", ]
all_zero_stats <- zero_summary$continuous_stats[
    zero_summary$continuous_stats$variable == "all_zero", ]
stopifnot(
    value_stats$sum == 6, value_stats$n == 4,
    value_stats$mean_no_zeros == 3,
    abs(value_stats$sd_no_zeros - sd(c(2, 4))) < 1e-12,
    value_stats$min_no_zeros == 2, value_stats$p25_no_zeros == 2.5,
    value_stats$p50_no_zeros == 3, value_stats$p75_no_zeros == 3.5,
    value_stats$max_no_zeros == 4,
    value_stats$sum_no_zeros == 6, value_stats$n_no_zeros == 2,
    all_zero_stats$sum == 0, all_zero_stats$n_no_zeros == 0,
    all_zero_stats$sum_no_zeros == 0, is.na(all_zero_stats$mean_no_zeros)
)
expect_error(h_generate_mock_fadn(observed), "summary must be returned")
ungrouped <- expect_warning(
    h_summarise_fadn(observations, variables = "value", year_col = "YEAR",
                     min_farms = 1, descriptive_only = TRUE),
    "no disclosure controls"
)
stopifnot(ungrouped$continuous_stats$n == 3,
          ungrouped$continuous_stats$max == 10)
observations$COUNTRY[4] <- NA
missing_group <- expect_warning(
    h_summarise_fadn(observations, variables = "value", group_cols = "COUNTRY",
                     descriptive_only = TRUE),
    "no disclosure controls"
)
stopifnot(missing_group$continuous_stats$mean[
    is.na(missing_group$continuous_stats$COUNTRY)
] == 10)

small <- d
small$COUNTRY <- factor(c(rep("SECRET_SMALL_GROUP", 2), rep("A", 10), rep("B", 12)))
small_s <- expect_warning(h_summarise_fadn(small, group_cols = "COUNTRY"), "Small groups")
stopifnot(
    identical(small_s$group_weights$COUNTRY, "B"),
    small_s$n == 12,
    !any(grepl("SECRET_SMALL_GROUP", capture.output(dput(small_s)), fixed = TRUE))
)
expect_error(h_summarise_fadn(d[1:2, ]), "No groups")

rare <- d
rare$ORGANIC[1] <- "SECRET_RARE_LEVEL"
rare$SIZE[] <- 0
rare$SIZE[1] <- 999999
rare$SIZE_COPY[1] <- NA
rare_s <- expect_warning(h_summarise_fadn(rare, group_cols = "COUNTRY"), "Sparse variable")
rare_simple <- expect_warning(
    h_summarise_fadn(rare, group_cols = "COUNTRY", compute_correlations = FALSE),
    "Sparse variable"
)
stopifnot(
    identical(rare_simple$continuous_stats, rare_s$continuous_stats),
    identical(rare_simple$categorical_stats, rare_s$categorical_stats),
    !any(grepl("SECRET_RARE_LEVEL", capture.output(dput(rare_s)), fixed = TRUE)),
    all(is.na(rare_s$continuous_stats$mean[
        rare_s$continuous_stats$COUNTRY == "A" &
        rare_s$continuous_stats$variable %in% c("SIZE", "SIZE_COPY")
    ]))
)
rare_m <- h_generate_mock_fadn(rare_s, n = 100)
stopifnot(all(is.na(rare_m$SIZE[rare_m$COUNTRY == "A"])),
          all(is.na(rare_m$ORGANIC[rare_m$COUNTRY == "A"])))

panel <- rbind(transform(d, YEAR = 2020), transform(d, YEAR = 2021))
quantity_cross <- h_summarise_fadn(panel, variables = c("CWHTC_PRQ", "ORGANIC"),
                                   categorical = "ORGANIC", group_cols = c("YEAR", "COUNTRY"),
                                   id_col = "ID", year_col = "YEAR")
stopifnot(length(quantity_cross$area_links) == 0,
          nrow(h_generate_mock_fadn(quantity_cross, n = 100)) == 100)
area_alternatives <- transform(d, CWHTC_TA = CWHTC_A)
alternate_link <- h_summarise_fadn(area_alternatives, variables = c("CWHTC_TA", "CWHTC_PRQ"))
stopifnot(identical(unname(alternate_link$area_links["CWHTC_PRQ"]), "CWHTC_TA"))
categorical_area <- h_summarise_fadn(d, variables = c("CWHTC_A", "CWHTC_PRQ"),
                                    categorical = "CWHTC_A")
stopifnot(length(categorical_area$area_links) == 0)
ps <- h_summarise_fadn(panel, group_cols = "COUNTRY", id_col = "ID", year_col = "YEAR")
simple_ps <- h_summarise_fadn(panel, group_cols = "COUNTRY", id_col = "ID",
                              year_col = "YEAR", compute_correlations = FALSE)
simple_pm <- h_generate_mock_fadn(simple_ps, n = 100, panel = TRUE)
stopifnot(
    identical(simple_ps$continuous_stats, ps$continuous_stats),
    identical(simple_ps$panel_dependence$autocorr, ps$panel_dependence$autocorr),
    identical(simple_ps$panel_dependence$retention, ps$panel_dependence$retention),
    identical(simple_ps$panel_dependence$cat_persistence, ps$panel_dependence$cat_persistence),
    is.null(simple_ps$panel_dependence$cor_core),
    nrow(simple_pm) == 200
)
one_year <- h_summarise_fadn(panel[panel$YEAR == 2020, ], id_col = "ID",
                             year_col = "YEAR", compute_correlations = FALSE)
stopifnot(is.null(one_year$dependence$cor_core),
          is.na(one_year$panel_dependence$retention),
          all(is.na(one_year$panel_dependence$autocorr)),
          all(is.na(one_year$panel_dependence$cat_persistence)),
          nrow(h_generate_mock_fadn(one_year, n = 20, panel = TRUE)) == 20)
pm <- h_generate_mock_fadn(ps, n = 100, panel = TRUE)
stopifnot(
    nrow(pm) == 200,
    !any(pm$ID %in% d$ID),
    !anyDuplicated(pm[c("ID", "YEAR")]),
    length(unique(pm$ID)) == 100,
    all(pm$CWHTC_PRQ[pm$CWHTC_A == 0] == 0),
    is.null(attr(pm, "latent"))
)
few_farms <- panel[panel$ID %in% d$ID[1:2], ]
expect_error(h_summarise_fadn(few_farms, id_col = "ID", year_col = "YEAR"), "No groups")

cross <- h_summarise_fadn(panel, group_cols = c("COUNTRY", "YEAR"),
                          id_col = "ID", year_col = "YEAR")
cm <- h_generate_mock_fadn(cross, n = 100)
stopifnot(nrow(cm) == 100, setequal(cm$YEAR, 2020:2021))
expect_error(h_generate_mock_fadn(cross, panel = TRUE), "leave year_col")

custom <- data.frame(farm = paste0("private_", 1:12),
                     area = rep(c(0, 1), each = 6),
                     output = rep(c(0, 4), each = 6))
cs <- h_summarise_fadn(custom, id_col = "farm", area_links = c(output = "area"))
custom_mock <- h_generate_mock_fadn(cs, n = 100)
stopifnot(all(custom_mock$output[custom_mock$area == 0] == 0))

empty_links <- h_summarise_fadn(custom, id_col = "farm", area_links = character())
stopifnot(length(empty_links$area_links) == 0,
          nrow(h_generate_mock_fadn(empty_links, n = 20)) == 20)

threshold <- data.frame(ID = 1:6, value = c(0, 0, 0, 1, 2, 3))
ts <- h_summarise_fadn(threshold)
stopifnot(is.finite(ts$continuous_stats$mean))
threshold$value[3] <- 1
ts <- expect_warning(h_summarise_fadn(threshold), "Sparse variable")
stopifnot(is.na(ts$continuous_stats$mean))

only_cat <- h_summarise_fadn(d, variables = "ORGANIC")
stopifnot(nrow(h_generate_mock_fadn(only_cat, n = 20)) == 20)
only_cont <- h_summarise_fadn(d, variables = "SIZE")
stopifnot(nrow(h_generate_mock_fadn(only_cont, n = 20)) == 20)
all_missing <- d
all_missing$ORGANIC <- NA_character_
ams <- h_summarise_fadn(all_missing, variables = "ORGANIC")
stopifnot(all(is.na(h_generate_mock_fadn(ams, n = 20)$ORGANIC)))

missing_area <- d
missing_area$CWHTC_A[1:5] <- NA
mas <- expect_warning(h_summarise_fadn(missing_area, group_cols = "COUNTRY"), "Sparse variable")
mam <- h_generate_mock_fadn(mas, n = 200)
stopifnot(all(is.na(mam$CWHTC_PRQ[is.na(mam$CWHTC_A)])),
          all(mam$CWHTC_PRQ[!is.na(mam$CWHTC_A) & mam$CWHTC_A == 0] == 0))
rare_output <- d
rare_output$CWHTC_PRQ[1:12] <- 0
rare_output$CWHTC_PRQ[12] <- 999999
ros <- expect_warning(h_summarise_fadn(rare_output, group_cols = "COUNTRY"), "Sparse variable")
rom <- h_generate_mock_fadn(ros, n = 200)
stopifnot(all(is.na(rom$CWHTC_PRQ[rom$COUNTRY == "A"])))

panel_sparse <- panel
panel_sparse$SIZE[] <- NA
panel_sparse$SIZE[panel_sparse$ID %in% d$ID[1:2]] <- 1:4
ss <- expect_warning(h_summarise_fadn(panel_sparse, variables = "SIZE",
                                     id_col = "ID", year_col = "YEAR"), "Sparse variable")
ss_simple <- expect_warning(
    h_summarise_fadn(panel_sparse, variables = "SIZE", id_col = "ID",
                     year_col = "YEAR", compute_correlations = FALSE),
    "Sparse variable"
)
stopifnot(is.na(ss$panel_dependence$autocorr[["SIZE"]]),
          identical(ss_simple$panel_dependence$autocorr, ss$panel_dependence$autocorr))

repeated <- data.frame(
    ID = rep(1:12, each = 2),
    YEAR = rep(2020:2021, 12),
    first = rep(ifelse(1:12 <= 6, 1:12, NA), each = 2),
    overlap = rep(ifelse(1:12 >= 5 & 1:12 <= 10, 1:12, NA), each = 2),
    same = rep(ifelse(1:12 <= 6, (1:12) * 2, NA), each = 2),
    constant = 1,
    category = rep(c(rep(c("a", "a"), 6), rep(c("a", "b"), 6)))
)
repeated_summary <- h_summarise_fadn(repeated, id_col = "ID", year_col = "YEAR")
correlations <- repeated_summary$dependence$cor_core
stopifnot(
    correlations["first", "overlap"] == 0,
    correlations["overlap", "first"] == 0,
    abs(correlations["first", "same"] - 1) < 1e-12,
    correlations["first", "constant"] == 0,
    all(repeated_summary$categorical_stats$count == c(18, 6))
)
repeated$category <- rep(c(rep(c("rare", "rare"), 2),
                           rep(c("common", "common"), 10)))
repeated_cat <- expect_warning(
    h_summarise_fadn(repeated, variables = "category", id_col = "ID"),
    "Sparse variable"
)
stopifnot(all(is.na(repeated_cat$categorical_stats$level)))
repeated$category <- "only"
single_cat <- h_summarise_fadn(repeated, variables = "category", id_col = "ID")
stopifnot(identical(single_cat$categorical_stats$level, "only"))

uneven <- panel[-which(panel$YEAR == 2021 & panel$ID %in% d$ID[1:3]), ]
us <- h_summarise_fadn(uneven, variables = "SIZE", id_col = "ID", year_col = "YEAR")
um <- h_generate_mock_fadn(us, panel = TRUE)
stopifnot(nrow(um) == 2 * round(us$n_per_year))

single_year_farms <- data.frame(
    ID = c(rep("ONLY_ONE_FARM", 4), paste0("other_", 1:6)),
    YEAR = c(2017:2020, rep(2021, 6)),
    value = seq_len(10)
)
expect_error(h_summarise_fadn(single_year_farms, id_col = "ID", year_col = "YEAR"),
             "Each panel year")

saved <- tempfile(fileext = ".rds")
saveRDS(s, saved)
stopifnot(identical(m, h_generate_mock_fadn(readRDS(saved), n = 1000, seed = 12)))
unlink(saved)

cat("All helper regression tests passed.\n")
