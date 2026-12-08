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
expect_error(h_generate_mock_fadn(s, variables = "CWHTC_PRQ"), "linked area")
expect_error(h_summarise_fadn(d, variables = "CWHTC_PRQ"), "linked area")
expect_error(h_summarise_fadn(d, variables = "ID"), "Identifier")
expect_error(h_summarise_fadn(d, group_cols = "ID"), "Identifier")
expect_error(h_summarise_fadn(d, min_farms = 2), "at least 3")
expect_error(h_summarise_fadn(d[names(d) != "ID"]), "id_col")
expect_error(h_generate_mock_fadn(s, panel = TRUE, years = 2020:2021), "year_col")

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
stopifnot(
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
ps <- h_summarise_fadn(panel, group_cols = "COUNTRY", id_col = "ID", year_col = "YEAR")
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
stopifnot(is.na(ss$panel_dependence$autocorr[["SIZE"]]))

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
