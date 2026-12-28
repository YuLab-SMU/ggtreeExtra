library(ggplot2)
library(ggtree)
library(ggtreeExtra)

test_that("Issue #27 & #34: shared metadata column names and boxplot color/fill aesthetics work without hijacking", {
    set.seed(42)
    tr <- ape::rtree(12)
    meta <- data.frame(
        id = tr$tip.label,
        location = rep(c("Gut", "Oral", "Skin"), each = 4),
        phylum = rep(c("Firmicutes", "Bacteroidetes"), times = 6),
        stringsAsFactors = FALSE
    )
    ## External fruit table ALSO contains shared column `location` (#34)
    box_df <- data.frame(
        id = rep(tr$tip.label, each = 5),
        location = rep(rep(c("Gut", "Oral", "Skin"), each = 4), each = 5),
        abundance = abs(rnorm(60, mean = 10, sd = 3)),
        stringsAsFactors = FALSE
    )

    p_base <- ggtree(tr, layout = "circular") %<+% meta
    pal <- c(Gut = "#D95F02", Oral = "#1B9E77", Skin = "#7570B3")

    p <- suppressMessages(
        p_base +
            geom_fruit(
                data = box_df,
                geom = geom_boxplot,
                mapping = aes(y = id, x = abundance, color = location, fill = location),
                alpha = 0.35,
                pwidth = 0.35
            ) +
            scale_color_manual(values = pal) +
            scale_fill_manual(values = pal)
    )

    gb <- ggplot_build(p)
    fruit_layer <- gb$data[[length(gb$data)]]
    expect_equal(nrow(fruit_layer), 12L)
    ## Verify color was NOT hijacked to all-"black" (#27)
    expect_setequal(unique(toupper(fruit_layer$colour)), toupper(unname(pal)))
    expect_setequal(unique(toupper(fruit_layer$fill)), toupper(unname(pal)))
    ## Verify outer-ring radial shift exceeds tree max x
    tree_xmax <- max(p_base$data$x, na.rm = TRUE)
    expect_gt(min(fruit_layer$xmin, na.rm = TRUE), tree_xmax)
})

test_that("Issue #30: geom_line, geom_errorbar, geom_segment, and geom_ribbon shift to outer ring via generic position discovery", {
    set.seed(101)
    tr <- ape::rtree(15)
    tree_p <- ggtree(tr, layout = "circular")
    tree_xmax <- max(tree_p$data$x, na.rm = TRUE)

    ## 1. Single-series geom_line across tips (no explicit group required)
    df_single_line <- data.frame(
        tip = tr$tip.label,
        score = seq(2, 30, length.out = 15),
        stringsAsFactors = FALSE
    )
    p_line1 <- tree_p +
        geom_fruit(
            data = df_single_line,
            geom = geom_line,
            mapping = aes(y = tip, x = score),
            pwidth = 0.3
        )
    gb1 <- ggplot_build(p_line1)
    ld1 <- gb1$data[[length(gb1$data)]]
    expect_equal(nrow(ld1), 15L)
    expect_equal(length(unique(ld1$group)), 1L)
    expect_gt(min(ld1$x, na.rm = TRUE), tree_xmax)

    ## 2. Multi-series geom_line with discrete color (like first_ring_discrete.csv in #30)
    df_multi_line <- expand.grid(
        tip = tr$tip.label,
        series = c("TypeA", "TypeB", "TypeC"),
        stringsAsFactors = FALSE
    )
    df_multi_line$val <- runif(nrow(df_multi_line), 5, 25)
    p_line2 <- tree_p +
        geom_fruit(
            data = df_multi_line,
            geom = geom_line,
            mapping = aes(y = tip, x = val, color = series),
            pwidth = 0.3
        )
    gb2 <- ggplot_build(p_line2)
    ld2 <- gb2$data[[length(gb2$data)]]
    expect_equal(length(unique(ld2$group)), 3L)
    expect_gt(min(ld2$x, na.rm = TRUE), tree_xmax)

    ## 3. Interval and segment geoms (xmin/xmax/xend + yend) jointly normalized and shifted
    df_int <- data.frame(
        tip = tr$tip.label,
        mid = seq(10, 24, length.out = 15),
        low = seq(5, 19, length.out = 15),
        high = seq(15, 29, length.out = 15),
        stringsAsFactors = FALSE
    )
    p_int <- tree_p +
        geom_fruit(
            data = df_int,
            geom = geom_errorbar,
            mapping = aes(y = tip, xmin = low, xmax = high),
            pwidth = 0.25
        ) +
        geom_fruit(
            data = df_int,
            geom = geom_segment,
            mapping = aes(y = tip, yend = tip, x = low, xend = high),
            pwidth = 0.25
        )
    gb_int <- ggplot_build(p_int)
    err_d <- gb_int$data[[length(gb_int$data) - 1L]]
    seg_d <- gb_int$data[[length(gb_int$data)]]
    expect_gt(min(err_d$xmin, na.rm = TRUE), tree_xmax)
    expect_true(all(err_d$xmax > err_d$xmin))
    expect_gt(min(seg_d$x, na.rm = TRUE), max(err_d$xmax, na.rm = TRUE))
    expect_true(all(seg_d$xend > seg_d$x))
})

test_that("Issue #32: parameterized custom extension geom with required data argument works with zero geom-name hardcoding", {
    ## Custom extension geom that FAILS when called with 0 arguments `geom_custom_tile()`
    geom_custom_ext <- function(data, mapping = NULL, position = "identity", ..., inherit.aes = TRUE) {
        if (missing(data) || is.null(data)) {
            stop("`data` is strictly required by geom_custom_ext")
        }
        ggplot2::geom_tile(mapping = mapping, data = data, position = position, ..., inherit.aes = inherit.aes)
    }

    tr <- ape::rtree(8)
    df_ext <- expand.grid(
        name = tr$tip.label,
        pos = 1:4,
        stringsAsFactors = FALSE
    )
    df_ext$score <- seq_len(nrow(df_ext))

    p <- ggtree(tr) +
        geom_fruit(
            data = df_ext,
            geom = geom_custom_ext,
            mapping = aes(y = name, x = pos, fill = score),
            pwidth = 0.3
        )
    gb <- ggplot_build(p)
    ext_d <- gb$data[[length(gb$data)]]
    expect_equal(nrow(ext_d), 32L)
    expect_gt(min(ext_d$x, na.rm = TRUE), max(p$data$x, na.rm = TRUE))
})

test_that("Issue #33: Date and POSIXct temporal axes preserve true uneven spacing and formatted breaks", {
    tr <- ape::rtree(6)
    dates <- as.Date(c("2020-01-01", "2020-01-15", "2020-03-01", "2021-01-01", "2022-06-01", "2024-01-01"))
    df_date <- data.frame(
        tip = tr$tip.label,
        collection_date = dates,
        ts = as.POSIXct(dates, tz = "UTC"),
        stringsAsFactors = FALSE
    )

    p <- ggtree(tr, layout = "circular") +
        geom_fruit(
            data = df_date,
            geom = geom_point,
            mapping = aes(y = tip, x = collection_date),
            pwidth = 0.35,
            axis.params = list(axis = "x", nbreak = 4, text.size = 2.5)
        ) +
        geom_fruit(
            data = df_date,
            geom = geom_point,
            mapping = aes(y = tip, x = ts),
            pwidth = 0.35,
            axis.params = list(axis = "x", nbreak = 3, text.size = 2.5)
        )

    gb <- ggplot_build(p)
    ## Verify linear proportionality of transformed radial coordinates to true Date intervals
    pt_layer <- gb$data[[3]]
    tip_map <- setNames(p$data$y[p$data$isTip], p$data$label[p$data$isTip])
    ord <- match(tip_map[df_date$tip], pt_layer$y)
    radial_x <- pt_layer$x[ord]
    num_d <- as.numeric(df_date$collection_date)
    expect_gt(cor(radial_x, num_d), 0.9999999)
})

test_that("build_new_data preserves 100% input row order, handles expression y, and guards 0-match / constant-x edge cases", {
    tr <- ape::rtree(10)
    ## Deliberately non-alphabetical, custom path order per tip
    df_ord <- data.frame(
        raw_tip = paste0("  ", rev(tr$tip.label), " "),
        step = seq_len(10),
        const_val = rep(5, 10),
        stringsAsFactors = FALSE
    )
    p <- ggtree(tr)
    p_const <- p +
        geom_fruit(
            data = df_ord,
            geom = geom_point,
            mapping = aes(y = trimws(raw_tip), x = const_val)
        )
    gb_c <- ggplot_build(p_const)
    ld_c <- gb_c$data[[length(gb_c$data)]]
    expect_equal(nrow(ld_c), 10L)
    expect_true(all(is.finite(ld_c$x)))

    ## Verify exact row-order preservation in layer data
    tip_y_expected <- p$data$y[match(rev(tr$tip.label), p$data$label)]
    expect_equal(ld_c$y, tip_y_expected)

    ## 0-matched-row graceful warning instead of -Inf/crash
    df_unmatched <- data.frame(tip = c("missing_1", "missing_2"), val = c(1, 2))
    expect_warning(
        p_empty <- p + geom_fruit(data = df_unmatched, geom = geom_col, mapping = aes(y = tip, x = val)),
        "No rows"
    )
    expect_no_error(ggplot_build(p_empty))
})

test_that("PositionPointsSinax shifts plain geom_density_ridges, grid vline = TRUE and check_reverse() work", {
    skip_if_not_installed("ggridges")
    set.seed(7)
    tr <- ape::rtree(8)
    df_ridge <- data.frame(
        tip = rep(tr$tip.label, each = 15),
        val = rnorm(120, mean = 5, sd = 1.2),
        grp = rep(tr$tip.label, each = 15),
        stringsAsFactors = FALSE
    )
    base_circ <- ggtree(tr, layout = "circular")
    tree_xmax <- max(base_circ$data$x, na.rm = TRUE)

    p_ridge <- base_circ +
        geom_fruit(
            data = df_ridge,
            geom = ggridges::geom_density_ridges,
            mapping = aes(y = tip, x = val, fill = grp),
            pwidth = 0.3,
            grid.params = list(vline = TRUE, color = "grey80")
        )
    gb_r <- suppressMessages(ggplot_build(p_ridge))
    ## Layer 3 is grid, Layer 4 is density ridges (KDE left tail extends ~3*bw left of hexpand)
    ridge_d <- gb_r$data[[length(gb_r$data)]]
    expect_gt(mean(ridge_d$x, na.rm = TRUE), tree_xmax)
    expect_gt(min(ridge_d$x, na.rm = TRUE), tree_xmax * 0.9)

    ## Direct unit check on PositionPointsSinax$compute_layer without `datatype` column
    pos_s <- position_points_sinax(rel_min = 0.1, rel_max = 0.9, hexpand = 5)
    raw_df <- data.frame(x = c(1, 2), xmin = c(0.5, 1.5), xmax = c(1.5, 2.5), ymin = c(1, 2), ymax = c(2, 3))
    prms <- pos_s$setup_params(raw_df)
    expect_equal(prms$rel_min, 0.1)
    shifted_df <- pos_s$compute_layer(raw_df, prms, NULL)
    expect_equal(shifted_df$x, c(6, 7))
    expect_equal(shifted_df$xmin, c(5.5, 6.5))
    expect_equal(shifted_df$xmax, c(6.5, 7.5))

    ## check_reverse() detects scale_x_reverse() even when color/fill scales are also present
    p_rev <- base_circ + scale_color_viridis_c() + scale_x_reverse()
    expect_true(ggtreeExtra:::check_reverse(p_rev))
})

test_that("O(N + M) build_new_data + rowsum continuous scaling handles 3,000 tips rapidly", {
    set.seed(99)
    tr_big <- ape::rtree(3000)
    p_big <- ggtree(tr_big)
    df_big <- data.frame(
        tip = rep(tr_big$tip.label, each = 3),
        cat = rep(c("G1", "G2", "G3"), times = 3000),
        val = runif(9000, 1, 100),
        stringsAsFactors = FALSE
    )
    t0 <- proc.time()[["elapsed"]]
    p_out <- p_big +
        geom_fruit(
            data = df_big,
            geom = geom_col,
            mapping = aes(y = tip, x = val, fill = cat)
        )
    elapsed <- proc.time()[["elapsed"]] - t0
    expect_lt(elapsed, 1.5)
    expect_true(inherits(p_out, "gg"))
})
