library(ggplot2)
library(ggtreeExtra)

quietly <- function(expr) {
    suppressMessages(suppressWarnings(expr))
}

test_that("geom_fruit works on layouts without position scales", {
    tr <- ggtree::read.tree(text = "((A:1,B:1):2,C:2);")
    d <- data.frame(tip = c("A", "B", "C"), value = 1:3,
                    stringsAsFactors = FALSE)

    for (lay in c("spiral", "daylight")) {
        p <- ggtree::ggtree(tr, layout = lay)
        expect_false(ggtreeExtra:::check_reverse(p))

        q <- p + geom_fruit(data = d, geom = geom_col,
                            mapping = aes(x = value, y = tip))
        expect_no_error(quietly(ggplot2::ggplot_build(q)))
    }
})

test_that("geom_fruit does not need the cached angle column", {
    tr <- ggtree::read.tree(text = "((A:1,B:1):2,C:2);")
    d <- data.frame(tip = c("A", "B", "C"), value = 1:3,
                    stringsAsFactors = FALSE)

    for (lay in c("rectangular", "circular", "fan")) {
        p <- ggtree::ggtree(tr, layout = lay)
        p$data$angle <- NULL

        q_col <- p + geom_fruit(data = d, geom = geom_col,
                                mapping = aes(x = value, y = tip))
        q_text <- p + geom_fruit(data = d, geom = geom_text,
                                 mapping = aes(x = value, y = tip,
                                               label = tip))
        expect_no_error(quietly(ggplot2::ggplot_build(q_col)))
        expect_no_error(quietly(ggplot2::ggplot_build(q_text)))
    }
})

test_that("geom_fruit geom_star works without the angle column", {
    skip_if_not_installed("ggstar")
    suppressPackageStartupMessages(library(ggstar))

    tr <- ggtree::read.tree(text = "((A:1,B:1):2,C:2);")
    d <- data.frame(tip = c("A", "B", "C"), value = 1:3,
                    stringsAsFactors = FALSE)
    p <- ggtree::ggtree(tr, layout = "circular")
    p$data$angle <- NULL

    q <- p + geom_fruit(data = d, geom = geom_star,
                        mapping = aes(x = value, y = tip))
    expect_no_error(quietly(ggplot2::ggplot_build(q)))
})
