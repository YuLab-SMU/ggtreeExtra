library(ggplot2)
library(ggtreeExtra)

quietly <- function(expr) {
    suppressMessages(suppressWarnings(expr))
}

test_that("geom_fruit works on the crown layout", {
    skip_if_not(exists("coord_crown", envir = asNamespace("ggtree")),
                "ggtree does not provide the crown layout")

    tr <- ggtree::read.tree(text = "((A:1,B:1):2,(C:1,D:1):2);")
    d <- data.frame(tip = tr$tip.label, value = seq_along(tr$tip.label),
                    stringsAsFactors = FALSE)
    p <- ggtree::ggtree(tr, layout = "crown")
    p$data$angle <- NULL

    q_col <- p + geom_fruit(data = d, geom = geom_col,
                            mapping = aes(x = value, y = tip))
    q_text <- p + geom_fruit(data = d, geom = geom_text,
                             mapping = aes(x = value, y = tip, label = tip))
    expect_no_error(quietly(ggplot2::ggplot_build(q_col)))
    expect_no_error(quietly(ggplot2::ggplot_build(q_text)))
    expect_no_error(quietly(ggplot2::ggplotGrob(q_col)))

    d_tile <- data.frame(tip = rep(tr$tip.label, 2),
                         track = rep(c("A", "B"), each = 4),
                         value = seq_len(8),
                         stringsAsFactors = FALSE)
    q_tile <- p + geom_fruit(data = d_tile, geom = geom_tile,
                             mapping = aes(x = track, y = tip, fill = value))
    expect_no_error(quietly(ggplot2::ggplot_build(q_tile)))
    expect_no_error(quietly(ggplot2::ggplotGrob(q_tile)))
})

test_that("geom_fruit geom_star works on the crown layout", {
    skip_if_not_installed("ggstar")
    suppressPackageStartupMessages(library(ggstar))
    skip_if_not(exists("coord_crown", envir = asNamespace("ggtree")),
                "ggtree does not provide the crown layout")

    tr <- ggtree::read.tree(text = "((A:1,B:1):2,(C:1,D:1):2);")
    d <- data.frame(tip = tr$tip.label, value = seq_along(tr$tip.label),
                    stringsAsFactors = FALSE)
    p <- ggtree::ggtree(tr, layout = "crown")
    p$data$angle <- NULL

    q <- p + geom_fruit(data = d, geom = geom_star,
                        mapping = aes(x = value, y = tip))
    expect_no_error(quietly(ggplot2::ggplot_build(q)))
    expect_no_error(quietly(ggplot2::ggplotGrob(q)))
})
