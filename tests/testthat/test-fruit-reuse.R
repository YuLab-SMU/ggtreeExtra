library(ggplot2)
library(ggtreeExtra)

test_that("adding fruit layers does not change their positions in later plots", {
    tr <- ggtree::read.tree(text = "((A:1,B:1):2,C:2);")
    d <- expand.grid(tip = c("B", "A", "C"), track = c("RNA", "protein"),
                     stringsAsFactors = FALSE)
    base <- function() ggtree::ggtree(tr, layout = "circular")
    tiles <- function() geom_fruit(data = d, geom = geom_tile,
                                   mapping = ggplot2::aes(x = track, y = tip))
    marks <- function(position = "auto") {
        geom_fruit(data = d, geom = geom_point, position = position,
                   mapping = ggplot2::aes(x = track, y = tip))
    }
    radii <- function(p) {
        layers <- utils::tail(ggplot2::ggplot_build(p)$data, 2)
        lapply(layers, function(layer) sort(unique(layer$x)))
    }
    a <- tiles()
    b <- marks()
    shared <- radii(base() + geom_fruit_list(a, b))
    expect_equal(shared[[1]], shared[[2]])
    expect_true(is.na(b$params$position$hexpand))
    separate <- radii(base() + a + b)
    expect_equal(separate, radii(base() + tiles() + marks()))
    expect_gt(min(separate[[2]]), max(separate[[1]]))
    expect_true(is.na(a$params$position$hexpand))
    expect_true(is.na(b$params$position$hexpand))
    expect_equal(radii(base() + b + a), radii(base() + marks() + tiles()))

    pos <- position_identityx(hexpand = 10)
    fixed <- marks(pos)
    aligned <- radii(base() + geom_fruit_list(tiles(), fixed))
    expect_equal(aligned[[1]], aligned[[2]])
    expect_equal(pos$hexpand, 10)
    expect_gt(min(radii(base() + tiles() + fixed)[[2]]), 10)
})
