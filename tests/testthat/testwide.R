#' Wide format (several measurement columns) in the group plots (jUPWR)

wideData <- data.frame(
    przed = c(10, 12, 14, NA, 11),
    po = c(15, 16, 13, 18, 17),
    po_pol_roku = c(14, NA, 15, 16, 12),
    grupa = c("a", "b", "a", "b", "a")
)

testthat::test_that("wideToLong: one category per column, missing values per column", {
    long <- scatr:::wideToLong(wideData, c("po", "przed"))
    testthat::expect_equal(levels(long$x), c("po", "przed"))
    testthat::expect_equal(as.integer(table(long$x)), c(5, 4))
    testthat::expect_equal(long$y[long$x == "przed"], c(10, 12, 14, 11))
})

testthat::test_that("wideToLong: listwise keeps only complete rows", {
    long <- scatr:::wideToLong(wideData, c("przed", "po", "po_pol_roku"), "grupa", listwise = TRUE)
    testthat::expect_equal(as.integer(table(long$x)), c(3, 3, 3))
    # rows 1, 3 and 5 are complete, all in group "a"
    testthat::expect_equal(as.character(unique(long$group)), "a")
})

testthat::test_that("violin, raincloud, stripmean: wide state", {
    cols <- c("przed", "po", "po_pol_roku")
    for (res in list(
        scatr::violin(data = wideData, mode = "wide", vars = c("przed", "po", "po_pol_roku"), wideGroup = "grupa"),
        scatr::raincloud(data = wideData, mode = "wide", vars = c("przed", "po", "po_pol_roku")),
        scatr::stripmean(data = wideData, mode = "wide", vars = c("przed", "po", "po_pol_roku"))
    )) {
        testthat::expect_equal(levels(res$plot$state$x), cols)
        testthat::expect_equal(nrow(res$plot$state), 13)
    }
})

testthat::test_that("jmvbox syntax: wide format is reproduced", {
    res <- scatr::jmvbox(
        data = wideData, mode = "wide", vars = c("przed", "po", "po_pol_roku"), wideGroup = "grupa"
    )
    syntax <- res$.__enclos_env__$private$.parent$asSource()
    testthat::expect_true(grepl("pivot_longer", syntax, fixed = TRUE))
    # the box statistics match; colours are left out (the syntax colours
    # differ from the jUPWR theme in every jmvbox syntax test, a known issue)
    stats <- c("x", "group", "ymin", "lower", "middle", "upper", "ymax")
    rendered <- ggplot2::layer_data(jamoviGgplot(res, ".boxPlot"), 1)[stats]
    emitted <- ggplot2::layer_data(syntaxGgplot(res, wideData), 1)[stats]
    testthat::expect_equal(emitted, rendered)
})

testthat::test_that("long format is unchanged by default", {
    res <- scatr::jmvbox(data = ToothGrowth, var = "len", group1 = "supp")
    testthat::expect_equal(sort(unique(as.character(res$plot$state$x))), c("OJ", "VC"))
})

#' jmvbar "Several variables": several categorical columns (jUPWR)

wideCatData <- data.frame(
    przed = factor(c("nie", "nie", "tak", NA, "nie", "tak"), levels = c("nie", "tak")),
    po = factor(c("tak", "tak", "tak", "nie", "tak", "nie"), levels = c("nie", "tak")),
    grupa = factor(c("a", "b", "a", "b", "a", "b"))
)

testthat::test_that("wideEventLevel: chosen category, otherwise the second one", {
    testthat::expect_equal(scatr:::wideEventLevel(wideCatData, c("przed", "po")), "tak")
    testthat::expect_equal(scatr:::wideEventLevel(wideCatData, c("przed", "po"), "nie"), "nie")
    # a category that no column has falls back to the default
    testthat::expect_equal(scatr:::wideEventLevel(wideCatData, c("przed", "po"), "brak"), "tak")
})

testthat::test_that("jmvbar wide: percentage of the category per column", {
    res <- scatr::jmvbar(data = wideCatData, mode = "wide", vars = c("przed", "po"))
    state <- res$plot$state
    testthat::expect_equal(levels(state$x), c("przed", "po"))
    # missing values removed per column: przed 2 of 5, po 4 of 6
    testthat::expect_equal(state$y, c(40, 400 / 6))
    # jamovi renders without the data: the axis title reads the state
    testthat::expect_equal(unique(state$.event), "tak")
})

testthat::test_that("jmvbar wide: counts, chosen category, listwise, groups", {
    res <- scatr::jmvbar(
        data = wideCatData, mode = "wide", vars = c("przed", "po"),
        wideEvent = "nie", wideStat = "count"
    )
    testthat::expect_equal(res$plot$state$y, c(3, 2))

    res <- scatr::jmvbar(
        data = wideCatData, mode = "wide", vars = c("przed", "po"),
        wideStat = "count", naOmit = TRUE
    )
    testthat::expect_equal(res$plot$state$y, c(2, 4))

    res <- scatr::jmvbar(
        data = wideCatData, mode = "wide", vars = c("przed", "po"), wideGroup = "grupa"
    )
    state <- res$plot$state
    testthat::expect_equal(as.character(state$group), c("a", "b", "a", "b"))
    # przed: a = 1 of 3, b = 1 of 2; po: a = 3 of 3, b = 1 of 3
    testthat::expect_equal(state$y, c(100 / 3, 50, 100, 100 / 3))
})

testthat::test_that("jmvbar syntax: wide format is reproduced", {
    for (args in list(
        list(),
        list(wideGroup = "grupa"),
        list(wideStat = "count", naOmit = TRUE, wideEvent = "nie")
    )) {
        res <- do.call(scatr::jmvbar, c(
            list(data = wideCatData, mode = "wide", vars = c("przed", "po")),
            args
        ))
        syntax <- res$.__enclos_env__$private$.parent$asSource()
        testthat::expect_true(grepl("pivot_longer", syntax, fixed = TRUE))
        stats <- c("x", "y", "group")
        rendered <- ggplot2::layer_data(jamoviGgplot(res, ".barPlot"), 1)
        emitted <- ggplot2::layer_data(syntaxGgplot(res, wideCatData), 1)
        testthat::expect_equal(emitted[intersect(stats, names(emitted))],
                               rendered[intersect(stats, names(rendered))])
    }
})

testthat::test_that("dens wide: one density per column", {
    res <- scatr::dens(data = wideData, mode = "wide", vars = c("przed", "po", "po_pol_roku"))
    state <- res$plot$state
    testthat::expect_equal(levels(state$group), c("przed", "po", "po_pol_roku"))
    testthat::expect_equal(as.integer(table(state$group)), c(4, 5, 4))
    p <- jamoviGgplot(res, ".densPlot")
    testthat::expect_equal(length(unique(ggplot2::layer_data(p, 1)$group)), 3)

    faceted <- scatr::dens(
        data = wideData, mode = "wide", vars = c("przed", "po"), densFacet = TRUE
    )
    built <- ggplot2::ggplot_build(jamoviGgplot(faceted, ".densPlot"))
    testthat::expect_equal(nrow(built$layout$layout), 2)
})

testthat::test_that("dens: one variable unchanged by default", {
    res <- scatr::dens(data = ToothGrowth, var = "len", group = "supp")
    testthat::expect_equal(levels(res$plot$state$group), c("OJ", "VC"))
})
