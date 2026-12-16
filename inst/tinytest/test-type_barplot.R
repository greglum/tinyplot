source("helpers.R")
using("tinysnapshot")

f = function() {
  tinyplot(~ cyl, data = mtcars, type = "barplot")
}
expect_snapshot_plot(f, label = "barplot_simple")

f = function() {
  tinyplot(~ cyl | vs, data = mtcars, type = "barplot")
}
expect_snapshot_plot(f, label = "barplot_group")


f = function() {
  tinyplot(~ cyl | vs, data = mtcars, type = "barplot", beside = TRUE)
}
expect_snapshot_plot(f, label = "barplot_group_beside")

f = function() {
  tinyplot(~ cyl | vs, data = mtcars, type = "barplot", facet = "by")
}
expect_snapshot_plot(f, label = "barplot_facet")

f = function() {
  tinyplot(~ cyl | vs, data = mtcars, type = "barplot",
           facet = "by", facet.args = list(free = TRUE))
}
expect_snapshot_plot(f, label = "barplot_facet_free")

f = function() {
  tinyplot(extra ~ ID | group, facet = "by", data = sleep,
    type = "barplot", beside = TRUE)
}
expect_snapshot_plot(f, label = "barplot_aggregation")

f = function() {
  tinyplot(Freq ~ Sex | Survived, facet = ~ Class, data = as.data.frame(Titanic),
           type = "barplot", flip = TRUE, beside = TRUE)
}
expect_snapshot_plot(f, label = "barplot_flip_fancy")

f = function() {
  tinyplot(~ cyl, data = mtcars, type = "barplot", xlevels = 3:1)
}
expect_snapshot_plot(f, label = "barplot_xlevels_issue430")

f = function() {
  tab = as.data.frame(xtabs(~ cyl, data = mtcars))
  tinyplot(Freq ~ cyl, data = tab, type = "barplot")
  tinyplot_add(type = "text", labels = tab$Freq, pos = 3, xpd = TRUE)
}
expect_snapshot_plot(f, label = "barplot_text_issue469")

#
## Custom axis titles for one-sided barplots (issue #423)

f = function() {
  set.seed(2025)
  n = 100L
  grp = factor(sample(0:1, size = n, replace = TRUE))
  x = rpois(n, 5)
  plt(~ x | grp, type = "barplot", beside = TRUE, xlab = "Custom x title")   
}
expect_snapshot_plot(f, label = "barplot_custom_xtitle")

# issue #423
f = function() {
  set.seed(2025)
  n = 100L
  grp = factor(sample(0:1, size = n, replace = TRUE))
  x = rpois(n, 5)
  plt(~ x | grp, type = "barplot", beside = TRUE, ylab = "Custom y title")   
}
expect_snapshot_plot(f, label = "barplot_custom_ytitle")


# univariate formula: factor(y) ~ 1 infers barplot
f = function() {
  tinyplot(Species ~ 1, data = iris)
}
expect_snapshot_plot(f, label = "barplot_formula_y1")

# univariate formula: ~ factor(x) infers barplot
f = function() {
  tinyplot(~ Species, data = iris)
}
expect_snapshot_plot(f, label = "barplot_formula_univariate")


#
## offset argument

# Scalar offset shifts all bars
f = function() {
  tinyplot(extra ~ ID, data = sleep[sleep$group == 1, ],
    type = type_barplot(offset = 10))
}
expect_snapshot_plot(f, label = "barplot_offset_scalar")

# Vector offset (waterfall pattern)
f = function() {
  d = data.frame(x = factor(LETTERS[1:4]), y = c(10, 5, -3, 8))
  d$off = c(0, cumsum(d$y[-4]))
  tinyplot(y ~ x, data = d, type = type_barplot(offset = d$off))
}
expect_snapshot_plot(f, label = "barplot_offset_waterfall")

# Offset + beside with grouping
f = function() {
  tinyplot(extra ~ ID | group, data = sleep,
    type = type_barplot(beside = TRUE, offset = rep(1, 10)))
}
expect_snapshot_plot(f, label = "barplot_offset_beside_group")

# Offset + stacked
f = function() {
  tinyplot(Freq ~ Sex | Survived, data = as.data.frame(Titanic)[1:8, ],
    type = type_barplot(offset = c(10, 20)))
}
expect_snapshot_plot(f, label = "barplot_offset_stacked")

# Offset + flip
f = function() {
  d = data.frame(x = factor(LETTERS[1:3]), y = c(5, 3, 7))
  tinyplot(y ~ x, data = d, type = type_barplot(offset = c(2, 4, 1)), flip = TRUE)
}
expect_snapshot_plot(f, label = "barplot_offset_flip")

# Offset + center warns and ignores center
expect_warning(
  tinyplot(~ cyl | vs, data = mtcars,
    type = type_barplot(offset = c(5, 10, 15), center = TRUE)),
  "cannot be combined"
)

# Wrong offset length errors
expect_error(
  tinyplot(~ cyl, data = mtcars, type = type_barplot(offset = c(1, 2))),
  "must be length"
)


#
## by-level offset ("set aside" / diverging-Likert)

hec = as.data.frame(proportions(HairEyeColor, 2:3))

# Character offset auto-places a set-aside category (the #420 use case)
f = function() {
  tinyplot(Freq ~ Eye | Hair, facet = Sex ~ 1, data = hec, type = "barplot",
    center = TRUE, flip = TRUE, lighten = FALSE, offset = "Red",
    yaxl = "percent")
}
expect_snapshot_plot(f, label = "barplot_offset_aside")

# Named numeric offset places a set-aside category at an explicit baseline
f = function() {
  tinyplot(Freq ~ Eye | Hair, facet = Sex ~ 1, data = hec, type = "barplot",
    center = TRUE, flip = TRUE, lighten = FALSE, offset = c(Red = 1.1),
    yaxl = "percent")
}
expect_snapshot_plot(f, label = "barplot_offset_aside_explicit")

# Invalid by-level offsets error
expect_error( # unknown level
  tinyplot(~ cyl | vs, data = mtcars, type = type_barplot(offset = "nope")),
  "must name levels"
)
expect_error( # no `by` grouping
  tinyplot(~ cyl, data = mtcars, type = type_barplot(offset = "4")),
  "requires a 'by' grouping"
)
expect_error( # requires stacked bars
  tinyplot(~ cyl | vs, data = mtcars,
    type = type_barplot(offset = "0", beside = TRUE)),
  "requires stacked bars"
)

# xlab = NA should suppress the axis title, not error (#635)

f = function() {
  tinyplot(~ Species, data = iris, type = "barplot", xlab = NA)
}
expect_snapshot_plot(f, label = "barplot_xlab_na_issue635")

# Lighter opaque grouped fills (#646). The grouped bar fill should default to a
# lighter, opaque tint of the palette colour, and `lighten = FALSE` should fall
# back to the fully-saturated palette colour.
f = function() {
  tinyplot(~ cyl | vs, data = mtcars,
    type = type_barplot(lighten = FALSE), theme = "clean2")
}
expect_snapshot_plot(f, label = "barplot_group_lighten_false")


#
## xord -----

# sort bars by height -- not previously possible without relevelling by hand
f = function() tinyplot(~ cyl, data = mtcars, type = type_barplot(xord = "desc"))
expect_snapshot_plot(f, label = "barplot_xord_desc")

f = function() tinyplot(~ cyl, data = mtcars, type = type_barplot(xord = "rev"))
expect_snapshot_plot(f, label = "barplot_xord_rev")

# `xord` must rank the *aggregated* bars, not the raw cells. With unequal cell
# counts these two order the bars oppositely (means: few>mid>many; sums:
# many>mid>few), so the pair pins the ranking to whatever `fun` actually drew.
bars = data.frame(
  g = factor(rep(c("few", "many", "mid"), times = c(1, 6, 3))),
  v = c(10, rep(3, 6), rep(5, 3))
)

f = function() tinyplot(v ~ g, data = bars, type = type_barplot(xord = "desc"))
expect_snapshot_plot(f, label = "barplot_xord_aggregated_mean")

f = function() tinyplot(v ~ g, data = bars, type = type_barplot(xord = "desc", fun = sum))
expect_snapshot_plot(f, label = "barplot_xord_aggregated_sum")

# `FUN` is a backwards-compatible alias for `fun` (this type's released
# spelling); `fun` wins if both are given. No other type accepts `FUN`. (#695)
expect_equal(type_barplot(FUN = sum), type_barplot(fun = sum))
expect_equal(type_barplot(fun = median, FUN = sum), type_barplot(fun = median))
expect_equal(type_barplot(5/6, FALSE, FALSE, NULL, sum), type_barplot(fun = sum))


# `xord` no longer accepts explicit levels; that is what `xlevels` is for
expect_error(
  tinyplot(~ cyl, data = mtcars, type = type_barplot(xord = c("8", "6", "4"))),
  pattern = "must be NULL"
)
# and `xlevels` no longer accepts the ord keywords: a keyword matches none of
# the levels, which is fatal rather than a silent all-NA factor
expect_error(
  tinyplot(~ cyl, data = mtcars, type = type_barplot(xlevels = "asis")),
  pattern = "matches none of the levels"
)

# `xord` is validated even where the ordering itself is a no-op, so that a typo
# does not lie dormant until the data gains a second category
one_level = data.frame(g = factor("only"), v = 1)
expect_error(
  tinyplot(v ~ g, data = one_level, type = type_barplot(xord = "des")),
  pattern = "must be NULL"
)

# "start"/"end" name a position along a secondary axis, which x-categories do
# not have; offering them here would silently alias "desc" (ungrouped) or
# silently re-read as "first/last `by` level" (grouped)
expect_error(
  tinyplot(~ cyl, data = mtcars, type = type_barplot(xord = "end")),
  pattern = "not available for this plot type"
)

# a bar is a single aggregate, so it has no variance to rank on: "minvar" is
# not part of this type's vocabulary at all
expect_error(
  tinyplot(~ cyl | vs, data = mtcars, type = type_barplot(xord = "minvar")),
  pattern = "must be NULL"
)

# a ranking function may not ask for `x` here: bar categories are a flat set,
# so the only thing to hand over would be the `by` level index -- a nominal
# code that lm() would happily regress on and return a meaningless number
expect_error(
  tinyplot(~ cyl | vs, data = mtcars,
           type = type_barplot(xord = function(y, x) coef(lm(y ~ x))[2])),
  pattern = "no secondary axis"
)
# ...but a plain function is fine. "asc" is now the direct route to ascending
# order, and must agree with the function that used to be the only way there
f = function() tinyplot(~ cyl, data = mtcars, type = type_barplot(xord = function(y) sum(y)))
expect_snapshot_plot(f, label = "barplot_xord_ascending")

f = function() tinyplot(~ cyl, data = mtcars, type = type_barplot(xord = "asc"))
expect_snapshot_plot(f, label = "barplot_xord_ascending")

# naming a strict subset of levels silently dropped the rest to NA, taking
# those observations out of the plot without a word (#645 follow-up)
expect_warning(
  tinyplot(~ cyl, data = mtcars, type = type_barplot(xlevels = c("8", "4"))),
  pattern = "omits 1 of the 3 levels"
)

asis_dat = data.frame(
  g = factor(c("z", "z", "a", "m", "m", "m")),   # appearance z,a,m; levels a,m,z
  v = c(5, 5, 1, 3, 3, 3)
)
# what "asis" computes: appearance order, not level order
expect_equal(
  levels(tinyplot:::sanitize_ord(asis_dat$g, NULL, NULL, "asis", keywords = tinyplot:::ord_keywords_scalar)),
  c("z", "a", "m")
)
# ...and *where* barplot applies it, which the unit call above cannot check:
# "asis" has to run before aggregate(), which sorts on the grouping columns and
# would otherwise leave it returning plain level order. The ranking keywords
# have the opposite requirement, so the two are applied at different points.
f = function() tinyplot(v ~ g, data = asis_dat, type = type_barplot(xord = "asis"))
expect_snapshot_plot(f, label = "barplot_xord_asis")


# xaxl dictionary relabelling (replaces deprecated, type-specific xaxalabels)
f = function() {
  tinyplot(~ cyl, data = mtcars, type = "barplot",
           xaxl = c("4" = "four", "6" = "six", "8" = "eight"))
}
expect_snapshot_plot(f, label = "barplot_xaxl_dict")



# What is a cell that no observation reaches worth? aggregate() completes the
# x-by-facet grid so that stacking has somewhere to stand, then fills those
# invented cells with NA rather than calling `fun` on them -- so `fun`'s own answer
# for no data decides. A *mean* of nothing is undefined, so nothing is drawn:
# here carb = 1 is unobserved for vs = 0, and carb = 3, 6, 8 for vs = 1. (#711)
f = function() {
  tinyplot(mpg ~ factor(carb), data = mtcars, type = "barplot", facet = ~vs,
           facet.args = list(ncol = 1))
}
expect_snapshot_plot(f, label = "barplot_facet_unobserved")

# ... whereas a *count* of nothing is 0, a real value, so the bar draws (flat,
# along the baseline). cyl = 8 never occurs with vs = 1.
f = function() {
  tinyplot(~ cyl | vs, data = mtcars, type = "barplot", facet = "by",
           facet.args = list(ncol = 1))
}
expect_snapshot_plot(f, label = "barplot_facet_unobserved_count")

# `offset` moves the baseline, and a zero-height bar only reads as zero from a
# zero baseline, so an offset layout draws nothing there whatever `fun` says. Every
# item here has just one of the two `by` levels, so 5 of the 10 cells are empty.
wf = data.frame(item = factor(c("Sales", "Costs", "TOTAL"), levels = c("Sales", "Costs", "TOTAL")),
                value = c(100, -80, 20))
wf$off = c(0, 100, 0)
f = function() {
  tinyplot(value ~ item | I(value < 0), data = wf, legend = FALSE,
           type = type_barplot(offset = wf$off, fun = sum))
}
expect_snapshot_plot(f, label = "barplot_offset_unobserved_sum")

# `na.as.zero` overrides the `fun`-derived default either way
f = function() {
  tinyplot(mpg ~ factor(carb), data = mtcars, facet = ~vs,
           type = type_barplot(na.as.zero = TRUE),
           facet.args = list(ncol = 1))
}
expect_snapshot_plot(f, label = "barplot_na_as_zero_true")

f = function() {
  tinyplot(~ cyl | vs, data = mtcars, facet = "by",
           type = type_barplot(na.as.zero = FALSE),
           facet.args = list(ncol = 1))
}
expect_snapshot_plot(f, label = "barplot_na_as_zero_false")

expect_error(
  tinyplot(~ cyl, data = mtcars, type = type_barplot(na.as.zero = "yes")),
  pattern = "na.as.zero"
)

# Mapping two aesthetics to the same variable leaves only the diagonal cells able
# to hold data, so the rest are impossible rather than empty and are never marked
# as zeros -- not even with na.as.zero = TRUE. (#711)
f = function() {
  tinyplot(~ cyl | cyl, data = mtcars, type = "barplot", legend = FALSE,
           main = "by == x: no phantom bars")
}
expect_snapshot_plot(f, label = "barplot_by_equals_x")

# ... and the same where the facet, rather than x, repeats the `by` variable. The
# `facet = "by"` keyword form of this is covered by barplot_facet above; here the
# variable is simply named twice, which the keyword flag alone would miss.
f = function() {
  tinyplot(~ carb | vs, data = mtcars, type = "barplot", facet = ~vs,
           facet.args = list(ncol = 1), main = "facet == by (same variable)")
}
expect_snapshot_plot(f, label = "barplot_facet_equals_by")

# ... while a genuine zero still draws (and is still `drop.zeros`' business)
zero_dat = data.frame(g = factor(c("a", "b", "c")), v = c(2, 0, 3))
f = function() tinyplot(v ~ g, data = zero_dat, type = "barplot")
expect_snapshot_plot(f, label = "barplot_genuine_zero")
# A named atomic vector (#714)
f = function() tinyplot(c("A" = 1, "B" = 2, "C" = 3), type = "barplot")
expect_snapshot_plot(f, label = "barplot_named_vector")

#
## Stacked bars with negative values (#664)

# Rectangles in drawing order (facet, then `by` group, vectorised over x), read
# off the display list so that flipping and faceting are included.
bar_rects = function(...) {
  pdf(NULL)
  on.exit(dev.off())
  dev.control("enable")
  tinyplot(...)
  usr = par("usr")
  dl = recordPlot()[[1]]
  r = Filter(function(e) identical(e[[2]][[1]][["name"]], "C_rect"), dl)
  r = do.call(rbind, lapply(seq_along(r), function(i) {
    a = r[[i]][[2]]
    data.frame(grp = i, xl = a[[2]], yb = a[[3]], xr = a[[4]], yt = a[[5]])
  }))
  list(rects = r, usr = usr)
}

sgn = data.frame(
  x = factor(rep("a", 4)),
  g = factor(c("p1", "n1", "p2", "n2"), levels = c("p1", "n1", "p2", "n2")),
  y = c(4, -3, 2, -1)
)
expect_silent(bar_rects(y ~ x | g, data = sgn, type = "barplot"))
res = bar_rects(y ~ x | g, data = sgn, type = "barplot")
# positives stack up from zero, negatives down, each in level order
expect_equal(res$rects$grp, 1:4)
expect_equal(res$rects$yb, c(0, -3, 4, -4))
expect_equal(res$rects$yt, c(4, 0, 6, -3))
expect_equal(res$rects$xl, rep(1 - 5/12, 4))
expect_equal(res$rects$xr, rep(1 + 5/12, 4))
# y-range spans the separate extents: +6 and -4
expect_equal(res$usr[3:4], c(-4, 6) * 1.02)

# flipped: the same stacks along the x-axis
res = bar_rects(y ~ x | g, data = sgn, type = "barplot", flip = TRUE)
expect_equal(res$rects$xl, c(0, -3, 4, -4))
expect_equal(res$rects$xr, c(4, 0, 6, -3))
expect_equal(res$usr[1:2], c(-4, 6) * 1.02)

# explicit limits are respected and leave the stacks unchanged
res = bar_rects(y ~ x | g, data = sgn, type = "barplot", ylim = c(-10, 10))
expect_equal(res$usr[3:4], c(-10, 10))
expect_equal(res$rects$yb, c(0, -3, 4, -4))
expect_equal(res$rects$yt, c(4, 0, 6, -3))

# a category that changes sign across x switches stacks, keeping its order
rev_dat = data.frame(
  date = factor(rep(c("d1", "d2"), each = 2)),
  g = factor(rep(c("A", "B"), 2)),
  y = c(3, -1, -2, 4)
)
res = bar_rects(y ~ date | g, data = rev_dat, type = "barplot")
# group A at d1 and d2, then group B at d1 and d2
expect_equal(res$rects$grp, c(1, 1, 2, 2))
expect_equal(res$rects$yb, c(0, -2, -1, 0))
expect_equal(res$rects$yt, c(3, 0, 0, 4))
expect_equal(res$usr[3:4], c(-2, 4) * 1.02)

# all-negative stacks hang down from zero
neg_dat = data.frame(x = factor(c("a", "a")), g = factor(c("A", "B")), y = c(-2, -3))
res = bar_rects(y ~ x | g, data = neg_dat, type = "barplot")
expect_equal(res$rects$yb, c(-2, -5))
expect_equal(res$rects$yt, c(0, -2))
expect_equal(res$usr[3:4], c(-5.1, 0))

# all-positive stacks are unchanged (and still need no `beside`)
pos_dat = data.frame(x = factor(c("a", "a")), g = factor(c("A", "B")), y = c(2, 3))
expect_silent(bar_rects(y ~ x | g, data = pos_dat, type = "barplot"))
res = bar_rects(y ~ x | g, data = pos_dat, type = "barplot")
expect_equal(res$rects$yb, c(0, 2))
expect_equal(res$rects$yt, c(2, 5))

# a zero sits on the positive stack, as in an all-positive chart
zero_sgn = data.frame(
  x = factor(rep("a", 3)), g = factor(c("A", "B", "C")), y = c(2, 0, -1)
)
res = bar_rects(y ~ x | g, data = zero_sgn, type = "barplot")
expect_equal(res$rects$yb, c(0, 2, -1))
expect_equal(res$rects$yt, c(2, 2, 0))

# an unobserved cell (mean of nothing) is not drawn and does not shift others
miss_dat = data.frame(
  x = factor(c("a", "a", "b")), g = factor(c("A", "B", "A")), y = c(2, -1, -3)
)
res = bar_rects(y ~ x | g, data = miss_dat, type = "barplot")
expect_equal(nrow(res$rects), 3L)
expect_equal(res$rects$grp, c(1, 1, 2))
expect_equal(res$rects$yb, c(0, -3, -1))
expect_equal(res$rects$yt, c(2, 0, 0))
expect_equal(res$usr[3:4], c(-3, 2) * 1.02)

# facets stack within each panel
fac_dat = data.frame(
  x = factor(rep("a", 4)), g = factor(rep(c("A", "B"), 2)),
  f = factor(rep(c("F1", "F2"), each = 2)), y = c(1, -2, -3, 4)
)
res = bar_rects(y ~ x | g, data = fac_dat, facet = ~f, type = "barplot")
# panel F1 (groups A, B), then panel F2
expect_equal(res$rects$grp, 1:4)
expect_equal(res$rects$yb, c(0, -2, -3, 0))
expect_equal(res$rects$yt, c(1, 0, 0, 4))

# centering has no signed split, so it still falls back to `beside`
expect_warning(
  tinyplot(y ~ x | g, data = sgn, type = type_barplot(center = TRUE)),
  "'center' is used"
)

# an explicit offset keeps one running total across signs (as before)
res = bar_rects(y ~ x | g, data = sgn, type = type_barplot(offset = 0))
expect_equal(res$rects$yb, c(0, 4, 1, 3))
expect_equal(res$rects$yt, c(4, 1, 3, 2))
