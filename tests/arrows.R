
library(lattice)

pdf("arrows.pdf")
oopt <- lattice.options(panel.error = stop)

## Issue #39: panel.arrows() inside panel.groups when panel.superpose passes 'type'
newdat <- read.table(text = "
    age    Sex distance      thi       tlo
      8 Female 21.20909 33.31712  9.101058
     10 Female 22.16818 34.15627 10.180096
     12 Female 23.12727 35.16402 11.090529
     14 Female 24.08636 36.34037 11.832354
      8   Male 22.61563 34.47677 10.754479
     10   Male 24.18438 35.96306 12.405693
     12   Male 25.75312 37.56526 13.940990
     14   Male 27.32187 39.28338 15.360370
", header = TRUE)

print(xyplot(distance ~ age, groups = Sex, data = newdat, ylim = c(0, 50),
             panel = panel.superpose.2, col = c("red", "blue"),
             panel.groups = function(x, y, lx, ux, subscripts, group.value, ...) {
                 x <- if (group.value == "Male") x - 0.1 else x + 0.1
                 panel.xyplot(x, y, ...)
                 panel.arrows(x0 = x, y0 = lx[subscripts],
                              x1 = x, y1 = ux[subscripts], ...)
             },
             lx = newdat$tlo, ux = newdat$thi))
grobs <- grid::grid.get("\\.arrows\\.", grep = TRUE, global = TRUE)
stopifnot(length(grobs) == 2L,
          all(vapply(grobs, function(g) identical(g$arrow$type, 1L), logical(1L))))

## panel.superpose with multi-element type and type = "g" (character(0) after stripping "g")
print(xyplot(distance ~ age, groups = Sex, data = newdat, ylim = c(0, 50),
             type = c("p", "l"),
             panel = panel.superpose,
             panel.groups = function(x, y, lx, ux, subscripts, ...) {
                 panel.xyplot(x, y, ...)
                 panel.arrows(x0 = x, y0 = lx[subscripts],
                              x1 = x, y1 = ux[subscripts],
                              ends = "both", length = 0.1, angle = 90, ...)
             },
             lx = newdat$tlo, ux = newdat$thi))
grobs <- grid::grid.get("\\.arrows\\.", grep = TRUE, global = TRUE)
stopifnot(length(grobs) == 2L,
          all(vapply(grobs, function(g) identical(g$arrow$type, 1L), logical(1L))))

print(xyplot(distance ~ age, groups = Sex, data = newdat, ylim = c(0, 50),
             type = "g",
             panel = panel.superpose,
             panel.groups = function(x, y, lx, ux, subscripts, ...) {
                 panel.xyplot(x, y, ...)
                 panel.arrows(x0 = x, y0 = lx[subscripts],
                              x1 = x, y1 = ux[subscripts], ...)
             },
             lx = newdat$tlo, ux = newdat$thi))
grobs <- grid::grid.get("\\.arrows\\.", grep = TRUE, global = TRUE)
stopifnot(length(grobs) == 2L,
          all(vapply(grobs, function(g) identical(g$arrow$type, 1L), logical(1L))))

## Non-grouped panel forwarding 'type' via '...'
print(xyplot(1:4 ~ 1:4, type = "b",
             panel = function(x, y, ...) {
                 panel.xyplot(x, y, ...)
                 panel.arrows(x0 = x, y0 = y - 0.5, x1 = x, y1 = y + 0.5, ...)
             }))
grob_panel <- grid::grid.get("\\.arrows\\.", grep = TRUE)
stopifnot(identical(grob_panel$arrow$type, 1L))

## Explicit arrow type ("open", "closed", vectorized, and factor) is preserved
print(xyplot(1:2 ~ 1:2,
             panel = function(x, y, ...) {
                 panel.arrows(x0 = x, y0 = y - 0.2, x1 = x, y1 = y + 0.2,
                              type = c("open", "closed"),
                              identifier = "explicit")
             }))
grob_explicit <- grid::grid.get("explicit.arrows", grep = TRUE)
stopifnot(identical(grob_explicit$arrow$type, c(1L, 2L)))

print(xyplot(1:2 ~ 1:2,
             panel = function(x, y, ...) {
                 panel.arrows(x0 = x, y0 = y - 0.2, x1 = x, y1 = y + 0.2,
                              type = factor("closed"),
                              identifier = "factor_closed")
             }))
grob_factor <- grid::grid.get("factor_closed.arrows", grep = TRUE)
stopifnot(identical(grob_factor$arrow$type, 2L))

## Invalid direct 'type' values still raise an error
grid::grid.newpage()
grid::pushViewport(grid::viewport())
for (bad_type in list("clsoed", 1, NA, NULL)) {
    err <- try(larrows(0, 0, 1, 1, type = bad_type), silent = TRUE)
    stopifnot(inherits(err, "try-error"))
}
grid::popViewport()

lattice.options(oopt)
dev.off()
