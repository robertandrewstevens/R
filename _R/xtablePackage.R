# The xtable gallery
# Jonathan Swinton <jonathan@swintons.net>
# with small contributions from others
# January 31, 2014

library(xtable)

data(tli)

## Demonstrate data.frame
tli.table <- xtable(tli[1:10, ])
digits(tli.table)[c(2, 6)] <- 0
print(tli.table,floating = FALSE)
