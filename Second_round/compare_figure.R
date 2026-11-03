# 把同一個結果在各方法下的估計值畫在一起（資料：table/compare_all_methods.csv）
d <- read.csv("table/compare_all_methods.csv", stringsAsFactors = FALSE)
methods <- c("R1 OLS", "R1 PSM", "R2 OLS", "R2 PSM", "Panel OLS", "FE")
labs <- c("Round 1 OLS", "Round 1 PSM", "Round 2 OLS", "Round 2 PSM", "Panel pooled OLS", "Panel FE")
outs <- c("Happiness", "Quality of life", "Job satisfaction", "Family-life satisfaction",
          "Work-to-family conflict", "(1) Too tired after work")
col_a <- "#2a78d6"; col_b <- "#eb6834"
png("table/fe_fig5_method_compare.png", width = 9, height = 6.2, units = "in", res = 200)
par(mfrow = c(2, 3), mar = c(4.2, 1, 2.6, 1), oma = c(0, 8.5, 0, 0), cex = .72)
for (k in seq_along(outs)) {
  e <- d[d$outcome == outs[k], ]; y <- rev(seq_along(methods))
  m <- match(methods, e$method)
  lo <- e$b[m] - 1.96 * e$se[m]; hi <- e$b[m] + 1.96 * e$se[m]
  plot(NA, xlim = range(c(lo, hi, 0), na.rm = TRUE), ylim = c(.5, 6.5), yaxt = "n", ylab = "", bty = "n",
       xlab = "Estimate, in points of the outcome", main = outs[k])
  abline(v = 0, col = "grey55")
  if ((k - 1) %% 3 == 0) axis(2, at = y, labels = labs, las = 1, tick = FALSE, outer = FALSE, cex.axis = 1.05, xpd = NA)
  cl <- ifelse(methods == "FE", col_b, col_a); ph <- ifelse(methods == "FE", 17, 19)
  segments(lo, y, hi, y, col = cl, lwd = 2)
  points(e$b[m], y, pch = ph, col = cl, cex = 1.3)
}
dev.off()
