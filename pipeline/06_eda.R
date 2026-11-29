# 06_eda.R
# Descriptive figures and table: Table II, Figs. 2 and 3 (base R only).
#   Input : pipeline/projects_clean.csv
#   Output: pipeline/fig_sector.pdf, pipeline/fig_cost_duration.pdf, printed table
# Usage: Rscript pipeline/06_eda.R [clean.csv] [output folder]

args <- commandArgs(trailingOnly = TRUE)
clean_path <- if (length(args) >= 1) args[1] else "pipeline/projects_clean.csv"
out_dir    <- if (length(args) >= 2) args[2] else "pipeline"
d <- read.csv(clean_path, stringsAsFactors = FALSE, na.strings = c("", "NA"))
m <- d[!is.na(d$label_anticipated) & !is.na(d$approval_year), ]

# ---------- overrun share by sector (sectors with >= 20 projects) ----------
s <- aggregate(label_anticipated ~ sector, data = m, FUN = mean)
s$n <- as.vector(table(m$sector)[s$sector])
s <- s[s$n >= 20, ]; s <- s[order(s$label_anticipated), ]
cat("sectors shown:", nrow(s), "of", length(unique(m$sector)), "| projects covered:", sum(s$n), "\n")
print(s, row.names = FALSE)
pdf(file.path(out_dir, "fig_sector.pdf"), width = 3.5, height = 2.2, pointsize = 8)
short <- c("Road Transport And Highways" = "Roads", "Department Of Higher Education" = "Higher education",
           "Urban Development" = "Urban development", "Water Resources" = "Water resources",
           "Civil Aviation" = "Civil aviation")
lab <- ifelse(s$sector %in% names(short), short[s$sector], s$sector)
par(mar = c(3.2, 7, 0.6, 0.6), mgp = c(2.1, 0.6, 0))
bp <- barplot(100 * s$label_anticipated, horiz = TRUE, names.arg = lab, las = 1, col = "grey60",
              border = NA, xlim = c(0, 70), xlab = "Overrun by estimate (%)", cex.names = 0.85)
abline(v = 100 * mean(m$label_anticipated), lty = 3)            # overall share, drawn before the counts
text(67, bp, s$n, adj = 1, cex = 0.75)                          # project counts in a fixed column at the right
mtext("n", side = 3, at = 67, adj = 1, line = -0.6, cex = 0.75)
dev.off()

# ---------- overrun share by quintile of cost and planned duration ----------
q <- function(x) cut(x, quantile(x, 0:5 / 5, na.rm = TRUE), include.lowest = TRUE, labels = 1:5)
m$cq <- q(m$cost_original); m$dq <- q(m$planned_duration)
rc <- tapply(m$label_anticipated, m$cq, mean); rd <- tapply(m$label_anticipated, m$dq, mean)
cat("\ncost quintile upper bounds (Rs crore):", round(quantile(m$cost_original, 1:5 / 5)), "\n")
cat("overrun share by cost quintile:", round(100 * rc, 1), "\n")
cat("duration quintile upper bounds (months):", round(quantile(m$planned_duration, 1:5 / 5, na.rm = TRUE)), "\n")
cat("overrun share by duration quintile:", round(100 * rd, 1), "\n")
pdf(file.path(out_dir, "fig_cost_duration.pdf"), width = 3.5, height = 1.9, pointsize = 8)
par(mfrow = c(1, 2), mar = c(3.2, 3.4, 0.6, 0.4), mgp = c(2.1, 0.6, 0))
barplot(100 * rc, col = "grey60", border = NA, ylim = c(0, 50), las = 1,
        xlab = "Original cost quintile", ylab = "Overrun by estimate (%)")
barplot(100 * rd, col = "grey60", border = NA, ylim = c(0, 50), las = 1,
        xlab = "Planned duration quintile", ylab = "")
dev.off()

# ---------- descriptive table by label ----------
desc <- function(x) c(n = nrow(x), cost_med = median(x$cost_original),
  dur_med = median(x$planned_duration, na.rm = TRUE), year_med = median(x$approval_year),
  spent_med = median(x$spent_share, na.rm = TRUE))
cat("\ndescriptives (medians): overrun vs. no overrun vs. all\n")
print(round(rbind(overrun = desc(m[m$label_anticipated == 1, ]),
                  no_overrun = desc(m[m$label_anticipated == 0, ]), all = desc(m)), 2))
cat("\nmissing planned duration:", sum(is.na(m$planned_duration)), "\n")
