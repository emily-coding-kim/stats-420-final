# =============================================================================
# fig2_design.R
# Figure 2: study design timeline (approval, time zero, treatment window,
# outcome window). Reads the settings used by 03_build_analysis_data.R.
# Needs: paper/design_checks.rds   Writes: paper/fig2_design.png
# =============================================================================
setwd("/Users/angeliquerubio/Desktop/STATS 420")
dir.create("paper", showWarnings = FALSE)
S  <- readRDS("Clean Fingerhut Data 20261210/design_checks.rds")$settings
dD <- S$D_DAYS; dX <- S$X_DAYS; dY <- S$Y_FROM_APPROVAL

png("paper/fig2_design.png", width = 1700, height = 620, res = 160)
par(mar = c(3.2, 1, 1, 1))
plot(NA, xlim = c(-12, dY + 3), ylim = c(0, 4), axes = FALSE, xlab = "", ylab = "")
axis(1, at = unique(c(0, dD, dD + dX, dY)))
mtext("Days since credit approval", side = 1, line = 2.2, cex = 0.9)
segments(unique(c(0, dD)), 0.6, unique(c(0, dD)), 3.5, lty = 2, col = "grey40")   # behind the boxes
rect(-12, 2.6, dD, 3.3, col = "grey85", border = NA)
text((-12 + dD) / 2, 2.95, "Confounders measured\n(strictly before time zero)", cex = 0.75)
rect(dD, 2.6, dD + dX, 3.3, col = "grey60", border = NA)
text(dD + dX / 2, 2.95, "Treatment\nwindow", cex = 0.75, col = "white")
rect(0, 1.4, dY, 2.0, col = "grey92", border = "grey60")
text(dY / 2, 1.7, paste0("Outcome: order shipped by day ", dY), cex = 0.8)
text(0, 3.75, "Approval", cex = 0.75)
text(dD, 0.35, "Time zero", cex = 0.75, adj = 0)
text(dD + dX + 2, 0.9, paste0("Eligible: approved, no purchase or shipment by day ", dD),
     cex = 0.7, adj = 0)
invisible(dev.off())
cat("Saved paper/fig2_design.png\n")