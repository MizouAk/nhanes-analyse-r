# Comparaison issue de la matrice de corr\u00e9lation de la question 8.2.
# Depuis la racine du d\u00e9pôt : Rscript graphique_portfolio.R
m <- read.csv("resultats/Q8_2_Correlations.csv", row.names = 1)
r <- m[c("Age", "BMI"), "BPSysAve"]
stopifnot(length(r) == 2, all(is.finite(r)), all(r >= 0), all(r <= 1))

png("figures/pression-systolique.png", width = 1200, height = 600,
    bg = "#101125", res = 144, type = "cairo")
par(mar = rep(0, 4), family = "sans", xaxs = "i", yaxs = "i")
plot.new()
plot.window(xlim = c(0, 1200), ylim = c(600, 0))
texte <- function(x, y, valeur, taille, couleur, face = 1, pos = 0) {
  text(x, y, valeur, cex = taille, col = couleur, font = face, adj = c(pos, .5))
}
texte(68, 92, "Pression art\u00e9rielle systolique", 2.34, "#F7F4FF", 2)
texte(69, 160, "Corr\u00e9lation de Pearson  \u00b7  382 dossiers complets", 1.45, "#C6BCDF")
for (k in 0:5) {
  x <- 213 + 146 * k
  segments(x, 232, x, 478, col = "#323153", lwd = 1.4, lty = ifelse(k == 0, 1, 3))
  texte(x, 518, format(k/10, decimal.mark = ",", nsmall = 1), 1.1, "#AEAACC", pos = .5)
}
for (i in 1:2) {
  y <- c(294, 414)[i]
  texte(68, y, c("\u00c2ge", "IMC")[i], 1.76, "#EDEAFF", 2)
  rect(213, y-25, 943, y+25, col = "#252341", border = NA)
  rect(213, y-25, 213+1460*r[i], y+25, col = c("#B18AFF", "#8273DD")[i], border = NA)
  texte(1123, y, format(round(r[i], 2), nsmall = 2, decimal.mark = ","),
        1.89, "#D0B8FF", 2, 1)
}
invisible(dev.off())
