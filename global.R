# =============================================================================
# Statistiques descriptives d'une variable — fonctions utilitaires
# Daniel Coulombe, Ph.D. — révision 2026
# =============================================================================

# ---------------------------------------------------------------------------
# 1. Mise en forme française des nombres
# ---------------------------------------------------------------------------

# Nombre de décimales adapté à l'échelle des données
dec_auto <- function(s) {
  if (!is.finite(s) || s <= 0) return(2)
  min(5, max(2, 2 - floor(log10(s))))
}

# Texte : virgule décimale, espace insécable fine pour les milliers
fmt <- function(x, d = 2) {
  out <- formatC(round(x, d), format = "f", digits = d, decimal.mark = ",",
                 big.mark = " ")
  out <- sub("^-", "−", out)
  out[!is.finite(x)] <- "—"
  out
}
fmt_pct <- function(x, d = 1) paste0(fmt(100 * x, d), " %")

# Dans MathJax : la virgule décimale s'écrit {,} et l'espace des milliers \,
fmtm <- function(x, d = 2) {
  out <- formatC(round(x, d), format = "f", digits = d, decimal.mark = ",",
                 big.mark = "")
  out <- gsub(",", "{,}", out, fixed = TRUE)
  out <- gsub("^-", "-", out)
  out
}

# Somme de termes pour MathJax (dans un environnement aligned),
# avec un retour à la ligne tous les « par » termes.
somme_tex <- function(termes, par = 4) {
  out <- termes[1]
  for (i in seq_along(termes)[-1]) {
    t <- termes[i]
    sep <- " + "
    if (startsWith(t, "-")) { t <- sub("^-", "", t); sep <- " - " }
    if ((i - 1) %% par == 0) sep <- paste0(" \\\\ &\\quad", sep)
    out <- paste0(out, sep, t)
  }
  out
}

# Densité à noyau ; pour une variable de rapport, la courbe ne descend pas sous 0
densite <- function(x, adj, rapport = FALSE) {
  d <- density(x, adjust = adj)
  if (rapport && min(d$x) < 0) d <- density(x, adjust = adj, from = 0)
  d
}

# Graphiques : axes à virgule (OutDec local)
renderPlot <- function(expr, ..., env = parent.frame(), quoted = FALSE) {
  if (!quoted) expr <- substitute(expr)
  expr <- bquote({
    .op <- options(OutDec = ",")
    tryCatch({ .(expr); invisible(NULL) }, finally = options(.op))
  })
  shiny::renderPlot(expr, ..., env = env, quoted = TRUE)
}

# Paramètres graphiques communs (texte lisible)
par_base <- function(mar = c(5, 5.5, 4, 2)) {
  par(mar = mar, cex.lab = 1.45, cex.axis = 1.25, cex.main = 1.55,
      las = 1, mgp = c(3.6, 0.8, 0), family = "sans")
}

# ---------------------------------------------------------------------------
# 2. Génération des données
# ---------------------------------------------------------------------------

formes <- c(
  "Normale (symétrique)"          = "norm",
  "Asymétrique à droite"          = "droite",
  "Asymétrique à gauche"          = "gauche",
  "Bimodale"                      = "bimod",
  "Uniforme"                      = "unif",
  "Symétrique à queues épaisses"  = "queues"
)

# Valeurs centrées réduites (moyenne 0, écart-type 1) de la forme choisie
gen_z <- function(n, forme) {
  switch(forme,
    norm   = rnorm(n),
    droite = (rgamma(n, shape = 2) - 2) / sqrt(2),
    gauche = -(rgamma(n, shape = 2) - 2) / sqrt(2),
    bimod  = sample(c(-0.9, 0.9), n, replace = TRUE) + rnorm(n, 0, sqrt(1 - 0.81)),
    unif   = runif(n, -sqrt(3), sqrt(3)),
    queues = rt(n, df = 4) / sqrt(2)
  )
}

# Variable quantitative simulée.
# Pour une variable de rapport, les valeurs négatives (impossibles) sont
# retirées et remplacées par de nouveaux tirages : effet plancher.
gen_quanti <- function(n, forme, mu, sigma, rapport, n_ext = 0, cote = "droite") {
  x <- mu + sigma * gen_z(n, forme)
  n_plancher <- 0
  if (rapport) {
    neg <- x < 0
    essais <- 0
    while (any(neg) && essais < 200) {
      n_plancher <- n_plancher + sum(neg)
      x[neg] <- mu + sigma * gen_z(sum(neg), forme)
      neg <- x < 0
      essais <- essais + 1
    }
    x[x < 0] <- abs(x[x < 0])
  }
  ext <- numeric(0)
  if (n_ext > 0) {
    q <- quantile(x, c(0.25, 0.75), names = FALSE)
    eiq <- diff(q)
    if (cote == "droite") {
      ext <- q[2] + eiq * runif(n_ext, 3.2, 5)
    } else {
      ext <- q[1] - eiq * runif(n_ext, 3.2, 5)
      if (rapport) ext <- pmax(ext, 0)
      if (rapport && any(ext >= q[1] - 1.5 * eiq)) {
        # Impossible de descendre assez bas au-dessus de zéro
        ext <- ext[ext < q[1] - 1.5 * eiq]
      }
    }
  }
  list(x = c(x, ext), base = x, ext = ext, n_plancher = n_plancher)
}

# Variable qualitative simulée
gen_quali <- function(n, k, repartition, ordinale) {
  p <- switch(repartition,
    hasard     = runif(k, 1, 100),
    uniforme   = rep(1, k),
    concentree = { v <- rep(1, k); v[sample(k, 1)] <- 3 * k; v },
    polarisee  = { v <- rep(0.6, k); v[c(1, k)] <- k; v }
  )
  p <- p / sum(p)
  codes <- sample(seq_len(k), n, replace = TRUE, prob = p)
  niv <- if (ordinale) as.character(seq_len(k)) else LETTERS[seq_len(k)]
  factor(niv[codes], levels = niv, ordered = ordinale)
}

# ---------------------------------------------------------------------------
# 3. Lecture des données saisies
# ---------------------------------------------------------------------------

lire_quanti <- function(txt) {
  tok <- unlist(strsplit(txt, "[[:space:];]+"))
  tok <- tok[nzchar(tok)]
  tok <- gsub(",", ".", tok, fixed = TRUE)
  val <- suppressWarnings(as.numeric(tok))
  list(x = val[is.finite(val)], rejets = tok[!is.finite(val)])
}

lire_quali <- function(txt, ordinale) {
  # Catégories nominales : une par ligne ou séparées par « ; » (elles peuvent contenir des espaces).
  # Codes ordinaux : séparés par des espaces, des « ; » ou des retours à la ligne.
  sep <- if (ordinale) "[[:space:];]+" else "[\n;]+"
  tok <- trimws(unlist(strsplit(txt, sep)))
  tok <- tok[nzchar(tok)]
  if (!ordinale) {
    niv <- unique(tok)
    return(list(f = factor(tok, levels = niv), rejets = character(0)))
  }
  val <- suppressWarnings(as.integer(tok))
  ok <- !is.na(val) & val >= 1
  niv <- as.character(seq_len(max(c(val[ok], 2))))
  list(f = factor(as.character(val[ok]), levels = niv, ordered = TRUE),
       rejets = tok[!ok])
}

# ---------------------------------------------------------------------------
# 4. Statistiques
# ---------------------------------------------------------------------------

asym_G1 <- function(x) {
  n <- length(x); m <- mean(x)
  m2 <- mean((x - m)^2); m3 <- mean((x - m)^3)
  g1 <- m3 / m2^1.5
  if (n < 3) return(NA)
  g1 * sqrt(n * (n - 1)) / (n - 2)
}
vous_G2 <- function(x) {
  n <- length(x); m <- mean(x)
  m2 <- mean((x - m)^2); m4 <- mean((x - m)^4)
  g2 <- m4 / m2^2 - 3
  if (n < 4) return(NA)
  ((n + 1) * g2 + 6) * (n - 1) / ((n - 2) * (n - 3))
}
mode_densite <- function(x) {
  d <- density(x)
  d$x[which.max(d$y)]
}

stats_quanti <- function(x, rapport) {
  q <- quantile(x, c(0.25, 0.5, 0.75), names = FALSE)
  eiq <- q[3] - q[1]
  m <- mean(x)
  s <- sd(x)
  bornes <- c(q[1] - 1.5 * eiq, q[3] + 1.5 * eiq)
  list(
    n = length(x),
    moyenne = m,
    mediane = q[2],
    tronquee = mean(x, trim = 0.1),
    mode = mode_densite(x),
    geom = if (rapport && all(x > 0)) exp(mean(log(x))) else NA,
    min = min(x), max = max(x), etendue = max(x) - min(x),
    q1 = q[1], q3 = q[3], eiq = eiq,
    ecart_moy = mean(abs(x - m)),
    ecart_med = mean(abs(x - q[2])),
    variance = var(x), et = s,
    cv = if (rapport && m > 0) 100 * s / m else NA,
    G1 = asym_G1(x), G2 = vous_G2(x),
    bornes = bornes,
    n_ext = sum(x < bornes[1] | x > bornes[2])
  )
}

stats_quali <- function(f) {
  tab <- table(f)
  N <- sum(tab); k <- length(tab)
  p <- as.numeric(tab) / N
  fm <- max(tab)
  modes <- names(tab)[tab == fm]
  pp <- p[p > 0]
  res <- list(
    tab = tab, N = N, k = k, p = p,
    modes = modes, fmode = fm,
    RV = 1 - fm / N,
    DMM = 1 - sum(fm - tab) / (N * (k - 1)),
    H = -sum(pp * log(pp)) / log(k)
  )
  if (is.ordered(f)) {
    cod <- as.integer(f)
    q <- quantile(cod, c(0.25, 0.5, 0.75), type = 1, names = FALSE)
    X <- seq_len(k)
    mu <- sum(p * X)
    dx <- k - 1
    terme <- ifelse(p > 0, p * log2(1 - abs(X - mu) / dx), 0)
    res <- c(res, list(
      q = levels(f)[q], mu = mu, dx = dx,
      Cns = 1 + sum(terme), termes = terme,
      cum = cumsum(as.numeric(tab)) / N
    ))
  }
  res
}

# ---------------------------------------------------------------------------
# 5. Graphiques — variable quantitative
# ---------------------------------------------------------------------------

col_moy <- "#1f4e9c"
col_med <- "#1b7a3a"
col_ext <- "#c0392b"
col_rempl <- "#a8c8e8"

lignes_centre <- function(st, horizontal = FALSE) {
  if (horizontal) {
    abline(v = st$moyenne, col = col_moy, lwd = 3)
    abline(v = st$mediane, col = col_med, lwd = 3, lty = 2)
  } else {
    abline(v = st$moyenne, col = col_moy, lwd = 3)
    abline(v = st$mediane, col = col_med, lwd = 3, lty = 2)
  }
}
legende_centre <- function(st, d, pos = "topright") {
  legend(pos, bty = "n", cex = 1.2, lwd = 3, lty = c(1, 2),
         col = c(col_moy, col_med),
         legend = c(paste0("Moyenne = ", fmt(st$moyenne, d)),
                    paste0("Médiane = ", fmt(st$mediane, d))))
}

g_histo <- function(x, st, d, classes, axe, cumul, fractiles, centre, ext, xlab) {
  par_base()
  h <- hist(x, breaks = classes, plot = FALSE)
  n <- length(x)
  y <- switch(axe,
    "Fréquences"   = h$counts,
    "Pourcentages" = 100 * h$counts / n,
    "Densités"     = h$density)
  ylab <- axe
  if (cumul) {
    y <- switch(axe,
      "Fréquences"   = cumsum(h$counts),
      "Pourcentages" = 100 * cumsum(h$counts) / n,
      "Densités"     = cumsum(h$counts) / n)
    ylab <- switch(axe,
      "Fréquences" = "Fréquences cumulées",
      "Pourcentages" = "Pourcentages cumulés",
      "Densités" = "Proportion cumulée")
  }
  h$counts <- y
  plot(h, freq = TRUE, col = col_rempl, border = "white",
       main = if (cumul) "Histogramme cumulatif" else "Histogramme",
       xlab = xlab, ylab = ylab, ylim = c(0, max(y) * 1.12))
  box(bty = "l")
  if (length(ext)) rug(ext, col = col_ext, lwd = 3, ticksize = 0.05)
  if (fractiles != "Aucun") {
    pr <- if (fractiles == "Quartiles") c(0.25, 0.5, 0.75) else seq(0.1, 0.9, 0.1)
    lab <- if (fractiles == "Quartiles") c("Q1", "Q2", "Q3") else paste0("D", 1:9)
    qt <- quantile(x, pr, names = FALSE)
    abline(v = qt, col = "#d35400", lty = 3, lwd = 2)
    mtext(lab, side = 3, at = qt, line = 0.2, col = "#d35400", cex = 1.05, font = 2)
  }
  if (centre) {
    lignes_centre(st)
    legende_centre(st, d, if (st$moyenne > st$mediane) "topright" else "topleft")
  }
}

g_densite <- function(x, st, d, adj, centre, ext, xlab, rapport = FALSE) {
  par_base()
  de <- densite(x, adj, rapport)
  plot(de, main = "Courbe de densité", xlab = xlab, ylab = "Densité",
       lwd = 3, col = "#2c3e50", zero.line = FALSE,
       sub = "")
  polygon(de, col = adjustcolor(col_rempl, 0.6), border = NA)
  lines(de, lwd = 3, col = "#2c3e50")
  mtext(paste0("Largeur de bande = ", fmt(de$bw, d + 1),
               "  (lissage × ", fmt(adj, 2), ")"),
        side = 3, line = 0.2, cex = 1.05)
  rug(x, col = "grey40")
  if (length(ext)) rug(ext, col = col_ext, lwd = 3, ticksize = 0.05)
  box(bty = "l")
  if (centre) {
    lignes_centre(st)
    legende_centre(st, d, if (st$moyenne > st$mediane) "topright" else "topleft")
  }
}

# Boîte à moustaches calculée avec les quartiles affichés dans le tableau
dessine_boite <- function(x, st, at = 1, largeur = 0.5, col = col_rempl) {
  b <- st$bornes
  w_bas <- min(x[x >= b[1]])
  w_haut <- max(x[x <= b[2]])
  rect(st$q1, at - largeur / 2, st$q3, at + largeur / 2, col = col, border = "#2c3e50", lwd = 2)
  segments(st$mediane, at - largeur / 2, st$mediane, at + largeur / 2, lwd = 4, col = "#2c3e50")
  segments(c(w_bas, st$q3), at, c(st$q1, w_haut), at, lwd = 2, lty = 1)
  segments(c(w_bas, w_haut), at - largeur / 4, c(w_bas, w_haut), at + largeur / 4, lwd = 2)
  hors <- x[x < b[1] | x > b[2]]
  if (length(hors)) points(hors, rep(at, length(hors)), pch = 19, col = col_ext, cex = 1.4)
  invisible(c(w_bas, w_haut))
}

g_boite <- function(x, st, d, points_on, centre, xlab) {
  par_base(mar = c(5, 2, 8, 2))
  b <- st$bornes
  xl <- range(c(x, b))
  plot(NA, xlim = xl, ylim = c(0.35, 1.75), yaxt = "n", ylab = "", xlab = xlab,
       main = "")
  title(main = "Boîte à moustaches", line = 6.2)
  abline(v = b, lty = 3, col = "grey45", lwd = 2)
  w <- dessine_boite(x, st, at = 1, largeur = 0.45)
  if (points_on) {
    set.seed(1)
    points(x, 1 + runif(length(x), 0.32, 0.62), pch = 16,
           col = adjustcolor("#34495e", 0.45), cex = 0.9)
  }
  # Annotations
  mtext(paste0("Q1 = ", fmt(st$q1, d)), side = 3, at = st$q1, line = 0.4,
        cex = 1.05, font = 2, col = "#2c3e50", adj = 1)
  mtext(paste0("Q3 = ", fmt(st$q3, d)), side = 3, at = st$q3, line = 0.4,
        cex = 1.05, font = 2, col = "#2c3e50", adj = 0)
  mtext(paste0("Médiane = ", fmt(st$mediane, d)), side = 3, at = st$mediane, line = 2.2,
        cex = 1.05, font = 2, col = "#2c3e50")
  text(b, 1.72, c("Q1 − 1,5 EIQ", "Q3 + 1,5 EIQ"), col = "grey30",
       cex = 1.05, pos = c(4, 2))
  text(mean(c(st$q1, st$q3)), 0.6, paste0("EIQ = ", fmt(st$eiq, d)), cex = 1.15)
  arrows(st$q1, 0.68, st$q3, 0.68, code = 3, length = 0.08, lwd = 1.5)
  if (centre) {
    points(st$moyenne, 1, pch = 23, bg = "white", col = col_moy, cex = 2.2, lwd = 2.5)
    legend("bottomright", bty = "n", cex = 1.15, pch = c(23, 19), pt.cex = c(2, 1.3),
           col = c(col_moy, col_ext), pt.bg = "white",
           legend = c(paste0("Moyenne = ", fmt(st$moyenne, d)),
                      "Valeur extrême (hors des bornes)"))
  }
}

g_hdb <- function(x, st, d, classes, adj, centre, ext, xlab, rapport = FALSE) {
  layout(matrix(1:2, ncol = 1), heights = c(3, 1.25))
  par_base(mar = c(0.5, 5.5, 4, 2))
  h <- hist(x, breaks = classes, plot = FALSE)
  de <- densite(x, adj, rapport)
  xl <- range(c(h$breaks, de$x))
  plot(h, freq = FALSE, col = col_rempl, border = "white", xlim = xl,
       ylim = c(0, max(h$density, de$y) * 1.1), main = "Histogramme, densité et boîte",
       xlab = "", ylab = "Densité", xaxt = "n")
  lines(de, lwd = 3, col = "#2c3e50")
  if (length(ext)) rug(ext, col = col_ext, lwd = 3, ticksize = 0.05)
  if (centre) {
    lignes_centre(st)
    legende_centre(st, d, if (st$moyenne > st$mediane) "topright" else "topleft")
  }
  par(mar = c(5, 5.5, 0.5, 2))
  plot(NA, xlim = xl, ylim = c(0.5, 1.5), yaxt = "n", ylab = "", xlab = xlab, bty = "n")
  dessine_boite(x, st, at = 1, largeur = 0.6)
  if (centre) points(st$moyenne, 1, pch = 23, bg = "white", col = col_moy, cex = 2, lwd = 2.5)
  layout(1)
}

g_violon <- function(x, st, d, adj, points_on, centre, xlab, rapport = FALSE) {
  par_base(mar = c(5, 2, 4, 2))
  de <- densite(x, adj, rapport)
  h <- 0.42 * de$y / max(de$y)
  plot(NA, xlim = range(de$x), ylim = c(0.45, 1.55), yaxt = "n", ylab = "",
       xlab = xlab, main = "Diagramme en violon")
  polygon(c(de$x, rev(de$x)), c(1 + h, rev(1 - h)), col = adjustcolor(col_rempl, 0.8),
          border = "#2c3e50", lwd = 2)
  dessine_boite(x, st, at = 1, largeur = 0.1, col = "#f7dc6f")
  if (points_on) {
    set.seed(1)
    points(x, 1 + runif(length(x), -0.3, 0.3) * approx(de$x, h, x)$y / 0.42,
           pch = 16, col = adjustcolor("#34495e", 0.35), cex = 0.8)
  }
  if (centre) {
    points(st$moyenne, 1, pch = 23, bg = "white", col = col_moy, cex = 2.2, lwd = 2.5)
    legende_centre(st, d)
  }
}

g_pluie <- function(x, st, d, adj, centre, xlab, rapport = FALSE) {
  par_base(mar = c(5, 2, 4, 2))
  de <- densite(x, adj, rapport)
  h <- 0.55 * de$y / max(de$y)
  plot(NA, xlim = range(de$x), ylim = c(0.2, 1.65), yaxt = "n", ylab = "",
       xlab = xlab, main = "Diagramme en nuage de pluie")
  polygon(c(de$x, rev(de$x)), c(1.02 + h, rep(1.02, length(h))),
          col = adjustcolor(col_rempl, 0.85), border = "#2c3e50", lwd = 2)
  dessine_boite(x, st, at = 0.9, largeur = 0.1)
  set.seed(1)
  points(x, runif(length(x), 0.3, 0.75), pch = 16,
         col = adjustcolor("#34495e", if (length(x) > 300) 0.3 else 0.55),
         cex = if (length(x) > 300) 0.7 else 1)
  if (centre) {
    points(st$moyenne, 0.9, pch = 23, bg = "white", col = col_moy, cex = 2.2, lwd = 2.5)
    legende_centre(st, d)
  }
}

# ---------------------------------------------------------------------------
# 6. Graphiques — variable qualitative
# ---------------------------------------------------------------------------

couleurs_cat <- function(k) hcl.colors(k, "Set 2")

# Les catégories simulées s'appellent A, B, C… : on les présente comme « Catégorie A ».
# Les catégories saisies gardent leur nom.
lettres <- function(f) all(levels(f) %in% LETTERS)
etiq_cat <- function(f) {
  if (is.ordered(f) || !lettres(f)) levels(f) else paste0("Catégorie ", levels(f))
}

g_barres <- function(f, sq, axe) {
  par_base(mar = c(5.5, 5.5, 4, 2))
  y <- if (axe == "Pourcentages") 100 * sq$p else as.numeric(sq$tab)
  lab <- if (axe == "Pourcentages") paste0(fmt(y, 1), " %") else fmt(y, 0)
  nm <- if (is.ordered(f)) levels(f) else levels(f)
  bp <- barplot(y, names.arg = nm, col = couleurs_cat(sq$k), border = "white",
                ylim = c(0, max(y) * 1.18), ylab = axe, yaxt = "n",
                xlab = if (is.ordered(f)) "Catégorie (ordonnée)" else "Catégorie",
                main = "Diagramme en barres")
  at <- pretty(c(0, max(y) * 1.1))
  if (axe == "Fréquences") at <- at[at == round(at)]
  axis(2, at = at)
  text(bp, y, lab, pos = 3, cex = 1.15, font = 2, col = "#2c3e50")
  box(bty = "l")
}

g_secteurs <- function(f, sq, etiq) {
  par(mar = c(1, 1, 4, 1), cex.main = 1.55)
  lab <- switch(etiq,
    "Noms" = etiq_cat(f),
    "Fréquences" = fmt(as.numeric(sq$tab), 0),
    "Pourcentages" = paste0(fmt(100 * sq$p, 1), " %"))
  garder <- sq$p > 0
  pie(as.numeric(sq$tab)[garder], labels = lab[garder], col = couleurs_cat(sq$k)[garder],
      border = "white", clockwise = TRUE, radius = 0.9, cex = 1.2,
      main = "Diagramme en secteurs")
  if (etiq != "Noms") {
    legend("topleft", fill = couleurs_cat(sq$k), legend = etiq_cat(f), bty = "n", cex = 1.25)
  }
}

g_pareto <- function(f, sq, axe) {
  par_base(mar = c(5.5, 5.5, 4, 5.5))
  o <- order(as.numeric(sq$tab), decreasing = TRUE)
  fr <- as.numeric(sq$tab)[o]
  y <- if (axe == "Pourcentages") 100 * fr / sq$N else fr
  cum <- 100 * cumsum(fr) / sq$N
  bp <- barplot(y, names.arg = levels(f)[o], col = couleurs_cat(sq$k)[o], border = "white",
                ylim = c(0, max(y) * 1.12), ylab = axe, xlab = "Catégorie (de la plus à la moins fréquente)", yaxs = "i",
                main = "Diagramme de Pareto")
  ech <- max(y) * 1.12 / 105
  lines(bp, cum * ech, type = "b", pch = 19, lwd = 2.5, col = "#c0392b")
  axis(4, at = seq(0, 100, 20) * ech, labels = paste0(seq(0, 100, 20), " %"),
       col.axis = "#c0392b", col = "#c0392b")
  mtext("Pourcentage cumulé", side = 4, line = 4, las = 0, cex = 1.3, col = "#c0392b")
  abline(h = 80 * ech, lty = 3, col = "#c0392b")
  box(bty = "u")
}

g_cumul <- function(f, sq) {
  par_base(mar = c(5.5, 5.5, 4, 7))
  y <- 100 * sq$cum
  bp <- barplot(y, names.arg = levels(f), col = col_rempl, border = "white",
                ylim = c(0, 112), ylab = "Pourcentage cumulé",
                xlab = "Catégorie (ordonnée)", main = "Pourcentages cumulés")
  lines(bp, y, type = "b", pch = 19, lwd = 2.5, col = "#2c3e50")
  text(bp, y, paste0(fmt(y, 1), " %"), pos = 3, cex = 1.05, font = 2)
  abline(h = c(25, 50, 75), lty = 3, col = "#d35400", lwd = 1.5)
  mtext(c("Q1", "Médiane", "Q3"), side = 4, at = c(25, 50, 75), las = 1,
        line = 0.3, col = "#d35400", cex = 1, font = 2)
  box(bty = "l")
}

# ---------------------------------------------------------------------------
# 7. Tableaux HTML
# ---------------------------------------------------------------------------

# lignes : liste de vecteurs c(libellé, valeur1[, valeur2])
tableau_html <- function(blocs, entetes, align = "right") {
  ncol <- length(entetes)
  css_th <- "background:#2c3e50;color:white;padding:8px 12px;text-align:left;"
  css_bloc <- "background:#e8f0f8;font-weight:600;padding:6px 12px;"
  css_td <- "padding:6px 12px;border-bottom:1px solid #dde4ea;"
  rows <- list(tags$tr(lapply(entetes, function(e) tags$th(style = css_th, e))))
  for (nm in names(blocs)) {
    rows[[length(rows) + 1]] <- tags$tr(tags$td(colspan = ncol, style = css_bloc, nm))
    for (r in blocs[[nm]]) {
      rows[[length(rows) + 1]] <- tags$tr(
        tags$td(style = css_td, HTML(r[1])),
        lapply(r[-1], function(v) tags$td(style = paste0(css_td, "text-align:", align, ";font-variant-numeric:tabular-nums;"), HTML(v)))
      )
    }
  }
  tags$table(style = "border-collapse:collapse;width:100%;font-size:16px;margin-top:8px;", rows)
}
