# Evaluation des 35 heures par controle synthetique (Abadie, Diamond, Hainmueller)
# Donnees trimestrielles OCDE (API SDMX). Lancer : Rscript scm_35h_ocde.R
# Le traitement estime est le paquet complet : RTT + allegements de cotisations.

if (!requireNamespace("Synth", quietly = TRUE))
  install.packages("Synth", repos = "https://cloud.r-project.org")
library(Synth)
options(timeout = 900)
dir.create("data_ocde", showWarnings = FALSE)
dir.create("resultats", showWarnings = FALSE)

## ---- Parametres ------------------------------------------------------------
qi  <- function(y, q) y * 4 + q - 1                  # index trimestriel entier
lab <- function(t) paste0(t %/% 4, "T", t %% 4 + 1)
T0    <- qi(1998, 1)   # 1er trimestre traite (annonce oct. 1997, Aubry I juin 1998)
DEBUT <- qi(1985, 1)
FIN   <- qi(2007, 4)   # on s'arrete avant la crise de 2008
# Exclus : PRT, KOR (reformes de la duree legale), ITA (loi 40h), BEL (38h).
# DEU : n'entre que si la serie couvre toute la periode (reunification).
DONNEURS <- c("AUS","AUT","CAN","CHE","DEU","DNK","ESP","FIN","GBR","GRC",
              "IRL","JPN","NLD","NOR","NZL","SWE","USA")
PAYS <- c("FRA", DONNEURS)

## ---- Telechargement --------------------------------------------------------
telecharge <- function(nom, flux, cle) {
  f <- file.path("data_ocde", paste0(nom, ".csv"))
  if (!file.exists(f)) {
    url <- paste0("https://sdmx.oecd.org/public/rest/data/", flux, "/", cle,
                  "?startPeriod=1980-Q1&format=csvfilewithlabels")
    ok <- try(download.file(url, f, mode = "wb"), silent = TRUE)
    if (inherits(ok, "try-error")) { unlink(f); stop("Echec du telechargement : ", url) }
  }
  d <- read.csv(f, check.names = TRUE, stringsAsFactors = FALSE)
  d <- d[d$REF_AREA %in% PAYS & grepl("Q", d$TIME_PERIOD), ]
  d$t <- qi(as.integer(substr(d$TIME_PERIOD, 1, 4)),
            as.integer(sub(".*Q", "", d$TIME_PERIOD)))
  d
}

emp <- telecharge("qna_emploi", "OECD.SDD.NAD,DSD_NAMAIN1@DF_QNA_POP_EMPNC,",
                  "Q............")
qna <- telecharge("qna_pib", "OECD.SDD.NAD,DSD_NAMAIN1@DF_QNA,",
                  "Q.....B1GQ.......")
une <- telecharge("chomage", "OECD.SDD.TPS,DSD_LFS@DF_IALFS_UNE_M,",
                  "..PT_LF_SUB._Z.Y._T.Y_GE15..Q")

# Base de productivite trimestrielle (un echec ne bloque pas le reste)
pdb <- tryCatch(telecharge("productivite_q",
                  "OECD.SDD.TPS,DSD_PDB@DF_PDB_ULC_Q,", ".Q......."),
                error = function(e) { message(conditionMessage(e)); NULL })
if (!is.null(pdb)) {
  cat("\n== Mesures disponibles dans la base de productivite ==\n")
  print(unique(pdb[intersect(c("MEASURE","Measure"), names(pdb))]), row.names = FALSE)
}

## ---- Une serie par pays ----------------------------------------------------
# Par pays : la serie la plus longue, en preferant les donnees CVS (Y).
serie <- function(d, nom) {
  vide <- data.frame(REF_AREA = character(), t = numeric(), v = numeric())
  names(vide)[3] <- nom
  if (!nrow(d)) return(vide)
  dims <- intersect(c("ADJUSTMENT","SECTOR","PRICE_BASE","TRANSFORMATION",
                      "TABLE_IDENTIFIER","ACTIVITY","UNIT_MEASURE"), names(d))
  if (!"ADJUSTMENT" %in% names(d)) d$ADJUSTMENT <- "Y"
  d$k <- do.call(paste, c(list(""), d[dims]))
  out <- lapply(split(d, d$REF_AREA), function(x) {
    n <- tapply(x$t, x$k, function(z) length(unique(z[z >= DEBUT & z <= FIN])))
    cvs <- tapply(x$ADJUSTMENT == "Y", x$k, all)
    best <- names(n)[order(-n, -cvs[names(n)])][1]
    x <- x[x$k == best & !duplicated(paste(x$k, x$t)), ]
    data.frame(REF_AREA = x$REF_AREA, t = x$t, v = x$OBS_VALUE)
  })
  out <- do.call(rbind, out); names(out)[3] <- nom; out
}

emploi <- serie(subset(emp, TRANSACTION == "EMP" & UNIT_MEASURE == "PS" &
                         ACTIVITY == "_T"), "emploi")
heures <- serie(subset(emp, TRANSACTION == "EMP" & UNIT_MEASURE == "H" &
                         ACTIVITY == "_T"), "heures")
pib    <- serie(subset(qna, TRANSACTION == "B1GQ" & UNIT_MEASURE == "XDC" &
                         PRICE_BASE %in% c("L","LR","Q") & TRANSFORMATION == "N"), "pib")
chom   <- serie(une, "chomage")

# Productivite horaire : code GDPHRS, sinon libelle "per hour"
ph <- data.frame()
if (!is.null(pdb)) {
  garde <- pdb$MEASURE == "GDPHRS"
  if (!any(garde) && "Measure" %in% names(pdb))
    garde <- grepl("per hour worked", pdb$Measure, ignore.case = TRUE)
  ph <- pdb[which(garde), ]
  if ("ACTIVITY" %in% names(ph)) ph <- ph[ph$ACTIVITY %in% c("_T","_Z"), ]
  if ("TRANSFORMATION" %in% names(ph))            # niveaux ou indices, pas de taux
    ph <- ph[ph$TRANSFORMATION %in% c("N","_Z","IX"), ]
}
prod_h <- serie(ph, "productivite")

panel <- Reduce(function(a, b) merge(a, b, by = c("REF_AREA","t"), all = TRUE),
                list(emploi, heures, pib, chom, prod_h))
panel <- panel[order(panel$REF_AREA, panel$t), ]
# PIB par personne employee : PAS une productivite horaire
panel$pib_par_emploi <- panel$pib / panel$emploi
panel$croissance <- ave(panel$pib, panel$REF_AREA, FUN = function(x)
  if (length(x) > 4) 100 * (x / c(rep(NA, 4), head(x, -4)) - 1) else NA * x)
write.csv(panel, "resultats/panel.csv", row.names = FALSE)

cat("\n== Couverture (premier - dernier trimestre) ==\n")
for (v in c("emploi","heures","pib","chomage","productivite")) {
  cat("\n--", v, "--\n")
  ok <- panel[!is.na(panel[[v]]), ]
  for (p in PAYS) {
    z <- ok$t[ok$REF_AREA == p]
    cat(p, if (length(z)) paste(lab(min(z)), lab(max(z))) else "absent", "\n")
  }
}

## ---- Controle synthetique --------------------------------------------------
# Renvoie poids, ecarts (France - synthetique) et ratio RMSPE apres/avant.
scm <- function(d, traite, controles, debut, t0, fin) {
  d$id <- match(d$iso, PAYS)
  pre <- debut:(t0 - 1)
  pts <- unique(pre[round(c(.1, .35, .6, .85, 1) * length(pre))])
  preds <- Filter(function(p)
    all(sapply(c(traite, controles), function(i)
      any(!is.na(d[[p]][d$iso == i & d$t %in% pre])))),
    c("croissance","chomage_x"))
  dp <- dataprep(
    foo = d,
    predictors = if (length(preds)) preds else NULL,
    predictors.op = "mean",
    special.predictors = lapply(pts, function(p) list("y", p, "mean")),
    dependent = "y", unit.variable = "id", time.variable = "t",
    unit.names.variable = "iso",
    treatment.identifier = match(traite, PAYS),
    controls.identifier = match(controles, PAYS),
    time.predictors.prior = pre, time.optimize.ssr = pre,
    time.plot = debut:fin)
  s <- synth(dp, optimxmethod = c("Nelder-Mead","BFGS"))
  w <- setNames(as.numeric(s$solution.w), PAYS[as.numeric(rownames(s$solution.w))])
  synthetique <- as.numeric(dp$Y0plot %*% s$solution.w)
  obs <- as.numeric(dp$Y1plot)
  gap <- obs - synthetique
  t <- debut:fin
  list(w = w, t = t, obs = obs, synth = synthetique, gap = gap,
       ratio = sqrt(mean(gap[t >= t0]^2)) / sqrt(mean(gap[t < t0]^2)),
       rmspe_pre = sqrt(mean(gap[t < t0]^2)))
}

analyse <- function(v) {
  d <- panel
  d$iso <- d$REF_AREA
  d$y <- d[[v]]
  d$chomage_x <- d$chomage
  f <- d$t[d$iso == "FRA" & !is.na(d$y)]
  if (!length(f)) { cat("\n", v, ": pas de donnees pour la France\n"); return(invisible()) }
  debut <- max(DEBUT, min(f)); fin <- min(FIN, max(f))
  if (T0 - debut < 12) {
    cat("\n", v, ": pre-periode trop courte (", T0 - debut, " trimestres)\n"); return(invisible())
  }
  d <- d[d$t >= debut & d$t <= fin, ]
  complet <- sapply(PAYS, function(p)
    sum(!is.na(d$y[d$iso == p])) == fin - debut + 1)
  d <- d[d$iso %in% PAYS[complet], ]
  donneurs <- intersect(DONNEURS, PAYS[complet])
  if (!complet["FRA"] || length(donneurs) < 5) {
    cat("\n", v, ": series incompletes\n"); return(invisible())
  }
  # Emploi, heures, productivite en indice 100 = dernier trimestre avant T0
  d$y <- ave(seq_len(nrow(d)), d$iso, FUN = function(i)
      100 * d$y[i] / d$y[i][d$t[i] == T0 - 1])
  cat("\n=====", v, ":", lab(debut), "-", lab(fin), "| donneurs :", donneurs, "\n")

  res <- scm(d, "FRA", donneurs, debut, T0, fin)
  print(round(sort(res$w[res$w > .001], decreasing = TRUE), 3))
  apres <- res$t >= T0
  cat("RMSPE avant :", round(res$rmspe_pre, 2),
      "| ecart moyen apres :", round(mean(res$gap[apres]), 2),
      "| ecart final :", round(tail(res$gap, 1), 2), "\n")

  # Placebos dans l'espace
  pl <- lapply(setNames(donneurs, donneurs), function(p)
    tryCatch(scm(d, p, setdiff(donneurs, p), debut, T0, fin), error = function(e) NULL))
  pl <- Filter(Negate(is.null), pl)
  ratios <- c(FRA = res$ratio, sapply(pl, `[[`, "ratio"))
  cat("p-value placebo (rang du ratio RMSPE) :", round(mean(ratios >= res$ratio), 3), "\n")

  # Placebo dans le temps (faux traitement 4 ans plus tot)
  faux <- if (T0 - 16 - debut >= 12)
    tryCatch(scm(d, "FRA", donneurs, debut, T0 - 16, T0 - 1), error = function(e) NULL)
  if (!is.null(faux))
    cat("Placebo temporel, ecart moyen :",
        round(mean(faux$gap[faux$t >= T0 - 16]), 2), "\n")

  # Leave-one-out sur les donneurs a poids notable
  loo <- lapply(names(res$w[res$w > .05]), function(p)
    tryCatch(scm(d, "FRA", setdiff(donneurs, p), debut, T0, fin), error = function(e) NULL))
  loo <- Filter(Negate(is.null), loo)
  if (length(loo))
    cat("Leave-one-out, ecart moyen :",
        paste(round(range(sapply(loo, function(r) mean(r$gap[r$t >= T0]))), 2),
              collapse = " a "), "\n")

  an <- res$t / 4
  write.csv(data.frame(trimestre = lab(res$t), france = res$obs,
                       synthetique = res$synth, ecart = res$gap),
            paste0("resultats/", v, "_series.csv"), row.names = FALSE)
  write.csv(data.frame(pays = names(res$w), poids = res$w),
            paste0("resultats/", v, "_poids.csv"), row.names = FALSE)

  pdf(paste0("resultats/", v, ".pdf"), width = 8, height = 5)
  matplot(an, cbind(res$obs, res$synth), type = "l", lty = 1:2, col = 1, lwd = 2,
          xlab = "", ylab = v, main = paste("France et France synthetique :", v))
  abline(v = T0 / 4, lty = 3)
  legend("topleft", c("France","Synthetique"), lty = 1:2, lwd = 2, bty = "n")
  G <- sapply(pl, `[[`, "gap")
  matplot(an, G, type = "l", lty = 1, col = "grey70", ylim = range(G, res$gap),
          xlab = "", ylab = "ecart", main = "Ecarts : France (noir) et placebos")
  lines(an, res$gap, lwd = 3); abline(h = 0, v = T0 / 4, lty = 3)
  dev.off()
}

# Resultat principal : emploi total. Le chomage ne sert que de predicteur.
for (v in c("emploi","heures","productivite","pib_par_emploi")) analyse(v)
cat("\nTermine : voir le dossier resultats/\n")
