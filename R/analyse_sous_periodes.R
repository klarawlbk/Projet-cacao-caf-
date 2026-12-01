# =============================================================================
#  PROJET D'ÉCONOMÉTRIE – « Du cacao au café »
#  ANALYSE PAR SOUS-PÉRIODES (partie 6.5 et annexe E du mémoire)
#
#  Question : la relation cacao -> café est-elle la même selon le contexte
#  de marché ? On estime le modèle final, ARDL(2,1,1,0), sur trois périodes
#  économiquement distinctes, on compare les résultats, puis on vérifie par
#  des tests de rupture si les différences sont réelles ou dues au hasard.
#
#    Période 1 : janv. 2000 – août 2008  avant la crise financière,
#                                        entrée des fonds indiciels
#    Période 2 : sept. 2008 – déc. 2019  après Lehman Brothers : supercycle
#                                        de 2011, puis prix bas
#    Période 3 : janv. 2020 – sept. 2026 Covid, inflation, crise du cacao
#
#  Prérequis : base_cacao_cafe_2000_2026.csv dans le dossier de travail
# =============================================================================

# ---- 0. Packages --------------------------------------------------------------
# install.packages(c("ARDL", "performance", "lmtest", "strucchange"))
library(ARDL)
library(performance)   # check_normality, check_autocorrelation, check_heteroscedasticity
library(lmtest)        # bgtest
library(strucchange)   # tests de rupture : Chow, sup-F, Bai-Perron

# ---- 1. Données et découpage --------------------------------------------------
data <- read.csv("base_cacao_cafe_2000_2026.csv")
data$date <- as.Date(data$date)
vars <- c("larabica", "lcacao", "lsucre", "lbrent")

periodes <- list(
  "1. 2000-2008 (avant la crise financière)" = c("2000-01-01", "2008-08-01"),
  "2. 2008-2019 (après Lehman)"              = c("2008-09-01", "2019-12-01"),
  "3. 2020-2026 (Covid et crise du cacao)"   = c("2020-01-01", "2026-09-01"),
  "Ensemble 2000-2026"                       = c("2000-01-01", "2026-09-01"))

# ---- 2. Estimation du modèle sur une période --------------------------------
# ordre = c(2,1,1,0) : même spécification que le modèle final, pour comparer
# des choses comparables ; ordre = NULL : retards choisis par AIC (contrôle)
estime_periode <- function(debut, fin, ordre = c(2, 1, 1, 0)) {
  sous <- data[data$date >= as.Date(debut) & data$date <= as.Date(fin), ]
  sous_ts <- ts(sous[, vars], frequency = 12)
  if (is.null(ordre)) {
    m <- auto_ardl(larabica ~ lcacao + lsucre + lbrent, data = sous_ts,
                   max_order = 4, selection = "AIC")$best_model
  } else {
    m <- ardl(larabica ~ lcacao + lsucre + lbrent, data = sous_ts, order = ordre)
  }
  bornes <- bounds_f_test(m, case = 3)
  lt     <- multipliers(m)                                   # long terme
  cf     <- coef(m)
  ect    <- sum(cf[grep("^L\\(larabica", names(cf))]) - 1     # vitesse d'ajustement
  dc <- diff(sous$lcacao); da <- diff(sous$larabica)
  data.frame(
    mois          = nrow(sous),
    ordre         = paste(m$order, collapse = ","),
    F_bornes      = round(unname(bornes$statistic), 2),
    p_bornes      = round(bornes$p.value, 3),
    elasticite_LT = round(lt$Estimate[2], 2),
    ecart_type_LT = round(lt$`Std. Error`[2], 2),
    p_LT          = round(lt$`Pr(>|t|)`[2], 3),
    effet_CT      = round(unname(cf["lcacao"]), 3),          # effet le mois même
    ECT           = round(unname(ect), 3),
    demi_vie_mois = round(log(0.5) / log(1 + unname(ect)), 1),
    corr_niveaux  = round(cor(sous$lcacao, sous$larabica), 2),
    corr_variat   = round(cor(dc, da), 2),
    vol_cacao_pct = round(100 * sd(dc), 1),
    vol_cafe_pct  = round(100 * sd(da), 1),
    p_normalite   = round(as.numeric(check_normality(m)), 3),
    p_autocorr12  = round(bgtest(m, order = 12)$p.value, 3),
    p_hetero      = round(as.numeric(check_heteroscedasticity(m)), 3))
}

# ---- 3. Tableau comparatif ----------------------------------------------------
tab_fixe <- do.call(rbind, lapply(periodes, function(p) estime_periode(p[1], p[2])))
tab_aic  <- do.call(rbind, lapply(periodes, function(p) estime_periode(p[1], p[2], ordre = NULL)))
print(tab_fixe[, 1:10])
print(tab_fixe[, 11:17])
print(tab_aic[, 1:10])          # contrôle : retards réoptimisés dans chaque période

# ---- 4. Tests de rupture sur le modèle complet -------------------------------
# Les différences entre périodes sont-elles réelles ? On teste si les
# coefficients du modèle estimé sur 2000-2026 changent à une date donnée.
modele <- ardl(larabica ~ lcacao + lsucre + lbrent,
               data = ts(data[, vars], start = c(2000, 1), frequency = 12),
               order = c(2, 1, 1, 0))
y  <- modele$model[, 1]
X  <- model.matrix(modele)
dates_mod <- tail(data$date, length(y))

# (a) Test de Chow aux deux dates de découpage (H0 : pas de rupture)
for (b in c("2008-09-01", "2020-01-01")) {
  ch <- sctest(y ~ X - 1, type = "Chow", point = which(dates_mod == as.Date(b)))
  cat("Chow au", b, ": F =", round(ch$statistic, 2), "; p =", round(ch$p.value, 3), "\n")
}

# (b) Test sup-F d'Andrews : rupture à une date inconnue, cherchée sur toute
#     la période (15 % des observations exclues à chaque bord)
fs <- Fstats(y ~ X - 1, from = 0.15)
print(sctest(fs))
cat("Date de rupture la plus probable :", format(dates_mod[fs$breakpoint]), "\n")

# (c) Bai-Perron : nombre de ruptures choisi par le critère BIC
#     (segments d'au moins 5 ans)
bp <- breakpoints(y ~ X - 1, h = 60)
print(summary(bp)$RSS)          # ligne BIC : le minimum indique le nombre de ruptures
cat("Nombre de ruptures retenu par le BIC :",
    which.min(summary(bp)$RSS["BIC", ]) - 1, "\n")

# ---- 5. Figure : élasticité de long terme par période ------------------------
png("figE4_sous_periodes.png", width = 2400, height = 950, res = 220)
par(mar = c(3.2, 4.2, 0.8, 0.8))
el <- tab_fixe$elasticite_LT; se <- tab_fixe$ecart_type_LT
bas <- el - 1.96 * se; haut <- el + 1.96 * se
noms <- c("2000-2008", "2008-2019", "2020-2026", "Ensemble\n2000-2026")
plot(1:4, el, ylim = c(-0.7, 1.9), xlim = c(0.5, 4.5), xaxt = "n", pch = 16, cex = 1.6,
     col = c("#1f4e79", "#1f4e79", "#1f4e79", "#7b3f00"), las = 1, xlab = "",
     ylab = "Élasticité de long terme au cacao")
axis(1, at = 1:4, labels = noms, padj = 0.5)
arrows(1:4, bas, 1:4, haut, angle = 90, code = 3, length = 0.06, lwd = 2,
       col = c("#1f4e79", "#1f4e79", "#1f4e79", "#7b3f00"))
abline(h = 0, col = "grey60"); abline(h = 0.869, lty = 2, col = "#7b3f00")
text(1:4, haut + 0.13, paste0("test des bornes : p = ", formatC(tab_fixe$p_bornes, format = "f", digits = 3, decimal.mark = ",")), cex = 0.8)
dev.off()

# ---- 6. Export ----------------------------------------------------------------
write.csv(cbind(periode = rownames(tab_fixe), tab_fixe), "tableau19_sous_periodes.csv", row.names = FALSE)
write.csv(cbind(periode = rownames(tab_aic),  tab_aic),  "tableau19b_sous_periodes_aic.csv", row.names = FALSE)

# ---- 7. Lecture des résultats -------------------------------------------------
# - Le lien de long terme n'apparaît nettement qu'après 2008 : élasticité non
#   significative avant 2008, 0,87 entre 2008 et 2019, 0,52 depuis 2020.
# - Les deux marchés bougent de plus en plus ensemble à court terme : l'effet
#   le mois même passe d'environ 0,06-0,10 à 0,20 depuis 2020, la corrélation
#   des variations mensuelles de 0,13 à 0,33 et celle des prix de 0,41 à 0,67.
# - Sur ces périodes courtes (7 à 11 ans), le test des bornes ne conclut pas,
#   alors qu'il conclut sur toutes les sous-périodes d'au moins 14 ans
#   (robustesse, tableau D3) : une relation de long terme se lit sur des
#   cycles complets, d'où l'intérêt de toute la période.
# - Aucun test de rupture n'est significatif (Chow : p = 0,76 et 0,12 ;
#   sup-F : p = 0,61 ; Bai-Perron : 0 rupture) : les écarts entre périodes
#   restent dans la marge d'incertitude ; le modèle 2000-2026 reste valide.
