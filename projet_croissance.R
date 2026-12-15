# =====================================================================
# SAE 5-03 - Projet "croissance des enfants" (sujet 1 : contexte hôpital)
# Groupe : Mell OBISSA, Remède MOUANIA-MAFOUKOU, Oussama LAIFI
# Enseignante : Douaa Benhaddouche
#
# Le script lit croissance.csv dans le dossier de travail de R. Il crée le
# dossier figures/ (figures du rapport) et le fichier enfants_a_verifier.csv.
# =====================================================================

library(class)   # knn
library(rpart)   # arbre de décision
library(e1071)   # naiveBayes
library(MASS)    # lda, qda

set.seed(123)
dir.create("figures", showWarnings = FALSE)

col_F <- "#C2185B"   # couleur des filles
col_M <- "#1565C0"   # couleur des garçons
cols  <- c(F = col_F, M = col_M)


# =====================================================================
# 1. Import, consultation et prétraitement
# =====================================================================

d <- read.csv("croissance.csv", stringsAsFactors = FALSE)
str(d)
summary(d)
cat("Mesures :", nrow(d), "- enfants :", length(unique(d$ind)), "\n")
cat("Valeurs manquantes par colonne :\n"); print(colSums(is.na(d)))

# Le sexe ne change pas au cours du temps : quand il manque sur une ligne,
# on reprend celui des autres mesures du même enfant.
sexe_enfant <- tapply(d$sexe, d$ind, function(s) unique(s[!is.na(s)]))
cat("Enfants sans aucun sexe connu :", sum(sapply(sexe_enfant, length) == 0), "\n")
d$sexe <- factor(unlist(sexe_enfant)[d$ind], levels = c("F", "M"))

# Taille ou poids manquants : on supprime ces lignes.
d <- d[!is.na(d$taille) & !is.na(d$poids), ]
cat("Après nettoyage :", nrow(d), "mesures,", length(unique(d$ind)), "enfants\n")
cat("Nombre minimal de mesures par enfant :", min(table(d$ind)), "\n")

# Contrôle : la taille ne doit pas diminuer d'une mesure à l'autre.
# On regarde, pour chaque enfant, la plus forte baisse de taille.
d <- d[order(d$ind, d$age), ]
plus_forte_baisse <- sapply(split(d$taille, d$ind), function(x) min(diff(x)))
cat("Enfants dont la taille baisse de plus de 1 cm :", sum(plus_forte_baisse < -1), "\n")
print(round(plus_forte_baisse[plus_forte_baisse < -1], 1))


# =====================================================================
# 2. Analyse descriptive
# =====================================================================

enfants <- unique(d[, c("ind", "sexe")])
cat("\nRépartition filles / garçons :\n"); print(table(enfants$sexe))
cat("Plage d'âges :", range(d$age), "\n")
cat("Nombre de mesures par enfant :\n"); print(summary(as.numeric(table(d$ind))))

d$imc <- d$poids / (d$taille / 100)^2
cat("\nIMC calculé sur les mesures brutes :\n"); print(summary(d$imc))
d$age_arrondi <- round(d$age)

# Figure 1 : taille et poids moyens (± 1 écart-type) selon l'âge et le sexe
pdf("figures/fig1_courbes_moyennes.pdf", width = 8, height = 3.6)
par(mfrow = c(1, 2), mar = c(4, 4, 2, 0.5))
for (v in c("taille", "poids")) {
  m <- tapply(d[[v]], list(d$age_arrondi, d$sexe), mean)
  s <- tapply(d[[v]], list(d$age_arrondi, d$sexe), sd)
  a <- as.numeric(rownames(m))
  plot(a, m[, "F"], type = "n", ylim = range(m - s, m + s),
       xlab = "Âge (ans)", ylab = ifelse(v == "taille", "Taille (cm)", "Poids (kg)"),
       main = ifelse(v == "taille", "Taille moyenne", "Poids moyen"))
  for (g in c("F", "M")) {
    polygon(c(a, rev(a)), c(m[, g] - s[, g], rev(m[, g] + s[, g])),
            col = adjustcolor(cols[g], 0.15), border = NA)
    lines(a, m[, g], col = cols[g], lwd = 2)
  }
  legend("topleft", c("Filles", "Garçons"), col = cols, lwd = 2, bty = "n")
}
dev.off()

# Figure 2 : IMC selon l'âge (médiane et intervalle entre les centiles 5 et 95)
pdf("figures/fig2_imc_selon_age.pdf", width = 5.5, height = 3.6)
par(mar = c(4, 4, 1, 0.5))
q <- function(g, p) tapply(d$imc[d$sexe == g], d$age_arrondi[d$sexe == g], quantile, p)
a <- sort(unique(d$age_arrondi))
plot(a, rep(NA, length(a)), ylim = c(7, 46), xlab = "Âge (ans)", ylab = expression("IMC (kg/m"^2*")"))
for (g in c("F", "M")) {
  polygon(c(a, rev(a)), c(unlist(q(g, 0.05)), rev(unlist(q(g, 0.95)))),
          col = adjustcolor(cols[g], 0.15), border = NA)
  lines(a, unlist(q(g, 0.5)), col = cols[g], lwd = 2)
}
abline(h = c(18, 35), lty = 2)
legend("topleft", c("Filles", "Garçons", "Seuils 18 et 35"),
       col = c(cols, "black"), lwd = c(2, 2, 1), lty = c(1, 1, 2), bty = "n")
dev.off()

# Part des enfants sous 18 selon le sexe, à la dernière mesure de chaque enfant
derniere_brute <- do.call(rbind, lapply(split(d, d$ind), function(s) s[which.max(s$age), ]))
cat("\nIMC < 18 à la dernière mesure brute, par sexe (%) :\n")
print(round(100 * tapply(derniere_brute$imc < 18, derniere_brute$sexe, mean), 1))
# IMC moyen de chaque enfant entre 5 et 12 ans : un groupe de filles ressort
# avec des valeurs très basses (voir figure 2).
entre_5_12 <- d$age >= 5 & d$age <= 12
imc_enfance <- tapply(d$imc[entre_5_12], d$ind[entre_5_12], mean)
sexe_de <- enfants$sexe[match(names(imc_enfance), enfants$ind)]
imc_bas_enfance <- names(imc_enfance)[imc_enfance < 12]
cat("\nEnfants dont l'IMC moyen entre 5 et 12 ans est inférieur à 12 :", length(imc_bas_enfance), "\n")
print(table(sexe_de[imc_enfance < 12]))
cat("Part des filles / garçons concernés (%) :\n")
print(round(100 * tapply(imc_enfance < 12, sexe_de, mean), 1))


# =====================================================================
# 3. Échelle temporelle commune : 1, 2, ..., 18 ans (spline cubique)
# =====================================================================

AGES <- 1:18

# Pour un enfant : spline cubique naturelle de la taille et du poids,
# évaluée aux âges entiers. On reste dans l'intervalle d'âges où l'enfant
# a été mesuré (pas d'extrapolation) : ailleurs la valeur reste NA.
interpoler <- function(s) {
  s <- s[order(s$age), ]
  dans_intervalle <- AGES >= min(s$age) & AGES <= max(s$age)
  taille <- poids <- rep(NA_real_, length(AGES))
  taille[dans_intervalle] <- spline(s$age, s$taille, xout = AGES[dans_intervalle],
                                    method = "natural")$y
  poids[dans_intervalle]  <- spline(s$age, s$poids,  xout = AGES[dans_intervalle],
                                    method = "natural")$y
  data.frame(ind = s$ind[1], sexe = s$sexe[1], age = AGES, taille = taille, poids = poids)
}
di <- do.call(rbind, lapply(split(d, d$ind), interpoler))
rownames(di) <- NULL
di$imc <- di$poids / (di$taille / 100)^2

# Nombre d'enfants ayant une valeur à chaque âge
couverture <- sapply(AGES, function(a) sum(!is.na(di$taille[di$age == a])))
names(couverture) <- AGES
cat("\nNombre d'enfants avec une valeur interpolée à chaque âge :\n"); print(couverture)
cat("En pourcentage :\n"); print(round(100 * couverture / length(unique(d$ind)), 1))

# Figure 3 : exemple d'interpolation pour un enfant
pdf("figures/fig3_exemple_spline.pdf", width = 4.2, height = 3.2)
par(mar = c(4, 4, 1, 0.5))
ex <- d[d$ind == "ind_1", ]
plot(ex$age, ex$taille, pch = 19, xlab = "Âge (ans)", ylab = "Taille (cm)")
ex_i <- di[di$ind == "ind_1" & !is.na(di$taille), ]
sp <- spline(ex$age, ex$taille, n = 200, method = "natural")
lines(sp, col = "grey40")
points(ex_i$age, ex_i$taille, pch = 4, col = col_M, lwd = 2)
legend("topleft", c("Mesures", "Âges entiers"), pch = c(19, 4), col = c("black", col_M), bty = "n")
dev.off()


# =====================================================================
# 4. Différence filles / garçons à chaque âge (taille et poids)
# =====================================================================

# Test de Student (version de Welch, variances non supposées égales).
# Les effectifs sont grands (au moins 1800 enfants par sexe), le test reste
# donc valable sans normalité parfaite.
tests <- data.frame(age = AGES, n_F = NA, n_M = NA,
                    diff_taille = NA, ic_t_bas = NA, ic_t_haut = NA, p_taille = NA,
                    diff_poids = NA, ic_p_bas = NA, ic_p_haut = NA, p_poids = NA)
for (i in seq_along(AGES)) {
  s <- di[di$age == AGES[i] & !is.na(di$taille), ]
  f <- s[s$sexe == "F", ]; m <- s[s$sexe == "M", ]
  tt <- t.test(f$taille, m$taille)
  tp <- t.test(f$poids, m$poids)
  tests[i, c("n_F", "n_M")] <- c(nrow(f), nrow(m))
  tests[i, c("diff_taille", "ic_t_bas", "ic_t_haut", "p_taille")] <-
    c(tt$estimate[1] - tt$estimate[2], tt$conf.int, tt$p.value)
  tests[i, c("diff_poids", "ic_p_bas", "ic_p_haut", "p_poids")] <-
    c(tp$estimate[1] - tp$estimate[2], tp$conf.int, tp$p.value)
}
print(tests, digits = 3)

# Seuil à 5 %, puis seuil corrigé pour 18 tests par variable (Bonferroni)
seuil <- 0.05; seuil_corrige <- 0.05 / length(AGES)
cat("\nTaille : âges sans différence significative (5 %) :",
    tests$age[tests$p_taille >= seuil], "\n")
cat("Poids : âges sans différence significative (5 %) :",
    tests$age[tests$p_poids >= seuil], "\n")
cat("Taille : âges non significatifs avec seuil corrigé :",
    tests$age[tests$p_taille >= seuil_corrige], "\n")
cat("Poids : âges non significatifs avec seuil corrigé :",
    tests$age[tests$p_poids >= seuil_corrige], "\n")

# Figure 4 : écart moyen filles - garçons avec son intervalle de confiance à 95 %
pdf("figures/fig4_ecarts_filles_garcons.pdf", width = 8, height = 3.4)
par(mfrow = c(1, 2), mar = c(4, 4, 2, 0.5))
for (v in c("taille", "poids")) {
  dif <- tests[[paste0("diff_", v)]]
  bas <- tests[[ifelse(v == "taille", "ic_t_bas", "ic_p_bas")]]
  haut <- tests[[ifelse(v == "taille", "ic_t_haut", "ic_p_haut")]]
  plot(AGES, dif, ylim = range(bas, haut), pch = 19, xlab = "Âge (ans)",
       ylab = ifelse(v == "taille", "Écart de taille F - G (cm)", "Écart de poids F - G (kg)"),
       main = ifelse(v == "taille", "Taille", "Poids"))
  arrows(AGES, bas, AGES, haut, angle = 90, code = 3, length = 0.03)
  abline(h = 0, lty = 2)
}
dev.off()


# =====================================================================
# 5. Classification supervisée
# =====================================================================

# Variables explicatives : taille et poids interpolés à quelques âges.
# Une ligne par enfant, une colonne par variable et par âge (taille_8, poids_8, ...).
# On garde les enfants qui ont une valeur à tous les âges choisis.
construire_base <- function(ages) {
  base <- data.frame(ind = enfants$ind, sexe = enfants$sexe)
  for (v in c("taille", "poids")) {
    for (a in ages) {
      s <- di[di$age == a, ]
      base[[paste0(v, "_", a)]] <- s[[v]][match(base$ind, s$ind)]
    }
  }
  base[complete.cases(base), ]
}

# Indicateurs de qualité vus en TP (classe positive = "F")
VP <- function(reel, pred, pos) sum(reel == pos & pred == pos)
VN <- function(reel, pred, pos) sum(reel != pos & pred != pos)
FP <- function(reel, pred, pos) sum(reel != pos & pred == pos)
FN <- function(reel, pred, pos) sum(reel == pos & pred != pos)
sensibilite <- function(reel, pred, pos) VP(reel, pred, pos) / (VP(reel, pred, pos) + FN(reel, pred, pos))
specificite <- function(reel, pred, pos) VN(reel, pred, pos) / (VN(reel, pred, pos) + FP(reel, pred, pos))

# Validation croisée à 10 blocs, tirage stratifié par sexe, pour les six
# méthodes. Renvoie les erreurs de chaque bloc et, pour chaque enfant, la
# probabilité QDA d'être du sexe opposé au sexe déclaré (calculée par un
# modèle qui ne l'a pas vu), ainsi que les prédictions hors apprentissage.
methodes <- c("kNN", "arbre", "logit", "LDA", "QDA", "bayes_naif")

validation_croisee <- function(base, K = 10) {
  variables <- setdiff(names(base), c("ind", "sexe"))
  formule <- as.formula(paste("sexe ~", paste(variables, collapse = " + ")))
  n <- nrow(base)
  blocs <- integer(n)
  for (g in c("F", "M")) {
    i <- which(base$sexe == g)
    blocs[i] <- sample(rep(1:K, length.out = length(i)))
  }
  exactitude <- matrix(NA, K, length(methodes), dimnames = list(NULL, methodes))
  predictions <- data.frame(matrix(NA, n, length(methodes), dimnames = list(NULL, methodes)))
  proba_M_qda <- rep(NA_real_, n)
  for (k in 1:K) {
    app <- base[blocs != k, ]; test <- base[blocs == k, ]
    # kNN : variables centrées-réduites avec la moyenne et l'écart-type de l'apprentissage
    mu <- colMeans(app[, variables]); ec <- apply(app[, variables], 2, sd)
    p_knn <- knn(scale(app[, variables], mu, ec), scale(test[, variables], mu, ec),
                 cl = app$sexe, k = 15)
    p_arbre <- predict(rpart(formule, data = app, method = "class"), test, type = "class")
    # avertissements attendus : les deux sexes sont presque parfaitement séparés
    m_logit <- suppressWarnings(glm(formule, data = app, family = binomial))
    p_logit <- factor(ifelse(predict(m_logit, test, type = "response") > 0.5, "M", "F"),
                      levels = c("F", "M"))
    p_lda <- predict(lda(formule, data = app), test)$class
    res_qda <- predict(qda(formule, data = app), test)
    p_nb <- predict(naiveBayes(formule, data = app), test)
    pr <- list(kNN = p_knn, arbre = p_arbre, logit = p_logit, LDA = p_lda,
               QDA = res_qda$class, bayes_naif = p_nb)
    for (m in methodes) {
      exactitude[k, m] <- mean(pr[[m]] == test$sexe)
      predictions[blocs == k, m] <- as.character(pr[[m]])
    }
    proba_M_qda[blocs == k] <- res_qda$posterior[, "M"]
  }
  proba_autre <- ifelse(base$sexe == "F", proba_M_qda, 1 - proba_M_qda)
  list(exactitude = exactitude, predictions = predictions, proba_autre = proba_autre)
}

# 5.1 Choix des âges : on compare quelques jeux d'âges (une validation croisée chacun)
jeux_ages <- list("3, 9, 15" = c(3, 9, 15), "8, 12, 16" = c(8, 12, 16),
                  "4, 8, 12, 16" = c(4, 8, 12, 16))
choix_ages <- data.frame(ages = names(jeux_ages), enfants = NA, erreurs_QDA = NA,
                         exactitude_QDA = NA, exactitude_logit = NA, exactitude_kNN = NA)
for (j in seq_along(jeux_ages)) {
  b <- construire_base(jeux_ages[[j]])
  r <- validation_croisee(b)
  choix_ages[j, -1] <- c(nrow(b), round(nrow(b) * (1 - mean(r$exactitude[, "QDA"]))),
                         round(100 * mean(r$exactitude[, "QDA"]), 2),
                         round(100 * mean(r$exactitude[, "logit"]), 2),
                         round(100 * mean(r$exactitude[, "kNN"]), 2))
}
cat("\nComparaison de jeux d'âges (validation croisée à 10 blocs) :\n"); print(choix_ages)

# 5.2 Jeu retenu : 8, 12 et 16 ans (avant la puberté, pendant, et fin de croissance).
# C'est le jeu qui se trompe le moins et qui garde le plus d'enfants.
base <- construire_base(c(8, 12, 16))
variables <- setdiff(names(base), c("ind", "sexe"))
cat("\nVariables :", variables, "\n")
cat("Enfants retenus :", nrow(base), "sur", length(unique(d$ind)), "\n")
print(table(base$sexe))
cat("Enfants sans valeur à l'un des âges :", length(unique(d$ind)) - nrow(base), "\n")


# =====================================================================
# 6. Validation croisée (10 blocs, stratifiée, répétée 5 fois)
# =====================================================================

N_rep <- 5
exact_rep <- matrix(NA, N_rep, length(methodes), dimnames = list(NULL, methodes))
proba_rep <- matrix(NA, nrow(base), N_rep)
pred_rep <- vector("list", N_rep)
for (r in 1:N_rep) {
  res <- validation_croisee(base)
  exact_rep[r, ] <- colMeans(res$exactitude)
  proba_rep[, r] <- res$proba_autre
  pred_rep[[r]] <- res$predictions
}
bilan <- data.frame(
  methode = methodes,
  exactitude = round(100 * colMeans(exact_rep), 2),
  ecart_type_rep = round(100 * apply(exact_rep, 2, sd), 3),
  enfants_mal_classes = round(nrow(base) * (1 - colMeans(exact_rep))))
cat("\nExactitude moyenne (5 x 10 blocs) :\n"); print(bilan, row.names = FALSE)

# Qualité de la méthode retenue (QDA), à partir des prédictions de la 1re répétition
pred_qda <- factor(pred_rep[[1]]$QDA, levels = c("F", "M"))
cat("\nMatrice de confusion de la QDA (prédictions hors apprentissage) :\n")
print(table(reel = base$sexe, predit = pred_qda))
cat("Sensibilité (filles) :", round(sensibilite(base$sexe, pred_qda, "F"), 4), "\n")
cat("Spécificité (garçons) :", round(specificite(base$sexe, pred_qda, "F"), 4), "\n")

# Probabilité moyenne (5 répétitions) d'être du sexe opposé au sexe déclaré
base$proba_autre <- rowMeans(proba_rep)
signales_croissance <- base[base$proba_autre > 0.5, ]


# =====================================================================
# 7. Enfants à vérifier
# =====================================================================

# 7a. Croissance proche de celle de l'autre sexe : enfants que la QDA
# classe dans l'autre sexe (probabilité > 0,5, moyenne des 5 répétitions).
cat("\nEnfants dont la croissance ressemble à celle de l'autre sexe :",
    nrow(signales_croissance), "\n")
print(signales_croissance[order(-signales_croissance$proba_autre),
                          c("ind", "sexe", "taille_16", "poids_16", "proba_autre")], digits = 3)
cat("Enfants avec une probabilité entre 0.1 et 0.5 (à surveiller) :",
    sum(base$proba_autre > 0.1 & base$proba_autre <= 0.5), "\n")
# Nombre de méthodes (sur 6, première répétition) qui se trompent sur ces enfants
mal_classe <- sapply(methodes, function(m) pred_rep[[1]][, m] != as.character(base$sexe))
signales_croissance$methodes_en_erreur <- rowSums(mal_classe)[base$proba_autre > 0.5]
print(signales_croissance[, c("ind", "methodes_en_erreur")])

pdf("figures/fig5_classification.pdf", width = 5.2, height = 3.8)
par(mar = c(4, 4, 1, 0.5))
plot(base$taille_16, base$poids_16, pch = 16, cex = 0.4,
     col = adjustcolor(cols[as.character(base$sexe)], 0.35),
     xlab = "Taille à 16 ans (cm)", ylab = "Poids à 16 ans (kg)")
points(signales_croissance$taille_16, signales_croissance$poids_16, pch = 1, cex = 1.8, lwd = 2)
legend("topleft", c("Filles", "Garçons", "Enfants repérés"), pch = c(16, 16, 1),
       col = c(cols, "black"), bty = "n")
dev.off()

# 7b. IMC hors de [18 ; 35]. Ces seuils sont ceux de l'adulte : on les applique
# à la dernière valeur interpolée de chaque enfant, à condition qu'elle
# corresponde à un âge d'au moins 16 ans.
di_imc <- di[!is.na(di$imc), ]
derniere <- do.call(rbind, lapply(split(di_imc, di_imc$ind), function(s) s[which.max(s$age), ]))
cat("\nDernier âge interpolé des enfants :\n"); print(table(derniere$age))
non_evalues <- derniere[derniere$age < 16, ]
evalues <- derniere[derniere$age >= 16, ]
cat("Enfants dont le dernier âge est inférieur à 16 ans (IMC non évalué) :", nrow(non_evalues), "\n")
signales_imc <- evalues[evalues$imc < 18 | evalues$imc > 35, ]
cat("Enfants évalués :", nrow(evalues), "\n")
cat("IMC < 18 :", sum(signales_imc$imc < 18), "- IMC > 35 :", sum(signales_imc$imc > 35), "\n")
cat("Part des filles parmi les IMC < 18 :",
    round(100 * mean(signales_imc$sexe[signales_imc$imc < 18] == "F"), 1), "%\n")
# Parmi les enfants à IMC très bas dans l'enfance, combien sont aussi sous 18 à la fin ?
gb <- evalues[evalues$ind %in% imc_bas_enfance, ]
cat("Enfants à IMC très bas dans l'enfance et évalués :", nrow(gb),
    "- dont IMC < 18 à la fin :", sum(gb$imc < 18), "\n")
cat("Autres filles : part avec IMC < 18 (%) :",
    round(100 * mean(evalues$imc[evalues$sexe == "F" & !(evalues$ind %in% imc_bas_enfance)] < 18), 1), "\n")
cat("Garçons : part avec IMC < 18 (%) :",
    round(100 * mean(evalues$imc[evalues$sexe == "M"] < 18), 1), "\n")

# 7c. Liste finale
a_verifier <- union(signales_croissance$ind, signales_imc$ind)
cat("\nEnfants à vérifier :", length(a_verifier), "sur", length(unique(d$ind)),
    "(", round(100 * length(a_verifier) / length(unique(d$ind)), 1), "%)\n")
cat("Dont les deux critères à la fois :",
    length(intersect(signales_croissance$ind, signales_imc$ind)), "\n")

liste <- data.frame(ind = a_verifier)
liste$sexe <- enfants$sexe[match(liste$ind, enfants$ind)]
liste$croissance_autre_sexe <- liste$ind %in% signales_croissance$ind
liste$proba_autre_sexe <- round(base$proba_autre[match(liste$ind, base$ind)], 3)
liste$imc_hors_bornes <- liste$ind %in% signales_imc$ind
liste$imc <- round(derniere$imc[match(liste$ind, derniere$ind)], 1)
liste$age_imc <- derniere$age[match(liste$ind, derniere$ind)]
liste$imc_bas_enfance <- liste$ind %in% imc_bas_enfance
liste <- liste[order(-liste$croissance_autre_sexe, liste$imc), ]
write.csv(liste, "enfants_a_verifier.csv", row.names = FALSE)
cat("Liste enregistrée dans enfants_a_verifier.csv\n")
