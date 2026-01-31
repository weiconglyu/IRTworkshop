# Install R packages
install.packages(c("mirt", "devtools"))
devtools::install_github("cddesja/hemp")

# Load package and data
library(mirt)
library(hemp)
data(SAPA)
SAPA
dim(SAPA)

# Rasch model
fit_rasch <- mirt(SAPA, itemtype = "Rasch")
coef(fit_rasch, IRTpars = TRUE, simplify = TRUE)
plot(fit_rasch, type = "trace", which.items = 1:8)
plot(fit_rasch, type = "trace", facet_items = FALSE)

# 2PL model
fit_2pl <- mirt(SAPA, itemtype = "2PL")
coef(fit_2pl, IRTpars = TRUE, simplify = TRUE)
plot(fit_2pl, type = "trace", facet_items = FALSE)

# 3PL model
fit_3pl <- mirt(SAPA, itemtype = "3PL")
fit_3pl <- mirt(SAPA, itemtype = "3PL", technical = list(NCYCLES = 10000))
coef(fit_3pl, IRTpars = TRUE, simplify = TRUE)
plot(fit_3pl, type = "trace", facet_items = FALSE)

# Model comparison
anova(fit_rasch, fit_2pl, fit_3pl)

# Ability estimation
latent_2pl <- fscores(fit_2pl, full.scores.SE = TRUE)
latent_2pl
hist(latent_2pl[, 1])
latent_3pl <- fscores(fit_3pl, full.scores.SE = TRUE)
latent_3pl
cor(latent_2pl[, 1], latent_3pl[, 1])

# Item and test information
plot(fit_2pl, type = "infotrace")
plot(fit_rasch, type = "infotrace", facet_items = FALSE)
plot(fit_3pl, type = "infoSE")

# Item fit
itemfit(fit_2pl)
itemfit(fit_2pl, na.rm = TRUE)
itemfit(fit_rasch, fit_stats = "infit", na.rm = TRUE)
itemfit(fit_3pl, empirical.plot = 1)

# Person fit
pfit <- personfit(fit_2pl)
pfit
round(pfit, 4)
hist(pfit$Zh)
subset(pfit, Zh < -2)

# Graded response model
data(rse)
rse
fit_grm <- mirt(rse[, 1:10], itemtype = "graded")
coef(fit_grm, IRTpars = TRUE, simplify = TRUE)
plot(fit_grm, type = "trace")
plot(fit_grm, type = "infoSE")

# Partial credit model
fit_pcm <- mirt(rse[, 1:10], itemtype = "Rasch")
coef(fit_pcm, IRTpars = TRUE, simplify = TRUE)

# Generalized partial credit model
fit_gpcm <- mirt(rse[, 1:10], itemtype = "gpcm")
coef(fit_gpcm, IRTpars = TRUE, simplify = TRUE)
anova(fit_grm, fit_pcm, fit_gpcm)
