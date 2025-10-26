
# --- 01: prep

## load the necessary packages
rm(list = ls())
pacman::p_load(
  boot, 
  readstata13, 
  parallel, 
  reshape2, 
  lme4,
  tidyverse,
  pls,
  ggrepel, 
  gridExtra, 
  qgraph, 
  igraph, 
  bootnet, 
  BMA, 
  psych, 
  sjPlot,
  hrbrthemes, 
  RColorBrewer
)

## data cleaning
df <- read.dta13(
  "./data/WVS_EVS_Joint2017.dta", 
  convert.factors = FALSE) |>
  subset(select = c(
    cntry, 
    A124_02, 
    A124_06, 
    B008, 
    C001, 
    C002, 
    D059, 
    D060, 
    D061, 
    D078,
    E033, 
    E035, 
    E036, 
    E037, 
    E039, 
    E114, 
    E115, 
    E117, 
    E224, 
    E225, 
    E226, 
    E227, 
    E229,
    E233, 
    E233A,
    E233B, 
    E235, 
    F120, 
    F144_02, 
    G052,
    G007_35_B, 
    G007_36_B,
    E069_01, 
    E069_02, 
    E069_04, 
    E069_05, 
    E069_06, 
    E069_07,
    E069_08,
    E069_18A,
    E069_18,
    E069_11, 
    E069_12, 
    E069_13, 
    E069_14, 
    E069_17,
    E069_20
  )) %>% ## N = 135.000
  mutate(
    B008 = ifelse(B008 == 3, NA_real_, B008),
    C001 = recode(C001, "1" = 3, "2" = 1, "3" = 2),
    C002 = recode(C002, "1" = 3, "2" = 1, "3" = 2),
    E224 = ifelse(E224 == 0, NA_real_, E224),
    E225 = ifelse(E225 == 0, NA_real_, E225),
    E226 = ifelse(E226 == 0, NA_real_, E226),
    E227 = ifelse(E227 == 0, NA_real_, E227),
    E229 = ifelse(E229 == 0, NA_real_, E229),
    E233 = ifelse(E233 == 0, NA_real_, E233),
    E233A = ifelse(E233A == 0, NA_real_, E233A),
    E233B = ifelse(E233B == 0, NA_real_, E233B)
  )

## scale construction
items.conf <- c(
  "E069_01", 
  "E069_02", 
  "E069_04",
  "E069_05",
  "E069_06", 
  "E069_07",
  "E069_08",
  "E069_18A",
  "E069_18", 
  "E069_11", 
  "E069_12", 
  "E069_13", 
  "E069_14", 
  "E069_17", 
  "E069_20"
)

## clean
df <- df %>%
  mutate(
    conf = rowMeans(df[, items.conf], na.rm = TRUE)
  ) %>%
  subset(select = -c(
    E069_01, 
    E069_02, 
    E069_04, 
    E069_05, 
    E069_06, 
    E069_07, 
    E069_08, 
    E069_18A,
    E069_18, 
    E069_11, 
    E069_12, 
    E069_13, 
    E069_14, 
    E069_17,
    E069_20
  ))

## macros
macro_issue <- read.csv(
  "./data/addsheets_issuemacro.csv",
  na.strings = "."
)
issues <- unique(macro_issue$var)
macro_country <- read.csv(
  "./data/addsheets_countrymacro.csv",
  na.strings = "."
) %>%
  mutate(
    d_mode = factor(d_mode, levels = c("PAPI", "CAPI", "Others")),
    d_lang = factor(d_lang, levels = c("Single", "Multiple"))
  )
countries <- unique(df$cntry)

# --- 02: networks

## construct adjacency matrices
df.mat <- list()
loopfr <- 1 ## our loop friend
for (c in countries) {
  print(c)
  df.cnty <- df %>%
    filter(cntry == c) %>%
    subset(select = -c(cntry))
  df.cnty <- df.cnty[, colSums(is.na(df.cnty)) < nrow(df.cnty)]
  adj.mat <- suppressWarnings(cor_auto(df.cnty,
    npn.SKEPTIC = T,
    ordinalLevelMax = 7,
    forcePD = TRUE,
    missing = "pairwise",
    verbose = FALSE
  ))
  df.mat[[loopfr]] <- adj.mat^2
  names(df.mat)[loopfr] <- c
  rm(df.cnty, adj.mat)
  loopfr <- loopfr + 1
}
rm(c, loopfr) ## clean-up

## construct edge-list data frame
df.cor <- list()
loopfr <- 1 ## our loop friend
for (c in countries) {
  print(c)
  adj.mat <- df.mat[[as.character(c)]]
  adj.cor <- data.frame(
    x = rownames(adj.mat)[row(adj.mat)[upper.tri(adj.mat)]],
    y = colnames(adj.mat)[col(adj.mat)[upper.tri(adj.mat)]],
    c = adj.mat[upper.tri(adj.mat)]
  )
  df.cor[[loopfr]] <- adj.cor
  names(df.cor)[loopfr] <- c ## give names to list elements
  rm(adj.mat, adj.cor)
  loopfr <- loopfr + 1
}
rm(c, loopfr) ## clean-up

## construct bootstrapped adjacency matrices
df.bts <- list()
loopfr <- 1 # our loop friend
for (c in countries) {
  print(c)
  df.cnty <- df %>%
    filter(cntry == c) %>%
    subset(select = -c(cntry))
  df.cnty <- df.cnty[, colSums(is.na(df.cnty)) < nrow(df.cnty)]
  df.boot <- bootnet(df.cnty,
    nBoots = 1000, nCores = 6,
    default = "cor", type = "nonparametric", model = "GGM",
    corMethod = "cor_auto", corArgs = list(npn.SKEPTIC = TRUE, 
                                           forcePD = TRUE),
    statistics = "edge", computeCentrality = F
  )
  df.bts[[loopfr]] <- df.boot
  names(df.bts)[loopfr] <- c
  rm(df.cnty, adj.mat)
  loopfr <- loopfr + 1
}
rm(c, loopfr, df.boot) # clean-up
save(df.bts, file = "./data/bootstrapped_graphs.saved")

# --- 03: graphs

## let's compute network density
nt_structures <- as.data.frame(
  matrix(NA, nrow = length(countries), ncol = 2))
nt_structures[, 1] <- countries
for (i in sort(countries)) {
  print(i)
  ## networks
  g_adjmat <- df.mat[as.character(i)][[1]] ## adjacency matrices
  g_qgraph <- qgraph(g_adjmat, DoNotPlot = TRUE, diag = FALSE) ## qgraph object
  g_igraph <- as.igraph(g_qgraph, attributes = TRUE) ## igraph object
  nt_structures[nt_structures$V1 == i, 2] <-
    2 * sum((E(g_igraph)$weight)) / ((vcount(g_igraph) * (vcount(g_igraph) - 1)))
}
rm(i, g_adjmat, g_qgraph, g_igraph) ## clean-up
nt_structures <- nt_structures %>%
  dplyr::rename(cnty = V1, den = V2) %>%
  left_join(macro_country, by = "cnty") %>%
  na.omit()

## party institutionalization index

## variable list
partyinst_var <- c("parorg", 
                   "parbra", 
                   "parlink", 
                   "parplat", 
                   "parcoh")
## scale reliability & principal component analyses
partyinst_pca <- pca(nt_structures[, partyinst_var]) 
nt_structures$partyinst_f <- 
  predict.psych(partyinst_pca, nt_structures[, partyinst_var])
psych::alpha(nt_structures[, partyinst_var]) ## 0.86
nt_structures$partyinst <- rowMeans(nt_structures[, partyinst_var])
cor(nt_structures[, 13:17]) ## correlation matrix
## solution comparison (cor = 99.5%)
cor(nt_structures$partyinst, nt_structures$partyinst_f, 
    use = "pairwise.complete.obs")
## partial least squares regressions
partyinst_mvr <- mvr(den ~ parorg + parbra + parlink + parplat + parcoh,
  data = nt_structures
)
partyinst_val <- crossval(partyinst_mvr, 
                          segments = 2, 
                          segment.type = "random")
plot(t(partyinst_val$validation$PRESS)) ## one-component model

## corr
cor(nt_structures$partyinst, 
    nt_structures$den) # a correlation of 0.65

## fig 1
png("./figures/FIG01.png", 
    width = 12, 
    height = 7.5, 
    res = 1000, 
    units = "in")
ggplot(nt_structures, aes(scale(partyinst), den)) +
  geom_point(alpha = 0.75, color = "black") +
  geom_smooth(se = T, 
              fill = "gray90", 
              method = "lm", 
              formula = y ~ splines::bs(x, 3), 
              col = "black") +
  xlab("Ideological Institutionalization") +
  ylab("Constraint") +
  geom_text_repel(aes(label = label)) +
  scale_y_continuous(
    limits = c(0.008, 0.060),
    breaks = c(0.01, 0.02, 0.03, 0.04, 0.05, 0.06)
  ) +
  theme_ipsum()
dev.off()

## user-function for scaling
scale.items <- function(x) {
  (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
}

## scale the predictors
nt_structures <- nt_structures %>% mutate_at(
  c(
    "den", 
    "partyinst", 
    "educ",
    "polact", 
    "civic", 
    "nparty", 
    "parorg", 
    "parbra", 
    "parlink",
    "parplat", 
    "parcoh",
    "polar", 
    "media", 
    "ethnic", 
    "relig"
  ),
  scale.items) %>% ## scale the items
  mutate(d_polid = 1 - d_polid) ## countries political ideology is asked

## model selection
fit.bic <- bicreg(nt_structures[, c(5:12, 18:21, 23)], 
                  nt_structures$den)
summary(fit.bic) 

## linear fits and control for regression assumptions
fit.lm1 <- lm(
  den ~ partyinst + d_polid + d_mode + d_size + d_lang +
    educ + media + polact + civic + nparty + polar + ethnic + relig,
  data = nt_structures
)
fit.lm2 <- lm(
  den ~ partyinst + d_polid + d_mode + d_size + d_lang +
    polact, ## reduced model
  data = nt_structures
)
tab_model(fit.lm1, fit.lm2,
  collapse.se = TRUE, digits = 3, p.style = "stars", show.ci = F
)
## potential explanations for the education
fit.med <- mediate(
  den ~ educ + (partyinst) + (polact),
  data = nt_structures, n.iter = 10000
)

# --- 04: bootstraps

## prepare row bootstraps
nt_bootstraps <- matrix(NA,
  nrow = length(countries),
  ncol = 1001
)
nt_bootstraps[, 1] <- sort(countries)
nt_bootstraps <- as.data.frame(nt_bootstraps)
matrix_loopfr <- 1 ## our loop friend
for (c in countries) {
  print(c)
  cor.dta <- df.bts[[as.character(c)]]$boots

  for (i in 1:1000) {
    g1 <- abs(cor.dta[[i]]$graph)^2
    g2 <- graph_from_adjacency_matrix(
      g1,
      mode = "undirected", weighted = TRUE
    )
    nt_bootstraps[nt_bootstraps$V1 == c, i + 1] <-
      2 * sum((E(g2)$weight)) / ((vcount(g2) * (vcount(g2) - 1)))
    rm(g1, g2)
  }
  matrix_loopfr <- matrix_loopfr + 1
}
rm(c, i, cor.dta, matrix_loopfr)
for (a in 1:length(countries)) {
  nt_bootstraps$stdv[a] <- sd(
    nt_bootstraps[a, 2:1001],
    na.rm = TRUE
  )
}
nt_bootstraps$mean <- rowMeans(
  nt_bootstraps[, 2:1001],
  na.rm = TRUE
)
rm(a) ## clean-up

## prepare covariates
nt_bootstraps <- 
  nt_bootstraps %>% 
  left_join(macro_country, by = c("V1" = "cnty"))
nt_bootstraps$partyinst <- 
  rowMeans(nt_bootstraps[, partyinst_var])
nt_bootstraps <- 
  nt_bootstraps %>% 
  mutate_at(c("partyinst", "polact"), scale.items)
nt_bootstraps <- 
  nt_bootstraps %>% na.omit()

## bootstrapped fits
fit.bts <- as.data.frame(matrix(NA, nrow = 1000, ncol = 2))

for (i in 1:1000) {
  print(i) ## 1000 OLS regression models for each bootstrapped network data
  reg.fit <- lm(
    scale.items(nt_bootstraps[, i + 1]) ~
      partyinst + polact + d_polid + d_mode + d_size + d_lang,
    data = nt_bootstraps
  )
  fit.bts[i, 1] <- t(as.data.frame(summary(reg.fit)$coefficients)[2, 1])
  fit.bts[i, 2] <- abs(t(as.data.frame(summary(reg.fit)$coefficients)[2, 3]))
}
rm(reg.fit, i) ## clean-up

## visualize bootstrapped linear fits
viz.fits <- ggplot(fit.bts, aes(x = V2)) +
  geom_histogram(aes(y = ..density..), bins = 30) +
  geom_density(size = 0.5) +
  theme_ipsum() +
  ggtitle(element_blank()) +
  xlab("The Distribution of t-values") +
  ylab("Density") +
  scale_x_continuous(limits = c(3.5, 5), breaks = c(3.5, 4, 4.5, 5))

## visualize bootstrapped mean values
viz.boot <- ggplot(
  nt_bootstraps,
  aes(
    x = scale.items(partyinst),
    y = mean
  )
) +
  geom_smooth(se = F, 
              col = "black", 
              size = 1, 
              method = "lm", 
              formula = y ~ splines::bs(x, 3)) +
  geom_smooth(aes(x = scale.items(partyinst), y = mean + 1.96 * stdv),
    se = F, col = "gray50", size = 0.5, method = "lm",
    formula = y ~ splines::bs(x, 3), linetype = "dashed"
  ) +
  geom_smooth(aes(x = scale.items(partyinst), y = mean - 1.96 * stdv),
    se = F, col = "gray50", size = 0.5, method = "lm",
    formula = y ~ splines::bs(x, 3), linetype = "dashed"
  ) +
  theme_ipsum() +
  ggtitle(element_blank()) +
  xlab("Ideological Institutionalization") +
  ylab("Constraint")

## fig 2
png("./figures/FIG02.png", 
    width = 15, 
    height = 5, 
    res = 1000, 
    units = "in")
grid.arrange(viz.fits, viz.boot, nrow = 1)
dev.off()

## belief pairs for each country
nt_itemselect <- 
  bind_rows(df.cor, .id = "cnty")
nt_itemselect$cnty <- 
  as.integer(nt_itemselect$cnty)
nt_itemselect$pair <- 
  paste(nt_itemselect$x, nt_itemselect$y, sep = ", ")

## user-written function for estimating constraint
items.selection <- function(dinput, times) {
  newsample <- sample(issues, times)
  newdatafr <- dinput %>%
    mutate(fi = x %in% newsample & y %in% newsample) %>%
    subset(fi == TRUE)
  newconstr <- newdatafr %>%
    group_by(cnty) %>%
    summarise(mean = mean(abs(c))) %>%
    left_join(macro_country, by = "cnty")
  newconstr$partyinst <- rowMeans(newconstr[, partyinst_var])
  fitted_model <- lm(
    scale.items(mean) ~
      scale.items(partyinst) +
      scale.items(polact) +
      d_polid + d_mode + d_size + d_lang,
    data = newconstr
  ) ## OLS regression models
  coef <- summary(fitted_model)$coefficients[2, 1]
  tval <- summary(fitted_model)$coefficients[2, 3]
  fitted_coefficients <- data.frame(list(coef, tval))
  return(fitted_coefficients)
}

## find the bootstrapped regression results
set.seed(1212) ## replicability for item heterogeneity
fit.it1 <- (replicate(
  1000,
  items.selection(nt_itemselect, 24)
))
fit.it2 <- (replicate(
  1000,
  items.selection(nt_itemselect, 16)
))

## bootstrapped fits and visualizations
fit.it1 <- as.data.frame(t(matrix(unlist(fit.it1), nrow = 2)))
fit.it2 <- as.data.frame(t(matrix(unlist(fit.it2), nrow = 2)))
viz.item1 <- ggplot(fit.it1, aes(x = V2)) +
  geom_histogram(aes(y = ..density..), bins = 30) +
  geom_density(size = 0.5) +
  theme_ipsum() +
  ggtitle("N = 24") +
  xlab("The Distribution of t-values") +
  ylab("Density") +
  scale_x_continuous(limits = c(3, 5), breaks = c(3, 3.5, 4, 4.5, 5))
viz.item2 <- ggplot(fit.it2, aes(x = V2)) +
  geom_histogram(aes(y = ..density..), bins = 30) +
  geom_density(size = 0.5) +
  theme_ipsum() +
  ggtitle("N = 16") +
  geom_vline(xintercept = 1.96, linetype = "dashed") + # t = 1.96 cut
  xlab("The Distribution of t-values") +
  ylab("Density") +
  scale_x_continuous(limits = c(1.5, 5.5), breaks = c(1.5, 2.5, 3.5, 4.5, 5.5))

## fig 3
png("./figures/FIG03.png", 
    width = 15,
    height = 5, 
    res = 1000, 
    units = "in")
grid.arrange(viz.item1, viz.item2, nrow = 1)
dev.off()

# --- 05: edges

## edge-list network properties
nt_edgeweight <- bind_rows(df.cor, .id = "cnty")
nt_edgeweight$pair <- paste(nt_edgeweight$x, 
                            nt_edgeweight$y, sep = ", ")
nt_edgeweight$cnty <- as.integer(nt_edgeweight$cnty)
nt_edgeweight <- nt_edgeweight %>%
  left_join(macro_country, by = "cnty") %>%
  left_join(macro_issue, by = c("x" = "var")) %>%
  left_join(macro_issue, by = c("y" = "var")) %>%
  mutate(issues = paste(type.x, type.y, sep = "-")) %>%
  mutate(issues = recode(issues,
    "Symbolic-Symbolic" = "Symbolic",
    "Operational-Operational" = "Operational",
    "Symbolic-Operational" = "Cross-Levels",
    "Operational-Symbolic" = "Cross-Levels"
  )) %>%
  mutate(
    issues =
      factor(issues,
        levels = c("Symbolic", "Operational", "Cross-Levels")
      )
  ) %>%
  na.omit()
nt_edgeweight$partyinst <- rowMeans(nt_edgeweight[, partyinst_var])
nt_edgeweight <- nt_edgeweight %>% 
  mutate_at(c("partyinst", "polact"), scale.items)

## fit multilevel models
fit.ml1 <- lmer(
  scale.items(c) ~
    (1 + 1 | pair) +
    partyinst + polact + d_polid + d_mode + d_size + d_lang,
  data = nt_edgeweight,
  control = lmerControl(optimizer = "bobyqa")
)
fit.ml2 <- lmer(
  scale.items(c) ~
    (1 + partyinst | pair) +
    partyinst + polact + d_polid + d_mode + d_size + d_lang,
  data = nt_edgeweight,
  control = lmerControl(optimizer = "bobyqa")
)
fit.ml3 <- lmer(
  scale.items(c) ~
    (1 + partyinst + polact | pair) +
    partyinst + polact + d_polid + d_mode + d_size + d_lang,
  data = nt_edgeweight,
  control = lmerControl(optimizer = "bobyqa")
)

## compare the model fits & extract coefficients
BIC(fit.ml1)
BIC(fit.ml2)
BIC(fit.ml3) ## the best model is the model #3.
partyinst_mle <- coef(fit.ml3)$pair$partyinst %>%
  as.data.frame() %>%
  rename("coef" = ".") ## varying slopes

## fig 4
png("./figures/FIG04.png", 
    width = 7.5, 
    height = 5, 
    res = 1000,
    units = "in")
ggplot(partyinst_mle, aes(x = coef)) +
  geom_histogram(aes(y = ..density..), bins = 30) +
  geom_density(size = 0.5) +
  theme_ipsum() +
  geom_vline(xintercept = 0, linetype = "dashed") +
  xlab("The Distribution of Varying Slopes") +
  ylab("Density")
dev.off()

## the variations among issue levels
item.constraints <- nt_edgeweight %>%
  group_by(cnty, issues) %>% summarise(cor = mean(c, na.rm = TRUE))

## fig 5
png("./figures/FIG05.png", 
    width = 10, 
    height = 5, 
    res = 1000, 
    units = "in")
ggplot(item.constraints, aes(x = issues, y = cor)) +
  geom_boxplot() +
  geom_jitter(width = 0.1, alpha = 0.25) +
  theme_ipsum() +
  xlab("Item Levels") +
  ylab("Mean Constraint")
dev.off()

## within-group standardization
nt_edgeweight <- nt_edgeweight %>%
  group_by(issues) %>%
  mutate(c_std = scale.items(c))
nt_edgeweight <- nt_edgeweight %>% 
  mutate_at(c("partyinst", "polact"), scale.items)

## fig 6
png("./figures/FIG06.png", 
    w = 10, 
    h = 7.5, 
    units = "in", 
    res = 1000)
nt_edgeweight %>%
  ggplot(aes(partyinst, c_std, color = issues)) +
  geom_smooth(se = T, 
              fill = "gray90", 
              method = "lm", 
              formula = y ~ splines::bs(x, 3)) +
  xlab("Ideological Institutionalization") +
  ylab("Mean Constraint of Within-Standardized Edge Weights") +
  theme_ipsum() +
  theme(legend.position = "bottom") +
  scale_color_brewer(palette = "Dark2") +
  labs(color = "Item Levels") +
  guides(color = guide_legend(nrow = 1, byrow = TRUE))
dev.off()

## a more formal test: multi-level fits
fit.ml4 <- lmer(
  scale.items(c) ~
    (1 + partyinst + polact | pair) +
    partyinst * issues + polact + d_polid + d_mode + d_size + d_lang,
  data = nt_edgeweight,
  control = lmerControl(optimizer = "bobyqa")
)
tab_model(fit.ml4, 
          collapse.se = TRUE, 
          digits = 3, 
          p.style = "stars", 
          show.ci = F)

# --- 06: education

## grouping
df_educ <- read.dta13("./data/WVS_EVS_Joint2017.dta", 
                      convert.factors = FALSE) %>%
  subset(select = c(cntry, X025R, X025A_01)) %>%
  mutate(X025R = ifelse(cntry == 840 & X025A_01 == 3, 1, X025R))
df_educ <- df_educ %>%
  mutate(
    X025R = recode(X025R,
      "-5" = NA_real_, "-2" = NA_real_, "-1" = NA_real_,
      "1" = 1, "2" = 2, "3" = 3
    )
  ) %>%
  subset(select = -c(cntry, X025A_01))
df$educ <- df_educ$X025R
df_H <- df %>% filter(educ == 3) %>% 
  subset(select = -c(educ)) # educational group = high
df_L <- df %>% filter(educ == 1) %>% 
  subset(select = -c(educ)) # educational group = low

## calculate the correlation matrices for each group

### group H
df.mat.H <- list()
loopfr <- 1
for (c in countries) {
  print(c)
  df.cnty <- df_H %>%
    filter(cntry == c) %>%
    subset(select = -c(cntry))
  df.cnty <- df.cnty[, colSums(is.na(df.cnty)) < nrow(df.cnty)]
  adj.mat <- suppressWarnings(cor_auto(df.cnty,
    npn.SKEPTIC = T,
    ordinalLevelMax = 7,
    forcePD = TRUE,
    missing = "pairwise",
    verbose = FALSE
  ))
  df.mat.H[[loopfr]] <- adj.mat^2
  names(df.mat.H)[loopfr] <- c
  rm(df.cnty, adj.mat)
  loopfr <- loopfr + 1
}
rm(c, loopfr) # clean-up

### group L
df.mat.L <- list()
loopfr <- 1
for (c in countries) {
  print(c)
  df.cnty <- df_L %>%
    filter(cntry == c) %>%
    subset(select = -c(cntry))
  df.cnty <- df.cnty[, colSums(is.na(df.cnty)) < nrow(df.cnty)]
  adj.mat <- suppressWarnings(cor_auto(df.cnty,
    npn.SKEPTIC = T,
    ordinalLevelMax = 7,
    forcePD = TRUE,
    missing = "pairwise",
    verbose = FALSE
  ))
  df.mat.L[[loopfr]] <- adj.mat^2
  names(df.mat.L)[loopfr] <- c
  rm(df.cnty, adj.mat)
  loopfr <- loopfr + 1
}
rm(c, loopfr)

## prepare the country-level constraint data frames

### group H
nt_structures.H <-
  as.data.frame(matrix(NA, nrow = length(countries), ncol = 2))
nt_structures.H[, 1] <- countries
for (i in sort(countries)) {
  print(i)
  g_adjmat <- df.mat.H[as.character(i)][[1]]
  g_qgraph <- qgraph(g_adjmat, DoNotPlot = TRUE, diag = FALSE)
  g_igraph <- as.igraph(g_qgraph, attributes = TRUE)
  nt_structures.H[nt_structures.H$V1 == i, 2] <-
    2 * sum((E(g_igraph)$weight)) / ((vcount(g_igraph) * (vcount(g_igraph) - 1)))
}
rm(i, g_adjmat, g_qgraph, g_igraph)

### group L
nt_structures.L <- 
  as.data.frame(matrix(NA, nrow = length(countries), ncol = 2))
nt_structures.L[, 1] <- countries

for (i in sort(countries)) {
  print(i)
  g_adjmat <- df.mat.L[as.character(i)][[1]]
  g_qgraph <- qgraph(g_adjmat, DoNotPlot = TRUE, diag = FALSE)
  g_igraph <- as.igraph(g_qgraph, attributes = TRUE)
  nt_structures.L[nt_structures.L$V1 == i, 2] = 
    2*sum((E(g_igraph)$weight)) / ((vcount(g_igraph)*(vcount(g_igraph)-1)))
}
rm(i, g_adjmat, g_qgraph, g_igraph)

## compare the within-country differences

## t-test of differences
nt_structures_educ <- inner_join(nt_structures.L, 
                                 nt_structures.H, 
                                 by = "V1")
t.test(nt_structures_educ$V2.x, 
       nt_structures_educ$V2.y, 
       paired = T, var.equal = T) # t = -3.72 & p < 0.001

## prepare the main data frame
nt_structures_educ <- nt_structures_educ %>%
  dplyr::rename(
    cnty = V1,
    denL = V2.x,
    denH = V2.y
  ) %>%
  left_join(macro_country, by = "cnty") %>%
  na.omit()
nt_structures_educ$partyinst <-
  rowMeans(nt_structures_educ[, partyinst_var])
nt_structures_educ <- nt_structures_educ %>%
  mutate_at(
    c(
      "partyinst",
      "educ",
      "polact",
      "civic",
      "nparty",
      "parorg",
      "parbra",
      "parlink",
      "parplat",
      "parcoh",
      "polar",
      "media",
      "ethnic",
      "relig"
    ),
    scale.items
  ) %>%
  mutate(d_polid = 1 - d_polid)

## regression analyses

### separate groups
fit.edH <- lm(scale.items(denH) ~ 
                partyinst + polact + d_polid + d_mode + d_size + d_lang + educ,
  data = nt_structures_educ
)
fit.edL <- lm(scale.items(denL) ~ 
                partyinst + polact + d_polid + d_mode + d_size + d_lang + educ,
  data = nt_structures_educ
)
tab_model(fit.edH, fit.edL,
  collapse.se = TRUE, digits = 3, p.style = "stars", show.ci = F
)

### pooled groups
nt_structures_educ_M <- nt_structures_educ %>%
  subset(select = c(denH, denL, cnty)) %>%
  gather(key = "group", value, -cnty) %>%
  mutate(cnty = as.integer(cnty)) %>%
  left_join(nt_structures_educ, by = "cnty")
fit.edT <- lm(
  scale.items(value) ~
    partyinst + polact + d_polid + d_mode + d_size + d_lang + educ +
    factor(group),
  data = nt_structures_educ_M
)
tab_model(fit.edT,
  digits = 3, p.style = "stars", show.ci = F
)

## fini
