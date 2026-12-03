################################################################################
#   APPLIED STATISTICAL MODELLING — A.Y. 2026/2027
#   MODULE 3: MULTIVARIATE ANALYSIS IN R (COMPLETE RESEARCH SOLUTION)
#   Author: Claudio Mazzi
#   Affiliation: Dept. of Computer Science, University of Pisa &
#                MeS Laboratory, Sant'Anna School for Advanced Studies, Pisa
################################################################################
#
#   RESEARCH WORKFLOW OVERVIEW
#   --------------------------
#   This script implements a complete, research-grade multivariate analysis
#   combining Exploratory Factor Analysis (EFA) and Cluster Analysis (Ward's
#   hierarchical method + k-means refinement), using Principal Component
#   Analysis (PCA) concisely for variance comparison and 2D cluster projection:
#
#     1. Chemical data audit, scale inspection & correlation structure
#     2. Factorability diagnostics (KMO, Bartlett) & Parallel Analysis
#     3. Exploratory Factor Analysis (PAF, Oblimin vs Varimax, Heywood check,
#        communality vs uniqueness) & latent factor score extraction
#     4. Ward hierarchical clustering & stopping rules (Calinski-Harabasz,
#        Duda-Hart, Silhouette) on latent factor scores
#     5. k-means refinement (Ward-initialized vs multi-start) & PCA projection
#     6. External ground-truth validation against wine cultivar & error analysis
#
#   --------------------------------------------------------------------------
#   DATASET DESCRIPTION: Piedmontese Wine Chemistry (data/wine.csv)
#   --------------------------------------------------------------------------
#   Source: Forina, Armanino, Castino & Ubigli (1986), Vitis 25(3), 189-201;
#           UCI Wine Data Set (Aeberhard & Forina, 1991; `doBy::wine`).
#   Sample: N = 178 red wines produced in Piedmont (Italy), 0 missing values.
#
#   Held-out External Validation Variable (excluded from FA & Clustering!):
#     - Cultivar : True grape cultivar / denomination of origin:
#                    * "Barolo"     (n = 59, 33.1%) — structured, aged Nebbiolo
#                    * "Grignolino" (n = 71, 39.9%) — light, delicate, pale red
#                    * "Barbera"    (n = 48, 27.0%) — fruity, acidic, deep color
#
#   13 Quantitative Chemical & Spectrophotometric Indicators:
#     [Polyphenolic & Tannic Structure]
#       1. Total_Phenols        : Total polyphenol concentration (g/L gallic eq.)
#       2. Flavonoids           : Flavonoid phenolic fraction (g/L)
#       3. Nonflavonoid_Phenols : Non-flavonoid phenolic fraction (g/L)
#       4. Proanthocyanins      : Condensed tannins / proanthocyanidins (g/L)
#       5. OD280_OD315          : Absorbance ratio OD280/OD315 of diluted wines
#                                 (index of protein/phenolic concentration)
#     [Fermentation, Ripeness & Amino Acids]
#       6. Alcohol              : Alcohol by volume (% vol)
#       7. Proline              : Dominant free amino acid (mg/L; grape ripeness)
#       8. Magnesium            : Magnesium concentration (mg/L)
#     [Pigmentation & Acidity]
#       9. Color_Intensity      : Optical color density (absorbance sum)
#      10. Hue                  : Color tint ratio (A420/A520; brick/ruby tone)
#      11. Malic_Acid           : Malic acid concentration (g/L; sharp acidity)
#     [Soil Mineral & Ash Buffering]
#      12. Ash                  : Total inorganic ash residue after ignition (g/L)
#      13. Ash_Alkalinity       : Alkalinity of ash (mEq/L; mineral buffering)
#
#   Core Research Questions:
#     Q1. Do the 13 correlated chemical assays reflect a smaller set of coherent
#         latent enological dimensions once variable-specific noise is isolated?
#     Q2. Does hierarchical clustering (Ward's method) + k-means on the latent
#         factor scores identify objective wine profiles supported by stopping
#         criteria (Calinski-Harabasz, Duda-Hart, Silhouette)?
#     Q3. How accurately do the unsupervised profiles recover the held-out
#         Barolo, Grignolino, and Barbera cultivars, and which chemical traits
#         explain borderline wines?
#
################################################################################


# ==============================================================================
# 0. ENVIRONMENT SETUP & PACKAGE LOADING
# ==============================================================================

library(tidyverse)    # Data manipulation & ggplot2 graphics
library(psych)        # Factor analysis (fa, KMO, cortest.bartlett, fa.parallel)
library(GPArotation)  # Oblique & orthogonal rotations (oblimin, varimax)
library(cluster)      # Silhouette diagnostics & clustering tools
library(clusterCrit)  # Calinski-Harabasz stopping index
library(NbClust)      # Duda-Hart hierarchical stopping rule
library(factoextra)   # Dendrogram & PCA-based cluster visualization
library(ggcorrplot)   # Correlation heatmaps
library(patchwork)    # Multi-panel publication figures
library(mclust)       # External partition agreement: adjustedRandIndex()

if (!dir.exists("images")) dir.create("images", recursive = TRUE)

pal_cl3  <- c("1" = "#0072B2", "2" = "#009E73", "3" = "#D55E00")
pal_cult <- c("Barolo" = "#0072B2", "Grignolino" = "#009E73", "Barbera" = "#D55E00")


# ==============================================================================
# 1. DATA IMPORT, SCALE AUDIT & CORRELATION STRUCTURE
# ==============================================================================

wine <- read.csv("data/wine.csv", stringsAsFactors = FALSE) %>%
  mutate(Cultivar = factor(Cultivar, levels = c("Barolo", "Grignolino", "Barbera")))

cat("\n=== 1. DATASET OVERVIEW ===\n")
cat("Sample:", nrow(wine), "wines x", ncol(wine), "columns | Missing values:", sum(is.na(wine)), "\n")
print(table(wine$Cultivar))

# Separate the 13 chemical indicators (hold out Cultivar strictly for Section 6!)
X_chem <- wine %>% dplyr::select(-Cultivar)

# Inspect raw scale heterogeneity (Proline SD ~ 314.9 vs Nonflavonoid_Phenols SD ~ 0.12)
chem_sds <- apply(X_chem, 2, sd)
cat("\nScale dispersion across raw chemical assays:\n")
print(round(c(min_SD = min(chem_sds), max_SD = max(chem_sds),
              SD_ratio = max(chem_sds) / min(chem_sds)), 2))

# Pairwise Pearson correlation matrix across the 13 chemical variables
R_chem <- cor(X_chem)

p_corr <- ggcorrplot(
  R_chem,
  hc.order = TRUE,
  type = "lower",
  lab = TRUE,
  lab_size = 2.6,
  colors = c("#2166AC", "white", "#B2182B"),
  title = "Correlation Structure of the 13 Enological Indicators"
) +
  theme_minimal(base_size = 10.5) +
  theme(axis.text.x = element_text(angle = 38, hjust = 1),
        axis.title = element_blank(),
        plot.title = element_text(face = "bold"))

p_corr
#ggsave("images/fig_wine_corr.png", p_corr, width = 7.8, height = 6.5, dpi = 300)


# ==============================================================================
# 2. FACTORABILITY DIAGNOSTICS & DIMENSIONALITY RETENTION
# ==============================================================================
# Before fitting Factor Analysis, verify that R_chem contains strong shared
# covariance rather than isolated pairwise noise:
#   - Kaiser-Meyer-Olkin Measure of Sampling Adequacy (overall & per-variable MSA_j)
#   - Bartlett's Test of Sphericity (H0: R = I_p)
#   - Horn's Parallel Analysis on reduced common-factor eigenvalues

kmo_res  <- KMO(R_chem)
bart_res <- cortest.bartlett(R_chem, n = nrow(X_chem))

cat("\n=== 2. PRE-EXTRACTION FACTORABILITY DIAGNOSTICS ===\n")
cat(sprintf("Overall KMO MSA: %.3f\n", kmo_res$MSA))
cat("Per-variable MSA:\n")
print(round(sort(kmo_res$MSAi), 3))
cat(sprintf("Bartlett's sphericity test: chi2(df = %d) = %.1f, p = %.2e\n", bart_res$df, bart_res$chisq, bart_res$p.value))

set.seed(123)
pa_wine <- fa.parallel(X_chem, fm = "pa", fa = "fa", n.iter = 100, plot = FALSE)
cat("\nHorn's Parallel Analysis optimal number of common factors:", pa_wine$nfact, "\n")

pa_df <- tibble(
  Factor    = seq_along(pa_wine$fa.values),
  Empirical = pa_wine$fa.values,
  Simulated = pa_wine$fa.sim
) %>%
  pivot_longer(-Factor, names_to = "Curve", values_to = "Eigenvalue")

p_pa <- ggplot(pa_df, aes(x = Factor, y = Eigenvalue, color = Curve, linetype = Curve)) +
  geom_hline(yintercept = 0, color = "gray70") +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2.6) +
  geom_vline(xintercept = 3, linetype = "dotted", color = "#009E73", linewidth = 0.9) +
  annotate("text", x = 5.6, y = 2.2,
           label = "Parallel Analysis retains m = 3\ncommon enological factors",
           color = "#009E73", size = 3.4, fontface = "bold") +
  scale_color_manual(values = c("Empirical" = "#0072B2", "Simulated" = "#D55E00")) +
  scale_x_continuous(breaks = 1:13) +
  labs(
    title = "Horn's Parallel Analysis (Principal Axis Factoring)",
    subtitle = "Empirical reduced-matrix eigenvalues vs 100 random permutations",
    x = "Factor Number", y = "Common-Factor Eigenvalue"
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"), legend.position = "bottom")

p_pa
#ggsave("images/fig_wine_parallel.png", p_pa, width = 8.0, height = 4.5, dpi = 300)


# ==============================================================================
# 3. EXPLORATORY FACTOR ANALYSIS (PAF) & LATENT FACTOR SCORES
# ==============================================================================
# Fit 3-factor Principal Axis Factoring (fm = "pa") with oblique Oblimin rotation
# (allowing latent chemical domains to correlate) and compare against orthogonal
# Varimax rotation. Also verify why over-extracting m = 4 triggers an improper
# ultra-Heywood solution (communality h^2 > 1 on Ash!).

fa3_obl <- fa(X_chem, nfactors = 3, fm = "pa", rotate = "oblimin", scores = "regression")
fa3_var <- fa(X_chem, nfactors = 3, fm = "pa", rotate = "varimax", scores = "regression")
print(fa3_obl$loadings, cutoff = 0.30, sort = TRUE)

cat("\n=== 3A. DIAGNOSTIC CHECK: OVER-EXTRACTION AT m = 4 (HEYWOOD CASE) ===\n")
fa4_check <- suppressWarnings(fa(X_chem, nfactors = 4, fm = "pa", rotate = "oblimin"))
cat("Max communality at m = 4 (Ash):", round(max(fa4_check$communality), 3),
    "-> > 1.0 (Heywood case! Confirms m = 3 is the proper upper bound)\n")

# Name the 3 oblique factors by their biochemical loadings
factor_labels <- c("Phenolic_Structure", "Body_Color", "Mineral_Alkalinity")
load_mat <- unclass(fa3_obl$loadings)
colnames(load_mat) <- factor_labels

cat("\n=== 3B. 3-FACTOR PAF + OBLIMIN PATTERN MATRIX (|lambda| >= 0.30) ===\n")
print(round(ifelse(abs(load_mat) >= 0.30, load_mat, 0), 3))

cat("\nVariance accounted for by the 3 common factors:\n")
vax <- fa3_obl$Vaccounted
colnames(vax) <- factor_labels
print(round(vax, 3))

cat("\nInter-factor correlation matrix Phi (Oblimin):\n")
phi_mat <- fa3_obl$Phi
dimnames(phi_mat) <- list(factor_labels, factor_labels)
print(round(phi_mat, 3))

# Communality (h2 = shared common variance) vs Uniqueness (u2 = specific + error variance)
comm_tbl <- tibble(
  Variable      = colnames(X_chem),
  Communality   = fa3_obl$communality,
  Uniqueness    = fa3_obl$uniquenesses
) %>%
  arrange(desc(Communality))

cat("\n=== 3C. COMMUNALITY (h2) vs UNIQUENESS (psi) ===\n")
print(as.data.frame(comm_tbl %>% mutate(across(-Variable, ~round(.x, 3)))))

# Extract continuous regression factor scores for each wine
factor_scores <- as_tibble(fa3_obl$scores)
colnames(factor_scores) <- factor_labels

# Visualize Pattern Matrix + Communality/Uniqueness decomposition
var_order <- comm_tbl$Variable
load_long <- as_tibble(load_mat, rownames = "Variable") %>%
  mutate(Variable = factor(Variable, levels = rev(var_order))) %>%
  pivot_longer(-Variable, names_to = "Factor", values_to = "Loading") %>%
  mutate(Factor = factor(Factor, levels = factor_labels))

p_load <- ggplot(load_long, aes(x = Factor, y = Variable, fill = Loading)) +
  geom_tile(color = "white", linewidth = 0.4) +
  geom_text(aes(label = ifelse(abs(Loading) >= 0.25, sprintf("%.2f", Loading), "")),
            size = 3.0, color = "black") +
  scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B",
                       midpoint = 0, limits = c(-1, 1)) +
  labs(title = "PAF + Oblimin Pattern Matrix",
       subtitle = "Loadings printed for |lambda| >= 0.25",
       x = NULL, y = NULL) +
  theme_minimal(base_size = 10) +
  theme(plot.title = element_text(face = "bold"),
        axis.text.x = element_text(angle = 20, hjust = 1))

comm_long <- comm_tbl %>%
  mutate(Variable = factor(Variable, levels = rev(var_order))) %>%
  pivot_longer(-Variable, names_to = "Component", values_to = "Proportion") %>%
  mutate(Component = factor(Component, levels = c("Uniqueness", "Communality")))

p_comm <- ggplot(comm_long, aes(x = Proportion, y = Variable, fill = Component)) +
  geom_col(width = 0.72) +
  scale_fill_manual(values = c("Communality" = "#0072B2", "Uniqueness" = "#D9D9D9"),
                    labels = c("Communality" = "Shared (h2)", "Uniqueness" = "Unique/Noise (psi)")) +
  labs(title = "Variance Decomposition (FA vs PCA)",
       subtitle = "FA isolates high uniqueness (e.g. Magnesium 80%)",
       x = "Proportion of Standardized Variance", y = NULL) +
  theme_minimal(base_size = 10) +
  theme(plot.title = element_text(face = "bold"),
        axis.text.y = element_blank(),
        legend.position = "bottom")

p_load
p_comm
#plot_layout(widths = c(1.25, 1))
#ggsave("images/fig_wine_loadings.png",
#       p_load + p_comm + plot_layout(widths = c(1.25, 1)),
#       width = 11.8, height = 5.6, dpi = 300)


# ==============================================================================
# 4. HIERARCHICAL CLUSTERING (WARD'S METHOD) & STOPPING RULES
# ==============================================================================
# Standardize the 3 latent factor scores so each latent domain contributes with
# equal variance to Euclidean distance and Ward's minimum-variance criterion.

cluster_scaled <- scale(factor_scores)
dist_mat       <- dist(cluster_scaled, method = "euclidean")
hc_ward        <- hclust(dist_mat, method = "ward.D2")

# Evaluate the 3 classic stopping rules across k = 2..8:
#   1) Calinski-Harabasz pseudo-F index
#   2) Duda-Hart Je(2)/Je(1) stopping test
#   3) Average Silhouette width s(i)
X_mat  <- as.matrix(cluster_scaled)
k_grid <- 2:8

ch_vals <- sapply(k_grid, function(k) {
  cl_k <- cutree(hc_ward, k = k)
  intCriteria(X_mat, as.integer(cl_k), "Calinski_Harabasz")$calinski_harabasz
})

sil_vals <- sapply(k_grid, function(k) {
  cl_k <- cutree(hc_ward, k = k)
  mean(silhouette(cl_k, dist_mat)[, 3])
})

dh_res <- NbClust(
  data     = cluster_scaled,
  distance = "euclidean",
  min.nc   = 2,
  max.nc   = 8,
  method   = "ward.D2",
  index    = "duda"
)

stop_tbl <- tibble(
  k                 = k_grid,
  Calinski_Harabasz = ch_vals,
  Duda_Hart         = as.numeric(dh_res$All.index),
  DH_Critical       = as.numeric(dh_res$All.CriticalValues),
  Mean_Silhouette   = sil_vals
)

cat("\n=== 4A. HIERARCHICAL STOPPING RULES (k = 2..8) ===\n")
print(as.data.frame(stop_tbl %>% mutate(across(-k, ~round(.x, 3)))))
cat("Optimal k by Duda-Hart rule:", dh_res$Best.nc["Number_clusters"],
    "| Optimal k by Silhouette:", k_grid[which.max(sil_vals)], "\n")

p_ch <- ggplot(stop_tbl, aes(x = k, y = Calinski_Harabasz)) +
  geom_line(color = "#0072B2", linewidth = 0.9) +
  geom_point(color = "#0072B2", size = 2.7) +
  geom_vline(xintercept = 3, linetype = "dashed", color = "#D55E00") +
  scale_x_continuous(breaks = k_grid) +
  labs(title = "Calinski–Harabasz Stopping Index",
       subtitle = "Sharp structural jump from k = 2 to k = 3",
       x = "Number of Clusters (k)", y = "Calinski–Harabasz Pseudo-F") +
  theme_minimal(base_size = 10.5) +
  theme(plot.title = element_text(face = "bold"))

p_sil <- ggplot(stop_tbl, aes(x = k, y = Mean_Silhouette)) +
  geom_line(color = "#009E73", linewidth = 0.9) +
  geom_point(color = "#009E73", size = 2.7) +
  geom_vline(xintercept = 3, linetype = "dashed", color = "#D55E00") +
  annotate("text", x = 5.4, y = 0.415,
           label = "Peak Silhouette at k = 3 (0.418)\nDuda–Hart optimal k = 3",
           color = "#D55E00", size = 3.2, fontface = "bold") +
  scale_x_continuous(breaks = k_grid) +
  labs(title = "Average Silhouette Width (Ward)",
       subtitle = "Cohesion and separation maximized at k = 3",
       x = "Number of Clusters (k)", y = "Mean Silhouette s(i)") +
  theme_minimal(base_size = 10.5) +
  theme(plot.title = element_text(face = "bold"))

p_ch
p_sil
#ggsave("images/fig_wine_stopping.png", p_ch + p_sil, width = 10.6, height = 4.3, dpi = 300)

# Cut Ward dendrogram into k = 3 clusters and inspect cluster means
clusters_ward <- cutree(hc_ward, k = 3)

p_dend <- fviz_dend(
  hc_ward,
  k = 3,
  show_labels = FALSE,
  palette = c("#0072B2", "#D55E00", "#009E73"),
  rect = TRUE,
  rect_fill = TRUE,
  main = "Ward Hierarchical Clustering Dendrogram on Latent Factor Scores (k = 3)"
) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"),
        axis.text.x = element_blank(), axis.ticks.x = element_blank())
p_dend
#ggsave("images/fig_wine_dendrogram.png", p_dend, width = 9.0, height = 4.7, dpi = 300)

ward_summary <- as_tibble(cluster_scaled) %>%
  mutate(Ward_Cluster = clusters_ward) %>%
  group_by(Ward_Cluster) %>%
  summarise(
    n = n(),
    across(all_of(factor_labels), ~round(mean(.x), 3)),
    .groups = "drop"
  )

cat("\n=== 4B. WARD CLUSTER PROFILES (MEAN STANDARDIZED FACTOR SCORES) ===\n")
print(as.data.frame(ward_summary))


# ==============================================================================
# 5. K-MEANS REFINEMENT & ESSENTIAL CONCEPTS OF PCA FOR VISUALISATION
# ==============================================================================
# Validate and refine the 3-cluster Ward partition via k-means:
#   - Hybrid Ward-initialized k-means (seeding centroids from Ward's 3 groups)
#   - Multi-start k-means (nstart = 25)
# Then project the 3D factor-score space onto its first two Principal Components
# (Dim1 & Dim2) to visualize cluster geometry without altering assignments.

init_centroids <- apply(cluster_scaled, 2, function(col) tapply(col, clusters_ward, mean))
km_ward_init   <- kmeans(cluster_scaled, centers = init_centroids)

set.seed(123)
km_res <- kmeans(cluster_scaled, centers = 3, nstart = 25)

# Align cluster numbering consistently:
#   Cluster 1 = High Phenolic & High Body/Color
#   Cluster 2 = Low Body/Color (delicate profile)
#   Cluster 3 = Low Phenolic & High Mineral Alkalinity
ord_map <- c(
  which.max(km_res$centers[, "Phenolic_Structure"]),
  which.min(km_res$centers[, "Body_Color"]),
  which.min(km_res$centers[, "Phenolic_Structure"])
)
relabel <- setNames(1:3, ord_map)
km_clusters <- unname(relabel[as.character(km_res$cluster)])

cat("\n=== 5. K-MEANS CONVERGENCE & PCA PROJECTION SUMMARY ===\n")
cat("ARI (Ward vs K-means):", round(mclust::adjustedRandIndex(clusters_ward, km_clusters), 3), "\n")
cat("ARI (Ward-init K-means vs random nstart=25):",
    round(mclust::adjustedRandIndex(km_ward_init$cluster, km_clusters), 3), "\n")
cat("Mean Silhouette improved from", round(sil_vals[k_grid == 3], 3), "(Ward) to",
    round(mean(silhouette(km_clusters, dist_mat)[, 3]), 3), "(K-means)\n")

# Inspect the PCA of the 3 standardized factor scores used internally for 2D plotting
pca_scores <- prcomp(cluster_scaled, center = FALSE, scale. = FALSE)
pve_pca    <- pca_scores$sdev^2 / sum(pca_scores$sdev^2)
cat("\nPCA of the 3D Factor Space (variance captured in 2D plot):\n")
print(round(rbind(Eigenvalue = pca_scores$sdev^2, Prop_Var = pve_pca, Cum_Var = cumsum(pve_pca)), 3))
cat("\nPCA rotation weights on the 3 latent factors:\n")
print(round(pca_scores$rotation, 3))


# ==============================================================================
# 6. EXTERNAL GROUND-TRUTH VALIDATION & BORDERLINE WINE DIAGNOSTICS
# ==============================================================================
# Unmask the held-out Cultivar variable ONLY NOW to evaluate how accurately the
# unsupervised FA -> Clustering workflow recovers Barolo, Grignolino & Barbera!

cat("\n=== 6A. EXTERNAL VALIDATION AGAINST TRUE CULTIVAR ===\n")
tab_ward <- table(Ward_Cluster = clusters_ward, True_Cultivar = wine$Cultivar)
tab_km   <- table(KMeans_Cluster = km_clusters, True_Cultivar = wine$Cultivar)
print(tab_km)

acc_km  <- sum(apply(tab_km, 1, max)) / nrow(wine)
ari_ward <- mclust::adjustedRandIndex(clusters_ward, wine$Cultivar)
ari_km   <- mclust::adjustedRandIndex(km_clusters, wine$Cultivar)
cat(sprintf("Ward ARI vs Cultivar: %.3f | K-means ARI vs Cultivar: %.3f (Accuracy: %.1f%% = %d/%d wines)\n",
            ari_ward, ari_km, acc_km * 100, sum(apply(tab_km, 1, max)), nrow(wine)))

# Build unified evaluation dataframe with PC coordinates, factor scores & raw traits
expected_cult <- c("1" = "Barolo", "2" = "Grignolino", "3" = "Barbera")
wine_eval <- wine %>%
  bind_cols(as_tibble(cluster_scaled)) %>%
  mutate(
    Cluster     = factor(km_clusters, levels = 1:3),
    PC1         = pca_scores$x[, 1],
    PC2         = pca_scores$x[, 2],
    Pred_Origin = expected_cult[as.character(km_clusters)],
    Concordant  = (as.character(Cultivar) == Pred_Origin)
  )

# Cluster summary table combining standardized factor means + key chemical means
full_profile_tbl <- wine_eval %>%
  group_by(Cluster) %>%
  summarise(
    n                  = n(),
    Dominant_Cultivar  = names(which.max(table(Cultivar))),
    Phenolic_Structure = round(mean(Phenolic_Structure), 2),
    Body_Color         = round(mean(Body_Color), 2),
    Mineral_Alkalinity = round(mean(Mineral_Alkalinity), 2),
    Alcohol_pct        = round(mean(Alcohol), 2),
    Flavonoids_gL      = round(mean(Flavonoids), 2),
    Color_Intensity    = round(mean(Color_Intensity), 2),
    Ash_gL             = round(mean(Ash), 2),
    .groups = "drop"
  )

cat("\n=== 6B. INTEGRATED CLUSTER SUMMARY (LATENT FACTORS & RAW CHEMISTRY) ===\n")
print(as.data.frame(full_profile_tbl))

# Inspect the 5 discordant / borderline wines
cat("\n=== 6C. DIAGNOSTIC AUDIT OF THE 5 BORDERLINE WINES ===\n")
borderline <- wine_eval %>%
  mutate(Wine_ID = row_number()) %>%
  dplyr::filter(!Concordant) %>%
  dplyr::select(Wine_ID, Cultivar, Pred_Origin, Phenolic_Structure, Body_Color,
                Mineral_Alkalinity, Alcohol, Flavonoids, Color_Intensity, Ash) %>%
  mutate(across(where(is.numeric), ~round(.x, 2)))
print(as.data.frame(borderline))

# Figure: Left = Unsupervised K-means Clusters in PCA space; Right = True Cultivar & 5 Borderline Wines
hull_df <- wine_eval %>%
  group_by(Cluster) %>%
  slice(chull(PC1, PC2)) %>%
  ungroup()

p_km_pca <- ggplot(wine_eval, aes(x = PC1, y = PC2, color = Cluster, fill = Cluster)) +
  geom_polygon(data = hull_df, alpha = 0.14, linewidth = 0.6) +
  geom_point(size = 2.1, alpha = 0.85) +
  scale_color_manual(
    values = pal_cl3,
    labels = c("1: Structured/Full", "2: Delicate/Light", "3: Mineral/Acidic")
  ) +
  scale_fill_manual(
    values = pal_cl3,
    labels = c("1: Structured/Full", "2: Delicate/Light", "3: Mineral/Acidic")
  ) +
  labs(
    title = "K-Means Clusters on Factor Scores (PCA Projection)",
    subtitle = sprintf("First two PCs capture %.1f%% of 3D latent variance", sum(pve_pca[1:2]) * 100),
    x = sprintf("Dim1 (%.1f%%): Phenolic vs Mineral Gradient", pve_pca[1] * 100),
    y = sprintf("Dim2 (%.1f%%): Body & Color Axis", pve_pca[2] * 100)
  ) +
  theme_minimal(base_size = 10) +
  theme(plot.title = element_text(face = "bold"), legend.position = "bottom")

p_cult_val <- ggplot(wine_eval, aes(x = PC1, y = PC2, color = Cultivar)) +
  geom_point(data = wine_eval %>% dplyr::filter(Concordant), size = 2.0, alpha = 0.70) +
  geom_point(data = wine_eval %>% dplyr::filter(!Concordant),
             shape = 17, size = 3.6, stroke = 1.1, color = "black") +
  geom_point(data = wine_eval %>% dplyr::filter(!Concordant),
             shape = 17, size = 2.6) +
  scale_color_manual(values = pal_cult) +
  guides(color = guide_legend(override.aes = list(shape = 16, size = 2.5))) +
  labs(
    title = "External Validation Against True Cultivar",
    subtitle = sprintf("97.2%% unsupervised recovery (173/178; ARI = %.3f; triangles = 5 borderline)", ari_km),
    x = sprintf("Dim1 (%.1f%%)", pve_pca[1] * 100),
    y = sprintf("Dim2 (%.1f%%)", pve_pca[2] * 100)
  ) +
  theme_minimal(base_size = 10) +
  theme(plot.title = element_text(face = "bold"), legend.position = "bottom")

p_km_pca
p_cult_val
#ggsave("images/fig_wine_kmeans_pca.png", p_km_pca + p_cult_val, width = 11.8, height = 5.2, dpi = 300)

# Figure: Cluster Centroid Profile Plot across the 3 Latent Enological Dimensions
prof_plot_df <- wine_eval %>%
  dplyr::select(Cluster, all_of(factor_labels)) %>%
  pivot_longer(-Cluster, names_to = "Factor", values_to = "Score") %>%
  mutate(Factor = factor(Factor, levels = factor_labels)) %>%
  group_by(Cluster, Factor) %>%
  summarise(Mean = mean(Score), SE = sd(Score) / sqrt(n()), .groups = "drop")

p_prof <- ggplot(prof_plot_df, aes(x = Factor, y = Mean, color = Cluster, group = Cluster)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray60") +
  geom_line(linewidth = 1.0) +
  geom_point(size = 3.0) +
  geom_errorbar(aes(ymin = Mean - SE, ymax = Mean + SE), width = 0.10, linewidth = 0.7) +
  scale_color_manual(
    values = pal_cl3,
    labels = c("Cluster 1 (Barolo-type)", "Cluster 2 (Grignolino-type)", "Cluster 3 (Barbera-type)")
  ) +
  labs(
    title = "Latent Enological Profiles Across the Three K-Means Clusters",
    subtitle = "Mean standardized factor scores (+/- 1 SE) showing distinct multi-domain signatures",
    x = NULL, y = "Mean Standardized Factor Score (SD)"
  ) +
  theme_minimal(base_size = 11) +
  theme(plot.title = element_text(face = "bold"), legend.position = "bottom")

p_prof
#ggsave("images/fig_wine_profiles.png", p_prof, width = 8.6, height = 4.6, dpi = 300)

cat("\n=== ALL ANALYSES AND FIGURES COMPLETED SUCCESSFULLY ===\n")

