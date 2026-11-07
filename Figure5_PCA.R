# =====================================================================
# Figure 5: PCA score plots of the metabolomic (A) and lipidomic (B)
# datasets including pooled QC samples.
# Input : PCA score files (pca_score3d JSON) exported from MetaboAnalyst 6.0
# Output: Figure5_PCA.png / .pdf / .tiff
# =====================================================================
for (p in c("jsonlite", "ggplot2", "dplyr", "ggrepel", "patchwork")) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
}
suppressPackageStartupMessages({
  library(jsonlite); library(ggplot2); library(dplyr); library(ggrepel); library(patchwork)
})

# ---- 1) Input / output (relative to the working directory) ----
met_json <- "data/pca_score3d_metabolomics.json"   # Metabolomics PCA (PC1 22.9%)
lip_json <- "data/pca_score3d_lipidomics.json"     # Lipidomics PCA (PC1 29.7%)
out_dir  <- "output"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# ---- 2) Colours ----
PAL <- c(QC = "#FF5555", AF = "#999999", SL = "#009E73", BG = "#CC79A7", SB = "#D55E00",
         SW = "#E69F00", SD = "#0072B2", SK = "#F0E442", SN = "#56B4E9")

# ---- 3) Read PCA scores ----
read_pca <- function(json_path) {
  j   <- fromJSON(json_path)
  xyz <- as.data.frame(j$score$xyz)
  list(df = data.frame(Sample = j$score$name, Group = j$score$facA, x = xyz[[1]], y = xyz[[2]]),
       axis = j$score$axis[1:2])
}

# ---- 4) Plot ----
plot_pca <- function(res) {
  df <- res$df %>%
    mutate(Group = factor(Group, levels = names(PAL))) %>%
    group_by(Group) %>%
    # label only the point closest to each group centroid
    mutate(d = (x - mean(x))^2 + (y - mean(y))^2,
           label = ifelse(d == min(d), as.character(Group), "")) %>%
    ungroup()
  ggplot(df, aes(x, y, fill = Group)) +
    geom_point(shape = 21, size = 5, colour = "black", stroke = 0.8) +
    geom_text_repel(aes(label = label), size = 4, fontface = "bold",
                    point.padding = 0.6, box.padding = 0.6, force = 3,
                    max.overlaps = Inf, min.segment.length = Inf, seed = 1) +
    scale_fill_manual(values = PAL, drop = FALSE) +
    scale_x_continuous(expand = expansion(mult = 0.08)) +
    scale_y_continuous(expand = expansion(mult = 0.08)) +
    labs(x = res$axis[1], y = res$axis[2], fill = NULL) +
    theme_bw() +
    theme(axis.title  = element_text(size = 14, face = "bold"),
          axis.text   = element_text(size = 11),
          legend.text = element_text(size = 12))
}

pA <- plot_pca(read_pca(met_json))
pB <- plot_pca(read_pca(lip_json))

fig5 <- (pA | pB) +
  plot_layout(guides = "collect") +
  plot_annotation(tag_levels = "A") &
  theme(legend.position = "bottom", plot.tag = element_text(size = 20, face = "bold")) &
  guides(fill = guide_legend(nrow = 1))

# ---- 5) Save ----
for (ext in c("png", "pdf", "tiff")) {
  ggsave(file.path(out_dir, paste0("Figure5_PCA.", ext)), fig5,
         width = 14, height = 6.5, dpi = 600, bg = "white")
}
message("Saved to: ", out_dir)
