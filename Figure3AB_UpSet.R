# =====================================================================
# Figure 3A and 3B: UpSet plots of shared and unique Tier 1 (A) and
# Tier 2 (B) metabolites among the eight forage samples.
# Also exports the species-specific unique metabolites (Table S4).
# Input : metabolite table with one sheet per forage sample (AF ... SN)
#         containing the columns "Tier", "NovaMT Library No.", and "Compound"
# Output: UpSet plots (output/) and unique metabolite table (output/)
# =====================================================================
library(tidyverse)
library(UpSetR)
library(readxl)
library(magick)
library(writexl)

# ---- Input / output (relative to the working directory) ----
file_path <- "data/metabolites_by_sample.xlsx"
out_dir   <- "output"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# Sample order: introduced legume (AF), silage (SL), introduced graminoids (BG, SB),
# native graminoids (SW, SD), native shrubs (SK, SN)
sheets <- c("AF", "SL", "BG", "SB", "SW", "SD", "SK", "SN")
cols   <- c("#999999", "#009E73", "#CC79A7", "#D55E00", "#E69F00", "#0072B2", "#F0E442", "#56B4E9")

data_list <- lapply(sheets, function(sheet) read_excel(file_path, sheet = sheet))
names(data_list) <- sheets

# Unique metabolite ID = NovaMT Library No. + compound name
create_compound_id <- function(df, tier_level) {
  df %>%
    filter(Tier == tier_level) %>%
    mutate(Compound_ID = paste(`NovaMT Library No.`, Compound, sep = "_")) %>%
    pull(Compound_ID) %>%
    unique()
}

get_unique <- function(tier_list) {
  u <- lapply(names(tier_list), function(name) {
    setdiff(tier_list[[name]], unlist(tier_list[names(tier_list) != name]))
  })
  names(u) <- names(tier_list)
  u
}

draw_upset <- function(tier_list, unique_list, out_file, scale_max, text_scale) {
  unique_df <- data.frame(sets = sheets, uniqueMetabolites = sapply(unique_list, length))
  png(out_file, width = 12, height = 10, units = "in", res = 600, bg = "transparent")
  print(upset(fromList(tier_list),
              sets = rev(sheets), keep.order = TRUE,
              order.by = "degree", decreasing = TRUE, group.by = "degree",
              main.bar.color = "black", sets.bar.color = rev(cols),
              set_size.scale_max = scale_max, scale.sets = "identity",
              nintersects = 20, text.scale = text_scale, point.size = 3, line.size = 1,
              mainbar.y.label = "Shared metabolites", sets.x.label = "Counts",
              mb.ratio = c(0.65, 0.35), show.numbers = "yes",
              set_size.show = TRUE, set_size.numbers_size = 8,
              set.metadata = list(data = unique_df,
                                  plots = list(list(type = "hist", column = "uniqueMetabolites", assign = 30)))))
  dev.off()
}

# ---- Tier 1 (Figure 3A) ----
tier1_list <- lapply(data_list, create_compound_id, tier_level = "Tier1")
unique_t1  <- get_unique(tier1_list)
draw_upset(tier1_list, unique_t1, file.path(out_dir, "Figure3A_UpSet_Tier1.jpg"), 800, 2.3)

# ---- Tier 2 (Figure 3B) ----
tier2_list <- lapply(data_list, create_compound_id, tier_level = "Tier2")
unique_t2  <- get_unique(tier2_list)
draw_upset(tier2_list, unique_t2, file.path(out_dir, "Figure3B_UpSet_Tier2.jpg"), 2300, 2.12)

# ---- Combine Tier 1 and Tier 2 side by side ----
img1 <- image_read(file.path(out_dir, "Figure3A_UpSet_Tier1.jpg"))
img2 <- image_read(file.path(out_dir, "Figure3B_UpSet_Tier2.jpg"))
h    <- max(image_info(img1)$height, image_info(img2)$height)
gap  <- image_blank(width = 150, height = h, color = "white")
image_write(image_append(c(image_resize(img1, paste0("x", h)), gap, image_resize(img2, paste0("x", h)))),
            file.path(out_dir, "Figure3AB_UpSet_combined.jpg"))

# ---- Export species-specific unique metabolites (Table S4) ----
get_unique_rows <- function(unique_list, tier_label) {
  lapply(setNames(sheets, sheets), function(s) {
    data_list[[s]] %>%
      filter(Tier == tier_label) %>%
      mutate(Compound_ID = paste(`NovaMT Library No.`, Compound, sep = "_")) %>%
      filter(Compound_ID %in% unique_list[[s]]) %>%
      select(-Compound_ID)
  })
}
u1 <- get_unique_rows(unique_t1, "Tier1")
u2 <- get_unique_rows(unique_t2, "Tier2")
write_xlsx(lapply(setNames(sheets, sheets), function(s) bind_rows(u1[[s]], u2[[s]])),
           file.path(out_dir, "Unique_metabolites_Tier1_Tier2.xlsx"))
message("Saved to: ", out_dir)
