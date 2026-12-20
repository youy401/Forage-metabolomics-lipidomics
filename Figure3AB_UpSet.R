# =====================================================================
# Figure 3A and 3B: UpSet plots of shared and unique Tier 1 (A) and
# Tier 2 (B) metabolites among the eight forage samples.
# Also exports the species-specific unique metabolites
# (Forage_metabolites_species-specific_Tier1_Tier2.xlsx on figshare).
#
# Input : data/Forage_metabolites_CIL_LC-MS_tiered_annotation.xlsx (figshare),
#         one sheet per forage sample (AF ... SN) and the columns
#         "Identification Level", "NovaMT Library No." and "Compound".
#
# Counting rule: a metabolite is defined by its NovaMT Library No.
# together with its compound name. Compound names are compared without
# regard to letter case or surrounding spaces, so that one library entry
# written with different capitalisation in different sheets is counted
# once. A compound detected in two labeling channels carries two library
# entries and is counted as two metabolites.
# =====================================================================
library(tidyverse)
library(UpSetR)
library(readxl)
library(magick)
library(writexl)

# ---- Input / output ----
file_path <- "data/Forage_metabolites_CIL_LC-MS_tiered_annotation.xlsx"
out_dir   <- "output"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# Sample order: introduced legume (AF), silage (SL), introduced graminoids (BG, SB),
# native graminoids (SW, SD), native shrubs (SK, SN)
sheets <- c("AF", "SL", "BG", "SB", "SW", "SD", "SK", "SN")
cols   <- c("#999999", "#009E73", "#CC79A7", "#D55E00", "#E69F00", "#0072B2", "#F0E442", "#56B4E9")

data_list <- lapply(sheets, function(s) {
  read_excel(file_path, sheet = s) %>%
    mutate(Compound_ID = paste(str_trim(`NovaMT Library No.`),
                               str_to_lower(str_trim(Compound)), sep = "_"))
})
names(data_list) <- sheets

get_ids <- function(df, tier_level) {
  df %>% filter(`Identification Level` == tier_level) %>% pull(Compound_ID) %>% unique()
}

get_unique <- function(tier_list) {
  u <- lapply(names(tier_list), function(name) {
    setdiff(tier_list[[name]], unlist(tier_list[names(tier_list) != name]))
  })
  names(u) <- names(tier_list)
  u
}

# ---- Unique metabolite panel ----
# UpSetR fixes the text size of the set metadata histogram (8.3 and 7),
# and text.scale does not apply to it. The function below replaces
# UpSetR's metadataHist so that the axis title reads "Unique metabolites"
# and its text size can be set.
uniq_title_size <- 16.6   # axis title (same size as the "Counts" title)
uniq_text_size  <- 12.6   # axis numbers

uniq_num_size   <- 9 / 2.845276 * 1.8   # numbers next to the bars (same as the Counts numbers)
uniq_cols       <- rev(cols)             # bar colours in plotting order (same as the Counts bars)

my_metadataHist <- function(metadata, y_data, colors){
  metadata <- metadata[c(1, match(y_data, names(metadata)))]
  names(metadata)[2] <- "n"
  ggplot(data = metadata, aes(x = sets, y = n)) +
    geom_bar(stat = "identity", position = "identity", width = 0.4, fill = uniq_cols) +
    geom_text(aes(label = n), hjust = 1.2, vjust = 0.5, size = uniq_num_size) +
    scale_x_continuous(limits = c(0.5, nrow(metadata) + 0.5), expand = c(0, 0)) +
    theme(panel.background = element_rect("white"),
          plot.margin = unit(c(0, 0, 0, 0), "lines"),
          axis.title.x = element_text(size = uniq_title_size),
          axis.text.x  = element_text(size = uniq_text_size),
          axis.line    = element_line(colour = "gray0"),
          axis.line.y  = element_blank(),
          axis.line.x  = element_line(colour = "gray0", linewidth = 0.3),
          axis.text.y  = element_blank(),
          axis.ticks.y = element_blank(),
          panel.grid.minor = element_blank(),
          panel.grid.major = element_blank()) +
    xlab(NULL) + ylab("Unique metabolites") +
    coord_flip() +
    scale_y_reverse(expand = expansion(mult = c(0.35, 0)))   # room for the numbers and the last axis number
}
assignInNamespace("metadataHist", my_metadataHist, ns = "UpSetR")

# ---- Set size ("Counts") panel ----
# Same as UpSetR's Make_size_plot (linear scale), except that the axis
# breaks can be set, so that larger axis numbers do not overlap.
size_breaks <- waiver()

my_Make_size_plot <- function(Set_size_data, sbar_color, ratios, ylabel, scale_sets, text_scale,
                              set_size_angle, set_size.show, set_size.scale_max,
                              set_size.number_size){
  if (length(text_scale) > 1 && length(text_scale) <= 6) {
    x_axis_title_scale <- text_scale[3]; x_axis_tick_label_scale <- text_scale[4]
  } else {
    x_axis_title_scale <- text_scale;    x_axis_tick_label_scale <- text_scale
  }
  num.size <- (ifelse(is.null(set_size.number_size), 7, set_size.number_size) / 2.845276) *
    x_axis_tick_label_scale
  p <- ggplot(data = Set_size_data, aes(x = x, y = y)) +
    geom_bar(stat = "identity", colour = sbar_color, width = 0.4,
             fill = sbar_color, position = "identity") +
    scale_x_continuous(limits = c(0.5, nrow(Set_size_data) + 0.5),
                       breaks = c(0, max(Set_size_data)), expand = c(0, 0)) +
    theme(panel.background = element_rect(fill = "white"),
          plot.margin = unit(c(-0.11, -1.3, 0.5, 0.5), "lines"),
          axis.title.x = element_text(size = 8.3 * x_axis_title_scale),
          axis.text.x  = element_text(size = 7 * x_axis_tick_label_scale, vjust = 1, hjust = 0.5),
          axis.line    = element_line(colour = "gray0"),
          axis.line.y  = element_blank(),
          axis.line.x  = element_line(colour = "gray0", linewidth = 0.3),
          axis.text.y  = element_blank(),
          axis.ticks.y = element_blank(),
          panel.grid.minor = element_blank(),
          panel.grid.major = element_blank()) +
    xlab(NULL) + ylab(ylabel) + coord_flip()
  if (set_size.show) {
    p <- p + geom_text(aes(label = y, vjust = 0.5, hjust = 1.2, angle = set_size_angle),
                       size = num.size)
  }
  if (!is.null(set_size.scale_max)) {
    p <- p + scale_y_continuous(limits = c(set_size.scale_max, 0), trans = "reverse",
                                breaks = size_breaks)
  } else {
    p <- p + scale_y_continuous(trans = "reverse", breaks = size_breaks)
  }
  ggplot_gtable(ggplot_build(p))
}
assignInNamespace("Make_size_plot", my_Make_size_plot, ns = "UpSetR")

# text_scale : c(intersection title, intersection ticks, set size title,
#                set size ticks, sample names, numbers above bars)
# scale_max  : length of the Counts axis (leave room for the numbers next to the bars)
# breaks     : numbers shown on the Counts axis
# uniq_text  : size of the axis numbers in the unique metabolite panel
draw_upset <- function(tier_list, unique_list, out_file, scale_max, text_scale,
                       breaks = waiver(), uniq_text = 12.6) {
  uniq_text_size <<- uniq_text
  size_breaks    <<- breaks
  unique_df <- data.frame(sets = sheets, uniqueMetabolites = sapply(unique_list, length))
  png(out_file, width = 12, height = 10, units = "in", res = 300, bg = "white")
  print(upset(fromList(tier_list),
              sets = rev(sheets), keep.order = TRUE,
              order.by = "degree", decreasing = TRUE, group.by = "degree",
              main.bar.color = "black", sets.bar.color = rev(cols),
              set_size.scale_max = scale_max, scale.sets = "identity",
              set_size.angles = 0,
              nintersects = 20, text.scale = text_scale, point.size = 3, line.size = 1,
              mainbar.y.label = "Shared metabolites", sets.x.label = "Counts",
              mb.ratio = c(0.6, 0.4), show.numbers = "yes",
              set_size.show = TRUE, set_size.numbers_size = 9,
              set.metadata = list(data = unique_df,
                                  plots = list(list(type = "hist", column = "uniqueMetabolites", assign = 30)))))
  dev.off()
}

# ---- Tier 1 (Figure 3A) ----
tier1_list <- lapply(data_list, get_ids, tier_level = "Tier 1")
unique_t1  <- get_unique(tier1_list)
draw_upset(tier1_list, unique_t1, file.path(out_dir, "Figure3A_UpSet_Tier1.png"),
           800,  c(2, 1.8, 2, 1.8, 2, 2.2), breaks = c(0, 200, 400, 600))

# ---- Tier 2 (Figure 3B) ----
tier2_list <- lapply(data_list, get_ids, tier_level = "Tier 2")
unique_t2  <- get_unique(tier2_list)
draw_upset(tier2_list, unique_t2, file.path(out_dir, "Figure3B_UpSet_Tier2.png"),
           2700, c(2, 1.8, 2, 1.8, 2, 2.2), breaks = c(0, 1000, 2000))

# ---- Check: numbers reported in the text, Figure 3A/3B and the shared metabolite file ----
cat("Tier 1 shared by all eight samples:", length(Reduce(intersect, tier1_list)), "\n")
cat("Tier 2 shared by all eight samples:", length(Reduce(intersect, tier2_list)), "\n")
print(data.frame(sample   = sheets,
                 tier1_n  = sapply(tier1_list, length), tier1_unique = sapply(unique_t1, length),
                 tier2_n  = sapply(tier2_list, length), tier2_unique = sapply(unique_t2, length)))

# ---- Shared Tier 1 and Tier 2 list (for checking against Forage_metabolites_shared_Tier1_Tier2_KEGG.xlsx) ----
shared_rows <- bind_rows(
  data_list[["AF"]] %>% filter(`Identification Level` == "Tier 1",
                               Compound_ID %in% Reduce(intersect, tier1_list)),
  data_list[["AF"]] %>% filter(`Identification Level` == "Tier 2",
                               Compound_ID %in% Reduce(intersect, tier2_list))) %>%
  distinct(`Identification Level`, Compound_ID, .keep_all = TRUE) %>%
  select(`Identification Level`, `NovaMT Library No.`, `External Identifier`, Compound)
write_xlsx(shared_rows, file.path(out_dir, "Shared_metabolites_Tier1_Tier2.xlsx"))

# ---- Combine Tier 1 and Tier 2 side by side ----
img1 <- image_read(file.path(out_dir, "Figure3A_UpSet_Tier1.png"))
img2 <- image_read(file.path(out_dir, "Figure3B_UpSet_Tier2.png"))
h    <- max(image_info(img1)$height, image_info(img2)$height)
gap  <- image_blank(width = 150, height = h, color = "white")
image_write(image_append(c(image_resize(img1, paste0("x", h)), gap, image_resize(img2, paste0("x", h)))),
            file.path(out_dir, "Figure3AB_UpSet_combined.png"))

# ---- Export species-specific unique metabolites ----
get_unique_rows <- function(unique_list, tier_label) {
  lapply(setNames(sheets, sheets), function(s) {
    data_list[[s]] %>%
      filter(`Identification Level` == tier_label, Compound_ID %in% unique_list[[s]]) %>%
      select(-Compound_ID)
  })
}
u1 <- get_unique_rows(unique_t1, "Tier 1")
u2 <- get_unique_rows(unique_t2, "Tier 2")
write_xlsx(lapply(setNames(sheets, sheets), function(s) bind_rows(u1[[s]], u2[[s]])),
           file.path(out_dir, "Unique_metabolites_Tier1_Tier2.xlsx"))
message("Saved to: ", out_dir)