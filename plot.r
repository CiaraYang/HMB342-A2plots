# setup
library(tidyverse)
library(fmsb)
library(ggplotify)
library(patchwork)
library(scales)

# read csv
df <- read.csv("group_checklist.csv", check.names = FALSE, stringsAsFactors = FALSE) %>%
  select(-matches("^Unnamed"))  # remove empty empty columns
item_levels <- unique(df[[1]])

# helper
map_section <- function(item){
  item <- as.character(item)
  if (item %in% c("1a","1b")) return("Title/Abstract")
  if (item %in% c("2","3"))   return("Introduction")
  if (item %in% c("4","5","6a","6b","7","8","9","10","11",
                  "12a","12b","12c","12d","12e")) return("Methods")
  if (item %in% c("13a","13b","13c","14a","14b","14c","15",
                  "16a","16b","16c","17")) return("Results")
  if (item %in% c("18","19","20","21")) return("Discussion")
  if (item %in% c("22")) return("Other")
  return(NA_character_)
}

long <- df %>%
  rename(Item = 1) %>%
  mutate(Section = vapply(Item, map_section, character(1))) %>%
  pivot_longer(cols = -c(Item, Section),
               names_to = "Member",
               values_to = "ResponseRaw") %>%
  mutate(
    ResponseRaw = str_trim(ResponseRaw),
    Response = case_when(
      ResponseRaw %in% c("Yes","Partial","Somewhat") ~ "Yes",
      TRUE ~ "No"
    ),
    YesFlag = ifelse(Response == "Yes", 1L, 0L)
  )

# rader plot
overall <- long %>%
  filter(!is.na(Section)) %>%
  group_by(Section) %>%
  summarise(YesProp = mean(YesFlag), .groups = "drop") %>%
  mutate(Section = factor(Section, levels = c("Title/Abstract","Introduction","Methods",
                                              "Results","Discussion","Other"))) %>%
  arrange(Section)

radar <- overall %>%
  pivot_wider(names_from = Section, values_from = YesProp)

radar_df <- rbind(
  rep(1, ncol(radar)),           # max
  rep(0, ncol(radar)),           # min
  as.numeric(radar[1, ])         # overall
)
radar_df <- as.data.frame(radar_df)
colnames(radar_df) <- colnames(radar)
rownames(radar_df) <- c("max","min","Overall")

radar_plot_gg <- ggplotify::as.ggplot(function(){
  op <- par(mar = c(1, 1, 2, 1))
  radarchart(
    radar_df,
    axistype = 1,
    pcol = 1,
    pfcol = scales::alpha(1, 0.15),
    plwd = 3,
    cglcol = "grey80",
    cglty = 1,
    axislabcol = "grey40",
    vlcex = 0.9,
    title = "1(b) Overall Compliance by STROBE Section"
  )
  legend("topright", legend = "Overall", col = 1, lwd = 3, bty = "n")
  par(op)
})

# bar plot
counts <- long %>%
  group_by(Item, Response) %>%
  summarise(Count = n(), .groups = "drop") %>%
  mutate(Count = ifelse(Response == "Yes", -Count, Count),
         Item = factor(Item, levels = rev(item_levels)))

p_diverging <- ggplot(counts, aes(x = Count, y = Item, fill = Response)) +
  geom_col(width = 0.55, alpha = 0.9) +
  geom_vline(xintercept = 0, linewidth = 0.6, color = "grey35") +
  scale_fill_manual(values = c("Yes" = "#2C7BB6", "No" = "#D7191C")) +
  scale_x_continuous(breaks = -4:4, labels = abs(-4:4),
                     expand = expansion(mult = c(0.02, 0.02))) +
  labs(x = "Count", y = NULL, title = "1(a) Yes (left) vs No (right) by Checklist Item") +
  theme_classic(base_size = 13) +
  theme(
    legend.position = "top",
    legend.title = element_blank(),
    axis.text.y = element_text(size = 10),
    axis.text.x = element_text(size = 10),
    axis.ticks.y = element_blank(),
    panel.grid.major.x = element_line(color = "grey90"),
    panel.grid.minor = element_blank()
  )

# heatmap
p_heatmap <- long %>%
  mutate(Item = factor(Item, levels = rev(item_levels))) %>%
  ggplot(aes(x = Member, y = Item, fill = Response)) +
  geom_tile(color = "white", linewidth = 0.3) +
  scale_fill_manual(values = c("Yes" = "#2C7BB6", "No" = "#D7191C")) +
  labs(title = "1(a) Member Responses Across Checklist Items", x = NULL, y = "Checklist Item") +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    legend.title = element_blank(),
    panel.grid = element_blank()
  )

# combine
fig_A <- p_diverging + radar_plot_gg + plot_layout(ncol = 2, widths = c(1.35, 1))
fig_B <- p_heatmap   + radar_plot_gg + plot_layout(ncol = 2, widths = c(1.35, 1))

fig_A
fig_B