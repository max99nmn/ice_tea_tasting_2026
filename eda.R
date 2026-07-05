library(tidyverse)
library(RColorBrewer)
library(corrr)
library(ggcorrplot)

#read all data
brand <- read_csv("00_data/brand.csv")
evaluation <- read_csv("00_data/evaluation.csv")
ice_tea <- read_csv("00_data/ice_tea.csv")
participant <- read_csv("00_data/participant.csv")


# Erste Plots zur Datenlage -----------------------------------------------
#wie viele ice teas sind zero
ice_tea |> 
  summarise(
    zero = sum(zero) / n(),
    rest = 1 - zero
  ) |> 
  pivot_longer(1:2, names_to = "attribute", values_to = "relative_amount") |> 
  ggplot(aes(x = "", y = relative_amount, fill = attribute)) + 
  geom_bar(stat = "identity", width = 1, color = "white") +
  coord_polar("y", start = 0) +
  scale_fill_brewer(palette = "YlOrBr") +
  theme_void() + # Entfernt Achsen und grauen Hintergrund
  labs(title = "Zero vs. Rest")

#wie viele sind eigenmarken und von welchen läden
YlOrBr_10 <- colorRampPalette(brewer.pal(9, "YlOrBr"))(10)

ice_tea |> 
  left_join(brand) |> 
  group_by(store) |> 
  summarise(
    amt = n()
  ) |> 
  mutate(store = ifelse(is.na(store), "Unique Brand", store)) |> 
  ggplot(aes(x = "", y = amt, fill = store)) + 
  geom_bar(stat = "identity", width = 1, color = "white") +
  coord_polar("y", start = 0) +
  scale_fill_manual(values = YlOrBr_10) +
  theme_void()

ice_tea |> 
  left_join(brand) |> 
  group_by(store) |> 
  summarise(
    .groups = "drop",
    amt = n()
  ) |> 
  drop_na() |> 
  arrange(desc(amt)) |> 
  mutate(store = fct_inorder(factor(store, levels = store))) |> 
  ggplot(aes(x = store, y = amt, fill = store)) + 
  geom_col() +
  scale_fill_manual(values = YlOrBr_10)


# Spannendere Plots -------------------------------------------------------
#wie korrelieren die teilnehmer?
eval_wide <- evaluation |> 
  pivot_wider(names_from = name, values_from = score) |> 
  select(-icetea_id)

cor_matrix <- cor(eval_wide, use = "pairwise.complete.obs", method = "pearson")

eval_correlation_plot <- ggcorrplot(cor_matrix, 
           hc.order = TRUE, 
           type = "lower",  
           lab = TRUE,    
           colors = c(YlOrBr_10[10], "white", "#6D9EC1"),
           title = "Pairwise Evaluation Correlation between Participants")

ggsave("01_exploratory_analysis/figures/eval_correlation_plot.jpg", plot = eval_correlation_plot, width = 7, height = 5, dpi = 300)
