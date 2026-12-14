library(tidyverse)
library(plotly)
library(htmlwidgets)
library(cluster)
library(sandwich)


analysis_data <- read_csv("analysis_data.csv")

# label variables
analysis_data <- analysis_data |>
  mutate(
    party_label = factor(party, levels = c("D", "R"),
                         labels = c("Democrat", "Republican")),
    hasc_label = factor(hasc, levels = c(0, 1),
                        labels = c("Nonmember", "HASC Member")))
    
# colors for parties
party_colors <- c(
  "Democrat" = "navy",
  "Republican" = "darkred"
)

# colors for committee membership
hasc_colors <- c(
  "HASC Member" = "steelblue",
  "Nonmember" = "lightgray"
)

# theme for all visuals
plot_theme <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 15),
    plot.subtitle = element_text(
      size = 11,
      color = "azure4"),
    axis.title = element_text(
      face = "bold"),
    strip.text = element_text(
      face = "bold",
      size = 11),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    plot.caption = element_text(
      color = "azure4",
      size = 9,
      hjust = 0)
  )



#Visual 1: funding share and legislative support -----------
set.seed(1234)
visual1 <- ggplot(analysis_data, aes(
    x = defense_share,
    y = pct_yes,
    color = party_label)) +
  
  # member-Congress observations
  geom_jitter(width = 0,height = 0.8,
              alpha = 0.35, size = 1.8) +
  
  # regression line
  geom_smooth(method = "lm", formula = y ~ x,
              se = FALSE, linewidth = 1.2) +
  facet_wrap(~ party_label) +
  
  # party colors
  scale_color_manual(values = party_colors) +
  
  # format axes as percentages
  scale_x_continuous(labels = scales::label_percent(scale = 1)) +
  
  scale_y_continuous(
    breaks = seq(0, 100, 25),
    labels = scales::label_percent(scale = 1)) +
  
  # range of the voting percents
  coord_cartesian(ylim = c(-2, 102)) +
  
  labs(
    title = "Defense PAC Funding and Legislative Support",
    subtitle = "117th and 118th Congresses, by political party",
    x = "Defense PAC share of total campaign receipts",
    y = "Percentage of selected votes cast Yes",
    caption = paste0(
      "Each point represents one member-Congress observation.")
  ) +
  plot_theme +
  theme(
    plot.margin = margin(t = 15, r = 20, b = 15, l = 15, unit = "pt")
  ) +
  theme(legend.position = "none")

visual1



# visual 1 interactive ----------
interactive_data <- analysis_data |>
  mutate(
    hover_info = paste0(
      "Representative: ", name,
      "<br>State: ", state,
      "<br>Congress: ", congress,
      "<br>Party: ", party_label,
      "<br>Committee: ", hasc_label,
      "<br>Defense PAC contributions: ",
      scales::dollar(defense_dollars),
      "<br>Total campaign receipts: ",
      scales::dollar(total_receipts),
      "<br>Defense PAC share: ",
      round(defense_share, 2), "%",
      "<br>Yes vote rate: ",
      round(pct_yes, 1), "%",
      "<br>Votes cast: ", votes_cast))

visual2_interactive_base <- ggplot(
  interactive_data,
  aes(
    x = defense_share,
    y = pct_yes,
    color = party_label)) +
  geom_point(
    aes(text = hover_info),
    alpha = 0.45,
    size = 2) +
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = FALSE) +
  facet_wrap(~ party_label) +
  scale_color_manual(values = party_colors) +
  scale_x_continuous(
    labels = scales::label_percent(scale = 1)) +
  scale_y_continuous(
    labels = scales::label_percent(scale = 1)) +
  labs(
    title = "Defense PAC Funding and Legislative Support",
    x = "Defense PAC share of campaign receipts",
    y = "Percentage of selected votes cast Yes") +
  plot_theme +
  theme(legend.position = "none")

visual2_interactive <- ggplotly(
  visual2_interactive_base,
  tooltip = "text")
visual2_interactive

saveWidget(
  visual2_interactive,
  file = "visual2_interactive.html",
  selfcontained = TRUE)





#Visual 2: voting by legislation category --------------
legislation_data <- analysis_data |>
  select(bioguide_id, name, congress, party_label,
         hasc_label, defense_share, pct_yes_ndaa, pct_yes_aid) |>
  pivot_longer(
    cols = c(pct_yes_ndaa, pct_yes_aid),
    names_to = "legislation_type",
    values_to = "yes_rate") |>
  mutate(
    legislation_type = factor(
      legislation_type,
      levels = c("pct_yes_ndaa", "pct_yes_aid"),
      labels = c("Defense Authorization (NDAA)",
                 "Foreign Military Aid"))
  ) |>
  filter(!is.na(yes_rate),
         !is.na(defense_share),
         !is.na(party_label))

head(legislation_data)

legislation_data |>
  count(legislation_type, party_label)

#plot
visual2 <- ggplot(legislation_data, aes(
    x = defense_share,
    y = yes_rate,
    color = party_label)) +

  geom_jitter(
    width = 0,
    height = 0.8,
    alpha = 0.30,
    size = 1.5) +
  
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    se = FALSE,
    linewidth = 1.1) +
  
  facet_grid(
    legislation_type ~ party_label) +
  
  scale_color_manual(values = party_colors) +
  
  scale_x_continuous(
    labels = scales::label_percent(scale = 1)) +
  
  scale_y_continuous(
    breaks = seq(0, 100, 25),
    labels = scales::label_percent(scale = 1)) +
  
  coord_cartesian(ylim = c(-2, 102)) +
  
  labs(
    title = "Defense PAC Funding and Support by Legislative Category",
    subtitle = "Comparing defense authorization and foreign military aid votes",
    x = "Defense PAC share of total campaign receipts",
    y = "Percentage of selected votes cast Yes") +
  
  plot_theme +
  theme(legend.position = "none")

visual2


# correlations for party and legislation type
legislation_correlations <- legislation_data |>
  group_by(party_label, legislation_type) |>
  summarise(
    n = n(),
    mean_funding_share = mean(defense_share),
    mean_yes_rate = mean(yes_rate),
    correlation = cor(defense_share, yes_rate),
    .groups = "drop")

legislation_correlations


#Visual 3 v2: representatives by committee membership -------
hasc_summary <- analysis_data |>
  filter(!is.na(hasc_label)) |>
  group_by(hasc_label) |>
  summarise(
    n_observations = n(),
    n_members = n_distinct(bioguide_id, na.rm = TRUE),
    mean_defense_share = mean(defense_share, na.rm = TRUE),
    median_defense_share = median(defense_share, na.rm = TRUE),
    mean_yes_rate = mean(pct_yes, na.rm = TRUE),
    mean_defense_dollars = mean(defense_dollars, na.rm = TRUE),
    .groups = "drop")

hasc_summary

supporting_data <- hasc_summary |>
  select(hasc_label, mean_defense_share, mean_yes_rate) |>
  pivot_longer(
    cols = c(mean_defense_share, mean_yes_rate),
    names_to = "measure",
    values_to = "value") |>
  mutate(measure = factor(measure,
      levels = c("mean_defense_share", "mean_yes_rate"),
      labels = c("Defense PAC Funding Share",
                 "Legislative Support")),
    value_label = case_when(
      measure == "Defense PAC Funding Share" ~
        sprintf("%.2f%%", value),
      measure == "Legislative Support" ~
        sprintf("%.1f%%", value)))
supporting_data

visual3 <- ggplot(supporting_data,
                  aes(x = hasc_label, y = value, fill = hasc_label)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = value_label), vjust = -0.5) +
  facet_wrap(~ measure, scales = "free_y") +
  scale_fill_manual(values = hasc_colors) +
  scale_y_continuous(labels = scales::label_percent(scale = 1),
                     expand = expansion(mult = c(0, 0.20))) +
  labs(title = "Funding and Voting by Committee Membership",
       subtitle = "Average values, 117th and 118th Congresses",
       x = NULL, y = "Average (%)") +
  plot_theme + theme(legend.position = "none")
visual3


# diff between committee members and nonmembers
committee_comparison <- hasc_summary |>
  summarise(
    funding_ratio = mean_defense_share[hasc_label == "HASC Member"] /
      mean_defense_share[hasc_label == "Nonmember"],
    funding_difference = mean_defense_share[hasc_label == "HASC Member"] -
      mean_defense_share[hasc_label == "Nonmember"],
    voting_difference = mean_yes_rate[hasc_label == "HASC Member"] -
      mean_yes_rate[hasc_label == "Nonmember"]
  )
committee_comparison


# visual 4 k-means clustering ------------
cluster_data <- analysis_data |>
  filter(
    !is.na(defense_share),
    !is.na(n_defense_pacs),
    !is.na(pct_yes_ndaa),
    !is.na(pct_yes_aid))

cluster_variables <- cluster_data |>
  select(
    defense_share,
    n_defense_pacs,
    pct_yes_ndaa,
    pct_yes_aid)

# standardize variables (mean = 0, SD = 1)
cluster_scaled <- scale(cluster_variables)
head(cluster_scaled)

set.seed(1234)

cluster_models <- lapply(1:10, function(k) {
  kmeans(cluster_scaled, centers = k, nstart = 25)
})

elbow_data <- tibble(
  k = 1:10,
  wss = sapply(cluster_models, function(model) {
    model$tot.withinss
  })
)

elbow_plot <- ggplot(elbow_data, aes(k, wss)) +
  geom_line() + geom_point() +
  scale_x_continuous(breaks = 1:10) +
  labs(title = "Elbow Method for K-means",
       x = "Number of clusters (K)", y = "Within-cluster sum of squares") +
  plot_theme
elbow_plot


# silhouette data for different cluster counts
cluster_distances <- dist(cluster_scaled, method = "euclidean")

silhouette_data <- tibble(
  k = 2:10,
  score = sapply(cluster_models[2:10], function(model) {
    mean(silhouette(model$cluster, cluster_distances)[, 3])
  }))

silhouette_plot <- ggplot(silhouette_data, aes(k, score)) +
  geom_line() + geom_point() +
  scale_x_continuous(breaks = 2:10) +
  labs(title = "Silhouette Evaluation of K-means",
       x = "Number of clusters (K)", y = "Average silhouette width") +
  plot_theme
silhouette_plot

#---
selected_k <- 4

kmeans_model <- cluster_models[[selected_k]]

cluster_data <- cluster_data |>
  mutate(cluster = factor(kmeans_model$cluster))

# financial and legislative characteristics
cluster_summary <- cluster_data |>
  group_by(cluster) |>
  summarise(n = n(),
            mean_defense_share = mean(defense_share),
            mean_defense_dollars = mean(defense_dollars, na.rm = TRUE),
            mean_number_pacs = mean(n_defense_pacs),
            mean_ndaa_support = mean(pct_yes_ndaa),
            mean_aid_support = mean(pct_yes_aid),
            mean_overall_support = mean(pct_yes, na.rm = TRUE),
            pct_republican = mean(party == "R", na.rm = TRUE) * 100,
            pct_hasc = mean(hasc == 1, na.rm = TRUE) * 100,
            .groups = "drop")
print(cluster_summary, width = Inf)
kmeans_model$centers


heatmap_data <- as_tibble(kmeans_model$centers, rownames = "cluster") |>
  pivot_longer(cols = -cluster, names_to = "variable",
               values_to = "standardized_mean") |>
  mutate(variable = recode(variable,
                           defense_share = "Defense PAC funding share",
                           n_defense_pacs = "Number of defense PACs",
                           pct_yes_ndaa = "NDAA support",
                           pct_yes_aid = "Foreign military aid support"
  ))
heatmap_data



# plot
visual4 <- ggplot(heatmap_data,
                  aes(x = paste("Cluster", cluster), y = variable,
                      fill = standardized_mean)) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(aes(label = round(standardized_mean, 2)), 
            size = 4.5,
            fontface = "bold") +
  scale_fill_gradient2(low = "#B85C38", mid = "white", high = "#28689C",
                       midpoint = 0, name = "Standardized mean") +
  scale_y_discrete(
    labels = c(
      "Defense PAC funding share" = "Defense PAC\nfunding share",
      "Number of defense PACs" = "Defense PAC\ncount",
      "NDAA support" = "NDAA vote\nsupport",
      "Foreign military aid support" = "Foreign military\naid support"
    )) +
  scale_x_discrete(
    labels = c(
      "Cluster 1" = "Higher-funded\nbroad supporters",
      "Cluster 2" = "Lower-funded\nbroad supporters",
      "Cluster 3" = "Lower-funded\nmilitary aid opponents",
      "Cluster 4" = "Lower-funded\nNDAA opponents"
    )) +
  labs(title = "Defense Funding and Voting Profiles",
       subtitle = "K-means clusters of member-Congress observations",
       x = NULL, y = NULL,
       caption = paste0(
         "Standardized cluster means | 837 member-Congress observations")) +
  plot_theme + 
  theme(panel.grid = element_blank())
visual4


#visual 4: clustering | version 2 side by side ---------------
# standardized cluster means
cluster_standardized <- as_tibble(
  kmeans_model$centers,
  rownames = "cluster"
) |>
  pivot_longer(
    cols = -cluster,
    names_to = "variable",
    values_to = "standardized_mean"
  )


# original cluster means
cluster_original <- cluster_summary |>
  mutate(cluster = as.character(cluster)) |>
  select(
    cluster,
    defense_share = mean_defense_share,
    n_defense_pacs = mean_number_pacs,
    pct_yes_ndaa = mean_ndaa_support,
    pct_yes_aid = mean_aid_support
  ) |>
  pivot_longer(
    cols = -cluster,
    names_to = "variable",
    values_to = "original_mean"
  )


# combine standardized and original cluster means
cluster_heatmap_data <- cluster_standardized |>
  left_join(
    cluster_original,
    by = c("cluster", "variable")
  ) |>
  mutate(
    cluster = factor(
      cluster,
      levels = c("1", "2", "3", "4")
    ),
    variable = factor(
      variable,
      levels = c(
        "pct_yes_aid",
        "pct_yes_ndaa",
        "n_defense_pacs",
        "defense_share"
      )
    ),
    standardized_label = sprintf(
      "%.2f", standardized_mean
    ),
    original_label = case_when(
      variable == "defense_share" ~
        sprintf("%.2f%%", original_mean),
      variable == "n_defense_pacs" ~
        sprintf("%.2f", original_mean),
      variable %in% c("pct_yes_ndaa", "pct_yes_aid") ~
        sprintf("%.1f%%", original_mean)
    )
  )

print(cluster_heatmap_data, n = Inf)



# panel A:
cluster_panel_a <- cluster_heatmap_data |>
  mutate(
    panel = "Panel A. Standardized cluster means",
    label = standardized_label
  )


#panel b:
cluster_panel_b <- cluster_heatmap_data |>
  mutate(
    panel = "Panel B. Original cluster means",
    label = original_label
  )


# combine heatmaps
cluster_plot_data <- bind_rows(
  cluster_panel_a,
  cluster_panel_b
) |>
  mutate(
    panel = factor(
      panel,
      levels = c(
        "Panel A. Standardized cluster means",
        "Panel B. Original cluster means"
      )))
print(cluster_plot_data, n = Inf)
    

visual4_combined <- ggplot(
  cluster_plot_data,
  aes(
    x = cluster,
    y = variable,
    fill = standardized_mean
  )) +
  geom_tile(
    color = "white",
    linewidth = 1
  ) + 
  geom_text(
    aes(label = label),
    size = 4.5,
    fontface = "bold"
  ) +
  scale_fill_gradient2(
    low = "#B85C38",
    mid = "white",
    high = "#28689C",
    midpoint = 0,
    name = "Standardized mean"
  ) +
  scale_y_discrete(
    labels = c(
      defense_share = "Defense PAC\nfunding share",
      n_defense_pacs = "Defense PAC\ncount",
      pct_yes_ndaa = "NDAA vote\nsupport",
      pct_yes_aid = "Foreign military\naid support"
    )
  ) +
  scale_x_discrete(
    labels = c(
      "1" = "Higher-funded\nbroad supporters",
      "2" = "Lower-funded\nbroad supporters",
      "3" = "Lower-funded\nmilitary aid\nopponents",
      "4" = "Lower-funded\nNDAA opponents"
    )
  ) +
  facet_wrap(
    ~ panel,
    nrow = 1
  ) +
  labs(
    x = NULL,
    y = NULL
  ) +
  plot_theme +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(
      size = 9
    ),
    axis.text.y = element_text(
      size = 10
    ),
    strip.text = element_text(
      size = 12,
      face = "bold"
    ),
    strip.background = element_blank(),
    legend.position = "bottom"
  )
visual4_combined


# Visual 5: regression ------
regression_data <- analysis_data |>
  filter(
    !is.na(defense_share),
    !is.na(pct_yes),
    !is.na(party),
    !is.na(hasc),
    !is.na(congress),
    !is.na(bioguide_id)) |>
  mutate(
    party = factor(party),
    hasc = factor(hasc),
    congress = factor(congress))

nrow(regression_data)

model1 <- lm(pct_yes ~ defense_share, data = regression_data)
model2 <- lm(pct_yes ~ defense_share + party, data = regression_data)
model3 <- lm(pct_yes ~ defense_share + party + hasc, data = regression_data)
model4 <- lm(pct_yes ~ defense_share + party + hasc + congress,
             data = regression_data)

#account for repeated observations from representatives
get_defense_coefficient <- function(model, model_name) {
  clustered_se <- sqrt(diag(vcovCL(model, cluster = regression_data$bioguide_id,
                                   type = "HC1"
                                   )))["defense_share"]
  estimate <- coef(model)["defense_share"]
  df <- n_distinct(regression_data$bioguide_id) - 1
  critical <- qt(0.975, df = df)
  tibble(
    model = model_name,
    estimate = as.numeric(estimate),
    std_error = as.numeric(clustered_se),
    p_value = as.numeric(2 * pt(-abs(estimate / clustered_se), df = df)),
    lower = as.numeric(estimate - critical * clustered_se),
    upper = as.numeric(estimate + critical * clustered_se)
  )}

coefficient_data <- bind_rows(
    get_defense_coefficient(model1, "M1: Unadjusted"),
    get_defense_coefficient(model2, "M2: + Party"),
    get_defense_coefficient(model3, "M3: + Committee"),
    get_defense_coefficient(model4, "M4: + Congress")) |>
  mutate(model = factor(model, levels = rev(unique(model))))

coefficient_data


# plot
visual5 <- ggplot(coefficient_data, aes(x = model, y = estimate)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(
    aes(ymin = lower, ymax = upper), width = 0.15, linewidth = 0.9,
    color = "steelblue") +
  geom_point(
    size = 3.5,
    color = "steelblue") +
  geom_text(
    aes(label = sprintf("%.2f", estimate)),
    vjust = -1.1,
    size = 3.8,
    fontface = "bold",
    color = "gray20"
  ) +
  coord_flip() +
  scale_x_discrete(labels = ~ stringr::str_wrap(.x, width = 22)) +
  labs(
    title = "Association Between Defense PAC Funding & Legislative Support",
    x = NULL,
    y = paste0(
      "Estimated percentage-point difference in Yes vote rate",
      "\nper one-percentage-point increase in defense PAC funding share"),
    caption = paste0(
      "95% member-clustered confidence intervals | N = 858")) +
  plot_theme

visual5
