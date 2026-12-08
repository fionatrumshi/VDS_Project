#> 4. Training code accessibility and organization: Heatmap showing training code
#> accessibility (Open (non-commercial), Open (restricted use), Open source,
#> Unreleased, Missing) for the 10 organizations that have produced the most
#> AI models, filtered by type of organization (Industry, Academia, Research collective).

# packages
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)

all_models <- read.csv("~/Desktop/Desktop/Master_TU/3. Semester/Visual Data Science/VDS_Project/datasets/all_ai_models.csv", sep = ",")

# for clarity we change column names (same as in the app)
colnames(all_models) <- sub("[.]$", "", colnames(all_models))
colnames(all_models) <- gsub("\\.\\.", "_", colnames(all_models))
colnames(all_models) <- gsub("\\.", "_", colnames(all_models))

# Types of organization to show
selected_types <- c("Industry", "Academia", "Research collective")


# -----------------------------------------------------------------------------
# Data preparation
# -----------------------------------------------------------------------------

# Many models are made by several organizations, e.g. Organization = "Google,Stanford University"
# with Organization_categorization = "Industry,Academia". We give every organization its own row.

# where a model lists as many types as organizations the i-th type belongs to the i-th organization.
org_type_lookup <- all_models %>%
  filter(Organization != "", Organization_categorization != "") %>%
  mutate(org = strsplit(Organization, ","),
         org_type = strsplit(Organization_categorization, ",")) %>%
  filter(lengths(org) == lengths(org_type)) %>%
  select(org, org_type) %>%
  unnest(c(org, org_type)) %>%
  mutate(across(everything(), trimws)) %>%
  count(org, org_type) %>%
  group_by(org) %>%
  slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(Organization = org, org_type)

# one row per model x organization, with that organization's type.
# Missing training code accessibility is shown as its own category.
org_data <- all_models %>%
  filter(!is.na(Organization) & Organization != "") %>%
  mutate(Training_code_accessibility = ifelse(
    is.na(Training_code_accessibility) | trimws(Training_code_accessibility) == "",
    "Missing", Training_code_accessibility)) %>%
  separate_rows(Organization, sep = ",") %>%
  mutate(Organization = trimws(Organization)) %>%
  inner_join(org_type_lookup, by = "Organization") %>%
  distinct(Model, Organization, .keep_all = TRUE)

access_levels <- c("Missing", "Unreleased", "Open (restricted use)",
                   "Open (non-commercial)", "Open source")

# only keep the selected types and the 10 organizations with the most models
selected <- org_data %>%
  filter(org_type %in% selected_types)

top_org <- selected %>%
  group_by(Organization) %>%
  summarise(n_models = n_distinct(Model)) %>%
  arrange(desc(n_models)) %>%
  slice_head(n = 10) %>%
  pull(Organization)

# % accessibility category within each organization
heat_data <- selected %>%
  filter(Organization %in% top_org) %>%
  count(Organization, Training_code_accessibility) %>%
  complete(Organization, Training_code_accessibility = access_levels,
           fill = list(n = 0)) %>%
  group_by(Organization) %>%
  mutate(prop = n / sum(n), N = sum(n)) %>%
  ungroup() %>%
  mutate(Organization = factor(Organization, levels = top_org),
         Training_code_accessibility = factor(Training_code_accessibility,
                                              levels = access_levels))

org_labels <- heat_data %>%
  distinct(Organization, N) %>%
  mutate(label = paste0(Organization, "\n(N=", N, ")"))


# -----------------------------------------------------------------------------
# Plot
# -----------------------------------------------------------------------------

ggplot(heat_data, aes(x = Organization, y = Training_code_accessibility, fill = prop)) +
  geom_tile(color = "white") +
  geom_text(aes(label = percent(prop, accuracy = 1), color = prop > 0.5), size = 3) +
  scale_color_manual(values = c("black", "white"), guide = "none") +
  scale_x_discrete(labels = setNames(org_labels$label, org_labels$Organization)) +
  scale_fill_gradient(low = "gray95", high = "navyblue",
                      labels = percent, limits = c(0, 1)) +
  labs(x = NULL, y = "Training code accessibility", fill = "% of models",
       title = "Training code accessibility by organization type") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid = element_blank())