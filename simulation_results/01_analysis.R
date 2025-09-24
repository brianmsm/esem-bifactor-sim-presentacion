library(tidyverse)
library(SimDesign)

load("simulation_results/xtarget_esem_sim_joined.RData")

# 1) Seleccionamos y pivotamos incluyendo _scaled opcional
ajuste <- xtarget_esem_sim_joined_results %>%
  select(starts_with("CFA_"), starts_with("ESEM_"),
         corr_FG, corr_FE, crossload_mag, crossload_perc, sample_size) %>%
  pivot_longer(
    cols = matches("\\.(CFI(_scaled)?|TLI(_scaled)?|RMSEA(_scaled)?)$"),
    names_to  = c("model", "metric"),
    names_sep = "\\.",
    values_to = "value"
  ) %>%
  # 2) separa “CFI_scaled” en metric="CFI" + estimator="scaled"
  separate(
    metric,
    into = c("stat", "estimator"),
    sep  = "_",
    fill = "right",
    extra = "merge"
  ) %>%
  mutate(
    estimator = ifelse(is.na(estimator), "ML", "MLR")
  )

# 3) Resumir media y SE por combinación
ajuste_sum <- ajuste %>%
  group_by(model, stat, estimator, corr_FE, crossload_mag, crossload_perc, sample_size) %>%
  summarise(
    mean = mean(value),
    se   = sd(value) / sqrt(n()),
    .groups = "drop"
  ) |> 
  mutate(
    crossload = case_when(
      !crossload_mag %in% c("none", "phantom") ~ paste0(crossload_mag, "\n(", as.numeric(crossload_perc)*100, "% ítems)"),
      .default = crossload_mag
    ),
    crossload = fct_relevel(
      crossload,
      "none", "phantom"
    )
  )

# 4) Gráfico de ejemplo: CFI (ambos estimadores) facetado por corr_FE × sample_size
cfi_plot <- ajuste_sum %>% 
  filter(stat == "CFI") |> 
  mutate(model = fct_reorder(model, mean,
                             .desc = TRUE)) |> 
  rename("n" = sample_size,
         "Corr FE" = corr_FE) |> 
  ggplot(
    aes(x = crossload, y = mean,
        color     = model,
        shape     = estimator,
        group     = interaction(model, estimator))
  ) +
  geom_line(linetype = "dotted") +
  geom_point(position = position_dodge(width = .5),
             size = 3) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se),
                position = position_dodge(width = .5), width = 1) +
  scale_color_brewer(palette = "Dark2") + 
  facet_grid(
    n ~  `Corr FE`, 
    labeller = label_both
  ) +
  labs(
    title = "CFI (±1 SE) (ML vs MLR) por modelo y condición",
    x     = "Magnitud de crossload",
    y     = NULL,
    color = NULL,
    shape = NULL
  ) +
  theme_bw(base_size = 12)

cfi_plot

tli_plot <- ajuste_sum %>% 
  filter(stat == "TLI") |> 
  mutate(model = fct_reorder(model, mean,
                             .desc = TRUE)) |> 
  rename("n" = sample_size,
         "Corr FE" = corr_FE) |> 
  ggplot(
    aes(x = crossload, y = mean,
        color     = model,
        shape     = estimator,
        group     = interaction(model, estimator))
  ) +
  geom_line(linetype = "dotted") +
  geom_point(position = position_dodge(width = .5),
             size = 3) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se),
                position = position_dodge(width = .5), width = 1) +
  scale_color_brewer(palette = "Dark2") + 
  facet_grid(
    n ~  `Corr FE`, 
    labeller = label_both
  ) +
  labs(
    title = "TLI (±1 SE) (ML vs MLR) por modelo y condición",
    x     = "Magnitud de crossload",
    y     = NULL,
    color = NULL,
    shape = NULL
  ) +
  theme_bw(base_size = 12)

tli_plot

rmsea_plot <- ajuste_sum %>% 
  filter(stat == "RMSEA") |> 
  mutate(model = fct_reorder(model, mean,
                             .desc = TRUE)) |> 
  rename("n" = sample_size,
         "Corr FE" = corr_FE) |> 
  ggplot(
    aes(x = crossload, y = mean,
        color     = model,
        shape     = estimator,
        group     = interaction(model, estimator))
  ) +
  geom_line(linetype = "dotted") +
  geom_point(position = position_dodge(width = .5),
             size = 3) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se),
                position = position_dodge(width = .5), width = 1) +
  scale_color_brewer(palette = "Dark2") + 
  facet_grid(
    n ~  `Corr FE`, 
    labeller = label_both
  ) +
  labs(
    title = "RMSEA (±1 SE) (ML vs MLR) por modelo y condición",
    x     = "Magnitud de crossload",
    y     = NULL,
    color = NULL,
    shape = NULL
  ) +
  theme_bw(base_size = 12)

rmsea_plot



# 1) Pivotamos bias y RMSE de lambda
sesgo_rmse <- xtarget_esem_sim_joined %>% 
  select(starts_with("CFA_"), starts_with("ESEM_"),
         corr_FE, crossload_mag, crossload_perc, sample_size) %>%
  pivot_longer(
    cols = matches("\\.(bias_lambda|RMSE_lambda)$"),
    names_to  = c("model", "metric"),
    names_sep = "\\.",
    values_to = "value"
  ) %>%
  mutate(
    metric = recode(metric,
                    bias_lambda = "Bias",
                    RMSE_lambda = "RMSE")
  )

# 2) Agrupamos para media y SE
sesgo_rmse_sum <- sesgo_rmse %>%
  group_by(model, metric, corr_FE, crossload_mag, crossload_perc, sample_size) %>%
  summarise(
    mean = mean(value),
    se   = sd(value) / sqrt(n()),
    .groups = "drop"
  ) %>%
  # 3) Etiqueta amigable de crossload
  mutate(
    crossload = case_when(
      crossload_mag %in% c("none", "phantom") ~ crossload_mag,
      TRUE ~ paste0(crossload_mag, "\n(", as.numeric(crossload_perc)*100, "% ítems)")
    ),
    crossload = fct_relevel(crossload, "none", "phantom")
  )

# 4) Plot: sesgo de lambda
bias_plot <- sesgo_rmse_sum %>% 
  filter(metric == "Bias") %>% 
  mutate(model = fct_reorder(model, mean, .desc = TRUE)) %>% 
  rename(
    n       = sample_size,
    `Corr FE` = corr_FE
  ) %>% 
  ggplot(aes(
    x     = crossload, 
    y     = mean,
    color = model,
    group = model
  )) +
  geom_line(linetype = "dotted") +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se),
                width = 0.3) +
  scale_color_brewer(palette = "Dark2") +
  facet_grid(n ~ `Corr FE`, labeller = label_both) +
  labs(
    title = "Sesgo de las cargas (Bias λ ±1 SE)",
    x     = "Magnitud de cross-load",
    y     = NULL,
    color = NULL
  ) +
  theme_bw(base_size = 12)

# 5) Plot: RMSE de lambda
rmse_plot <- sesgo_rmse_sum %>% 
  filter(metric == "RMSE") %>% 
  mutate(model = fct_reorder(model, mean, .desc = TRUE)) %>% 
  rename(
    n       = sample_size,
    `Corr FE` = corr_FE
  ) %>% 
  ggplot(aes(
    x     = crossload, 
    y     = mean,
    color = model,
    group = model
  )) +
  geom_line(linetype = "dotted") +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se),
                width = 0.3) +
  scale_color_brewer(palette = "Dark2") +
  facet_grid(n ~ `Corr FE`, labeller = label_both) +
  labs(
    title = "RMSE de las cargas (RMSE λ ±1 SE)",
    x     = "Magnitud de cros-‑load",
    y     = NULL,
    color = NULL
  ) +
  theme_bw(base_size = 12)



# 1) Pivotar bias_phi y RMSE_phi
phi_metrics <- xtarget_esem_sim_joined %>% 
  select(starts_with("CFA_"), starts_with("ESEM_"),
         corr_FE, crossload_mag, crossload_perc, sample_size) %>%
  pivot_longer(
    cols = matches("\\.(bias_phi|RMSE_phi)$"),
    names_to  = c("model", "metric"),
    names_sep = "\\.",
    values_to = "value"
  ) %>%
  mutate(
    metric = recode(metric,
                    bias_phi = "Bias",
                    RMSE_phi = "RMSE")
  )

# 2) Calcular media y SE
phi_summary <- phi_metrics %>%
  group_by(model, metric, corr_FE, crossload_mag, crossload_perc, sample_size) %>%
  summarise(
    mean = mean(value, na.rm = TRUE),
    se   = sd(value, na.rm = TRUE) / sqrt(n()),
    .groups = "drop"
  ) %>%
  # 3) Etiquetar crossload
  mutate(
    crossload = case_when(
      crossload_mag %in% c("none", "phantom") ~ crossload_mag,
      TRUE ~ paste0(crossload_mag, "\n(", as.numeric(crossload_perc)*100, "% ítems)")
    ),
    crossload = fct_relevel(crossload, "none", "phantom")
  )

# 4) Gráfico de Bias ϕ
bias_phi_plot <- phi_summary %>% 
  filter(metric == "Bias") %>% 
  mutate(model = fct_reorder(model, mean, .desc = TRUE)) %>% 
  rename(
    n       = sample_size,
    `Corr FE` = corr_FE
  ) %>% 
  ggplot(aes(
    x     = crossload, 
    y     = mean,
    color = model,
    group = model
  )) +
  geom_line(linetype = "dotted") +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se),
                width = 0.3) +
  scale_color_brewer(palette = "Dark2") +
  facet_grid(n ~ `Corr FE`, labeller = label_both) +
  labs(
    title = "Bias de correlaciones interfactoriales (Bias ϕ ±1 SE)",
    x     = "Magnitud de cross-load",
    y     = NULL,
    color = NULL
  ) +
  theme_bw(base_size = 12)

# 5) Gráfico de RMSE ϕ
rmse_phi_plot <- phi_summary %>% 
  filter(metric == "RMSE") %>% 
  mutate(model = fct_reorder(model, mean, .desc = TRUE)) %>% 
  rename(
    n       = sample_size,
    `Corr FE` = corr_FE
  ) %>% 
  ggplot(aes(
    x     = crossload, 
    y     = mean,
    color = model,
    group = model
  )) +
  geom_line(linetype = "dotted") +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = mean - se, ymax = mean + se),
                width = 0.3) +
  scale_color_brewer(palette = "Dark2") +
  facet_grid(n ~ `Corr FE`, labeller = label_both) +
  labs(
    title = "RMSE de correlaciones interfactoriales (RMSE ϕ ±1 SE)",
    x     = "Magnitud de cross‑load",
    y     = NULL,
    color = NULL
  ) +
  theme_bw(base_size = 12)

