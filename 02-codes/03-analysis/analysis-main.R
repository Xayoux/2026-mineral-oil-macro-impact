# Setup --------------------------------------------------------------------
source(here::here("02-codes", "utils", "setup.R"))

# Data analysis ------------------------------------------------------------
# Graphs for base and log_diff variables for each country
walk(
  df_main |>pull(country) |>unique(),
  \(country_name) {
    # Df with base variables in level
    df_base_series <-
      df_main |>
      filter(
        country == country_name
      ) |>
      select(
        time, country,
        !c(ends_with("log_diff"), ends_with("sa"), starts_with("CRUDOIL"), starts_with("LCPCASH"), starts_with("DJSTOXX"))
      ) |>
      pivot_longer(
        cols = !c(time, country),
        names_to = "variable",
        values_to = "value"
      ) |>
      mutate(
        variable = paste0(variable, "_sa")
      )

      # Df with seasonal adjustment variables in level
      df_sa_series <-
        df_main |>
        filter(
          country == country_name
        ) |>
        select(time, country, ends_with("sa")) |>
        select(!c(starts_with("CRUDOIL"), starts_with("LCPCASH"), starts_with("DJSTOXX"))) |>
        pivot_longer(
          cols = !c(time, country),
          names_to = "variable",
          values_to = "value"
        )

        # Graph in level
        graph_level <-
          ggplot() +
          geom_line(
            data = df_sa_series,
            aes(x = time, y = value, color = variable),
            linewidth = 1,
            ) +
          geom_line(
            data = df_base_series,
            aes(x = time, y = value),
            color = "grey50",
            linewidth = 1, alpha = 0.5
          ) +
          facet_wrap(variable~., scales = "free") +
          labs(color = NULL) +
          theme(
            panel.grid.minor = element_blank(),
            plot.title = element_text(size = 30, color = "black"),
            axis.text = element_text(size = 22, color = "black"),
            axis.title =  element_text(size = 28, color = "black"),
            legend.position = "none",
            strip.text = element_text(size = 28, color = "black"),
            strip.background = element_rect(fill = "grey90")
          ) +
          labs(
            x = country_name,
            y = NULL
          )

        # Save graph in levels
        ggsave(
          here(
            path_output_graphs_description_data_level_folder,
            glue("{country_name}-description-graph-level.png")
          ),
          graph_level,
          width = 30,
          height = 20
        )

        # Graph for log_diff variables (seasonal adjustment)
        graph_log_diff <-
          df_main |>
          filter(
            country == country_name
          ) |>
          select(time, country, ends_with("sa_log_diff")) |>
          select(!c(starts_with("CRUDOIL"), starts_with("LCPCASH"), starts_with("DJSTOXX"))) |>
          pivot_longer(
            cols = !c(time, country),
            names_to = "variable",
            values_to = "value"
          ) |>
          ggplot(aes(x = time, y = value, color = variable)) +
          geom_line(linewidth = 1.2, show.legend = FALSE) +
          facet_wrap(variable~., scales = "free")+
          labs(x = country_name) +
          theme(
            panel.grid.minor = element_blank(),
            plot.title = element_text(size = 30, color = "black"),
            axis.text = element_text(size = 22, color = "black"),
            axis.title =  element_text(size = 28, color = "black"),
            legend.position = "none",
            strip.text = element_text(size = 28, color = "black"),
            strip.background = element_rect(fill = "grey90")
          )

          # Save graph in log-diff
          ggsave(
            here(
              path_output_graphs_description_data_log_diff_folder,
              glue("{country_name}-description-graph-log-diff.png")
            ),
            graph_log_diff,
            width = 30,
            height = 20
          ) 
  }
)


# Linear LP ----------------------------------------------------------------
## 2SLS pct_change -----------------------------------------------------------
map_dfr(
  df_main |> pull(country) |> unique(),
  \(country_name) {
    res_lp <-
      function_lp_lin_instrum_graph_country(
        df = df_main,
        country_name = country_name,
        list_endog = list_endog,
        list_exog_copper = list_exog_copper_pct_change_month,
        list_exog_oil = list_exog_oil_pct_change_month,
        shock_copper = "LCPCASH_av_real_log_diff",
        shock_oil = "CRUDOIL_av_real_log_diff",
        instrum_copper = vector_instrum_copper,
        instrum_oil = vector_instrum_oil,
        cumul_mult = TRUE,
        lags_endog = 12,
        lags_exog = 12,
        trend = 0,
        hor = 48
      )

    ggsave(
      here(
        path_output_graphs_lp_lin_country_folder,
        "2SLS-pct-change",
        glue("{country_name}-lp-lin-2SLS.png")
      ),
      res_lp[["graph_lp_lin"]],
      width = 30,
      height = 20,
      create.dir = TRUE
    )
    
    return(res_lp[["df_lp_lin"]])
  }
) |>
  write_csv(
    file =
      here(
        path_processed_data_LP_lin_folder,
        "lp-lin-res-2SLS-pct-change.csv"
      )
  )



# with brent
map_dfr(
  df_main |> pull(country) |> unique(),
  \(country_name) {
    res_lp <-
      function_lp_lin_instrum_graph_country(
        df = df_main,
        country_name = country_name,
        list_endog = list_endog,
        list_exog_copper = list_exog_copper_pct_change_month,
        list_exog_oil = list_exog_oil_pct_change_month,
        shock_copper = "LCPCASH_av_real_log_diff",
        shock_oil = "EIAEBRT_av_real_log_diff",
        instrum_copper = vector_instrum_copper,
        instrum_oil = vector_instrum_oil,
        cumul_mult = TRUE,
        lags_endog = 12,
        lags_exog = 12,
        trend = 0,
        hor = 24
      )

    ggsave(
      here(
        path_output_graphs_lp_lin_country_folder,
        "2SLS-pct-change-with-brent",
        glue("{country_name}-lp-lin-2SLS.png")
      ),
      res_lp[["graph_lp_lin"]],
      width = 30,
      height = 20,
      create.dir = TRUE
    )
    
    return(res_lp[["df_lp_lin"]])
  }
) |>
  write_csv(
    file =
      here(
        path_processed_data_LP_lin_folder,
        "lp-lin-res-2SLS-pct-change-with-brent.csv"
      )
  )


## 2SLS pct_change 2 -----------------------------------------------------------
map_dfr(
  df_main |> pull(country) |> unique(),
  \(country_name) {
    res_lp <-
      function_lp_lin_instrum_graph_country(
        df = df_main,
        country_name = country_name,
        list_endog = list_endog_2,
        list_exog_copper = list_exog_copper_pct_change_month_2,
        list_exog_oil = list_exog_oil_pct_change_month_2,
        shock_copper = "LCPCASH_av_real_log_diff",
        shock_oil = "CRUDOIL_av_real_log_diff",
        instrum_copper = vector_instrum_copper,
        instrum_oil = vector_instrum_oil,
        cumul_mult = TRUE,
        lags_endog = 12,
        lags_exog = 12,
        trend = 0,
        hor = 24
      )

    ggsave(
      here(
        path_output_graphs_lp_lin_country_folder,
        "2SLS-pct-change-2",
        glue("{country_name}-lp-lin-2SLS.png")
      ),
      res_lp[["graph_lp_lin"]],
      width = 30,
      height = 20,
      create.dir = TRUE
    )
    
    return(res_lp[["df_lp_lin"]])
  }
) |>
  write_csv(
    file =
      here(
        path_processed_data_LP_lin_folder,
        "lp-lin-res-2SLS-pct-change-2.csv"
      )
  )



# with brent
map_dfr(
  df_main |> pull(country) |> unique(),
  \(country_name) {
    res_lp <-
      function_lp_lin_instrum_graph_country(
        df = df_main,
        country_name = country_name,
        list_endog = list_endog,
        list_exog_copper = list_exog_copper_pct_change_month,
        list_exog_oil = list_exog_oil_pct_change_month,
        shock_copper = "LCPCASH_av_real_log_diff",
        shock_oil = "EIAEBRT_av_real_log_diff",
        instrum_copper = vector_instrum_copper,
        instrum_oil = vector_instrum_oil,
        cumul_mult = TRUE,
        lags_endog = 12,
        lags_exog = 12,
        trend = 0,
        hor = 24
      )

    ggsave(
      here(
        path_output_graphs_lp_lin_country_folder,
        "2SLS-pct-change-with-brent",
        glue("{country_name}-lp-lin-2SLS.png")
      ),
      res_lp[["graph_lp_lin"]],
      width = 30,
      height = 20,
      create.dir = TRUE
    )
    
    return(res_lp[["df_lp_lin"]])
  }
) |>
  write_csv(
    file =
      here(
        path_processed_data_LP_lin_folder,
        "lp-lin-res-2SLS-pct-change-with-brent.csv"
      )
  )


## 2SLS level -----------------------------------------------------------
map_dfr(
  df_main |> pull(country) |> unique(),
  \(country_name) {
    res_lp <-
      function_lp_lin_instrum_graph_country(
        df = df_main,
        country_name = country_name,
        list_endog = list("hicp_total_ne_sa", "hicp_industrial_goods_ne_sa", "hicp_energy_sa", "hicp_total_sa"),
        list_exog_copper = list_exog_copper,
        list_exog_oil = list_exog_oil,
        shock_copper = "LCPCASH_av_sa_real_log",
        shock_oil = "CRUDOIL_av_sa_real_log",
        instrum_copper = vector_instrum_copper,
        instrum_oil = vector_instrum_oil,
        cumul_mult = TRUE,
        lags_endog = 12,
        lags_exog = 12,
        trend = 1,
        hor = 24
      )

    ggsave(
      here(
        path_output_graphs_lp_lin_country_folder,
        "2SLS-level",
        glue("{country_name}-lp-lin-2SLS.png")
      ),
      res_lp[["graph_lp_lin"]],
      width = 30,
      height = 20,
      create.dir = TRUE
    )

    return(res_lp[["df_lp_lin"]])
  }
) |>
  write_csv(
    file =
      here(
        path_processed_data_LP_lin_folder,
        "lp-lin-res-2SLS-level.csv"
      )
  )


# Non-linear LP ------------------------------------------------------------
## pct_change -----------------------------------------------------------
# Search grid to find the gamma which maximise the R² for the first horizon
# For each country, specification and shock
df_gamma <-
  future_map_dfr(
    df_main |> pull(country) |> unique(),
    \(country_name) function_grid_search_lp_gamma_country(
      df = df_main,
      country_name = country_name,
      list_endog = list_endog,
      list_exog_copper = list_exog_copper_pct_change_month,
      list_exog_oil = list_exog_oil_pct_change_month,
      shock_copper = "LCPCASH_av_real_log_diff",
      shock_oil = "CRUDOIL_av_real_log_diff",
      switching_var = "CRUDOIL_av_real_log",
      cumul_mult = TRUE,
      lags_endog = 12,
      lags_exog = 12,
      trend = 0
    )
  )

df_gamma |>
  write_csv(file = here(path_processed_data_LP_nl_folder, "gamma.csv"))


# Estimate the NL-LP for each country and specification
map_dfr(
  df_main |> pull(country) |> unique(),
  \(country_name) {
    res_lp <-
      function_lp_nl_graph_country(
        df = df_main,
        country_name = country_name,
        list_endog = list_endog,
        list_exog_copper = list_exog_copper_pct_change_month,
        list_exog_oil = list_exog_oil_pct_change_month,
        shock_copper = "LCPCASH_av_real_log_diff",
        shock_oil = "CRUDOIL_av_real_log_diff",
        switching_var = "CRUDOIL_av_real_log",
        df_gamma = df_gamma,
        cumul_mult = TRUE,
        lags_endog = 12,
        lags_exog = 12,
        trend = 0,
        hor = 24
      )

    ggsave(
      here(
        path_output_graphs_lp_nl_country_folder,
        "pct-change",
        glue("{country_name}-lp-ln.png")
      ),
      res_lp[["graph_lp_nl"]],
      width = 30,
      height = 20,
      create.dir = TRUE
    )
    
    return(res_lp[["df_lp_nl"]])
  }
) |>
  write_csv(file = here(path_processed_data_LP_nl_folder, "lp-nl-res-pct-change.csv"))


## pct_change 2 -----------------------------------------------------------
# Search grid to find the gamma which maximise the R² for the first horizon
# For each country, specification and shock
df_gamma_2 <-
  future_map_dfr(
    df_main |> pull(country) |> unique(),
    \(country_name) function_grid_search_lp_gamma_country(
      df = df_main,
      country_name = country_name,
      list_endog = list_endog_2,
      list_exog_copper = list_exog_copper_pct_change_month_2,
      list_exog_oil = list_exog_oil_pct_change_month_2,
      shock_copper = "LCPCASH_av_real_log_diff",
      shock_oil = "CRUDOIL_av_real_log_diff",
      switching_var = "hicp_total_ne_sa_pct_change_month",
      cumul_mult = TRUE,
      lags_endog = 12,
      lags_exog = 12,
      trend = 0
    )
  )

df_gamma_2 |>
  write_csv(file = here(path_processed_data_LP_nl_folder, "gamma-2.csv"))


# Estimate the NL-LP for each country and specification
map_dfr(
  df_main |> pull(country) |> unique(),
  \(country_name) {
    res_lp <-
      function_lp_nl_graph_country(
        df = df_main,
        country_name = country_name,
        list_endog = list_endog_2,
        list_exog_copper = list_exog_copper_pct_change_month_2,
        list_exog_oil = list_exog_oil_pct_change_month_2,
        shock_copper = "LCPCASH_av_real_log_diff",
        shock_oil = "CRUDOIL_av_real_log_diff",
        switching_var = "hicp_total_ne_sa_pct_change_month",
        df_gamma = df_gamma_2,
        cumul_mult = TRUE,
        lags_endog = 12,
        lags_exog = 12,
        trend = 0,
        hor = 24
      )

    ggsave(
      here(
        path_output_graphs_lp_nl_country_folder,
        "pct-change-2",
        glue("{country_name}-lp-ln.png")
      ),
      res_lp[["graph_lp_nl"]],
      width = 30,
      height = 20,
      create.dir = TRUE
    )
    
    return(res_lp[["df_lp_nl"]])
  }
) |>
  write_csv(file = here(path_processed_data_LP_nl_folder, "lp-nl-res-pct-change-2.csv"))


# Consumption demand shocks 2SLS -----------------------------------------------
# Create and save graphs for Linear LP IRFs for each specification and country
df_main <-
  df_main |>
  mutate(
    hicp_total_ne_sa_log = log(hicp_total_ne_sa) * 100,
    hicp_industrial_goods_ne_sa_log = log(hicp_industrial_goods_ne_sa) * 100
  )

map_dfr(
  df_main |> pull(country) |> unique(),
  \(country_name) {
    res_lp <-
      function_lp_lin_instrum_graph_country(
        df = df_main,
        country_name = country_name,
        list_endog = list("hicp_total_ne_sa_log", "hicp_industrial_goods_ne_sa_log"),
        list_exog_copper = list_exog_copper_pct_change_month,
        list_exog_oil = list_exog_oil_pct_change_month,
        shock_copper = "LCPCASH_log_diff",
        shock_oil = "CRUDOIL_log_diff",
        instrum_copper = "copper_supply_shocks",
        instrum_oil = "oil_consumption_demand_shocks",
        cumul_mult = TRUE
      )

    ggsave(
      here(
        path_output_graphs_lp_lin_country_folder,
        "consumption-demand-shocks-2SLS",
        glue("lp-lin-consumption-demand-shocks-shock-{country_name}.png")
      ),
      res_lp[["graph_lp_lin"]],
      width = 30,
      height = 20,
      create.dir = TRUE
    )

    return(res_lp[["df_lp_lin"]])
  }
) |>
  write_csv(
    file =
      here(
        path_processed_data_LP_lin_folder,
        "lp-lin-res-consumption-demand-shock.csv"
      )
  )

a <-
  read_csv(here(
        path_processed_data_LP_lin_folder,
        "lp-lin-res-consumption-demand-shock.csv"
      ))

a |>
  filter(
    ## var_endog == "hicp_total_sa_pct_change_month",
    country == "france"
  ) |>
  mutate(
    .by = var_endog,
    across(
      .cols = !c(h, country),
      .fns = cumsum
    )
  ) |>
  ggplot(aes(x = h)) +
    # Area for CI for copper shock
    geom_ribbon(aes(ymin = res_copper_low, ymax = res_copper_up),
                fill = "red", alpha = 0.2) +
    # Area for CI for oil shock
    geom_ribbon(aes(ymin = res_oil_low, ymax = res_oil_up),
                fill = "blue", alpha = 0.2) +
    # Mean IRF for copper shock
    geom_line(aes(y = res_copper_mean), color = "red", linewidth = 1) +
    # Mean IRF for oil shock
    geom_line(aes(y = res_oil_mean), color = "blue", linewidth = 1) +
    geom_hline(yintercept =  0, color = "black") +
    labs(
      y = NULL,
      x = NULL
    ) +
    theme(
      panel.grid = element_blank()
    ) +
    facet_wrap(facets = vars(var_endog), ncol = 3, scales = "free")
  



# indiv instrum ----------------------------------------------------------
df <-
  df_main |>
  filter(country == "france") |>
  mutate(hicp_total_ne_sa_log = log(hicp_total_ne_sa)) |>
  select(
    all_of(
      c(
        "hicp_total_ne_sa_log",
        list_exog_copper_pct_change_month[[1]],
        list_exog_oil_pct_change_month[[1]],
        "LCPCASH_log_diff",
        "CRUDOIL_log_diff",
        "copper_supply_shocks",
        "oil_supply_shocks",
        "copper_consumption_demand_shocks",
        "oil_consumption_demand_shocks"
      )
    )
  )  |>
  drop_na() |>
  print()

# Df with endogenous variable
  df_endog <-
    df |>
    select(all_of(c("hicp_total_ne_sa_log")))

  # Df with exogenous variables for copper shock
  df_exog_copper <-
    df |>
    select(all_of(list_exog_copper_pct_change_month[[1]]))

  # Df with exogenous variables for oil shocks
  df_exog_oil <-
    df |>
    select(all_of(list_exog_oil_pct_change_month[[1]])) 

  # Df with the copper shock variable
  df_shock_copper <-
    df |>
    select(all_of("LCPCASH_log_diff"))

  # Df with the oil shock variable
  df_shock_oil <-
    df |>
    select(all_of("CRUDOIL_log_diff"))

  # Df with the copper shock variable
  df_instrum_copper <-
    df |>
    select(all_of(c("copper_supply_shocks", "copper_consumption_demand_shocks")))

  # Df with the oil shock variable
  df_instrum_oil <-
    df |>
    select(all_of(c("oil_supply_shocks",
                    "oil_consumption_demand_shocks"
                    ))) 

  # LP res for the copper shock 
  res_copper <-
    lp_lin_iv(
      endog_data = df_endog,
      shock = df_shock_copper,
      instrum = df_instrum_copper,
      cumul_mult = TRUE,
      lags_endog = 24,
      confint = 1.96,
      hor = 24,
      trend = 0,
      lags_criterion = NaN,
      exog_data = df_exog_copper,
      lags_exog = 24,
      num_cores = NULL,
      use_twosls = TRUE
    )

res_copper_diag <-
  function_lp_lin_iv_diag(
    endog_data = df_endog,
    shock = df_shock_copper,
    instrum = df_instrum_copper,
    cumul_mult = TRUE,
    lags_endog = 24,
    confint = 1.96,
    hor = 24,
    trend = 0,
    lags_criterion = NaN,
    exog_data = df_exog_copper,
    lags_exog = 24,
    num_cores = NULL,
    use_twosls = TRUE
  )

res_copper_diag$first_stage_h1[[1]]$stats

# LP res for the oil shock
res_oil <-
  lp_lin_iv(
    endog_data = df_endog,
    shock = df_shock_oil,
    instrum = df_instrum_oil,
    cumul_mult = TRUE,
    lags_endog = 24,
    confint = 1.96,
    hor = 24,
    trend = 0,
    lags_criterion = NaN,
    exog_data = df_exog_oil,
    lags_exog = 24,
    num_cores = NULL,
    use_twosls = TRUE
  )

res_oil_diag <-
  function_lp_lin_iv_diag(
    endog_data = df_endog,
    shock = df_shock_oil,
    instrum = df_instrum_oil,
    cumul_mult = TRUE,
    lags_endog = 12,
    confint = 1.96,
    hor = 24,
    trend = 0,
    lags_criterion = NaN,
    exog_data = df_exog_oil,
    lags_exog = 12,
    num_cores = NULL,
    use_twosls = TRUE
  )

res_oil_diag$first_stage_h1[[1]]$stats

summary(res_copper)[[1]]

plot(res_copper)

plot(res_oil)

lm(LCPCASH_log_diff ~ copper_supply_shocks + copper_consumption_demand_shocks,
   data = df_main |>filter(country == "france")) |>
  summary()

lm(CRUDOIL_log_diff ~ oil_supply_shocks + oil_consumption_demand_shocks,
   data = df_main |>filter(country == "france")) |>
  summary()




df_global_data |>
  mutate(t = row_number()) |>
  ggplot() +
  geom_density(aes(x = LCPCASH_av_sa_real_log_diff), color = "red") +
  geom_density(aes(x = CRUDOIL_av_sa_real_log_diff), color = "blue")


colnames(df_global_data)
# TV LP test ------------------------------------------------------------
## France hicp_total_ne_sa_log copper ---------------------------------------
# --- 1. PARAMÈTRES ---
H      <- 48    # Horizon maximal (ex: 12 ou 24 mois)
p      <- 12    # 12 retards pour l'endogène et les exogènes
bw_val <- 0.45  # Fenêtre de lissage (entre 0.3 et 0.6 recommandé avec 12 retards)
runs_b <- 100   # Réplications wild bootstrap (passer à 500 pour l'article final)

# Construction du niveau cumulé de l'HICP pour obtenir l'IRF cumulative :
# - Si vous avez l'indice HICP brut : df$cum_hicp <- 100 * log(df$hicp_index)
# - Si vous avez uniquement l'HICP en variation en % :
## df <- df %>%
##   arrange(date) %>%
##   mutate(cum_hicp = cumsum(hicp))

df <-
  df_main |>
  filter(country == "france") |>
  arrange(time)



# --- 2. ESTIMATION TV-LP PAR HORIZON ---
tvlp_results <- list()

for (h in 0:H) {
  message("Estimation horizon h = ", h)
  
  # Variable dépendante cumulative : HICP(t+h) - HICP(t-1)
  reg_data <- data.frame(
    date   = df$time,
    y_cum  = lead(df$hicp_total_ne_log, h) - lag(df$hicp_total_ne_log, 1),
    copper = df$LCPCASH_av_real_log_diff
  )
  
  # Ajout des 12 retards (endogène + exogènes)
  for (l in 1:p) {
    reg_data[[paste0("hicp_total_ne_log_l", l)]] <- lag(df$hicp_total_ne_log, l)
    reg_data[[paste0("production_manufacturing_sa_pct_change_month_l", l)]] <-
      lag(df$production_manufacturing_sa_pct_change_month, l)
    reg_data[[paste0("producer_prices_manufacturing_sa_pct_change_month_l", l)]]  <-
      lag(df$producer_prices_manufacturing_sa_pct_change_month, l)
    reg_data[[paste0("CRUDOIL_av_real_log_diff_l", l)]]  <-
      lag(df$CRUDOIL_av_real_log_diff, l)
    reg_data[[paste0("DJSTOXX_av_log_diff_l", l)]]  <-
      lag(df$DJSTOXX_av_log_diff, l)
    # Optionnel (recommandé si le prix du cuivre est autocorrélé) :
    # reg_data[[paste0("copper_l", l)]] <- lag(df$copper, l)
  }
  
  # Suppression des NA induits par les lags/leads
  reg_clean <- na.omit(reg_data)
  dates_h   <- reg_clean$date
  reg_model <- reg_clean %>% select(-date)
  
  # Estimation Time-Varying OLS (noyau gaussien)
  fit <- tvLM(
    y_cum ~ .,
    data        = reg_model,
    bw          = bw_val,
    tkernel     = "Gaussian",
    singular.ok = TRUE
  )
  
  # Intervalles de confiance à 90 % par wild bootstrap (ou 0.95 pour 95 %)
  fit_ci <- confint(fit, level = 0.95, runs = runs_b, tboot = "wild")
  
  # Extraction du coefficient variable dans le temps du choc "copper"
  idx <- which(colnames(fit$coefficients) == "copper")
  
  tvlp_results[[h + 1]] <- data.frame(
    date    = dates_h,
    horizon = h,
    beta    = as.numeric(fit$coefficients[, idx]),
    lower   = as.numeric(fit_ci$Lower[, idx]),
    upper   = as.numeric(fit_ci$Upper[, idx])
  )
}

res_df <- bind_rows(tvlp_results)



# visualiser les résultats
# --- GRAPHIQUE A : Évolution dans le temps à horizons clés (avec IC) ---
# Le plus rigoureux pour vérifier la significativité statistique
horizons_cles <- c(0, 3, 6, 12, 18, 24, 30, 48)

p_time <- res_df %>%
  filter(horizon %in% horizons_cles) %>%
  mutate(horizon_lab = factor(paste("Horizon h =", horizon, "month"),
                              levels = paste("Horizon h =", horizons_cles, "month"))) %>%
  ggplot(aes(x = date, y = beta)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "#2b6cb0", alpha = 0.25) +
  geom_line(color = "#1a365d", linewidth = 0.8) +
  facet_wrap(~ horizon_lab, scales = "free_y", ncol = 2) +
  labs(
    ## title    = "Transmission variable dans le temps d'un choc de cuivre (+1 %) sur l'HICP",
    ## subtitle = "Effet cumulé (%) avec intervalles de confiance à 90 % (wild bootstrap)",
    x        = "Date",
    y        = "Cumulative response of hicp_total_ne_sa_log"
  ) 

print(p_time)

ggsave(
  here(
    path_output_graphs_folder,
    "TVLP",
    "horizon-fixed",
    glue("france-tvlp-copper-shock-hicp-total-ne-sa-log.png")
  ),
  width = 30,
  height = 20,
  create.dir = TRUE
)


# --- GRAPHIQUE B : Heatmap Date x Horizon ---
# Idéal pour repérer visuellement les ruptures structurelles
p_heat <- ggplot(res_df, aes(x = date, y = horizon, fill = beta)) +
  geom_tile(width = 31) +
  scale_fill_gradient2(
    low      = "#2166ac",
    mid      = "white",
    high     = "#b2182b",
    midpoint = 0,
    name     = "IRF (%)"
  ) +
  scale_y_continuous(breaks = seq(0, H, by = 3)) +
  labs(
    ## title = "Carte de chaleur de l'IRF cumulative (HICP suite à un choc de cuivre)",
    x     = "Date",
    y     = "Horizon (months)"
  )

print(p_heat)

ggsave(
  here(
    path_output_graphs_folder,
    "TVLP",
    "heat-map",
    glue("france-tvlp-copper-shock-hicp-total-ne-sa-log.png")
  ),
  width = 30,
  height = 20,
  create.dir = TRUE
)

# --- GRAPHIQUE C : Comparaison d'IRF complètes à 3 dates choisies ---
# Remplacez par 3 dates pertinentes dans votre échantillon
dates_comp <- as.Date(c("1997-02-01","2010-01-01", "2015-01-01", "2022-09-01"))

p_dates <- res_df %>%
  filter(date %in% dates_comp) %>%
  mutate(date_lab = format(date, "%Y-%m")) %>%
  ggplot(aes(x = horizon, y = beta, color = date_lab, fill = date_lab)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.12, color = NA) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = seq(0, H, by = 3)) +
  labs(
    ## title = "Comparaison de l'IRF cumulative à différentes dates",
    x     = "Horizon (months)",
    y     = "Cumulative response of hicp_total_ne_sa_log",
    color = "Date",
    fill  = "Date"
  )

print(p_dates)

ggsave(
  here(
    path_output_graphs_folder,
    "TVLP",
    "date-fixed",
    glue("france-tvlp-copper-shock-hicp-total-ne-sa-log.png")
  ),
  width = 30,
  height = 20,
  create.dir = TRUE
)


## France hicp_total_ne_sa_log oil ------------------------------------------
# --- 1. PARAMÈTRES ---
H      <- 48    # Horizon maximal (ex: 12 ou 24 mois)
p      <- 12    # 12 retards pour l'endogène et les exogènes
bw_val <- 0.45  # Fenêtre de lissage (entre 0.3 et 0.6 recommandé avec 12 retards)
runs_b <- 100   # Réplications wild bootstrap (passer à 500 pour l'article final)

# Construction du niveau cumulé de l'HICP pour obtenir l'IRF cumulative :
# - Si vous avez l'indice HICP brut : df$cum_hicp <- 100 * log(df$hicp_index)
# - Si vous avez uniquement l'HICP en variation en % :
## df <- df %>%
##   arrange(date) %>%
##   mutate(cum_hicp = cumsum(hicp))

df <-
  df_main |>
  filter(country == "france") |>
  arrange(time)



# --- 2. ESTIMATION TV-LP PAR HORIZON ---
tvlp_results <- list()

for (h in 0:H) {
  message("Estimation horizon h = ", h)
  
  # Variable dépendante cumulative : HICP(t+h) - HICP(t-1)
  reg_data <- data.frame(
    date   = df$time,
    y_cum  = lead(df$hicp_total_ne_log, h) - lag(df$hicp_total_ne_log, 1),
    copper = df$CRUDOIL_av_real_log_diff
  )
  
  # Ajout des 12 retards (endogène + exogènes)
  for (l in 1:p) {
    reg_data[[paste0("hicp_total_ne_log_l", l)]] <- lag(df$hicp_total_ne_log, l)
    reg_data[[paste0("production_manufacturing_sa_pct_change_month_l", l)]] <-
      lag(df$production_manufacturing_sa_pct_change_month, l)
    reg_data[[paste0("producer_prices_manufacturing_sa_pct_change_month_l", l)]]  <-
      lag(df$producer_prices_manufacturing_sa_pct_change_month, l)
    reg_data[[paste0("LCPCASH_av_real_log_diff_l", l)]]  <-
      lag(df$CRUDOIL_av_real_log_diff, l)
    reg_data[[paste0("DJSTOXX_av_log_diff_l", l)]]  <-
      lag(df$DJSTOXX_av_log_diff, l)
    # Optionnel (recommandé si le prix du cuivre est autocorrélé) :
    # reg_data[[paste0("copper_l", l)]] <- lag(df$copper, l)
  }
  
  # Suppression des NA induits par les lags/leads
  reg_clean <- na.omit(reg_data)
  dates_h   <- reg_clean$date
  reg_model <- reg_clean %>% select(-date)
  
  # Estimation Time-Varying OLS (noyau gaussien)
  fit <- tvLM(
    y_cum ~ .,
    data        = reg_model,
    bw          = bw_val,
    tkernel     = "Gaussian",
    singular.ok = TRUE
  )
  
  # Intervalles de confiance à 90 % par wild bootstrap (ou 0.95 pour 95 %)
  fit_ci <- confint(fit, level = 0.95, runs = runs_b, tboot = "wild")
  
  # Extraction du coefficient variable dans le temps du choc "copper"
  idx <- which(colnames(fit$coefficients) == "copper")
  
  tvlp_results[[h + 1]] <- data.frame(
    date    = dates_h,
    horizon = h,
    beta    = as.numeric(fit$coefficients[, idx]),
    lower   = as.numeric(fit_ci$Lower[, idx]),
    upper   = as.numeric(fit_ci$Upper[, idx])
  )
}

res_df <- bind_rows(tvlp_results)



# visualiser les résultats
# --- GRAPHIQUE A : Évolution dans le temps à horizons clés (avec IC) ---
# Le plus rigoureux pour vérifier la significativité statistique
horizons_cles <- c(0, 3, 6, 12, 18, 24, 30, 48)

p_time <- res_df %>%
  filter(horizon %in% horizons_cles) %>%
  mutate(horizon_lab = factor(paste("Horizon h =", horizon, "month"),
                              levels = paste("Horizon h =", horizons_cles, "month"))) %>%
  ggplot(aes(x = date, y = beta)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "#2b6cb0", alpha = 0.25) +
  geom_line(color = "#1a365d", linewidth = 0.8) +
  facet_wrap(~ horizon_lab, scales = "free_y", ncol = 2) +
  labs(
    ## title    = "Transmission variable dans le temps d'un choc de cuivre (+1 %) sur l'HICP",
    ## subtitle = "Effet cumulé (%) avec intervalles de confiance à 90 % (wild bootstrap)",
    x        = "Date",
    y        = "Cumulative response of hicp_total_ne_sa_log"
  ) 

print(p_time)

ggsave(
  here(
    path_output_graphs_folder,
    "TVLP",
    "horizon-fixed",
    glue("france-tvlp-oil-shock-hicp-total-ne-sa-log.png")
  ),
  width = 30,
  height = 20,
  create.dir = TRUE
)


# --- GRAPHIQUE B : Heatmap Date x Horizon ---
# Idéal pour repérer visuellement les ruptures structurelles
p_heat <- ggplot(res_df, aes(x = date, y = horizon, fill = beta)) +
  geom_tile(width = 31) +
  scale_fill_gradient2(
    low      = "#2166ac",
    mid      = "white",
    high     = "#b2182b",
    midpoint = 0,
    name     = "IRF (%)"
  ) +
  scale_y_continuous(breaks = seq(0, H, by = 3)) +
  labs(
    ## title = "Carte de chaleur de l'IRF cumulative (HICP suite à un choc de cuivre)",
    x     = "Date",
    y     = "Horizon (months)"
  )

print(p_heat)

ggsave(
  here(
    path_output_graphs_folder,
    "TVLP",
    "heat-map",
    glue("france-tvlp-oil-shock-hicp-total-ne-sa-log.png")
  ),
  width = 30,
  height = 20,
  create.dir = TRUE
)

# --- GRAPHIQUE C : Comparaison d'IRF complètes à 3 dates choisies ---
# Remplacez par 3 dates pertinentes dans votre échantillon
dates_comp <- as.Date(c("1997-02-01","2010-01-01", "2015-01-01", "2022-09-01"))

p_dates <- res_df %>%
  filter(date %in% dates_comp) %>%
  mutate(date_lab = format(date, "%Y-%m")) %>%
  ggplot(aes(x = horizon, y = beta, color = date_lab, fill = date_lab)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.12, color = NA) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = seq(0, H, by = 3)) +
  labs(
    ## title = "Comparaison de l'IRF cumulative à différentes dates",
    x     = "Horizon (months)",
    y     = "Cumulative response of hicp_total_ne_sa_log",
    color = "Date",
    fill  = "Date"
  )

print(p_dates)

ggsave(
  here(
    path_output_graphs_folder,
    "TVLP",
    "date-fixed",
    glue("france-tvlp-oil-shock-hicp-total-ne-sa-log.png")
  ),
  width = 30,
  height = 20,
  create.dir = TRUE
)




## France hicp_energy_sa_log copper ---------------------------------------
# --- 1. PARAMÈTRES ---
H      <- 48    # Horizon maximal (ex: 12 ou 24 mois)
p      <- 12    # 12 retards pour l'endogène et les exogènes
bw_val <- 0.45  # Fenêtre de lissage (entre 0.3 et 0.6 recommandé avec 12 retards)
runs_b <- 100   # Réplications wild bootstrap (passer à 500 pour l'article final)

# Construction du niveau cumulé de l'HICP pour obtenir l'IRF cumulative :
# - Si vous avez l'indice HICP brut : df$cum_hicp <- 100 * log(df$hicp_index)
# - Si vous avez uniquement l'HICP en variation en % :
## df <- df %>%
##   arrange(date) %>%
##   mutate(cum_hicp = cumsum(hicp))

df <-
  df_main |>
  filter(country == "france") |>
  arrange(time)



# --- 2. ESTIMATION TV-LP PAR HORIZON ---
tvlp_results <- list()

for (h in 0:H) {
  message("Estimation horizon h = ", h)
  
  # Variable dépendante cumulative : HICP(t+h) - HICP(t-1)
  reg_data <- data.frame(
    date   = df$time,
    y_cum  = lead(df$hicp_energy_sa_log, h) - lag(df$hicp_energy_sa_log, 1),
    copper = df$LCPCASH_av_real_log_diff
  )
  
  # Ajout des 12 retards (endogène + exogènes)
  for (l in 1:p) {
    reg_data[[paste0("hicp_energy_sa_log_l", l)]] <- lag(df$hicp_energy_sa_log, l)
    reg_data[[paste0("production_manufacturing_sa_pct_change_month_l", l)]] <-
      lag(df$production_manufacturing_sa_pct_change_month, l)
    reg_data[[paste0("producer_prices_manufacturing_sa_pct_change_month_l", l)]]  <-
      lag(df$producer_prices_manufacturing_sa_pct_change_month, l)
    reg_data[[paste0("CRUDOIL_av_real_log_diff_l", l)]]  <-
      lag(df$CRUDOIL_av_real_log_diff, l)
    reg_data[[paste0("DJSTOXX_av_log_diff_l", l)]]  <-
      lag(df$DJSTOXX_av_log_diff, l)
    # Optionnel (recommandé si le prix du cuivre est autocorrélé) :
    # reg_data[[paste0("copper_l", l)]] <- lag(df$copper, l)
  }
  
  # Suppression des NA induits par les lags/leads
  reg_clean <- na.omit(reg_data)
  dates_h   <- reg_clean$date
  reg_model <- reg_clean %>% select(-date)
  
  # Estimation Time-Varying OLS (noyau gaussien)
  fit <- tvLM(
    y_cum ~ .,
    data        = reg_model,
    bw          = bw_val,
    tkernel     = "Gaussian",
    singular.ok = TRUE
  )
  
  # Intervalles de confiance à 90 % par wild bootstrap (ou 0.95 pour 95 %)
  fit_ci <- confint(fit, level = 0.95, runs = runs_b, tboot = "wild")
  
  # Extraction du coefficient variable dans le temps du choc "copper"
  idx <- which(colnames(fit$coefficients) == "copper")
  
  tvlp_results[[h + 1]] <- data.frame(
    date    = dates_h,
    horizon = h,
    beta    = as.numeric(fit$coefficients[, idx]),
    lower   = as.numeric(fit_ci$Lower[, idx]),
    upper   = as.numeric(fit_ci$Upper[, idx])
  )
}

res_df <- bind_rows(tvlp_results)



# visualiser les résultats
# --- GRAPHIQUE A : Évolution dans le temps à horizons clés (avec IC) ---
# Le plus rigoureux pour vérifier la significativité statistique
horizons_cles <- c(0, 3, 6, 12, 18, 24, 30, 48)

p_time <- res_df %>%
  filter(horizon %in% horizons_cles) %>%
  mutate(horizon_lab = factor(paste("Horizon h =", horizon, "month"),
                              levels = paste("Horizon h =", horizons_cles, "month"))) %>%
  ggplot(aes(x = date, y = beta)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "#2b6cb0", alpha = 0.25) +
  geom_line(color = "#1a365d", linewidth = 0.8) +
  facet_wrap(~ horizon_lab, scales = "free_y", ncol = 2) +
  labs(
    ## title    = "Transmission variable dans le temps d'un choc de cuivre (+1 %) sur l'HICP",
    ## subtitle = "Effet cumulé (%) avec intervalles de confiance à 90 % (wild bootstrap)",
    x        = "Date",
    y        = "Cumulative response of hicp_energy_sa_log"
  ) 

print(p_time)

ggsave(
  here(
    path_output_graphs_folder,
    "TVLP",
    "horizon-fixed",
    glue("france-tvlp-copper-shock-hicp-energy-sa-log.png")
  ),
  width = 30,
  height = 20,
  create.dir = TRUE
)


# --- GRAPHIQUE B : Heatmap Date x Horizon ---
# Idéal pour repérer visuellement les ruptures structurelles
p_heat <- ggplot(res_df, aes(x = date, y = horizon, fill = beta)) +
  geom_tile(width = 31) +
  scale_fill_gradient2(
    low      = "#2166ac",
    mid      = "white",
    high     = "#b2182b",
    midpoint = 0,
    name     = "IRF (%)"
  ) +
  scale_y_continuous(breaks = seq(0, H, by = 3)) +
  labs(
    ## title = "Carte de chaleur de l'IRF cumulative (HICP suite à un choc de cuivre)",
    x     = "Date",
    y     = "Horizon (months)"
  )

print(p_heat)

ggsave(
  here(
    path_output_graphs_folder,
    "TVLP",
    "heat-map",
    glue("france-tvlp-copper-shock-hicp-energy-sa-log.png")
  ),
  width = 30,
  height = 20,
  create.dir = TRUE
)

# --- GRAPHIQUE C : Comparaison d'IRF complètes à 3 dates choisies ---
# Remplacez par 3 dates pertinentes dans votre échantillon
dates_comp <- as.Date(c("1997-02-01","2010-01-01", "2015-01-01", "2022-09-01"))

p_dates <- res_df %>%
  filter(date %in% dates_comp) %>%
  mutate(date_lab = format(date, "%Y-%m")) %>%
  ggplot(aes(x = horizon, y = beta, color = date_lab, fill = date_lab)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.12, color = NA) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = seq(0, H, by = 3)) +
  labs(
    ## title = "Comparaison de l'IRF cumulative à différentes dates",
    x     = "Horizon (months)",
    y     = "Cumulative response of hicp_energy_sa_log",
    color = "Date",
    fill  = "Date"
  )

print(p_dates)

ggsave(
  here(
    path_output_graphs_folder,
    "TVLP",
    "date-fixed",
    glue("france-tvlp-copper-shock-hicp-energy-sa-log.png")
  ),
  width = 30,
  height = 20,
  create.dir = TRUE
)


## France hicp_energy_sa_log oil ---------------------------------------
# --- 1. PARAMÈTRES ---
H      <- 48    # Horizon maximal (ex: 12 ou 24 mois)
p      <- 12    # 12 retards pour l'endogène et les exogènes
bw_val <- 0.45  # Fenêtre de lissage (entre 0.3 et 0.6 recommandé avec 12 retards)
runs_b <- 100   # Réplications wild bootstrap (passer à 500 pour l'article final)

# Construction du niveau cumulé de l'HICP pour obtenir l'IRF cumulative :
# - Si vous avez l'indice HICP brut : df$cum_hicp <- 100 * log(df$hicp_index)
# - Si vous avez uniquement l'HICP en variation en % :
## df <- df %>%
##   arrange(date) %>%
##   mutate(cum_hicp = cumsum(hicp))

df <-
  df_main |>
  filter(country == "france") |>
  arrange(time)



# --- 2. ESTIMATION TV-LP PAR HORIZON ---
tvlp_results <- list()

for (h in 0:H) {
  message("Estimation horizon h = ", h)
  
  # Variable dépendante cumulative : HICP(t+h) - HICP(t-1)
  reg_data <- data.frame(
    date   = df$time,
    y_cum  = lead(df$hicp_energy_sa_log, h) - lag(df$hicp_energy_sa_log, 1),
    copper = df$CRUDOIL_av_real_log_diff
  )
  
  # Ajout des 12 retards (endogène + exogènes)
  for (l in 1:p) {
    reg_data[[paste0("hicp_energy_sa_log_l", l)]] <- lag(df$hicp_energy_sa_log, l)
    reg_data[[paste0("production_manufacturing_sa_pct_change_month_l", l)]] <-
      lag(df$production_manufacturing_sa_pct_change_month, l)
    reg_data[[paste0("producer_prices_manufacturing_sa_pct_change_month_l", l)]]  <-
      lag(df$producer_prices_manufacturing_sa_pct_change_month, l)
    reg_data[[paste0("LCPCASH_av_real_log_diff_l", l)]]  <-
      lag(df$CRUDOIL_av_real_log_diff, l)
    reg_data[[paste0("DJSTOXX_av_log_diff_l", l)]]  <-
      lag(df$DJSTOXX_av_log_diff, l)
    # Optionnel (recommandé si le prix du cuivre est autocorrélé) :
    # reg_data[[paste0("copper_l", l)]] <- lag(df$copper, l)
  }
  
  # Suppression des NA induits par les lags/leads
  reg_clean <- na.omit(reg_data)
  dates_h   <- reg_clean$date
  reg_model <- reg_clean %>% select(-date)
  
  # Estimation Time-Varying OLS (noyau gaussien)
  fit <- tvLM(
    y_cum ~ .,
    data        = reg_model,
    bw          = bw_val,
    tkernel     = "Gaussian",
    singular.ok = TRUE
  )
  
  # Intervalles de confiance à 90 % par wild bootstrap (ou 0.95 pour 95 %)
  fit_ci <- confint(fit, level = 0.95, runs = runs_b, tboot = "wild")
  
  # Extraction du coefficient variable dans le temps du choc "copper"
  idx <- which(colnames(fit$coefficients) == "copper")
  
  tvlp_results[[h + 1]] <- data.frame(
    date    = dates_h,
    horizon = h,
    beta    = as.numeric(fit$coefficients[, idx]),
    lower   = as.numeric(fit_ci$Lower[, idx]),
    upper   = as.numeric(fit_ci$Upper[, idx])
  )
}

res_df <- bind_rows(tvlp_results)



# visualiser les résultats
# --- GRAPHIQUE A : Évolution dans le temps à horizons clés (avec IC) ---
# Le plus rigoureux pour vérifier la significativité statistique
horizons_cles <- c(0, 3, 6, 12, 18, 24, 30, 48)

p_time <- res_df %>%
  filter(horizon %in% horizons_cles) %>%
  mutate(horizon_lab = factor(paste("Horizon h =", horizon, "month"),
                              levels = paste("Horizon h =", horizons_cles, "month"))) %>%
  ggplot(aes(x = date, y = beta)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "#2b6cb0", alpha = 0.25) +
  geom_line(color = "#1a365d", linewidth = 0.8) +
  facet_wrap(~ horizon_lab, scales = "free_y", ncol = 2) +
  labs(
    ## title    = "Transmission variable dans le temps d'un choc de cuivre (+1 %) sur l'HICP",
    ## subtitle = "Effet cumulé (%) avec intervalles de confiance à 90 % (wild bootstrap)",
    x        = "Date",
    y        = "Cumulative response of hicp_energy_sa_log"
  ) 

print(p_time)

ggsave(
  here(
    path_output_graphs_folder,
    "TVLP",
    "horizon-fixed",
    glue("france-tvlp-oil-shock-hicp-energy-sa-log.png")
  ),
  width = 30,
  height = 20,
  create.dir = TRUE
)


# --- GRAPHIQUE B : Heatmap Date x Horizon ---
# Idéal pour repérer visuellement les ruptures structurelles
p_heat <- ggplot(res_df, aes(x = date, y = horizon, fill = beta)) +
  geom_tile(width = 31) +
  scale_fill_gradient2(
    low      = "#2166ac",
    mid      = "white",
    high     = "#b2182b",
    midpoint = 0,
    name     = "IRF (%)"
  ) +
  scale_y_continuous(breaks = seq(0, H, by = 3)) +
  labs(
    ## title = "Carte de chaleur de l'IRF cumulative (HICP suite à un choc de cuivre)",
    x     = "Date",
    y     = "Horizon (months)"
  )

print(p_heat)

ggsave(
  here(
    path_output_graphs_folder,
    "TVLP",
    "heat-map",
    glue("france-tvlp-oil-shock-hicp-energy-sa-log.png")
  ),
  width = 30,
  height = 20,
  create.dir = TRUE
)

# --- GRAPHIQUE C : Comparaison d'IRF complètes à 3 dates choisies ---
# Remplacez par 3 dates pertinentes dans votre échantillon
dates_comp <- as.Date(c("1997-02-01","2010-01-01", "2015-01-01", "2022-09-01"))

p_dates <- res_df %>%
  filter(date %in% dates_comp) %>%
  mutate(date_lab = format(date, "%Y-%m")) %>%
  ggplot(aes(x = horizon, y = beta, color = date_lab, fill = date_lab)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
  geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.12, color = NA) +
  geom_line(linewidth = 1) +
  scale_x_continuous(breaks = seq(0, H, by = 3)) +
  labs(
    ## title = "Comparaison de l'IRF cumulative à différentes dates",
    x     = "Horizon (months)",
    y     = "Cumulative response of hicp_energy_sa_log",
    color = "Date",
    fill  = "Date"
  )

print(p_dates)

ggsave(
  here(
    path_output_graphs_folder,
    "TVLP",
    "date-fixed",
    glue("france-tvlp-oil-shock-hicp-energy-sa-log.png")
  ),
  width = 30,
  height = 20,
  create.dir = TRUE
)


# test LP lin panel ---------------------------------------------------------

df_res_panel <-
  future_pmap_dfr(
  list(
    list_endog,
    list_exog_copper_pct_change_month,
    list_exog_oil_pct_change_month
  ),
  \(endog, exog_copper, exog_oil) {
    res_lp_panel_copper <-
      lp_lin_panel(
        data_set = df_main,
        endog_data = endog,
        cumul_mult = TRUE,
        shock = "LCPCASH_av_real_log_diff",
        diff_shock = FALSE,
        iv_reg = TRUE,
        instrum = vector_instrum_copper,
        panel_model = "within",
        panel_effect = "individual",
        robust_cov = "vcovNW",
        l_exog_data = c(exog_copper, endog),
        lags_exog_data = 12,
        confint = 1.96,
        hor = 48
      )

    res_lp_panel_oil <-
      lp_lin_panel(
        data_set = df_main,
        endog_data = endog,
        cumul_mult = TRUE,
        shock = "CRUDOIL_av_real_log_diff",
        diff_shock = FALSE,
        iv_reg = TRUE,
        instrum = vector_instrum_oil,
        panel_model = "within",
        panel_effect = "individual",
        robust_cov = "vcovNW",
        l_exog_data = c(exog_copper, endog),
        lags_exog_data = 12,
        confint = 1.96,
        hor = 48
      )


    df_res <-
      res_lp_panel_copper |>
      keep_at(\(name) str_starts(name, "^irf")) |>
      map(t) |>
      map(as.numeric) |>
      as_tibble() |>
      rename_with(\(x) str_replace(x, "irf_panel", "res_copper")) |>
      bind_cols(
        res_lp_panel_oil |>
          keep_at(\(name) str_starts(name, "^irf")) |>
          map(t) |>
          map(as.numeric) |>
          as_tibble() |>
          rename_with(\(x) str_replace(x, "irf_panel", "res_oil"))
      ) |>
      mutate(
        h = row_number(),
        endog_var = endog
      )

    return(df_res)
  }
)

df_res_panel |>
  mutate(
    endog_var = factor(endog_var, levels = c("hicp_total_sa_log", "hicp_total_ne_sa_log",
                                             "hicp_industrial_goods_ne_sa_log", "hicp_energy_sa_log"))
  ) |>
  ggplot(aes(x = h)) +
  # Area for CI for copper shock
  geom_ribbon(aes(ymin = res_copper_low, ymax = res_copper_up, fill = "Copper price shock"),
              alpha = 0.2) +
  # Area for CI for oil shock
  geom_ribbon(aes(ymin = res_oil_low, ymax = res_oil_up, fill = "Oil price shock"),
              alpha = 0.2) +
  # Mean IRF for copper shock
  geom_line(aes(y = res_copper_mean, color = "Copper price shock"), linewidth = 1) +
  # Mean IRF for oil shock
  geom_line(aes(y = res_oil_mean, color = "Oil price shock"), linewidth = 1) +
  geom_hline(yintercept = 0, color = "black") +
  scale_color_manual(
    name   = NULL,
    values = c("Copper price shock" = "red", "Oil price shock" = "blue")
  ) +
  scale_fill_manual(
    name   = NULL,
    values = c("Copper price shock" = "red", "Oil price shock" = "blue")
  ) +
  labs(
    y = NULL,
    x = NULL
  ) +
  theme(
    panel.grid      = element_blank(),
    legend.position = "bottom"
  ) +
  facet_wrap(facets = vars(endog_var), ncol = 2, scales = "free")

ggsave(
  here(
    path_output_graphs_folder,
    "lp-lin-panel",
    glue("lp-lin-panel-2SLS.png")
  ),
  width = 30,
  height = 20,
  create.dir = TRUE
)
