# =============================================================================
# 14_revision_round3.R   (revisión JCP, ronda 3, 2026-12) — Reviewer 3, II.1 y II.2
#   (1) Canales del cambio de la huella. Por la identidad MF = DE + RME_IMP − RME_EXP,
#       la variación anual del MF se parte exactamente en tres contribuciones, en % del
#       MF del año anterior:
#         c_DE  = 100·ΔDE/MF_{t−1}        (extracción doméstica)
#         c_RIM = 100·ΔRME_IMP/MF_{t−1}   (importaciones en RME)
#         c_REX = −100·ΔRME_EXP/MF_{t−1}  (extracción atribuida a exportaciones)
#       Medianas y medias por bloque, años SD frente al resto, 1996–2021 (años en que
#       las identidades de la GMFD cierran exactas).
#   (2) Heterogeneidad dentro de la UE: contenido indirecto de exportaciones e
#       importaciones por país (medianas 1994–2024, Tabla S9) y serie de Irlanda por período.
# Salidas: output/tables/footprint_channels_sd_years.csv
#          output/tables/eu_gap_sign_trade_sides.csv
#          output/tables/ireland_gap_periods.csv
# =============================================================================

suppressMessages(library(tidyverse))

.a <- commandArgs(FALSE); .f <- sub("^--file=", "", .a[grep("^--file=", .a)])
BASE <- if (length(.f)) normalizePath(file.path(dirname(.f), "..")) else normalizePath("..")
PROC <- file.path(BASE, "data/processed")
TABS <- file.path(BASE, "output/tables")

pc <- read_csv(file.path(PROC, "panel_components.csv"), show_col_types = FALSE)

# --- (1) canales -----------------------------------------------------------------
ch <- pc %>% group_by(iso3) %>% arrange(year) %>%
  mutate(mf_id  = DE + RME_IMP - RME_EXP,
         g_mf_id = 100 * (mf_id - lag(mf_id)) / lag(mf_id),
         c_de   = 100 * (DE - lag(DE)) / lag(mf_id),
         c_rim  = 100 * (RME_IMP - lag(RME_IMP)) / lag(mf_id),
         c_rex  = -100 * (RME_EXP - lag(RME_EXP)) / lag(mf_id),
         g_dmc  = 100 * (dmc_mt / lag(dmc_mt) - 1)) %>%
  ungroup() %>%
  filter(!is.na(c_de), !is.na(tapio), year >= 1996, year <= 2021) %>%
  mutate(state = if_else(tapio == "SD", "SD years", "Other years"))

# la identidad cierra: MF publicado = DE + RME_IMP − RME_EXP, y las tres partes suman
stopifnot(max(abs(ch$mf_id / ch$mf_mt - 1)) < 1e-6)
stopifnot(max(abs(ch$g_mf_id - (ch$c_de + ch$c_rim + ch$c_rex))) < 1e-8)

channels <- ch %>% group_by(bloc, state) %>%
  summarise(n = n(),
            across(c(g_mf_id, g_dmc, c_de, c_rim, c_rex),
                   list(median = ~ median(.x), mean = ~ mean(.x))),
            share_rex_negative = 100 * mean(c_rex < 0),
            .groups = "drop") %>%
  rename_with(~ str_replace(.x, "g_mf_id", "g_mf"))
print(as.data.frame(channels), digits = 3)
write_csv(channels, file.path(TABS, "footprint_channels_sd_years.csv"))

# sensibilidad: MERCOSUR sin Uruguay 2014 (MF −54 %)
print(ch %>% filter(bloc == "MERCOSUR", state == "SD years", !(iso3 == "URY" & year == 2014)) %>%
        summarise(n = n(), across(c(g_mf_id, c_de, c_rim, c_rex), list(median = median, mean = mean))) %>%
        as.data.frame(), digits = 3)

# --- (2) heterogeneidad en la UE ---------------------------------------------------
# Lados del comercio por país: las medianas 1994–2024 de la Tabla S9
# (gap_decomposition_country.csv, de 07_decomposition_global.R), ordenadas por el
# contenido indirecto de las exportaciones, (RME_EX − EX)/MF.
sides <- read_csv(file.path(TABS, "gap_decomposition_country.csv"), show_col_types = FALSE) %>%
  filter(bloc == "EU") %>% arrange(desc(ind_exp_med)) %>%
  mutate(rank_ind_exp = row_number(), negative_gap = gap_med < 0) %>%
  select(iso3, country, gap_med, ind_exp_med, ind_imp_med, rtb_med, ptb_med, rank_ind_exp, negative_gap)
print(as.data.frame(sides), digits = 3)
write_csv(sides, file.path(TABS, "eu_gap_sign_trade_sides.csv"))
print(sides %>% group_by(top5 = rank_ind_exp <= 5) %>%
        summarise(n = n(), exp_min = min(ind_exp_med), exp_max = max(ind_exp_med),
                  imp_min = min(ind_imp_med), imp_max = max(ind_imp_med),
                  n_negative = sum(negative_gap)) %>% as.data.frame(), digits = 3)
# los cinco de mayor contenido indirecto de exportaciones son los cinco de gap negativo
# (Malta, sexto país de mediana negativa, tiene un gap prácticamente nulo)
stopifnot(all(sides$negative_gap[1:5]), sum(sides$negative_gap) == 6)

# Irlanda: el signo cambia en 2015–2016 (panel 1995–2024)
irl <- pc %>% filter(iso3 == "IRL") %>%
  mutate(period = case_when(year <= 2014 ~ "1995-2014", year == 2015 ~ "2015",
                            TRUE ~ "2016-2024")) %>%
  group_by(period) %>%
  summarise(n = n(), gap_med = median(gap_rel), gap_min = min(gap_rel), gap_max = max(gap_rel),
            ind_imp_med = median(ind_imp_sh), ind_exp_med = median(ind_exp_sh),
            rtb_med = median(rtb_sh), ptb_med = median(ptb_sh), .groups = "drop")
print(as.data.frame(irl), digits = 3)
write_csv(irl, file.path(TABS, "ireland_gap_periods.csv"))

# --- (3) canales por estado de Tapio: ¿el canal exportador explica toda caída? ------
# En los años de desacople recesivo (RD) la huella también cae, pero con el PIB en baja.
# Si el gap se profundiza igual sin que opere el canal exportador, la asimetría no es
# sólo cuestión de atribución a exportaciones: donde DMC > MF, una caída de la absorción
# interna baja la huella en mayor proporción que el DMC.
by_state <- ch %>% group_by(bloc, tapio) %>%
  summarise(n = n(), across(c(g_mf_id, g_dmc, c_de, c_rim, c_rex), median), .groups = "drop") %>%
  rename(g_mf = g_mf_id)
print(as.data.frame(by_state), digits = 3)
write_csv(by_state, file.path(TABS, "footprint_channels_by_state.csv"))

# Los cinco miembros de la UE con gap negativo, años SD: ¿se parecen a MERCOSUR?
neg5 <- sides$iso3[1:5]
eu_neg5 <- pc %>% group_by(iso3) %>% arrange(year) %>%
  mutate(g_de = 100 * (DE / lag(DE) - 1), g_rex = 100 * (RME_EXP / lag(RME_EXP) - 1)) %>% ungroup() %>%
  inner_join(ch %>% select(iso3, year, g_mf_id, g_dmc, c_de, c_rim, c_rex), by = c("iso3", "year")) %>%
  filter(iso3 %in% neg5, tapio == "SD") %>%
  summarise(n = n(), across(c(g_mf_id, g_dmc, g_de, g_rex, c_de, c_rim, c_rex), median),
            share_rex_up = 100 * mean(g_rex > 0))
print(as.data.frame(eu_neg5), digits = 3)
write_csv(eu_neg5, file.path(TABS, "eu_negative_gap_sd_years.csv"))

# Irlanda año por año alrededor de 2015 (PIB +25 % ese año)
irl_y <- pc %>% filter(iso3 == "IRL", year >= 2012, year <= 2019) %>%
  transmute(year, gap_rel, g_gdp_pct = 100 * g_gdp, RME_IMP, IMP, RME_EXP, EXP, DE, mf_mt, dmc_mt)
print(as.data.frame(irl_y), digits = 4)
write_csv(irl_y, file.path(TABS, "ireland_2012_2019.csv"))

cat("14_revision_round3.R completado.\n")
