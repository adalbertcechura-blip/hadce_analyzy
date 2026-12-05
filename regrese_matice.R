#Regrese

library(tidyverse)
library(janitor)
library(readxl)
library(vegan)
library(GGally)
library(corrplot)
library(broom)
library(gordi)
library(patchwork)

# 1. PŘÍPRAVA DAT (Zkrácená verze importu z hlavního skriptu) -----------------

env <- read_delim("data/serp_env.csv", delim = ";", locale = locale(encoding = "Windows-1250")) %>% clean_names()
localities <- read_excel("Data/Hadce-lokality-regiony-strucne-nazvy.xlsx") %>% clean_names()
spe <- read_csv("data/spe_merged_covers.csv") %>% 
  clean_names()
serp_spe <- read_excel("Data/hadcovi_specialisti_edit.xlsx")

# Propojení s lokalitami
env <- env %>% 
  left_join(localities, by = c("locality_detail" = "jmeno_od_vojty"))

# 2. VÝPOČET NOVÝCH PROMĚNNÝCH (Circular, Ratio, Specialists) ----------------

env <- env %>%
  mutate(
    # TOC/TN Ratio
    toc_tn = toc / tn,
    #heat load index
    heat_load = (0.339+0.808*cos(deg_lat*pi/180)*cos(inclinatio*pi/180)-0.196*sin(deg_lat*pi/180)*sin(inclinatio*pi/180)-0.482*cos((abs(180-abs(exposition-225)))*pi/180)*sin(inclinatio*pi/180)
  ))

# Výpočet metrik specialistů (kategorie 1 a 2)
spe <- spe %>% # Předpokládáme 'spe' z hadce_analyzy.R (long format s cover_perc_new)
  left_join(serp_spe, by = c("species" = "species_name")) %>%
  group_by(releve_nr) %>%
  summarise(
    richness_all = n_distinct(species),
    # Počty specialistů
    n_spec_oblig = sum(serpentine_affinity == 2, na.rm = TRUE),
    n_spec_facult = sum(serpentine_affinity == 1, na.rm = TRUE),
    n_spec_total = sum(serpentine_affinity %in% c(1, 2), na.rm = TRUE),
    # Pokryvnosti specialistů
    cov_spec_total = sum(cover_perc_new[serpentine_affinity %in% c(1, 2)], na.rm = TRUE),
    # Podíly
    prop_n_spec = n_spec_total / richness_all,
    prop_cov_spec = cov_spec_total / sum(cover_perc_new, na.rm = TRUE)
  )

# Finální dataset pro regrese
env_all <- env %>%
  left_join(spe, by = c("poradi" = "releve_nr"))

write_csv(env_all, "data/env_all.csv") # Uložení pro další analýzy

#===========================================================================
# KORELAČNÍ MATICE A REDUKCE PROMĚNNÝCH -----------------------------------
#===========================================================================

env_all <- read_csv("data/env_all.csv")

# 1. Klimatické proměnné (sloupce 13 až 88)

to.cor <- env[, 13:88]

cor_mat <- round(cor(to.cor, use = "pairwise.complete.obs"), 3)

cor_mat[upper.tri(cor_mat, diag = TRUE)] <- NA

write_csv2(as_tibble(cor_mat, rownames = "variable"), "Data/cor_klima_triangle.csv", na = "")
write_csv2(as_tibble(cor_mat, rownames = "variable"), "Data/cor_klima_matrix.csv")

names(env)


to.cor_soil <- env_all |> select(c((108:118), "toc_tn", "toc", "kond"))

soil_selected <- names(to.cor_soil)

cor_mat <- round(cor(to.cor, use = "pairwise.complete.obs"), 3)

cor_mat[upper.tri(cor_mat, diag = TRUE)] <- NA

write_csv2(as_tibble(cor_mat, rownames = "variable"), "Data/cor_soil_triangle.csv", na = "")
write_csv2(as_tibble(cor_mat, rownames = "variable"), "Data/cor_soil_matrix.csv")
# Výběr proměnných pro regresní modely
clima_selected <- c("bio1_mean_annual_temperature",
                    "bio4_temperature_seasonality",
                    "bio8_mean_temperature_wettest_quarter",
                    "bio12_annual_precipitation",
                    "bio18_precipitation_warmest_quarter",
                    "gsp_growing_season_precipitation"
)

clima_selected_2 <- c("ai_aridity_index",
                     "bio1_mean_annual_temperature",
                     "bio2_mean_diurnal_range",
                     "bio3_isothermality",
                     "bio9_mean_temperature_driest_quarter",
                     "cmi_climate_moisture_index_range",
                     "fcf_frost_change_frequency",
                     "hurs_relative_humidity_range",
                     "lgd_longest_growth_duration",
                     "pet_potential_evapotranspiration_min",
                     "rsds_solar_radiation_mean",
                     "rsds_solar_radiation_min",
                     "rsds_solar_radiation_range")

#===========================================================================
# PCA vybraných klimatických proměnných
#===========================================================================
unique_colours <- unname(palette.colors(n = 30, palette = "Polychrome 36"))

clima_rename <- c(
  AI       = "ai_aridity_index",
  bio1     = "bio1_mean_annual_temperature",
  bio2     = "bio2_mean_diurnal_range",
  bio3     = "bio3_isothermality",
  bio9     = "bio9_mean_temperature_driest_quarter",
  CMI_rng  = "cmi_climate_moisture_index_range",
  FCF      = "fcf_frost_change_frequency",
  HURS_rng   = "hurs_relative_humidity_range",
  LGD      = "lgd_longest_growth_duration",
  PET_min  = "pet_potential_evapotranspiration_min",
  RSDS_mean = "rsds_solar_radiation_mean",
  RSDS_min  = "rsds_solar_radiation_min",
  RSDS_rng  = "rsds_solar_radiation_range"
)

env_clima_clean <- env_all |> 
  drop_na(all_of(unname(clima_rename))) |> 
  mutate(site = as.factor(site), region = as.factor(region))

clima <- env_clima_clean |> 
  select(all_of(clima_rename))

# 2. Výpočet PCA
pca_clima_res <- rda(clima, scale = TRUE)

options(ggrepel.max.overlaps = Inf)

# --- GRAF A: PC1 vs. PC2 ---
g12_clima <- gordi_read(
  m           = pca_clima_res,
  env         = env_clima_clean,
  choices     = c(1, 2),
  scaling     = "species",
  correlation = TRUE
) |> 
  gordi_sites(colour = "region") |>
  gordi_cluster(
    cluster = "region",                      
    spider  = TRUE,
    fill    = "region",
    colour  = "region",
    alpha   = 0.25
  ) |> 
  gordi_cluster(cluster = "site", label = TRUE, hull = FALSE, repel = TRUE, alpha = 0.25) 
  gordi_species(
    label  = TRUE,
    colour = "darkred",
    size   = 3.5,
    repel = TRUE
  )

# --- GRAF B: PC1 vs. PC3 ---
g13_clima <- gordi_read(
  m           = pca_clima_res,
  env         = env_clima_clean,
  choices     = c(1, 3),
  scaling     = "species",
  correlation = TRUE
) |> 
  gordi_sites(colour = "region") |>
  gordi_cluster(
    cluster = "region",
    spider  = TRUE,
    fill    = "region",
    colour  = "region",
    alpha   = 0.25
  ) |> 
  gordi_cluster(cluster = "site", label = TRUE, hull = FALSE, repel = TRUE, alpha = 0.25) 
  gordi_species(
    label  = TRUE,
    repel = TRUE,
    colour = "darkred",
    size   = 3.5
  )

pca_clima <- (g12_clima$plot + labs(title = "PCA climatic: PC1 vs. PC2")) +
(g13_clima$plot + labs(title = "PCA climatic: PC1 vs. PC3")) +
  plot_layout(guides = "collect")

ggsave(pca_clima, filename = "plots/pca_clima.png", width = 12, height = 6, dpi = 300)
#=======================================================================
# PCA vybraných půdních proměnných
#=======================================================================

soil_rename <- c(
  P    = "ppo43_miii",
  Ca   = "ca_miii",
  Mg   = "mg_miii",
  Fe   = "fe_miii",
  Mn   = "mn_miii",
  Cu   = "cu_miii",
  Cr   = "cr_miii",
  Ni   = "ni_miii",
  Co   = "co_miii",
  Al   = "al_miii",
  pH   = "s_ph_h2o",
  TOC_TN   = "toc_tn",
  TOC  = "toc",
  Cond = "kond"
)

env_soil_clean <- env_all |> 
  drop_na(all_of(unname(soil_rename))) |> 
  mutate(site = as.factor(site), region = as.factor(region))

soil <- env_soil_clean |> 
  select(all_of(soil_rename))

# 2. Výpočet PCA
pca_soil_res <- rda(soil, scale = TRUE)

# --- GRAF A: PC1 vs. PC2 ---
g12_soil <- gordi_read(
  m           = pca_soil_res,
  env         = env_soil_clean,
  choices     = c(1, 2),
  scaling     = "species",
  correlation = TRUE
) |> 
  gordi_sites(colour = "site") |>
    gordi_colour(
    what   = "sites",
    values = unique_colours
  ) |>
  gordi_cluster(
    cluster = "region",                      
    spider  = TRUE,
    fill    = "region",
    colour  = "region",
    alpha   = 0.25
  ) |> 
  gordi_species(
    label  = TRUE,
    repel = TRUE,
    colour = "darkred",
    size   = 3.5
  )

# --- GRAF B: PC1 vs. PC3 ---
g13_soil <- gordi_read(
  m           = pca_soil_res,
  env         = env_soil_clean,
  choices     = c(1, 3),
  scaling     = "species",
  correlation = TRUE
) |> 
  gordi_sites(colour = "site") |>
    gordi_colour(
    what   = "sites",
    values = unique_colours
  ) |>
  gordi_cluster(
    cluster = "region",
    spider  = TRUE,
    fill    = "region",
    colour  = "region",
    alpha   = 0.25
  ) |> 
  gordi_species(
    label  = TRUE,
    repel = TRUE,
    colour = "darkred",
    size   = 3.5
  )


pca_soil <- (g12_soil$plot + labs(title = "PCA soil: PC1 vs. PC2")) +
(g13_soil$plot + labs(title = "PCA soil: PC1 vs. PC3")) +
  plot_layout(guides = "collect")

ggsave(pca_soil, filename = "plots/pca_soil.png", width = 12, height = 6, dpi = 300)











# Funkce pro korelační matici
panel.cor <- function(x, y, method= "pearson", digits=2, cex.cor=5, no.col=FALSE) {
  usr <- par("usr"); on.exit(par(usr))
  par(usr = c(0, 1, 0, 1))
  r <- cor(x, y, use = "pairwise.complete.obs", method=method)
  ra <- cor.test(x, y, method=method)$p.value
  txt <- round(r, digits)
  prefix <- ""
  if(ra <= 0.1) prefix <- "."
  if(ra <= 0.05) prefix <- "*"
  if(ra <= 0.01) prefix <- "**"
  if(ra <= 0.001) prefix <- "***"
  
  if(no.col) {
    color <- 1
    if(r < 0) { if(ra <= 0.001) sig <- 4 else sig <- 3 }
    else { if(ra <= 0.001) sig <- 2 else sig <- 1 }
  } else {
    sig <- 1
    if(ra <= 0.001) sig <- 2
    color <- 2
    if(r < 0) color <- 4
  }
  txt <- paste(txt, prefix, sep="\n")
  text(0.5, 0.5, txt, cex = cex.cor, font=sig, col=color)
}

panel.hist <- function(x, no.col=FALSE, cex=10, ...) {
  usr <- par("usr"); on.exit(par(usr))
  par(usr = c(usr[1:2], 0, 1.5) )
  his <- hist(x, plot=FALSE)
  breaks <- his$breaks; nB <- length(breaks)
  y <- his$counts
  y <- y/max(y)
  if(no.col) rect(breaks[-nB], 0, breaks[-1], y, col="gray", ...)
  else rect(breaks[-nB], 0, breaks[-1], y, col="cyan", ...)
}

panel.smooth <- function (x, y, col=par("col"), bg=NA, pch=par("pch"), 
                          cex=5, col.smooth="black", span=2/3, iter=3, ...)  {
  points(x, y, pch=pch, col=col, bg=bg, cex=cex)
  ok <- is.finite(x) & is.finite(y)
  if (any(ok)) 
    lines(stats::lowess(x[ok], y[ok], f=span, iter=iter), col=col.smooth, ...)
}

final_cor <- env_all |> 
  select(
    all_of(clima_selected_2), 
    toc_tn, n_spec_total, cov_spec_total, prop_n_spec, prop_cov_spec, 
    s_ph_h2o, altitude, richness_all, heat_load
  ) |> 
  set_names(c("ai",
    "bio1","bio_2","bio3", "bio09", "cmi", "fcf", "hurs", "lgd", "pet", "rsds_mean", "rsds_min", "rsds_range",
    "toc_tn", "n_spec", "cov_spec", "p_n_spec", "p_cov_spec", 
    "pH", "altitude", "richness", "heat_load"
  ))

png("plots/cor_full.png", width = 8000, height = 8000, res = 300)
pairs(final_cor, 
      lower.panel = panel.smooth, 
      upper.panel = panel.cor, 
      diag.panel  = panel.hist,
      cex.labels  = 3,      # Velikost názvů v diagonále
      label.pos   = 0.5, 
      main        = "Correlation Matrix: Selected Variables")
dev.off()

warnings(50)
