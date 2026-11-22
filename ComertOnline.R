# ==============================================================================
# Panel UE27: Comerțul online și determinanții săi (cod corectat)
# ==============================================================================

library(eurostat)
library(dplyr)
library(tidyr)

# ---------- 1. Setări generale ----------
ani <- 2021:2025
ue27 <- c("AT","BE","BG","CY","CZ","DE","DK","EE","EL","ES","FI","FR","HR",
          "HU","IE","IT","LT","LU","LV","MT","NL","PL","PT","RO","SE","SI","SK")

tari_est <- c("BG", "CZ", "EE", "HR", "HU", "LT", "LV", "PL", "RO", "SI", "SK")

# Funcție sigură: descarcă setul complet și filtrează local în R (evită eroarea HTTP 400)
descarca_sigur <- function(id) {
  d <- get_eurostat(id, time_format = "num", cache = FALSE)
  if ("TIME_PERIOD" %in% names(d)) d <- rename(d, time = TIME_PERIOD)
  d %>%
    filter(geo %in% ue27, time %in% ani) %>%
    mutate(an = as.integer(time))
}

# ---------- 2. Descărcarea variabilelor ----------

# Y: Cumpărături online (% indivizi care au comandat în ultimele 12 luni)
dep <- descarca_sigur("isoc_ec_ib20") %>%
  filter(ind_type == "IND_TOTAL", indic_is == "I_BLT12", unit == "PC_IND") %>%
  distinct(geo, an, .keep_all = TRUE) %>%
  select(geo, an, cumpara_online = values)

# X1: PIB pe locuitor (EUR/locuitor)
pib <- descarca_sigur("nama_10_pc") %>%
  filter(unit == "CP_EUR_HAB", na_item == "B1GQ") %>%
  distinct(geo, an, .keep_all = TRUE) %>%
  select(geo, an, pib_loc = values)

# X2: Populația (25-64 ani) cu studii superioare (%)
educ <- descarca_sigur("edat_lfse_03") %>%
  filter(unit == "PC", sex == "T", age == "Y25-64", isced11 == "ED5-8") %>%
  distinct(geo, an, .keep_all = TRUE) %>%
  select(geo, an, studii_sup = values)

# X3: Vârsta mediană a populației
varsta <- descarca_sigur("demo_pjanind") %>%
  filter(indic_de == "MEDAGEPOP") %>%
  distinct(geo, an, .keep_all = TRUE) %>%
  select(geo, an, varsta_mediana = values)

# X4: Gospodării cu acces la internet broadband (% gospodării)
# Folosim isoc_r_broad_h (care conține și datele la nivel de țară NUTS 0)
broadband <- tryCatch({
  descarca_sigur("isoc_r_broad_h") %>%
    filter(unit == "PC_HH") %>%
    distinct(geo, an, .keep_all = TRUE) %>%
    select(geo, an, broadband = values)
}, error = function(e) {
  # Fallback la accesul general la internet la domiciliu (isoc_ci_in_h)
  descarca_sigur("isoc_ci_in_h") %>%
    filter(hhtyp == "TOTAL", unit == "PC_HH") %>%
    distinct(geo, an, .keep_all = TRUE) %>%
    select(geo, an, broadband = values)
})

# ---------- 3. Unirea datelor și crearea variabilelor derivate ----------
panel_final <- dep %>%
  left_join(pib, by = c("geo", "an")) %>%
  left_join(educ, by = c("geo", "an")) %>%
  left_join(varsta, by = c("geo", "an")) %>%
  left_join(broadband, by = c("geo", "an")) %>%
  mutate(
    log_pib_loc = log(pib_loc),
    dummy_est = ifelse(geo %in% tari_est, 1, 0)
  ) %>%
  select(geo, an, cumpara_online, pib_loc, log_pib_loc, studii_sup, varsta_mediana, broadband, dummy_est) %>%
  arrange(geo, an)

# ---------- 4. Diagnostic și Export ----------
cat("\n--- Rezumat valori lipsă (NA) per coloană ---\n")
print(colSums(is.na(panel_final)))

write.csv(panel_final, "panel_comert_online_ue27.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("\nFișier salvat cu succes: panel_comert_online_ue27.csv\n")
