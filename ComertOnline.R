library(eurostat)
library(tidyverse)

# Definirea intervalului de ani
ani_selectati <- 2020:2025

ue27 <- c("AT","BE","BG","CY","CZ","DE","DK","EE","EL","ES","FI","FR","HR",
          "HU","IE","IT","LT","LU","LV","MT","NL","PL","PT","RO","SE","SI","SK")
tari_est <- c("BG", "CZ", "EE", "HR", "HU", "LT", "LV", "PL", "RO", "SI", "SK")

# Dicționar cu denumirea țărilor în română
nume_tari_ro <- c(
  AT = "Austria", BE = "Belgia", BG = "Bulgaria", CY = "Cipru",
  CZ = "Cehia", DE = "Germania", DK = "Danemarca", EE = "Estonia",
  EL = "Grecia", ES = "Spania", FI = "Finlanda", FR = "Franța",
  HR = "Croația", HU = "Ungaria", IE = "Irlanda", IT = "Italia",
  LT = "Lituania", LU = "Luxemburg", LV = "Letonia", MT = "Malta",
  NL = "Țările de Jos", PL = "Polonia", PT = "Portugalia", RO = "România",
  SE = "Suedia", SI = "Slovenia", SK = "Slovacia"
)

# Descărcarea dicționarului oficial Eurostat pentru denumirea regiunilor NUTS 2
dic_regiuni <- get_eurostat_dic("geo") %>%
  rename(geo = code_name, nume_regiune = full_name)

# Funcție pentru descărcare și filtrare (2020-2025)
descarca_nuts2 <- function(id) {
  d <- get_eurostat(id, time_format = "num", cache = FALSE)
  if ("TIME_PERIOD" %in% names(d)) d <- rename(d, time = TIME_PERIOD)
  
  d %>%
    mutate(
      an = as.integer(time),
      tara = substr(geo, 1, 2)
    ) %>%
    filter(
      tara %in% ue27,
      nchar(geo) == 4,       # Păstrează strict nivelul regional NUTS 2
      !grepl("ZZ$", geo),    # Exclude regiunile Extra-Regio
      an %in% ani_selectati
    )
}

# 1. Cumpărături online (% indivizi)
dep <- descarca_nuts2("isoc_r_blt12_i") %>%
  filter(indic_is == "I_BLT12", unit == "PC_IND") %>%
  distinct(geo, an, .keep_all = TRUE) %>%
  select(geo, tara, an, cumpara_online = values)

# 2. PIB regional pe locuitor (EUR/locuitor)
pib <- descarca_nuts2("nama_10r_2gdp") %>%
  filter(unit == "EUR_HAB") %>%
  distinct(geo, an, .keep_all = TRUE) %>%
  select(geo, an, pib_loc = values)

# 3. Populația (25-64 ani) cu studii superioare (%)
educ <- descarca_nuts2("edat_lfse_04") %>%
  filter(unit == "PC", sex == "T", age == "Y25-64", isced11 == "ED5-8") %>%
  distinct(geo, an, .keep_all = TRUE) %>%
  select(geo, an, studii_sup = values)

# 4. Categorii de vârstă la nivel regional (% din populația totală)
varsta_grupe <- descarca_nuts2("demo_r_pjanind2") %>%
  filter(indic_de %in% c("PC_Y15_24", "PC_Y25_49", "PC_Y50_64", "PC_Y65_MAX")) %>%
  distinct(geo, an, indic_de, .keep_all = TRUE) %>%
  select(geo, an, indic_de, values) %>%
  pivot_wider(names_from = indic_de, values_from = values) %>%
  rename(
    pondere_15_24 = PC_Y15_24,
    pondere_25_49 = PC_Y25_49,
    pondere_50_64 = PC_Y50_64,
    pondere_65_plus = PC_Y65_MAX
  )

# 5. Gospodării cu acces la internet acasă (%)
internet <- descarca_nuts2("isoc_r_iacc_h") %>%
  filter(unit == "PC_HH") %>%
  distinct(geo, an, .keep_all = TRUE) %>%
  select(geo, an, acces_internet = values)

# Unirea datelor + atașarea numelor de țară și regiune
df_tabel <- dep %>%
  inner_join(pib, by = c("geo", "an")) %>%
  inner_join(educ, by = c("geo", "an")) %>%
  inner_join(varsta_grupe, by = c("geo", "an")) %>%
  inner_join(internet, by = c("geo", "an")) %>%
  left_join(dic_regiuni, by = "geo") %>%
  mutate(
    nume_tara = nume_tari_ro[tara],
    log_pib_loc = log(pib_loc),
    dummy_est = ifelse(tara %in% tari_est, 1, 0)
  ) %>%
  select(
    geo, nume_regiune, tara, nume_tara, an,
    cumpara_online, pib_loc, log_pib_loc, studii_sup,
    pondere_15_24, pondere_25_49, pondere_50_64, pondere_65_plus,
    acces_internet, dummy_est
  ) %>%
  drop_na(cumpara_online:dummy_est) %>%
  arrange(geo, an)

# 6. Salvarea automată a rezultatelor

# Instalarea pachetului necesar pentru formatul XLS (o singură dată)
if (!requireNamespace("WriteXLS", quietly = TRUE)) {
  install.packages("WriteXLS")
}

# Salvare CSV (compatibil cu Excel, separator ;)
write.csv2(
  df_tabel,
  file = "comert_online.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# Salvare Excel în format XLS
WriteXLS::WriteXLS(
  "df_tabel",
  ExcelFileName = "comert_online.xls",
  row.names = FALSE
)

# Afișarea numărului de observații
print(table(df_tabel$an))
cat("Număr total de observații:", nrow(df_tabel), "\n")

# Confirmarea salvării fișierelor
cat("\nFișierele au fost salvate în directorul:\n")
cat(getwd(), "\n")
cat("\n- comert_online.csv\n")
cat("- comert_online.xls\n")

# 1. Încărcarea datelor
df <- read.csv("df_tabel.csv")

# 2. Filtrarea eșantionului transversal pentru anul 2024
df_2024 <- subset(df, an == 2024)

# Verificare dimensiune eșantion (190 regiuni, 25 țări, fără NA)
cat("Observații 2024:", nrow(df_2024), "\n")
cat("Număr de țări:", length(unique(df_2024$tara)), "\n")
cat("Valori lipsă (NA):", sum(is.na(df_2024)), "\n\n")

# 3. Statistici descriptive (medie, min, max) pentru variabilele cheie
vars <- c("cumpara_online", "pib_loc", "studii_sup", "acces_internet")

rezumat <- data.frame(
  Variabila = vars,
  Medie     = sapply(df_2024[vars], function(x) round(mean(x), 2)),
  Min       = sapply(df_2024[vars], function(x) round(min(x), 2)),
  Max       = sapply(df_2024[vars], function(x) round(max(x), 2)),
  row.names = NULL
)

print(rezumat)

# 4. Structura geografică: Vest (0)/ Est (1)
cat("\nDistribuție dummy_est (0 = Vest/Rest UE, 1 = Est):\n")
print(table(df_2024$dummy_est))

# 5. Media cumpărăturilor online.
cat("\nMedia cumpara_online pe regiuni (0 vs. 1):\n")
print(round(tapply(df_2024$cumpara_online, df_2024$dummy_est, mean), 2))
