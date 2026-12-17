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
df_2024 <- subset(df_tabel, an == 2024)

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


# CERINȚA 2: ANALIZA EXPLORATORIE A DATELOR (EDA) - ANUL 2024 (CROSS-SECTION)

# 2.b. STATISTICI DESCRIPTIVE COMPLETE

vars_numerice <- c(
  "cumpara_online", "pib_loc", "log_pib_loc", "studii_sup",
  "acces_internet", "pondere_15_24", "pondere_25_49",
  "pondere_50_64", "pondere_65_plus"
)

stat_desc <- describe(df_2024[, vars_numerice]) %>%
  select(n, mean, sd, median, min, max, skew, kurtosis) %>%
  round(2)

print(stat_desc)

# Comparație Est (1) vs. Vest (0)
df_2024 %>%
  group_by(dummy_est) %>%
  summarise(
    nr_regiuni = n(),
    medie_online = round(mean(cumpara_online), 2),
    mediana_online = round(median(cumpara_online), 2),
    medie_pib = round(mean(pib_loc), 0),
    medie_studii = round(mean(studii_sup), 2),
    medie_internet = round(mean(acces_internet), 2)
  ) %>%
  print()

# 2.b. ANALIZE GRAFICE (DISTRIBUȚII ȘI CORELAȚII)

# Grafic 1: Justificarea logaritmării PIB-ului (asimetrie dreapta vs. normalizare)
g_pib <- ggplot(df_2024, aes(x = pib_loc)) +
  geom_histogram(aes(y = after_stat(density)), bins = 25, fill = "#2c7fb8", alpha = 0.7) +
  geom_density(color = "#d95f02", linewidth = 1) +
  labs(title = "Distribuția PIB/locuitor (EUR)", x = "PIB/locuitor", y = "Densitate") +
  theme_minimal()

g_log_pib <- ggplot(df_2024, aes(x = log_pib_loc)) +
  geom_histogram(aes(y = after_stat(density)), bins = 25, fill = "#41ab5d", alpha = 0.7) +
  geom_density(color = "#d95f02", linewidth = 1) +
  labs(title = "Distribuția ln(PIB/locuitor)", x = "ln(PIB/locuitor)", y = "Densitate") +
  theme_minimal()

g_pib + g_log_pib  # Afișează cele două grafice side-by-side

# Grafic 2: Boxplot decalaj Est vs. Vest la cumpărături online
ggplot(df_2024, aes(x = factor(dummy_est, labels = c("Vest / Rest UE", "Europa de Est")),
                    y = cumpara_online, fill = factor(dummy_est))) +
  geom_boxplot(alpha = 0.75, show.legend = FALSE) +
  geom_jitter(width = 0.15, alpha = 0.4, show.legend = FALSE) +
  scale_fill_manual(values = c("#2b8cbe", "#e34a33")) +
  labs(
    title = "Decalajul Est–Vest în adopția comerțului electronic (2024)",
    x = "Regiune geografică",
    y = "Indivizi care cumpără online (%)"
  ) +
  theme_minimal()

# Grafic 3: Matricea de corelații (Heatmap)
mat_cor <- cor(df_2024[, vars_numerice], use = "complete.obs")
corrplot(
  mat_cor,
  method = "color",
  type = "upper",
  addCoef.col = "black",
  number.cex = 0.75,
  tl.col = "black",
  tl.srt = 45,
  col = colorRampPalette(c("#d73027", "#f7f7f7", "#1a9850"))(200),
  title = "Matricea de corelații (Regiuni NUTS 2, 2024)",
  mar = c(0, 0, 2, 0)
)

# Grafic 4: Scatter plots (Y vs. principalii predictori, colorat după Est/Vest)
g1 <- ggplot(df_2024, aes(x = log_pib_loc, y = cumpara_online, color = factor(dummy_est))) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "black", linetype = "dashed") +
  scale_color_manual(values = c("#2b8cbe", "#e34a33"), labels = c("Vest", "Est"), name = "Regiune") +
  labs(title = "Online vs. ln(PIB/loc)", x = "ln(PIB/loc)", y = "Cumpără online (%)") +
  theme_minimal()

g2 <- ggplot(df_2024, aes(x = studii_sup, y = cumpara_online, color = factor(dummy_est))) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "black", linetype = "dashed") +
  scale_color_manual(values = c("#2b8cbe", "#e34a33"), labels = c("Vest", "Est"), name = "Regiune") +
  labs(title = "Online vs. Studii superioare", x = "Studii superioare (%)", y = "") +
  theme_minimal()

g3 <- ggplot(df_2024, aes(x = acces_internet, y = cumpara_online, color = factor(dummy_est))) +
  geom_point(alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "black", linetype = "dashed") +
  scale_color_manual(values = c("#2b8cbe", "#e34a33"), labels = c("Vest", "Est"), name = "Regiune") +
  labs(title = "Online vs. Acces internet", x = "Acces internet (%)", y = "") +
  theme_minimal()

(g1 | g2 | g3) + plot_layout(guides = "collect")

# 2.d. ÎMPĂRȚIREA STRATIFICATĂ ÎN TRAIN (80%) ȘI TEST (20%)

set.seed(123)  # Obligatoriu pentru reproductibilitate

# Stratificare după dummy_est ca proporția Est/Vest să fie identică în Train și Test
idx_train <- createDataPartition(df_2024$dummy_est, p = 0.80, list = FALSE)

train_data <- df_2024[idx_train, ]
test_data  <- df_2024[-idx_train, ]

cat("\nDimensiune Train:", nrow(train_data), "| Dimensiune Test:", nrow(test_data), "\n")
cat("Proporție Est în Train:", round(mean(train_data$dummy_est) * 100, 1), "%\n")
cat("Proporție Est în Test: ", round(mean(test_data$dummy_est) * 100, 1), "%\n")

# 2.e. CLUSTERING K-MEANS 
# Standardizare variabile cheie (medie 0, abatere standard 1)
vars_cluster <- df_2024 %>%
  select(cumpara_online, log_pib_loc, studii_sup, acces_internet, pondere_65_plus) %>%
  scale()

set.seed(123)
km_res <- kmeans(vars_cluster, centers = 3, nstart = 25)

# Adăugăm clusterul în tabel și calculăm mediile pe fiecare cluster
df_2024$cluster <- factor(km_res$cluster)

df_2024 %>%
  group_by(cluster) %>%
  summarise(
    nr_regiuni = n(),
    online_med = round(mean(cumpara_online), 1),
    pib_med = round(mean(pib_loc), 0),
    studii_med = round(mean(studii_sup), 1),
    internet_med = round(mean(acces_internet), 1),
    pondere_est = round(mean(dummy_est) * 100, 1)
  ) %>%
  print()

# Vizualizare clustere (proiecție PCA pe primele 2 componente)
fviz_cluster(
  km_res,
  data = vars_cluster,
  geom = "point",
  ellipse.type = "convex",
  palette = "jco",
  ggtheme = theme_minimal(),
  main = "Gruparea regiunilor NUTS 2 (K-Means, k = 3, anul 2024)"
)
  #CERINȚA 3: MODELARE ECONOMETRICĂ CLASICĂ

# PUNCTUL 3.a: CONSTRUIREA MODELELOR DE REGRESIE MULTIPLĂ (pe train_data)
# ==============================================================================

# Instalare pachet stargazer pentru tabelul comparativ
#if (!requireNamespace("stargazer", quietly = TRUE)) install.packages("stargazer")
library(stargazer)

# Model 1: Modelul de bază (lin-log cu determinanții principali)
m1 <- lm(cumpara_online ~ log_pib_loc + studii_sup + acces_internet + dummy_est, 
         data = train_data)

# Model 2: Modelul extins (adăugăm structura demografică: 25-49 ani și 65+ ani)
m2 <- lm(cumpara_online ~ log_pib_loc + studii_sup + acces_internet + dummy_est + 
           pondere_25_49 + pondere_65_plus, 
         data = train_data)

# Model 3: Model cu termen de interacțiune (PIB x Regiune Est/Vest)
m3 <- lm(cumpara_online ~ log_pib_loc * dummy_est + studii_sup + acces_internet + 
           pondere_25_49 + pondere_65_plus, 
         data = train_data)

# Model 4: Model rafinat (eliminăm variabila nesemnificativă pondere_65_plus, p = 0.159)
m4 <- lm(cumpara_online ~ log_pib_loc + studii_sup + acces_internet + 
           dummy_est + pondere_25_49, data = train_data)

# Afișarea tabelului comparativ în consolă
stargazer(m1, m2, m3, m4, 
          type = "text",
          title = "Modele de regresie multiplă - Determinanții comerțului online (Train, 2024)",
          dep.var.labels = "Cumpără online (%)",
          column.labels = c("M1 (Bază)", "M2 (Demografic)", "M3 (Interacțiune)", "M4 (Rafinat)"))

# Afișarea rezumatului detaliat pentru modelul rafinat (m4)
summary(m4)                 
