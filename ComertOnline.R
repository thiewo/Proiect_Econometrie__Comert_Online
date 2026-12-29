# Instalarea automată a pachetelor de bază (pentru reproductibilitate)
pachete_baza <- c("eurostat", "tidyverse", "writexl")
de_instalat_baza <- pachete_baza[!(pachete_baza %in% installed.packages()[, "Package"])]
if (length(de_instalat_baza)) install.packages(de_instalat_baza)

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

if (!file.exists("df_tabel.csv")) {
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

# Salvare CSV standard (separator virgulă, compatibil direct cu read.csv)
write.csv(
  df_tabel,
  file = "df_tabel.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# Salvare Excel în format XLSX (fără dependențe externe precum Perl)
writexl::write_xlsx(
  df_tabel,
  path = "comert_online.xlsx"
)

# Afișarea numărului de observații
print(table(df_tabel$an))
cat("Număr total de observații:", nrow(df_tabel), "\n")

# Confirmarea salvării fișierelor
cat("\nFișierele au fost salvate în directorul:\n")
cat(getwd(), "\n")
cat("\n- df_tabel.csv\n")
cat("- comert_online.xlsx\n")
}

# 1. Încărcarea datelor
df_tabel <- read.csv("df_tabel.csv", fileEncoding = "UTF-8")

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

# 5. Media cumpărăturilor online
cat("\nMedia cumpara_online pe regiuni (0 vs. 1):\n")
print(round(tapply(df_2024$cumpara_online, df_2024$dummy_est, mean), 2))


# ==============================================================================
# CERINȚA 2: ANALIZA EXPLORATORIE A DATELOR (EDA) - ANUL 2024 (CROSS-SECTION)
# ==============================================================================

pachete <- c("psych", "corrplot", "caret", "patchwork", "factoextra")
de_instalat <- pachete[!(pachete %in% installed.packages()[, "Package"])]
if (length(de_instalat)) install.packages(de_instalat)

library(psych)
library(corrplot)
library(caret)
library(patchwork)
library(factoextra)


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


# ==============================================================================
# CERINȚA 3: MODELARE ECONOMETRICĂ CLASICĂ
# ==============================================================================

# Instalarea și încărcarea pachetelor pentru modelare econometrică
pachete_econ <- c("stargazer", "car", "lmtest", "sandwich", "tseries")
de_instalat_econ <- pachete_econ[!(pachete_econ %in% installed.packages()[, "Package"])]
if (length(de_instalat_econ)) install.packages(de_instalat_econ)

# PUNCTUL 3.a: CONSTRUIREA MODELELOR DE REGRESIE MULTIPLĂ (pe train_data)
# ==============================================================================

# Instalare pachet stargazer pentru tabelul comparativ
#if (!requireNamespace("stargazer", quietly = TRUE)) install.packages("stargazer")
library(stargazer)

# Model 1: Modelul de bază (lin-log cu determinanții principali)
m1 <- lm(cumpara_online ~ log_pib_loc + studii_sup + acces_internet + dummy_est, 
         data = train_data)

# Afișarea rezumatului detaliat pentru modelul de bază(m1)
summary(m1)
                     
# Model 2: Modelul extins (adăugăm structura demografică: 25-49 ani și 65+ ani)
m2 <- lm(cumpara_online ~ log_pib_loc + studii_sup + acces_internet + dummy_est + 
           pondere_25_49 + pondere_65_plus, 
         data = train_data)

# Afișarea rezumatului detaliat pentru modelul extins (m2)
summary(m2)                   

# Model 3: Model cu termen de interacțiune (PIB x Regiune Est/Vest)
m3 <- lm(cumpara_online ~ log_pib_loc * dummy_est + studii_sup + acces_internet + 
           pondere_25_49 + pondere_65_plus, 
         data = train_data)

# Afișarea rezumatului detaliat pentru modelul cu termen de interacțiune(m3)
summary(m3)
                   
# Model 4: Model rafinat (eliminăm variabila nesemnificativă pondere_65_plus, p = 0.161)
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

# Afișarea intervalelor de încredere pentru datele modelului rafinat (m4)
confint(m4)
                     
# ==============================================================================
# PUNCTUL 3.b: VALIDITATEA MODELULUI, IPOTEZELE CLASICE, CORECȚII ȘI MODEL OPTIM
# ==============================================================================

library(car)       # pentru vif() și linearHypothesis() (Curs 6 & 7)
library(lmtest)    # pentru bptest(), resettest(), coeftest() (Curs 5 & 7)
library(sandwich)  # pentru vcovHC() - erori standard robuste (Curs 5)
library(tseries)   # pentru jarque.bera.test() (Curs 5)

# 1. Test F pentru restricția pondere_65_plus = 0 (comparare M2 vs M4)
anova(m4, m2)

# 2. Verificarea multicoliniarității (Ipoteza I7 - Curs 6)
vif_m2 <- vif(m2)
vif_m4 <- vif(m4)
cat("\n--- VIF Model 2 ---\n"); print(round(vif_m2, 2))
cat("\n--- VIF Model 4 ---\n"); print(round(vif_m4, 2))

# 3. Verificarea normalității erorilor (Ipoteza I6 - Curs 5)
cat("\n--- Teste de normalitate (M4) ---\n")
print(shapiro.test(residuals(m4)))
print(jarque.bera.test(residuals(m4)))

# Histograma și Q-Q plot pentru reziduurile lui M4
par(mfrow = c(1, 2))
hist(residuals(m4), breaks = 15, col = "#2c7fb8", main = "Histograma reziduurilor (M4)", xlab = "Reziduuri")
qqnorm(residuals(m4), main = "Normal Q-Q Plot (M4)"); qqline(residuals(m4), col = "red", lwd = 2)
par(mfrow = c(1, 1))

# 4. Verificarea homoscedasticității (Ipoteza I3 - Curs 5)
cat("\n--- Test Breusch-Pagan (M4) ---\n")
print(bptest(m4))

# Testul White (forma alternativă cu y_hat și y_hat^2, Curs 5 slide 15)
cat("\n--- Test White alternativ (M4) ---\n")
print(bptest(m4, ~ y_hat + I(y_hat^2), data = data.frame(y_hat = fitted(m4))))

# Grafic reziduuri vs valori ajustate (metoda grafică - Curs 5)
plot(fitted(m4), residuals(m4),
     main = "Reziduuri vs. Valori ajustate (M4)",
     xlab = "Valori ajustate (y_hat)", ylab = "Reziduuri", pch = 19, col = "#2b8cbe")
abline(h = 0, col = "red", lty = 2, lwd = 2)

# 5. Verificarea specificării formei funcționale - Testul Ramsey RESET (Ipoteza I1 - Curs 7)
cat("\n--- Test Ramsey RESET (M4) ---\n")
print(resettest(m4))

# 6. Verificarea punctelor influente - Distanța Cook (prag 4/n - Curs 5 & 13)
# Notă: Fiind date transversale, nu se testează autocorelarea temporală (DW/BG - Curs 6)
cook_m4 <- cooks.distance(m4)
prag_cook <- 4 / nrow(train_data)
cat("\n--- Puncte influente în M4 (Cook > 4/n =", round(prag_cook, 4), ") ---\n")
obs_influente <- train_data[cook_m4 > prag_cook, c("geo", "nume_regiune", "nume_tara", "cumpara_online")]
obs_influente$Cook <- round(cook_m4[cook_m4 > prag_cook], 4)
print(obs_influente[order(-obs_influente$Cook), ])

# 7. Corecția pentru heteroscedasticitate: Erori standard robuste HC1 (Curs 5, slide 29)
cat("\n--- Coeficienți M4 cu erori standard robuste (White/HC1) ---\n")
m4_robust <- coeftest(m4, vcov = vcovHC(m4, type = "HC1"))
print(m4_robust)

# 8. Compararea criteriilor econometrice pentru alegerea modelului optim (AIC, BIC, R2 adj)
criterii <- data.frame(
  Model = c("M1 (Bază)", "M2 (Demografic)", "M3 (Interacțiune)", "M4 (Rafinat)"),
  R2 = round(c(summary(m1)$r.squared, summary(m2)$r.squared, summary(m3)$r.squared, summary(m4)$r.squared), 4),
  R2_adj = round(c(summary(m1)$adj.r.squared, summary(m2)$adj.r.squared, summary(m3)$adj.r.squared, summary(m4)$adj.r.squared), 4),
  AIC = round(c(AIC(m1), AIC(m2), AIC(m3), AIC(m4)), 2),
  BIC = round(c(BIC(m1), BIC(m2), BIC(m3), BIC(m4)), 2),
  RSE = round(c(summary(m1)$sigma, summary(m2)$sigma, summary(m3)$sigma, summary(m4)$sigma), 3)       
)
cat("\n--- Comparație criterii econometrice ---\n")
print(criterii)


# ==============================================================================
# PUNCTUL 3.c: EVALUAREA CAPACITĂȚII PREDICTIVE ÎN AFARA EȘANTIONULUI (TEST DATA)
# ==============================================================================

eval_predictie <- function(model, test_df, nume_model) {
  y_real <- test_df$cumpara_online
  y_estimat <- predict(model, newdata = test_df)
  
  n_test <- length(y_real)
  k <- length(coef(model)) - 1  # numărul de regresori
  
  rmse <- sqrt(mean((y_real - y_estimat)^2))
  mae  <- mean(abs(y_real - y_estimat))
  mape <- mean(abs((y_real - y_estimat) / y_real)) * 100
  
  sse_test <- sum((y_real - y_estimat)^2)
  sst_test <- sum((y_real - mean(y_real))^2)
  r2_test  <- 1 - (sse_test / sst_test)
  r2_adj_test <- 1 - ((1 - r2_test) * (n_test - 1) / (n_test - k - 1))
  
  data.frame(
    Model = nume_model,
    RMSE = round(rmse, 3),
    MAE = round(mae, 3),
    MAPE_proc = round(mape, 2),
    R2_test = round(r2_test, 4),
    R2_adj_test = round(r2_adj_test, 4)
  )
}

rezultate_test <- rbind(
  eval_predictie(m1, test_data, "M1 (Bază)"),
  eval_predictie(m2, test_data, "M2 (Demografic)"),
  eval_predictie(m3, test_data, "M3 (Interacțiune)"),
  eval_predictie(m4, test_data, "M4 (Rafinat - Optim)")
)

cat("\n--- Performanța predictivă pe setul de testare (n = 38 regiuni) ---\n")
print(rezultate_test)


# ==============================================================================
# CERINȚA 4: EXTINDEREA MODELULUI ȘI SCENARII DE PROGNOZĂ
# ==============================================================================

# PUNCTUL 4.a: EXTINDEREA MODELULUI (LOG-LOG, POLINOMIAL, DUMMY & INTERACȚIUNE)
# ==============================================================================

# 1. Modelul LOG-LOG / MIXT (Cursul 7: elasticitate pe PIB, efecte procentuale pe restul)
# Logaritmăm variabila dependentă (cumpara_online); procentele și dummy rămân în niveluri (Curs 7)
m_loglog <- lm(log(cumpara_online) ~ log_pib_loc + studii_sup + acces_internet + 
                 dummy_est + pondere_25_49, data = train_data)

cat("\n--- 1. Rezumat Model LOG-LOG (elasticitate PIB & efecte procentuale) ---\n")
print(summary(m_loglog))
cat("Efect procentual exact dummy_est în m_loglog: +",
    round(100 * (exp(coef(m_loglog)["dummy_est"]) - 1), 2), "%\n", sep = "")

# Centrarea acces_internet față de media din train_data (Curs 7 & 13: elimină VIF structural
# în modelul polinomial și face dummy_est interpretabil la media accesului la internet)
medie_net <- mean(train_data$acces_internet)
train_data$acces_internet_c <- train_data$acces_internet - medie_net
test_data$acces_internet_c  <- test_data$acces_internet - medie_net

# 2. Modelul POLINOMIAL / PARABOLIC (Cursul 7: testare efecte neliniare / saturație)
# Adăugăm termenul pătratic centrat I(acces_internet_c^2) pe structura lui M4
m_poli <- lm(cumpara_online ~ log_pib_loc + studii_sup + acces_internet_c + 
               I(acces_internet_c^2) + dummy_est + pondere_25_49, data = train_data)

cat("\n--- 2. Rezumat Model POLINOMIAL centrat (cu acces_internet_c^2) ---\n")
print(summary(m_poli))
cat("VIF Model Polinomial centrat:\n")
print(round(vif(m_poli), 2))
cat("Test F comun (acces_internet_c și termen pătratic):\n")
print(linearHypothesis(m_poli, c("acces_internet_c = 0", "I(acces_internet_c^2) = 0")))

# 3. Modelul EXTINS cu interacțiune (acces_internet_c * dummy_est)
# Testează dacă accesul la internet are o pantă diferită în Est față de Vest (Test Chow - Curs 7)
m_ext <- lm(cumpara_online ~ log_pib_loc + studii_sup + acces_internet_c * dummy_est + 
              pondere_25_49, data = train_data)

cat("\n--- 3. Rezumat Model EXTINS centrat (acces_internet_c * dummy_est) ---\n")
print(summary(m_ext))
cat("Test F comun (Chow: diferență de intercept și pantă Est vs. Vest):\n")
print(linearHypothesis(m_ext, c("dummy_est = 0", "acces_internet_c:dummy_est = 0")))


# ==============================================================================
# PUNCTUL 4.b: BENEFICIILE TRANSFORMĂRILOR ȘI SCENARII DE PROGNOZĂ
# ==============================================================================

# 1. Compararea capacității predictive pe setul de testare (n = 38 regiuni)
# Notă (Curs 7): R2 din summary() nu se compară direct între Y și ln(Y); evaluăm toate modelele pe scara originală (%)
eval_ext <- function(model, test_df, nume_model, este_log = FALSE) {
  y_real <- test_df$cumpara_online
  y_estimat <- predict(model, newdata = test_df)
  
  if (este_log) {
    y_estimat <- exp(y_estimat)  # revenire din ln(Y) în Y (%)
  }
  
  n_test <- length(y_real)
  k <- length(coef(model)) - 1
  
  rmse <- sqrt(mean((y_real - y_estimat)^2))
  mae  <- mean(abs(y_real - y_estimat))
  mape <- mean(abs((y_real - y_estimat) / y_real)) * 100
  
  sse <- sum((y_real - y_estimat)^2)
  sst <- sum((y_real - mean(y_real))^2)
  r2_test <- 1 - (sse / sst)
  r2_adj_test <- 1 - ((1 - r2_test) * (n_test - 1) / (n_test - k - 1))
  
  data.frame(
    Model = nume_model,
    RMSE = round(rmse, 3),
    MAE = round(mae, 3),
    MAPE_proc = round(mape, 2),
    R2_test = round(r2_test, 4),
    R2_adj_test = round(r2_adj_test, 4)
  )
}

comparatie_4b <- rbind(
  eval_ext(m4, test_data, "M4 (Lin-Log Optim)", este_log = FALSE),
  eval_ext(m_loglog, test_data, "M_loglog (Log-Log/Mixt)", este_log = TRUE),
  eval_ext(m_poli, test_data, "M_poli (Pătratic)", este_log = FALSE),
  eval_ext(m_ext, test_data, "M_ext (Interacțiune)", este_log = FALSE)
)

cat("\n--- 1. Comparația predictivă pe setul de testare (scara originală %) ---\n")
print(comparatie_4b)

# 2. Scenarii de prognoză pe modelul optim validat (M4)
# Definim regiunea medie (de referință UE25) pe baza setului de antrenare
log_pib_mediu   <- mean(train_data$log_pib_loc)
studii_mediu    <- mean(train_data$studii_sup)
internet_mediu  <- mean(train_data$acces_internet)
pondere_25_49_m <- mean(train_data$pondere_25_49)

# Construim cele 3 scenarii (pentru o regiune din Est evaluată la nivelul mediu UE25, dummy_est = 1)
# Ipoteze:
# - Scenariul 1 (De bază): valori medii UE25 din 2024
# - Scenariul 2 (Optimist): +10% PIB/loc (+log(1.10)), +5 p.p. internet (plafonat la 100%), +3 p.p. studii sup.
# - Scenariul 3 (Pesimist): -5% PIB/loc (+log(0.95)), -3 p.p. internet, -2 p.p. studii sup.
scenarii <- data.frame(
  Scenariu = c("De bază (Mediu 2024)", "Optimist (Creștere digitală)", "Pesimist (Stagnare/Recesiune)"),
  log_pib_loc    = c(log_pib_mediu, log_pib_mediu + log(1.10), log_pib_mediu + log(0.95)),
  studii_sup     = c(studii_mediu, studii_mediu + 3, studii_mediu - 2),
  acces_internet = c(internet_mediu, pmin(100, internet_mediu + 5), internet_mediu - 3),
  dummy_est      = c(1, 1, 1),  # 1 = regiune din Est (se poate schimba în 0 pentru Vest)
  pondere_25_49  = c(pondere_25_49_m, pondere_25_49_m, pondere_25_49_m)
)

# Calculăm predicția punctuală + intervalul de încredere de 95% (media și individual)
# Notă: limita superioară a IP individual poate depăși 100% (limită specifică modelului liniar pe variabile procentuale)
pred_conf <- predict(m4, newdata = scenarii, interval = "confidence", level = 0.95)
pred_ind  <- predict(m4, newdata = scenarii, interval = "prediction", level = 0.95)

rezultat_prognoza <- data.frame(
  Scenariu = scenarii$Scenariu,
  Estimat_proc = round(pred_conf[, "fit"], 2),
  IC_medie_inf = round(pred_conf[, "lwr"], 2),
  IC_medie_sup = round(pred_conf[, "upr"], 2),
  IP_indiv_inf = round(pred_ind[, "lwr"], 2),
  IP_indiv_sup = round(pred_ind[, "upr"], 2)
)

cat("\n--- 2. Scenarii de prognoză pe Modelul M4 (regiune Est la media UE25, dummy_est = 1) ---\n")
print(rezultat_prognoza)


# ==============================================================================
# CERINȚA 5: REGULARIZARE ȘI INTEGRAREA TEHNICILOR DE MACHINE LEARNING
# ==============================================================================

# Instalarea și încărcarea pachetelor necesare pentru ML
pachete_ml <- c("glmnet", "randomForest")
de_instalat_ml <- pachete_ml[!(pachete_ml %in% installed.packages()[, "Package"])]
if (length(de_instalat_ml)) install.packages(de_instalat_ml)

library(glmnet)
library(randomForest)


# ==============================================================================
# PUNCTUL 5.a: APLICAREA TEHNICILOR DE REGULARIZARE (RIDGE, LASSO, ELASTIC NET)
# ==============================================================================

# Modelul multifactorial complet (toți determinanții economici, digitali și demografici)
# Regularizarea tratează automat multicoliniaritatea dintre grupele de vârstă și indicatorii socio-economici (Curs 9)
formula_ml <- cumpara_online ~ log_pib_loc + studii_sup + acces_internet + dummy_est +
  pondere_15_24 + pondere_25_49 + pondere_50_64 + pondere_65_plus

# Construirea matricelor de predictori (fără coloana de intercept, adăugată intern de glmnet)
# Notă (Curs 9): standardize = TRUE este obligatoriu în regularizare; glmnet reconvertește coeficienții la scara originală
X_train <- model.matrix(formula_ml, data = train_data)[, -1]
y_train <- train_data$cumpara_online

X_test  <- model.matrix(formula_ml, data = test_data)[, -1]
y_test  <- test_data$cumpara_online

# Model OLS multifactorial complet (reper direct pentru comparația coeficienților cu ML)
m_full <- lm(formula_ml, data = train_data)

# Definirea acelorași 10 fold-uri CV pentru o comparație echitabilă între Ridge, Lasso și Elastic Net
set.seed(123)
fold_ids <- sample(rep(1:10, length.out = nrow(X_train)))

# 1. Regresia RIDGE (alpha = 0, penalizare L2 - micșorează coeficienții fără a-i anula)
cv_ridge <- cv.glmnet(X_train, y_train, alpha = 0, standardize = TRUE, foldid = fold_ids)

# 2. Regresia LASSO (alpha = 1, penalizare L1 - selecție automată de variabile)
cv_lasso <- cv.glmnet(X_train, y_train, alpha = 1, standardize = TRUE, foldid = fold_ids)

# 3. Regresia ELASTIC NET (combinare L1 + L2; căutăm alpha optim între 0.1 și 0.9)
alphas <- seq(0.1, 0.9, by = 0.1)
lista_enet <- lapply(alphas, function(a) {
  cv.glmnet(X_train, y_train, alpha = a, standardize = TRUE, foldid = fold_ids)
})
cvm_min <- sapply(lista_enet, function(m) min(m$cvm))
idx_best_alpha <- which.min(cvm_min)
best_alpha <- alphas[idx_best_alpha]
cv_enet <- lista_enet[[idx_best_alpha]]

cat("\n--- Hiperparametrii optimi obținuți prin 10-fold Cross-Validation ---\n")
cat("Ridge (alpha = 0)        | lambda.min =", round(cv_ridge$lambda.min, 4),
    "| lambda.1se =", round(cv_ridge$lambda.1se, 4), "\n")
cat("Lasso (alpha = 1)        | lambda.min =", round(cv_lasso$lambda.min, 4),
    "| lambda.1se =", round(cv_lasso$lambda.1se, 4), "\n")
cat("Elastic Net (alpha =", best_alpha, ") | lambda.min =", round(cv_enet$lambda.min, 4),
    "| lambda.1se =", round(cv_enet$lambda.1se, 4), "\n")

# Grafic 5: Curbele de validare încrucișată (MSE vs. log(lambda))
par(mfrow = c(1, 3))
plot(cv_ridge, main = "Ridge (alpha = 0)")
plot(cv_lasso, main = "Lasso (alpha = 1)")
plot(cv_enet,  main = paste0("Elastic Net (alpha = ", best_alpha, ")"))
par(mfrow = c(1, 1))

# Grafic 5b: Drumul coeficienților în funcție de log(lambda) (Curs 9)
par(mfrow = c(1, 2))
plot(cv_ridge$glmnet.fit, xvar = "lambda", label = TRUE, main = "Drumul coeficienților - Ridge")
plot(cv_lasso$glmnet.fit, xvar = "lambda", label = TRUE, main = "Drumul coeficienților - Lasso")
par(mfrow = c(1, 1))

# Tabel comparativ al coeficienților: OLS (M4 și Multifactorial) vs. Ridge, Lasso, Elastic Net
extrage_coef_glmnet <- function(cv_mod, nume_col, s_val = "lambda.min") {
  mat <- as.matrix(coef(cv_mod, s = s_val))
  df_c <- data.frame(Variabila = rownames(mat), Valoare = round(as.numeric(mat[, 1]), 4))
  names(df_c)[2] <- nume_col
  df_c
}

df_coef_m4   <- data.frame(Variabila = names(coef(m4)),     OLS_M4_Optim = round(as.numeric(coef(m4)), 4))
df_coef_full <- data.frame(Variabila = names(coef(m_full)), OLS_Complet  = round(as.numeric(coef(m_full)), 4))

tabel_coef_ml <- df_coef_full %>%
  left_join(df_coef_m4, by = "Variabila") %>%
  left_join(extrage_coef_glmnet(cv_ridge, "Ridge"), by = "Variabila") %>%
  left_join(extrage_coef_glmnet(cv_lasso, "Lasso"), by = "Variabila") %>%
  left_join(extrage_coef_glmnet(cv_lasso, "Lasso_1se", s_val = "lambda.1se"), by = "Variabila") %>%
  left_join(extrage_coef_glmnet(cv_enet,  "Elastic_Net"), by = "Variabila")

cat("\n--- Comparația coeficienților: OLS vs. Regularizare (lambda.min & Lasso lambda.1se) ---\n")
print(tabel_coef_ml)


# ==============================================================================
# PUNCTUL 5.b: COMPARAȚIA PERFORMANȚELOR PREDICTIVE (OLS OPTIM VS. ML PE TEST)
# ==============================================================================

# Funcție unitară de evaluare pe setul de testare (aceleași formule ca în eval_predictie)
eval_ml <- function(y_real, y_estimat, nume_model, k_predictori) {
  y_estimat <- as.numeric(y_estimat)
  n_test <- length(y_real)
  
  rmse <- sqrt(mean((y_real - y_estimat)^2))
  mae  <- mean(abs(y_real - y_estimat))
  mape <- mean(abs((y_real - y_estimat) / y_real)) * 100
  
  sse_test <- sum((y_real - y_estimat)^2)
  sst_test <- sum((y_real - mean(y_real))^2)
  r2_test  <- 1 - (sse_test / sst_test)
  r2_adj_test <- 1 - ((1 - r2_test) * (n_test - 1) / (n_test - k_predictori - 1))
  
  data.frame(
    Model = nume_model,
    Nr_Predictori = k_predictori,
    RMSE = round(rmse, 3),
    MAE = round(mae, 3),
    MAPE_proc = round(mape, 2),
    R2_test = round(r2_test, 4),
    R2_adj_test = round(r2_adj_test, 4)
  )
}

# Predicții pe setul de testare (n = 38 regiuni)
pred_m4    <- predict(m4, newdata = test_data)
pred_mfull <- predict(m_full, newdata = test_data)
pred_ridge <- as.numeric(predict(cv_ridge, s = "lambda.min", newx = X_test))
pred_lasso <- as.numeric(predict(cv_lasso, s = "lambda.min", newx = X_test))
pred_enet  <- as.numeric(predict(cv_enet,  s = "lambda.min", newx = X_test))

# Numărul de predictori activi (nenuli, excluzând interceptul) pentru Lasso și Elastic Net
k_lasso <- sum(as.numeric(coef(cv_lasso, s = "lambda.min"))[-1] != 0)
k_enet  <- sum(as.numeric(coef(cv_enet,  s = "lambda.min"))[-1] != 0)

comparatie_5b <- rbind(
  eval_ml(y_test, pred_m4,    "OLS M4 (Optim)",      length(coef(m4)) - 1),
  eval_ml(y_test, pred_mfull, "OLS Multifactorial",  ncol(X_train)),
  eval_ml(y_test, pred_ridge, "Ridge (L2)",          ncol(X_train)),
  eval_ml(y_test, pred_lasso, "Lasso (L1)",          k_lasso),
  eval_ml(y_test, pred_enet,  "Elastic Net (L1+L2)", k_enet)
)

cat("\n--- 5.b. Performanța predictivă pe setul de testare: OLS vs. Regularizare ---\n")
print(comparatie_5b)


# ==============================================================================
# PUNCTUL 5.d (OPȚIONAL): REGRESIE AVANSATĂ NON-LINIARĂ - RANDOM FOREST
# ==============================================================================

set.seed(123)
m_rf <- randomForest(
  formula_ml,
  data = train_data,
  ntree = 500,
  importance = TRUE
)

pred_rf <- predict(m_rf, newdata = test_data)

# Tabel final complet (include și Random Forest)
comparatie_5d <- rbind(
  comparatie_5b,
  eval_ml(y_test, pred_rf, "Random Forest (500 arbori)", ncol(X_train))
)

cat("\n--- 5.d. Performanța predictivă completă (OLS vs. Regularizare vs. Random Forest) ---\n")
print(comparatie_5d)

# Verificare generalizare / supracalibrare (Train vs. Test RMSE) + Eroare OOB (Curs 9 & 12)
rmse_calc <- function(y, yhat) round(sqrt(mean((y - as.numeric(yhat))^2)), 3)
generalizare_ml <- data.frame(
  Model = c("OLS M4 (Optim)", "OLS Multifactorial", "Ridge (L2)", "Lasso (L1)", "Elastic Net (L1+L2)", "Random Forest (500 arbori)"),
  RMSE_Train = c(
    rmse_calc(y_train, predict(m4, newdata = train_data)),
    rmse_calc(y_train, predict(m_full, newdata = train_data)),
    rmse_calc(y_train, predict(cv_ridge, s = "lambda.min", newx = X_train)),
    rmse_calc(y_train, predict(cv_lasso, s = "lambda.min", newx = X_train)),
    rmse_calc(y_train, predict(cv_enet,  s = "lambda.min", newx = X_train)),
    rmse_calc(y_train, predict(m_rf, newdata = train_data))
  ),
  RMSE_Test = comparatie_5d$RMSE
)

cat("\n--- Verificare generalizare (Train vs. Test RMSE | reper sd(y_test) =",
    round(sd(y_test), 3), ") ---\n")
print(generalizare_ml)
cat("Random Forest Out-Of-Bag (OOB) RMSE:", round(sqrt(tail(m_rf$mse, 1)), 3), "\n")

# Grafic 6: Comparație vizuală RMSE și MAE pe setul de testare
comparatie_long <- comparatie_5d %>%
  dplyr::select(Model, RMSE, MAE) %>%
  pivot_longer(cols = c(RMSE, MAE), names_to = "Metrica", values_to = "Valoare")

g_ml_comp <- ggplot(comparatie_long, aes(x = reorder(Model, Valoare), y = Valoare, fill = Metrica)) +
  geom_col(position = "dodge", alpha = 0.85) +
  geom_text(aes(label = round(Valoare, 2)),
            position = position_dodge(width = 0.9), hjust = -0.15, size = 3.2) +
  coord_flip() +
  scale_fill_manual(values = c("MAE" = "#41ab5d", "RMSE" = "#2c7fb8")) +
  expand_limits(y = max(comparatie_long$Valoare) * 1.15) +
  labs(
    title = "Comparația erorilor de predicție pe setul de testare (2024)",
    subtitle = "Valori mai mici indică o acuratețe predictivă superioară",
    x = "", y = "Eroare (puncte procentuale)", fill = "Indicator"
  ) +
  theme_minimal()

print(g_ml_comp)

# Grafic 7: Importanța variabilelor în Random Forest (%IncMSE)
imp_rf <- data.frame(
  Variabila = rownames(importance(m_rf)),
  IncMSE = importance(m_rf)[, "%IncMSE"]
)

g_rf_imp <- ggplot(imp_rf, aes(x = reorder(Variabila, IncMSE), y = IncMSE)) +
  geom_col(fill = "#2b8cbe", alpha = 0.85) +
  coord_flip() +
  labs(
    title = "Importanța determinanților în Random Forest (%IncMSE)",
    subtitle = "Creșterea erorii de predicție la permutarea aleatorie a fiecărei variabile",
    x = "", y = "% Creștere MSE"
  ) +
  theme_minimal()

print(g_rf_imp)


# ==============================================================================
# CERINȚA 6: SUPORT EMPIRIC PENTRU DISCUȚII, VALIDARE ȘI LIMITĂRI
# ==============================================================================

# 1. Identificarea celui mai bun model ML după RMSE pentru graficul Real vs. Predicție
idx_best_ml <- which.min(comparatie_5d$RMSE[-c(1, 2)]) + 2
nume_best_ml <- comparatie_5d$Model[idx_best_ml]

lista_pred_ml <- list(
  "Ridge (L2)" = pred_ridge,
  "Lasso (L1)" = pred_lasso,
  "Elastic Net (L1+L2)" = pred_enet,
  "Random Forest (500 arbori)" = pred_rf
)
pred_best_ml <- lista_pred_ml[[nume_best_ml]]

# Grafic 8: Valori reale vs. estimate pe setul de testare (OLS M4 vs. Cel mai bun model ML)
df_pred_comp <- data.frame(
  Regiune = test_data$geo,
  Real = y_test,
  OLS_M4 = as.numeric(pred_m4),
  Best_ML = as.numeric(pred_best_ml)
) %>%
  pivot_longer(cols = c(OLS_M4, Best_ML), names_to = "Tip_Model", values_to = "Estimat") %>%
  mutate(Tip_Model = ifelse(Tip_Model == "OLS_M4", "OLS M4 (Optim)", nume_best_ml))

g_real_vs_pred <- ggplot(df_pred_comp, aes(x = Real, y = Estimat, color = Tip_Model)) +
  geom_point(alpha = 0.75, size = 2.5) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "black") +
  scale_color_manual(values = c("#2b8cbe", "#e34a33")) +
  labs(
    title = paste("Valori reale vs. estimate pe setul de testare (OLS vs.", nume_best_ml, ")"),
    subtitle = "Linia punctată reprezintă predicția perfectă (Real = Estimat)",
    x = "Cumpără online real (%)", y = "Cumpără online estimat (%)", color = "Model"
  ) +
  theme_minimal()

print(g_real_vs_pred)

# 2. Analiza celor mai mari discrepanțe la nivel regional (pentru secțiunea 6.b & 6.c)
erori_regiuni <- test_data %>%
  dplyr::select(geo, nume_regiune, nume_tara, dummy_est, cumpara_online) %>%
  mutate(
    Pred_OLS_M4 = round(as.numeric(pred_m4), 2),
    Eroare_OLS  = round(cumpara_online - Pred_OLS_M4, 2),
    Pred_ML     = round(as.numeric(pred_best_ml), 2),
    Eroare_ML   = round(cumpara_online - Pred_ML, 2)
  ) %>%
  arrange(desc(abs(Eroare_OLS)))

cat("\n--- 6.b. Top 8 regiuni din setul de testare cu cele mai mari reziduuri OLS ---\n")
print(head(erori_regiuni, 8))

# 3. Verificarea acoperirii geografice pentru secțiunea 6.c (Limitările studiului)
if (!exists("ue27")) {
  ue27 <- c("AT","BE","BG","CY","CZ","DE","DK","EE","EL","ES","FI","FR","HR",
            "HU","IE","IT","LT","LU","LV","MT","NL","PL","PT","RO","SE","SI","SK")
}

tari_lipsa_2024 <- setdiff(ue27, unique(df_2024$tara))
cat("\n--- 6.c. Diagnostic eșantion pentru secțiunea de Limitări ---\n")
cat("State UE27 absente din eșantionul 2024 după filtrare NA:",
    paste(tari_lipsa_2024, collapse = ", "), "\n")
cat("Total regiuni analizate (2024):", nrow(df_2024),
    "| Train:", nrow(train_data), "| Test:", nrow(test_data), "\n")

