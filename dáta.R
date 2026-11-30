=====================================================================
  # 01_stiahnutie_dat.R
  # Téma: Príjmová nerovnosť a ekonomický rast v krajinách EÚ-27
  # Zdroje: Eurostat API (balík eurostat) + World Bank API (balík WDI)
  #
  # Skript stiahne surové dáta a uloží ich ako CSV snímku do priečinka data/
  # s dátumom stiahnutia. Správa (projekt.qmd) aj dashboard potom pracujú
  # už len s týmito súbormi, nie s API.
  #
  # Spúšťa sa JEDNOU, z koreňa projektu (nie z podpriečinka).
  # Balíky si nainštalujte mimo skriptu (napr. v konzole):
  #   install.packages(c("eurostat", "WDI", "dplyr", "readr"))
  # =====================================================================

library(dplyr)     # práca s dátami
library(readr)     # zápis CSV
library(eurostat)  # Eurostat API
library(WDI)       # World Bank API

# ---------------------------------------------------------------------
# 0. Nastavenia
# ---------------------------------------------------------------------

# priečinok pre dáta (relatívna cesta, žiadne C:/Users/...)
dir.create("data", showWarnings = FALSE)

# dátum stiahnutia - pridáme ho do každej snímky aj do metadát
datum_stiahnutia <- Sys.Date()

# obdobie analýzy (zhodné s témou zapísanou v hárku)
rok_od <- 2010
rok_do <- 2024

# EÚ-27 - kódy podľa Eurostatu (Grécko = "EL", nie "GR")
eu27_eurostat <- c("AT", "BE", "BG", "HR", "CY", "CZ", "DK", "EE", "FI",
                   "FR", "DE", "EL", "HU", "IE", "IT", "LV", "LT", "LU",
                   "MT", "NL", "PL", "PT", "RO", "SK", "SI", "ES", "SE")

# rovnaké krajiny v kódoch World Bank (ISO2) - Grécko = "GR"
eu27_wb <- ifelse(eu27_eurostat == "EL", "GR", eu27_eurostat)

# pomocná funkcia: zjednotí názov stĺpca s časom (rôzne verzie balíka
# eurostat ho nazývajú "time" alebo "TIME_PERIOD") a urobí z neho rok
uprav_cas <- function(x) {
  if ("TIME_PERIOD" %in% names(x)) x <- rename(x, time = TIME_PERIOD)
  x %>% mutate(rok = as.integer(format(as.Date(time), "%Y")))
}

# ---------------------------------------------------------------------
# 1. Eurostat: Giniho koeficient (ilc_di12)
#    Závislá premenná: príjmová nerovnosť (0-100, vyššie = nerovnejšie)
# ---------------------------------------------------------------------

gini_raw <- get_eurostat("ilc_di12", time_format = "date")
cat("\n--- ilc_di12: stĺpce v stiahnutých dátach ---\n")
print(names(gini_raw))   # skontrolujte, aké dimenzie dataset má

gini <- gini_raw %>%
  uprav_cas()

# ak dataset obsahuje vekovú skupinu, ponecháme celú populáciu
if ("age" %in% names(gini)) gini <- filter(gini, age == "TOTAL")

gini <- gini %>%
  filter(geo %in% eu27_eurostat, rok >= rok_od, rok <= rok_do) %>%
  transmute(geo, rok, gini = values, datum_stiahnutia = datum_stiahnutia)

# ---------------------------------------------------------------------
# 2. Eurostat: sociálne výdavky štátu v % HDP (gov_10a_exp)
#    COFOG GF10 = sociálna ochrana, sektor S13 = verejná správa,
#    TE = celkové výdavky
# ---------------------------------------------------------------------

soc_raw <- get_eurostat("gov_10a_exp", time_format = "date")
cat("\n--- gov_10a_exp: stĺpce v stiahnutých dátach ---\n")
print(names(soc_raw))

socialne <- soc_raw %>%
  uprav_cas() %>%
  filter(unit == "PC_GDP",       # v % HDP
         sector == "S13",        # verejná správa
         cofog99 == "GF10",      # sociálna ochrana
         na_item == "TE",        # celkové výdavky
         geo %in% eu27_eurostat,
         rok >= rok_od, rok <= rok_do) %>%
  transmute(geo, rok, socialne_vydavky_pct_hdp = values,
            datum_stiahnutia = datum_stiahnutia)

# ---------------------------------------------------------------------
# 3. World Bank: HDP na obyvateľa a kontrolné premenné (WDI)
#    Pomenovaný vektor = stĺpce sa rovno prekódujú na čitateľné názvy
# ---------------------------------------------------------------------

wb_raw <- WDI(
  country   = eu27_wb,
  indicator = c(
    hdp_pc_ppp   = "NY.GDP.PCAP.PP.KD",   # HDP na obyv., PPP, stále ceny
    rast_hdp_pct = "NY.GDP.MKTP.KD.ZG",   # ročný rast HDP (%)
    nezamest_pct = "SL.UEM.TOTL.ZS",      # miera nezamestnanosti (%)
    otvorenost   = "NE.TRD.GNFS.ZS",      # obchod v % HDP
    pop65_pct    = "SP.POP.65UP.TO.ZS"    # podiel obyvateľov 65+ (%)
  ),
  start = rok_od, end = rok_do
)

wb <- wb_raw %>%
  transmute(iso2c, krajina = country, rok = year,
            hdp_pc_ppp, rast_hdp_pct, nezamest_pct, otvorenost, pop65_pct,
            datum_stiahnutia = datum_stiahnutia)

# ---------------------------------------------------------------------
# 4. Rýchla kontrola (podrobné upratanie patrí do projekt.qmd, čast 3)
# ---------------------------------------------------------------------

kontrola <- function(x, nazov) {
  cat(sprintf("\n%s: %d riadkov, %d stĺpcov, %d NA hodnôt\n",
              nazov, nrow(x), ncol(x), sum(is.na(x))))
}
kontrola(gini,     "Gini (Eurostat)")
kontrola(socialne, "Sociálne výdavky (Eurostat)")
kontrola(wb,       "World Bank")

# kódy krajín v Eurostate a vo World Bank sa líšia (EL vs GR) -
# toto riešime pri spájaní v správe

# ---------------------------------------------------------------------
# 5. Uloženie snímky dát (CSV)
# ---------------------------------------------------------------------

write_csv(gini,     file.path("data", "eurostat_gini.csv"))
write_csv(socialne, file.path("data", "eurostat_socialne_vydavky.csv"))
write_csv(wb,       file.path("data", "worldbank_indikatory.csv"))

# súbor s metadátami: zdroj, kód datasetu a dátum stiahnutia
metadata <- tibble(
  subor = c("eurostat_gini.csv", "eurostat_socialne_vydavky.csv",
            "worldbank_indikatory.csv"),
  zdroj = c("Eurostat API", "Eurostat API", "World Bank API"),
  kod   = c("ilc_di12", "gov_10a_exp",
            "NY.GDP.PCAP.PP.KD, NY.GDP.MKTP.KD.ZG, SL.UEM.TOTL.ZS, NE.TRD.GNFS.ZS, SP.POP.65UP.TO.ZS"),
  obdobie = paste(rok_od, rok_do, sep = "-"),
  datum_stiahnutia = as.character(datum_stiahnutia)
)
write_csv(metadata, file.path("data", "metadata.csv"))

cat("\nHotovo. Dáta uložené v priečinku data/ (dátum stiahnutia:",
    as.character(datum_stiahnutia), ")\n")
