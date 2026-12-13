# =============================================================================
# Türkiye saatlik elektrik fiyatı (PTF) ve net talep
# Doğrusal → Polinom → GAM → Tobit → Sansürlü GAM → AR(1)
# Veri: EPİAŞ Şeffaflık Platformu, 01.01.2025 – 10.12.2026, saatlik
# =============================================================================
# Gerekli paketler: tidyverse, lubridate, mgcv, survival, gridExtra, digest
# Çalışma klasöründe "data/" (CSV dosyaları) ve "cikti/" (çıktılar) bulunmalı.

library(tidyverse)
library(lubridate)
library(mgcv)
library(survival)

dir.create("cikti", showWarnings = FALSE)
theme_set(theme_minimal(base_size = 12) +
            theme(plot.background = element_rect(fill = "white", colour = NA)))   # PNG arka planı beyaz

# ---- 0) Sabit tablolar: resmî tatiller ve arifeler ---------------------------
tatiller <- as.Date(c(
  # 2025
  "2025-01-01",                                           # Yılbaşı
  "2025-03-30", "2025-03-31", "2025-04-01",               # Ramazan Bayramı
  "2025-04-23",                                           # 23 Nisan
  "2025-05-01",                                           # 1 Mayıs
  "2025-05-19",                                           # 19 Mayıs
  "2025-06-06", "2025-06-07", "2025-06-08", "2025-06-09", # Kurban Bayramı
  "2025-07-15",                                           # 15 Temmuz
  "2025-08-30",                                           # Zafer Bayramı
  "2025-10-29",                                           # Cumhuriyet Bayramı
  # 2026
  "2026-01-01",                                           # Yılbaşı
  "2026-03-20", "2026-03-21", "2026-03-22",               # Ramazan Bayramı
  "2026-04-23",                                           # 23 Nisan
  "2026-05-01",                                           # 1 Mayıs
  "2026-05-19",                                           # 19 Mayıs
  "2026-05-27", "2026-05-28", "2026-05-29", "2026-05-30", # Kurban Bayramı
  "2026-07-15",                                           # 15 Temmuz
  "2026-08-30",                                           # Zafer Bayramı
  "2026-10-29"                                            # Cumhuriyet Bayramı
))

arifeler <- as.Date(c(              # 13:00'ten sonrası tatil
  "2025-03-29",                     # Ramazan Bayramı arifesi
  "2025-06-05",                     # Kurban Bayramı arifesi
  "2025-10-28",                     # Cumhuriyet Bayramı arifesi
  "2026-03-19",                     # Ramazan Bayramı arifesi
  "2026-05-26",                     # Kurban Bayramı arifesi
  "2026-10-28"                      # Cumhuriyet Bayramı arifesi
))

# ---- 1) CSV okuma ------------------------------------------------------------
# Hepsi metin olarak okunur (BOM yüzünden "Tarih" adı eşleşmeyebiliyor),
# Tarih/Saat dışındaki sütunlar Türkçe sayı biçimiyle sayıya çevrilir.
oku_epias <- function(dosya) {
  d <- read_delim(dosya, delim = ";",
                  locale    = locale(encoding = "UTF-8"),
                  col_types = cols(.default = col_character()),
                  trim_ws   = TRUE, show_col_types = FALSE)
  names(d) <- trimws(gsub("﻿", "", names(d)))
  d |>
    mutate(across(-any_of(c("Tarih", "Saat")),
                  ~ parse_number(.x, locale = locale(decimal_mark = ",", grouping_mark = "."))))
}

# Birleştirme anahtarı "gg.aa.yyyy SS": saat dilimi dönüşümü yok
anahtar_ekle <- function(d) {
  d |>
    mutate(anahtar = paste(substr(Tarih, 1, 10), substr(Saat, 1, 2))) |>
    select(-Tarih, -Saat) |>
    distinct(anahtar, .keep_all = TRUE)
}

ptf <- bind_rows(
  oku_epias("data/Piyasa_Takas_Fiyati-01012025-01012026.csv"),
  oku_epias("data/Piyasa_Takas_Fiyati-01012026-10122026.csv")
) |> anahtar_ekle()

ytp <- bind_rows(
  oku_epias("data/Yuk_Tahmin_Plani-01012025-01012026.csv"),
  oku_epias("data/Yuk_Tahmin_Plani-01012026-10122026.csv")     # 12.05.2026 kaynakta eksik
) |> anahtar_ekle() |>
  rename(YTP = `Yük Tahmin Planı (MWh)`)

kgup <- oku_epias("data/Kesinlesmis_Gunluk_Uretim_Plani_(KGUP)-Ilk_Versiyon-01012025-10122026.csv") |>
  anahtar_ekle()

sapply(list(ptf = ptf, ytp = ytp, kgup = kgup), nrow)
anti_join(ptf, ytp, by = "anahtar") |> distinct(gun = substr(anahtar, 1, 10))   # eksik gün

# ---- 2) Birleştirme ve değişkenler -------------------------------------------
veri <- ptf |>
  inner_join(ytp,  by = "anahtar") |>
  inner_join(kgup, by = "anahtar") |>
  mutate(
    tarih      = dmy(substr(anahtar, 1, 10)),
    saat_num   = as.integer(substr(anahtar, 12, 13)),
    zaman      = as.POSIXct(tarih) + hours(saat_num),   # UTC etiketli; sadece sıra/grafik için
    PTF        = `PTF (TL/MWh)`,
    YTP_GWh    = YTP / 1000,
    Ruzgar_GWh = Rüzgar / 1000,
    Gunes_GWh  = Gunes / 1000,
    Akarsu_GWh = Akarsu / 1000,                         # akarsu santralleri (depolamasız hidro)
    Baraj_GWh  = Barajlı / 1000,
    net_GWh    = YTP_GWh - Ruzgar_GWh - Gunes_GWh,      # net talep (residual load)
    saat       = factor(saat_num),
    gun        = factor(wday(tarih, week_start = 1)),   # 1 = Pazartesi
    ay         = factor(month(tarih)),
    mevsim     = factor(case_when(
      month(tarih) %in% c(12, 1, 2) ~ "kis",
      month(tarih) %in% 3:5         ~ "ilkbahar",
      month(tarih) %in% 6:8         ~ "yaz",
      TRUE                          ~ "sonbahar"),
      levels = c("kis", "ilkbahar", "yaz", "sonbahar")),
    tatil      = factor(case_when(
      tarih %in% tatiller                  ~ "tatil",
      tarih %in% arifeler & saat_num >= 13 ~ "arife",
      TRUE                                 ~ "normal"),
      levels = c("normal", "arife", "tatil")),
    ust        = case_when(                             # EPDK azami fiyat limiti
      tarih < as.Date("2025-04-05") ~ 3000,
      tarih < as.Date("2026-04-04") ~ 3400,
      TRUE                          ~ 4500),
    donem      = factor(ust)
  ) |>
  arrange(zaman)

# Saat × mevsim etkisi (parametrik modeller için): her mevsimde toplamı sıfır olan saat etkileri.
# GAM'deki s(saat_num, by = mevsim) teriminin parametrik karşılığı; ay ile çoklu doğrusallık yaratmaz.
saat_mevsim_matris <- function(d) {
  S <- contr.sum(24)[d$saat_num + 1, ]
  M <- do.call(cbind, lapply(levels(d$mevsim), function(m) S * (d$mevsim == m)))
  colnames(M) <- paste0(rep(levels(d$mevsim), each = 23), "_s", 0:22)
  M
}
veri$SM <- saat_mevsim_matris(veri)

# Sansür matrisi (sansürlü GAM için): 2. sütun -Inf = alttan, Inf = üstten sansürlü
veri$y_cens <- with(veri, cbind(PTF, ifelse(PTF <= 0, -Inf, ifelse(PTF >= ust, Inf, PTF))))
# Tobit (survreg) için alt/üst sınırlar: NA = o yönde sansürlü
veri <- veri |>
  mutate(y_alt = ifelse(PTF >= ust, ust, ifelse(PTF <= 0, NA, PTF)),
         y_ust = ifelse(PTF <= 0, 0,   ifelse(PTF >= ust, NA, PTF)))

# ---- 3) Veri kontrolleri -----------------------------------------------------
model_sutunlari <- c("PTF", "YTP_GWh", "Ruzgar_GWh", "Gunes_GWh", "net_GWh", "saat_num", "gun", "ay", "mevsim", "tatil", "ust", "donem")
colSums(is.na(veri[model_sutunlari]))                   # hepsi 0 olmalı
count(veri, tarih) |> filter(n != 24)                   # boş tablo olmalı
stopifnot(all(veri$PTF <= veri$ust))
cat("Gözlem:", nrow(veri), "| Sansür oranı:", round(mean(veri$PTF <= 0 | veri$PTF >= veri$ust), 3),
    "| PTF = 0:", sum(veri$PTF <= 0), "| PTF = limit:", sum(veri$PTF >= veri$ust), "\n")

# ---- 4) Keşifsel veri analizi ------------------------------------------------
degiskenler <- c("PTF", "YTP_GWh", "Gunes_GWh", "Ruzgar_GWh", "net_GWh", "Akarsu_GWh", "Baraj_GWh")   # akarsu ve baraj sadece betimsel

ozet <- veri |>
  select(all_of(degiskenler)) |>
  pivot_longer(everything(), names_to = "degisken", values_to = "deger") |>
  group_by(degisken) |>
  summarise(min = min(deger), q1 = quantile(deger, .25), medyan = median(deger),
            ortalama = mean(deger), q3 = quantile(deger, .75), max = max(deger), sd = sd(deger))
print(ozet); write_csv(ozet, "cikti/ozet_istatistik.csv")

kor_p <- round(cor(veri[degiskenler]), 2)
kor_s <- round(cor(veri[degiskenler], method = "spearman"), 2)
print(kor_p); print(kor_s)
write.csv(kor_p, "cikti/korelasyon_pearson.csv"); write.csv(kor_s, "cikti/korelasyon_spearman.csv")

# Saatlik PTF dağılımı, limit dönemlerine göre: hiçbir saat limiti aşmıyor, limitte yığılma var
dagilim <- ptf |>
  transmute(tarih = dmy(substr(anahtar, 1, 10)), PTF = `PTF (TL/MWh)`) |>
  mutate(ust = case_when(tarih < as.Date("2025-04-05") ~ 3000,
                         tarih < as.Date("2026-04-04") ~ 3400,
                         TRUE ~ 4500),
         donem_e = factor(case_when(
           ust == 3000 ~ "01.01.2025 – 04.04.2025 (limit 3.000)",
           ust == 3400 ~ "05.04.2025 – 03.04.2026 (limit 3.400)",
           TRUE        ~ "04.04.2026 – 10.12.2026 (limit 4.500)"),
           levels = c("01.01.2025 – 04.04.2025 (limit 3.000)",
                      "05.04.2025 – 03.04.2026 (limit 3.400)",
                      "04.04.2026 – 10.12.2026 (limit 4.500)")))

dagilim_ozet <- dagilim |>
  group_by(donem_e, ust) |>
  summarise(saat = n(), maks = max(PTF), limitte = sum(PTF == ust), sifir = sum(PTF == 0),
            limit_ustu = sum(PTF > ust), .groups = "drop")
print(dagilim_ozet)      # limit_ustu her dönemde 0 olmalı

g1 <- ggplot(dagilim, aes(PTF)) +
  geom_histogram(binwidth = 100, boundary = 0, fill = "steelblue4") +
  geom_vline(aes(xintercept = ust), colour = "firebrick", linetype = "dashed") +
  geom_label(data = dagilim_ozet,
             aes(x = ust - 130, y = Inf, label = paste0("Limitte: ", limitte, " saat")),
             hjust = 1, vjust = 1.3, size = 3.8, colour = "firebrick", fill = "white", linewidth = 0) +
  facet_wrap(~ donem_e, ncol = 1, scales = "free_y") +
  scale_x_continuous(breaks = seq(0, 4500, 500)) +
  coord_cartesian(xlim = c(0, 4600)) +
  labs(x = "PTF (TL/MWh)", y = "Saat sayısı",
       title = "Saatlik PTF dağılımı, limit dönemlerine göre",
       subtitle = "Kesikli çizgi: azami fiyat limiti. 100 TL genişliğinde sütunlar; her saat bir gözlem")
ggsave("cikti/01_ptf_dagilim.png", g1, width = 10, height = 7, dpi = 150)

# Aylık özet: PTF için medyan ve %25–%75 aralığı (çok sayıda 0 TL saat ortalamayı çarpıtıyor),
# üretim ve net talep için ortalama.
# Eksik ay (Aralık 2026, 10 gün) yanıltmasın diye dışarıda bırakılıyor
aylik <- veri |>
  group_by(ay_t = floor_date(tarih, "month")) |>
  filter(n_distinct(tarih) >= 20) |>
  summarise(ptf_med = median(PTF), ptf_q1 = quantile(PTF, .25), ptf_q3 = quantile(PTF, .75),
            ptf_ort = mean(PTF), ptf_sifir = sum(PTF <= 0),
            net = mean(net_GWh), baraj = mean(Baraj_GWh), gaz = mean(Doğalgaz) / 1000)
print(aylik, n = Inf); write_csv(aylik, "cikti/aylik_ozet.csv")

# Ham saatlik PTF: özetleme yok, her nokta bir saat; kesikli çizgi azami fiyat limiti
ham_ptf <- ptf |>
  transmute(zaman = dmy_h(anahtar), PTF = `PTF (TL/MWh)`) |>
  mutate(ust = case_when(zaman < as.POSIXct("2025-04-05", tz = "UTC") ~ 3000,
                         zaman < as.POSIXct("2026-04-04", tz = "UTC") ~ 3400,
                         TRUE ~ 4500))
g2 <- ggplot(ham_ptf, aes(zaman, PTF)) +
  geom_point(size = 0.15, alpha = 0.35, colour = "steelblue4") +
  geom_step(aes(y = ust), colour = "firebrick", linetype = "dashed", linewidth = 0.6) +
  scale_x_datetime(date_breaks = "3 months", date_labels = "%m.%Y") +
  scale_y_continuous(breaks = seq(0, 4500, 500)) +
  labs(x = NULL, y = "PTF (TL/MWh)",
       title = "Saatlik PTF, Ocak 2025 – Aralık 2026 (ham veri, her nokta bir saat)",
       subtitle = "Kesikli çizgi: EPDK azami fiyat limiti (3.000 → 3.400 → 4.500 TL/MWh)")
ggsave("cikti/02_saatlik_ptf.png", g2, width = 10, height = 5.5, dpi = 150)

# Tüm değişkenlerin kutu grafikleri
g3 <- veri |>
  select(all_of(degiskenler)) |>
  pivot_longer(everything(), names_to = "degisken", values_to = "deger") |>
  ggplot(aes(x = "", y = deger)) + geom_boxplot() +
  facet_wrap(~ degisken, scales = "free_y", nrow = 2) +
  labs(x = NULL, y = NULL, title = "Değişkenlerin dağılımı ve uç değerler")
ggsave("cikti/03_kutu.png", g3, width = 10, height = 5, dpi = 150)

# Kaynak bazında üretim ve PTF (KGÜP ilk versiyon). Betimsel: termik kaynaklar fiyata tepki verir (içsel),
# bu yüzden modele girmez; amaç merit order'ı ve net talep tanımının gerekçesini göstermek
kaynaklar <- c("Doğalgaz", "Rüzgar", "Linyit", "Taş Kömür", "İthal Kömür", "Fueloil",
               "Jeotermal", "Barajlı", "Nafta", "Biyokütle", "Akarsu", "Gunes", "Diğer")
uzun <- veri |>
  select(zaman, PTF = `PTF (TL/MWh)`, all_of(kaynaklar)) |>
  pivot_longer(all_of(kaynaklar), names_to = "kaynak", values_to = "uretim") |>
  group_by(kaynak) |>
  filter(sd(uretim, na.rm = TRUE) > 0) |>   # hep 0 olan sütunları (ör. Taş Kömür) at
  ungroup()
kaynak_kor <- uzun |>
  group_by(kaynak) |>
  summarise(pearson = cor(uretim, PTF), spearman = cor(uretim, PTF, method = "spearman"), .groups = "drop") |>
  arrange(spearman)
print(kaynak_kor)
write_csv(kaynak_kor, "cikti/kaynak_ptf_korelasyon.csv")

g3b <- ggplot(uzun, aes(x = uretim, y = PTF)) +
  geom_point(alpha = 0.25, size = 0.8) +
  geom_smooth(method = "lm", se = TRUE, colour = "firebrick") +
  facet_wrap(~ kaynak, scales = "free_x") +
  scale_x_continuous(n.breaks = 4, labels = scales::label_number(big.mark = ".", decimal.mark = ",")) +  # eksen etiketleri üst üste binmesin
  labs(x = "Planlanan üretim (MWh)", y = "PTF (TL/MWh)",
       title = "Kaynak bazında üretim ve PTF") +
  theme_minimal() +
  theme(plot.background = element_rect(fill = "white", colour = NA), panel.spacing.x = unit(1.5, "lines"))
ggsave("cikti/03b_kaynak_ptf.png", g3b, width = 12, height = 8, dpi = 150)

# Kaynak bazında üretimin gün içi (24 saat) dağılımı
g3c <- veri |>
  select(saat_num, all_of(kaynaklar)) |>
  pivot_longer(-saat_num, names_to = "kaynak", values_to = "uretim") |>
  group_by(kaynak) |>
  filter(sd(uretim, na.rm = TRUE) > 0) |>
  ungroup() |>
  mutate(kaynak = factor(kaynak, levels = kaynaklar)) |>
  ggplot(aes(x = factor(saat_num), y = uretim)) +
  geom_boxplot(outlier.size = 0.3, outlier.alpha = 0.3) +
  facet_wrap(~ kaynak, scales = "free_y") +
  scale_x_discrete(breaks = seq(0, 23, 3)) +
  labs(x = "Saat", y = "Planlanan üretim (MWh)",
       title = "Kaynak bazında üretimin gün içi dağılımı") +
  theme_minimal() +
  theme(plot.background = element_rect(fill = "white", colour = NA))
ggsave("cikti/03c_kaynak_saat.png", g3c, width = 12, height = 8, dpi = 150)

# PTF – net talep (modeldeki tanım: YTP − Rüzgâr − Güneş)
g4_veri <- veri |>
  mutate(donem_g = ifelse(tarih >= as.Date("2026-02-01") & tarih < as.Date("2026-07-01"),
                          "Şubat–Haziran 2026", "Diğer aylar"))
cat("Korelasyon PTF ~ net talep: Pearson", round(cor(g4_veri$PTF, g4_veri$net_GWh), 3),
    "| Spearman", round(cor(g4_veri$PTF, g4_veri$net_GWh, method = "spearman"), 3), "\n")
g4 <- ggplot(g4_veri, aes(net_GWh, PTF, colour = donem_g)) +
  geom_point(alpha = 0.25, size = 0.4) +
  geom_smooth(aes(group = 1), colour = "black", se = FALSE, method = "gam", formula = y ~ s(x, bs = "cs")) +
  scale_colour_manual(values = c("Diğer aylar" = "steelblue4", "Şubat–Haziran 2026" = "darkorange2"), name = NULL) +
  guides(colour = guide_legend(override.aes = list(size = 3, alpha = 1))) +
  labs(x = "Net talep = YTP − Rüzgâr − Güneş (GWh)", y = "PTF (TL/MWh)", title = "PTF ve net talep",
       subtitle = "Siyah eğri: tek değişkenli spline düzleştirici. Turuncu: Şubat–Haziran 2026") +
  theme(legend.position = "bottom")
ggsave("cikti/04_ptf_net_talep.png", g4, width = 8, height = 5.5, dpi = 150)

# ---- 5) Ek keşif grafikleri --------------------------------------------------
# Korelasyon ısı haritası: modeldeki değişkenler (Pearson ve Spearman, alt üçgen)
kor_deg <- c(PTF = "PTF", YTP = "YTP_GWh", "Güneş" = "Gunes_GWh", "Rüzgâr" = "Ruzgar_GWh", "Net talep" = "net_GWh")
kor_uzun <- function(yontem) {
  K <- cor(veri[kor_deg], method = yontem); dimnames(K) <- list(names(kor_deg), names(kor_deg))
  as.data.frame(as.table(K), stringsAsFactors = FALSE) |>
    transmute(satir = Var1, sutun = Var2, r = Freq) |>
    filter(match(satir, names(kor_deg)) > match(sutun, names(kor_deg))) |>
    mutate(yontem = if (yontem == "pearson") "Pearson" else "Spearman (sıra)")
}
kor_isi <- bind_rows(kor_uzun("pearson"), kor_uzun("spearman")) |>
  mutate(satir = factor(satir, levels = rev(names(kor_deg)[-1])),
         sutun = factor(sutun, levels = names(kor_deg)[-length(kor_deg)]),
         vurgu = sutun == "PTF" & satir %in% c("YTP", "Net talep"))
g_kor <- ggplot(kor_isi, aes(sutun, satir, fill = r)) +
  geom_tile(colour = "white", linewidth = 1.5) +
  geom_tile(data = filter(kor_isi, vurgu), fill = NA, colour = "darkorange3", linewidth = 1.8, width = 0.96, height = 0.96) +
  geom_text(aes(label = formatC(r, format = "f", digits = 2, decimal.mark = ","),
                colour = abs(r) > 0.6), size = 6, fontface = "bold", show.legend = FALSE) +
  scale_colour_manual(values = c("FALSE" = "#14213D", "TRUE" = "white")) +
  scale_fill_gradient2(low = "#E9A23B", mid = "white", high = "#14213D", limits = c(-1, 1), name = "r") +
  facet_wrap(~ yontem) +
  labs(x = NULL, y = NULL) +
  theme(panel.grid = element_blank(), strip.text = element_text(size = 15, face = "bold"),
        axis.text = element_text(size = 13))
ggsave("cikti/14_korelasyon_isi.png", g_kor, width = 11, height = 5.5, dpi = 150)

# PTF – net talep, noktalar güneş ve rüzgâr üretimine göre renkli
g_renk <- bind_rows(
  transmute(veri, net_GWh, PTF, uretim = Gunes_GWh,  panel = "Renk: güneş üretimi"),
  transmute(veri, net_GWh, PTF, uretim = Ruzgar_GWh, panel = "Renk: rüzgâr üretimi")) |>
  arrange(uretim) |>
  ggplot(aes(net_GWh, PTF)) +
  geom_point(aes(colour = uretim), alpha = 0.5, size = 0.5) +
  geom_smooth(colour = "firebrick", se = FALSE, method = "gam", formula = y ~ s(x, bs = "cs")) +
  scale_colour_viridis_c(name = "Üretim (GWh)") +
  facet_wrap(~ panel) +
  labs(x = "Net talep = YTP − Rüzgâr − Güneş (GWh)", y = "PTF (TL/MWh)",
       title = "PTF ve net talep: güneş ve rüzgâr üretimine göre",
       subtitle = "Kırmızı eğri: tek değişkenli spline düzleştirici (iki panelde aynı)")
ggsave("cikti/15_ptf_net_renkli.png", g_renk, width = 12, height = 5.5, dpi = 150)

# Bir ay yakından: Ekim 2026, PTF ve net talep saat saat (özetleme yok)
ekim <- veri |> filter(tarih >= as.Date("2026-10-01"), tarih <= as.Date("2026-10-31"))
cat("Ekim 2026:", nrow(ekim), "saat | PTF = 0:", sum(ekim$PTF <= 0), "| limitte:", sum(ekim$PTF >= ekim$ust),
    "| net talep:", round(min(ekim$net_GWh), 1), "-", round(max(ekim$net_GWh), 1), "GWh\n")
pazarlar <- unique(ekim$tarih[ekim$gun == "7"])
g_ekim <- bind_rows(
  transmute(ekim, zaman, deger = PTF, seri = "PTF (TL/MWh)"),
  transmute(ekim, zaman, deger = net_GWh, seri = "Net talep (GWh)")) |>
  mutate(seri = factor(seri, levels = c("PTF (TL/MWh)", "Net talep (GWh)"))) |>
  ggplot(aes(zaman, deger)) +
  geom_line(colour = "steelblue4", linewidth = 0.4) +
  geom_vline(xintercept = as.POSIXct(pazarlar) + hours(12), colour = "darkorange3", linetype = "dashed") +
  facet_wrap(~ seri, ncol = 1, scales = "free_y") +
  scale_x_datetime(date_breaks = "1 week", date_labels = "%d.%m") +
  labs(x = NULL, y = NULL, title = "Ekim 2026: PTF ve net talep saat saat",
       subtitle = "Her saat bir gözlem. Turuncu kesikli çizgi: pazar günleri öğle saati")
ggsave("cikti/16_ekim_zaman.png", g_ekim, width = 12, height = 5.5, dpi = 150)

# Histogramlar: PTF, net talep, güneş
g_hist <- veri |>
  transmute(PTF, ust, `Net talep` = net_GWh, `Güneş` = Gunes_GWh) |>
  pivot_longer(-ust, names_to = "degisken", values_to = "deger") |>
  mutate(degisken = factor(degisken, levels = c("PTF", "Net talep", "Güneş")),
         isaret = case_when(
           degisken == "PTF" & (deger <= 0 | deger >= ust) ~ "PTF: 0 ya da limitte (sansür)",
           degisken == "Net talep" & (deger < 20 | deger > 45) ~ "Net talep: seyrek uçlar (< 20, > 45 GWh)",
           degisken == "Güneş" & deger < 0.1 ~ "Güneş: sıfıra yakın (gece)",
           TRUE ~ "Diğer saatler"),
         isaret = factor(isaret, levels = c("Diğer saatler", "PTF: 0 ya da limitte (sansür)",
                                            "Net talep: seyrek uçlar (< 20, > 45 GWh)", "Güneş: sıfıra yakın (gece)"))) |>
  ggplot(aes(deger, fill = isaret)) + geom_histogram(bins = 50) +
  facet_wrap(~ degisken, scales = "free", nrow = 1) +
  scale_fill_manual(values = c("grey70", "firebrick", "darkorange2", "goldenrod2"), name = NULL) +
  labs(x = "PTF: TL/MWh; net talep ve güneş: GWh", y = "Saat sayısı", title = "Model kararını belirleyen dağılımlar") +
  theme(legend.position = "bottom", legend.text = element_text(size = 11), strip.text = element_text(size = 13))
ggsave("cikti/17_histogramlar.png", g_hist, width = 12, height = 5, dpi = 150)

# Kutu grafikleri ve uç değerler
uc_deger <- veri |>
  select(PTF, YTP = YTP_GWh, `Güneş` = Gunes_GWh, `Rüzgâr` = Ruzgar_GWh, `Net talep` = net_GWh) |>
  pivot_longer(everything(), names_to = "degisken", values_to = "deger") |>
  group_by(degisken) |>
  summarise(q1 = quantile(deger, .25), q3 = quantile(deger, .75),
            alt = q1 - 1.5 * (q3 - q1), ust_s = q3 + 1.5 * (q3 - q1),
            uc_alt = sum(deger < alt), uc_ust = sum(deger > ust_s), .groups = "drop")
print(uc_deger); write_csv(uc_deger, "cikti/uc_degerler.csv")
g_kutu <- veri |>
  select(PTF, YTP = YTP_GWh, `Güneş` = Gunes_GWh, `Rüzgâr` = Ruzgar_GWh, `Net talep` = net_GWh) |>
  pivot_longer(everything(), names_to = "degisken", values_to = "deger") |>
  mutate(degisken = factor(degisken, levels = c("PTF", "Net talep", "YTP", "Güneş", "Rüzgâr"))) |>
  ggplot(aes(x = "", y = deger)) + geom_boxplot(outlier.colour = "firebrick", outlier.size = 0.6) +
  facet_wrap(~ degisken, scales = "free_y", nrow = 1) +
  labs(x = NULL, y = NULL, title = "Kutu grafikleri ve uç değerler", subtitle = "Kırmızı noktalar: kutunun 1,5 katı ötesinde kalan saatler")
ggsave("cikti/18_kutu_uc.png", g_kutu, width = 12, height = 5, dpi = 150)


# ---- 6) Eğitim ve test ayrımı ------------------------------------------------
kesim  <- max(veri$zaman) - days(45)                 # son 45 gün test
egitim <- filter(veri, zaman <= kesim)
test   <- filter(veri, zaman >  kesim)
cat("Eğitim:", nrow(egitim), "saat | Test:", nrow(test), "saat |",
    format(min(test$zaman), "%d.%m.%Y"), "-", format(max(test$zaman), "%d.%m.%Y"), "\n")

# AR(1) için: verinin başı ve 12.05.2026 boşluğundan sonraki ilk saat
egitim$ar_start <- c(TRUE, diff(as.numeric(egitim$zaman)) != 3600)

kn <- list(saat_num = c(0, 24))     # döngüsel saat spline'ı için uç noktalar

# ---- 7) Baseline -------------------------------------------------------------
# Karşılaştırma noktası: Adım 1'deki doğrusal regresyon (m_lin). rMAE = MAE / MAE(baseline)

# ---- 8) Model formülleri ve hata ölçüleri ------------------------------------
# Akarsu ve barajlı üretim modelde yok: ikisi de fiyata tepki veriyor (su biriktirilip pahalı saatlere kaydırılıyor)
kontrol_p <- "SM + gun + tatil + ay + donem"                               # parametrik
kontrol_g <- "s(saat_num, bs = 'cc', by = mevsim, k = 12) + gun + tatil + ay + donem"  # GAM

f_lin <- function(y) as.formula(paste(y, "~ net_GWh + Gunes_GWh + Ruzgar_GWh +", kontrol_p))
f_pol <- function(d) as.formula(sprintf(
  "PTF ~ poly(net_GWh, %d) + poly(Gunes_GWh, %d) + poly(Ruzgar_GWh, %d) + %s", d, d, d, kontrol_p))
f_gam <- function(y) as.formula(paste(y, "~ s(net_GWh, k = 15) + s(Gunes_GWh) + s(Ruzgar_GWh) +", kontrol_g))

# Ölçüler
sinirla <- function(p, ust) pmin(pmax(p, 0), ust)
tahmin  <- function(m, d = test) {
  p <- if (inherits(m, "survreg")) predict(m, newdata = d, type = "lp") else predict(m, newdata = d)
  sinirla(as.numeric(p), d$ust)
}
olc <- function(p, y = test$PTF) c(RMSE = sqrt(mean((y - p)^2)), MAE = mean(abs(y - p)))

# ---- 9) GAM'i anlatan şekiller -----------------------------------------------
# Baz fonksiyonları ve ceza parametresinin etkisi: 2026 baharı öncesinden 3.000 saatlik örneklem
set.seed(1)
d <- veri |> filter(tarih < as.Date("2026-02-01")) |> slice_sample(n = 3000)

# 1) Baz fonksiyonları ve ağırlıklı toplamları (kısıtsız kübik B-spline, 8 baz)
x <- seq(min(d$net_GWh), max(d$net_GWh), length.out = 300)
sm <- smoothCon(s(net_GWh, bs = "bs", k = 8), data = d, absorb.cons = FALSE)[[1]]
B  <- sm$X
bet <- coef(lm(d$PTF ~ B - 1))
Bx <- PredictMat(sm, data.frame(net_GWh = x))
baz_ham <- map_dfr(1:8, function(j) tibble(x = x, y = Bx[, j], j = j))
baz_agr <- map_dfr(1:8, function(j) tibble(x = x, y = Bx[, j] * bet[j], j = j))
toplam  <- tibble(x = x, y = as.numeric(Bx %*% bet))
p1 <- ggplot(baz_ham, aes(x, y, group = j)) + geom_line(colour = "steelblue4", linewidth = 0.9) +
  labs(x = "Net talep (GWh)", y = "bⱼ(x)", title = "1) 8 baz fonksiyonu", subtitle = "Kübik B-spline: her biri x'in bir bölgesinde etkili, başka yerde 0")
p2 <- ggplot() + geom_line(data = baz_agr, aes(x, y, group = j), colour = "grey60", linewidth = 0.8) +
  geom_line(data = toplam, aes(x, y), colour = "firebrick", linewidth = 1.6) +
  labs(x = "Net talep (GWh)", y = "PTF (TL/MWh)", title = "2) βⱼ ile ağırlıklandır ve topla",
       subtitle = "Gri: βⱼ · bⱼ(x). Kırmızı: f(x) = Σ βⱼ · bⱼ(x)")
png("cikti/gam_baz.png", width = 1800, height = 750, res = 150)
gridExtra::grid.arrange(p1, p2, ncol = 2)
dev.off()

# 2) Ceza parametresi: az, REML ile seçilen, çok
m_az  <- gam(PTF ~ s(net_GWh, k = 40), data = d, sp = 1e-6)
m_rem <- gam(PTF ~ s(net_GWh, k = 40), data = d, method = "REML")
m_cok <- gam(PTF ~ s(net_GWh, k = 40), data = d, sp = 1e6)
edf <- function(m) round(sum(m$edf) - 1, 1)
eg <- bind_rows(
  tibble(x = x, y = predict(m_az,  data.frame(net_GWh = x)), m = paste0("λ çok küçük: edf = ", edf(m_az))),
  tibble(x = x, y = predict(m_rem, data.frame(net_GWh = x)), m = paste0("λ REML ile: edf = ", edf(m_rem))),
  tibble(x = x, y = predict(m_cok, data.frame(net_GWh = x)), m = paste0("λ çok büyük: edf = ", edf(m_cok))))
eg$m <- factor(eg$m, levels = unique(eg$m))
g_b <- ggplot(d, aes(net_GWh, PTF)) +
  geom_point(alpha = 0.15, size = 0.6, colour = "grey40") +
  geom_line(data = eg, aes(x, y), colour = "firebrick", linewidth = 1.2) +
  facet_wrap(~ m) +
  labs(x = "Net talep (GWh)", y = "PTF (TL/MWh)")
ggsave("cikti/gam_ceza.png", g_b, width = 12, height = 4.5, dpi = 150)
cat("edf: λ küçük", edf(m_az), "| REML", edf(m_rem), "| λ büyük", edf(m_cok), "\n")

# ---- 10) Adım 1: Modeller ----------------------------------------------------
# 10a) Doğrusal (baseline)
m_lin <- lm(f_lin("PTF"), data = egitim)

# 10b) Polinom: 1–7. derece, AIC ile seçim
pol_modeller <- lapply(1:7, function(d) lm(f_pol(d), data = egitim))
pol_tablo <- data.frame(derece = 1:7,
                        AIC = sapply(pol_modeller, AIC),
                        BIC = sapply(pol_modeller, BIC),
                        test_RMSE = sapply(pol_modeller, function(m) olc(tahmin(m))["RMSE"]))
pol_secilen <- which.min(pol_tablo$AIC)
print(pol_tablo); cat("Seçilen derece:", pol_secilen, "\n")
m_pol <- pol_modeller[[pol_secilen]]
write_csv(pol_tablo, "cikti/polinom_derece.csv")

g5 <- pol_tablo |>
  select(derece, `AIC (eğitim)` = AIC, `RMSE (test, TL/MWh)` = test_RMSE) |>
  pivot_longer(-derece) |>
  group_by(name) |> mutate(en_iyi = value == min(value)) |> ungroup() |>
  ggplot(aes(derece, value)) +
  geom_line(colour = "steelblue4") +
  geom_point(aes(colour = en_iyi), size = 3, show.legend = FALSE) +
  geom_text(data = \(d) filter(d, en_iyi), aes(label = paste0("en iyi: ", derece, ". derece"), hjust = ifelse(derece < 4, -0.15, 0.5), vjust = ifelse(derece < 4, 0.5, -1.4)),
            colour = "firebrick", size = 4) +
  scale_colour_manual(values = c("FALSE" = "steelblue4", "TRUE" = "firebrick")) +
  scale_y_continuous(labels = scales::label_number(big.mark = ".", decimal.mark = ","), expand = expansion(mult = c(0.08, 0.15))) +
  facet_wrap(~ name, scales = "free_y") + scale_x_continuous(breaks = 1:7) +
  labs(x = "Polinom derecesi", y = NULL,
       title = "Polinom derecesi: eğitimde AIC düşüyor, testte hata artıyor",
       subtitle = "Kırmızı: her ölçüte göre en iyi derece. AIC ile seçilen derece 6")
ggsave("cikti/05_polinom_derece.png", g5, width = 10, height = 4.5, dpi = 150)

# 10c) GAM
m_gam <- gam(f_gam("PTF"), data = egitim, knots = kn, method = "REML")

# 10d) Tobit (doğrusal sansürlü regresyon)
m_tob <- survreg(update(f_lin("PTF"), Surv(y_alt, y_ust, type = "interval2") ~ .),
                 data = egitim, dist = "gaussian")

# 10e) Sansürlü GAM (cnorm ailesi; en uzun süren adım)
m_cgam <- gam(f_gam("y_cens"), family = cnorm(), data = egitim, knots = kn, method = "REML")

# ---- 11) Karşılaştırma: eğitim (R², AIC) ve test (RMSE, MAE) -----------------
modeller <- list("Doğrusal" = m_lin, "Polinom" = m_pol, "GAM" = m_gam,
                 "Tobit" = m_tob, "Sansürlü GAM" = m_cgam)
tahminler <- lapply(modeller, tahmin)

tablo <- tibble(
  model       = names(tahminler),
  olabilirlik = c("Normal", "Normal", "Normal", "Sansürlü", "Sansürlü"),
  RMSE        = sapply(tahminler, function(p) olc(p)["RMSE"]),
  MAE         = sapply(tahminler, function(p) olc(p)["MAE"]),
  AIC         = sapply(modeller, AIC)
) |>
  mutate(rMAE = MAE / MAE[model == "Doğrusal"],            # baseline doğrusal modele göre göreli MAE
         across(c(RMSE, MAE, AIC), ~ round(.x, 1)), rMAE = round(rMAE, 3))
print(tablo, n = Inf)
write_csv(tablo, "cikti/karsilastirma_tablosu.csv")
# Not: AIC yalnızca aynı olabilirlik grubunda (Normal / Sansürlü) karşılaştırılabilir.

# Eğitim verisinde açıklama gücü
r2 <- c(dogrusal = summary(m_lin)$adj.r.squared, polinom = summary(m_pol)$adj.r.squared,
        gam = summary(m_gam)$r.sq)
print(round(r2, 3))

# Test hatalarının çubuk grafiği
g6 <- tablo |>
  mutate(model = fct_reorder(model, RMSE)) |>
  pivot_longer(c(RMSE, MAE)) |>
  ggplot(aes(value, model)) + geom_col(fill = "steelblue4") +
  facet_wrap(~ name, scales = "free_x") +
  labs(x = "TL/MWh (test dönemi)", y = NULL, title = "Test dönemi hata karşılaştırması")
ggsave("cikti/06_karsilastirma.png", g6, width = 10, height = 4, dpi = 150)

# Test dönemi: gerçek ve tahmin
g7 <- tibble(zaman = test$zaman, Gerçek = test$PTF,
             `Doğrusal (baseline)` = tahminler[["Doğrusal"]],
             `Tobit (testte en iyi)` = tahminler[["Tobit"]],
             `Sansürlü GAM` = tahminler[["Sansürlü GAM"]]) |>
  pivot_longer(-c(zaman, Gerçek), names_to = "model", values_to = "tahmin") |>
  mutate(model = factor(model, levels = c("Doğrusal (baseline)", "Tobit (testte en iyi)", "Sansürlü GAM"))) |>
  group_by(model) |>
  mutate(model_et = paste0(model, " · ortalama sapma ", format(round(mean(Gerçek - tahmin)), big.mark = "."), " TL/MWh")) |>
  ungroup() |>
  mutate(model_et = factor(model_et, levels = unique(model_et[order(model)]))) |>
  ggplot(aes(zaman)) +
  geom_line(aes(y = Gerçek), colour = "black", linewidth = 0.3) +
  geom_line(aes(y = tahmin), colour = "firebrick", linewidth = 0.3) +
  facet_wrap(~ model_et, ncol = 1) +
  labs(x = NULL, y = "PTF (TL/MWh)", title = "Test dönemi: gerçek (siyah) ve tahmin (kırmızı)",
       subtitle = "Ortalama sapma = gerçek − tahmin; pozitif değer modelin fiyatı düşük tahmin ettiğini gösterir")
ggsave("cikti/07_test_tahmin.png", g7, width = 10, height = 7, dpi = 150)

# ---- 12) Model eğrileri ve sansürlü GAM terimleri ----------------------------
izgara <- egitim |> slice(rep(1, 200)) |>
  mutate(net_GWh    = seq(quantile(egitim$net_GWh, .005), quantile(egitim$net_GWh, .995), length.out = 200),
         Gunes_GWh  = median(egitim$Gunes_GWh), Ruzgar_GWh = median(egitim$Ruzgar_GWh),
         saat_num = 12, saat = factor("12", levels = levels(egitim$saat)),
         mevsim = factor("sonbahar", levels = levels(egitim$mevsim)),
         gun = factor("3", levels = levels(egitim$gun)), tatil = factor("normal", levels = levels(egitim$tatil)),
         ay = factor("10", levels = levels(egitim$ay)), donem = factor("4500", levels = levels(egitim$donem)))
izgara$SM <- saat_mevsim_matris(izgara)

egriler <- bind_rows(lapply(c("Doğrusal", "Polinom", "GAM", "Sansürlü GAM"), function(nm) {
  tibble(net_GWh = izgara$net_GWh, tahmin = as.numeric(predict(modeller[[nm]], newdata = izgara)), model = nm)
}))
egriler$model <- factor(egriler$model, levels = c("Doğrusal", "Polinom", "GAM", "Sansürlü GAM"))
g8 <- ggplot(egitim, aes(net_GWh, PTF)) +
  geom_point(alpha = 0.06, size = 0.3, colour = "grey40") +
  geom_line(data = egriler, aes(y = tahmin, colour = model), linewidth = 1) +
  geom_hline(yintercept = c(0, 4500), linetype = "dotted") +
  annotate("text", x = min(egitim$net_GWh), y = c(0, 4500), vjust = -0.4, hjust = 0, size = 3.3,
           label = c("PTF alt limiti: 0 TL", "PTF üst limiti: 4.500 TL")) +
  labs(x = "Net talep (GWh)", y = "PTF (TL/MWh)", colour = NULL,
       title = "Net talep arttıkça PTF yükseliyor",
       subtitle = "Gri noktalar: gerçek saatler. Çizgiler: modellerin tahmini (Ekim, çarşamba 12:00; güneş ve rüzgâr ortanca değerde)") +
  theme(legend.position = "bottom")
ggsave("cikti/08_model_egrileri.png", g8, width = 10, height = 6, dpi = 150)

# Sansürlü GAM'in kısmi etkileri: 3 değişken + 4 mevsimin saat etkisi
png("cikti/09_kismi_etkiler.png", width = 1800, height = 900, res = 130)
par(mfrow = c(2, 4), mar = c(4, 4, 2, 1))
basliklar <- c("Net talep", "Güneş", "Rüzgâr", "Saat (kış)", "Saat (ilkbahar)", "Saat (yaz)", "Saat (sonbahar)")
for (i in 1:7) plot(m_cgam, select = i, shade = TRUE, shade.col = "lightsteelblue", main = basliklar[i],
                    xlab = if (i <= 3) "GWh" else "Saat", ylab = "Kısmi etki (TL/MWh)")
dev.off()

summary(m_cgam)
s_tablo <- data.frame(terim = rownames(summary(m_cgam)$s.table),
                      edf = round(summary(m_cgam)$s.table[, "edf"], 2),
                      p = signif(summary(m_cgam)$s.table[, 4], 3), row.names = NULL)
print(s_tablo); write_csv(s_tablo, "cikti/son_model_terimler.csv")

# ---- 13) 1 GWh ek güneş / rüzgâr üretiminin etkisi (sansürlü GAM) ------------
d_gunes  <- mutate(veri, Gunes_GWh  = Gunes_GWh  + 1, net_GWh = net_GWh - 1)
d_ruzgar <- mutate(veri, Ruzgar_GWh = Ruzgar_GWh + 1, net_GWh = net_GWh - 1)

taban <- as.numeric(predict(m_cgam, newdata = veri))
p_g   <- as.numeric(predict(m_cgam, newdata = d_gunes))
p_r   <- as.numeric(predict(m_cgam, newdata = d_ruzgar))

etki <- veri |>
  mutate(yap_gunes  = p_g - taban,                                             # yapısal (gizli fiyat)
         yap_ruzgar = p_r - taban,
         pi_gunes   = sinirla(p_g, ust) - sinirla(taban, ust),                 # gerçekleşen piyasa
         pi_ruzgar  = sinirla(p_r, ust) - sinirla(taban, ust))

etki_ozet <- tibble(
  kaynak        = c("Güneş", "Rüzgâr"),
  yapisal_etki  = round(c(mean(etki$yap_gunes), mean(etki$yap_ruzgar)), 1),
  piyasa_etkisi = round(c(mean(etki$pi_gunes),  mean(etki$pi_ruzgar)),  1))
print(etki_ozet); write_csv(etki_ozet, "cikti/etki_ozet.csv")

etki_bolge <- etki |>
  mutate(bolge = cut(net_GWh, quantile(net_GWh, 0:4/4), include.lowest = TRUE, dig.lab = 3)) |>
  group_by(bolge) |>
  summarise(saat = n(), gunes = mean(pi_gunes), ruzgar = mean(pi_ruzgar))
etki_mevsim <- etki |> group_by(mevsim) |>
  summarise(gunes = mean(pi_gunes), ruzgar = mean(pi_ruzgar))
print(etki_bolge); print(etki_mevsim)
write_csv(etki_bolge, "cikti/etki_net_talep.csv"); write_csv(etki_mevsim, "cikti/etki_mevsim.csv")

g10 <- etki_bolge |>
  pivot_longer(c(gunes, ruzgar), names_to = "kaynak") |>
  mutate(kaynak = recode(kaynak, gunes = "Güneş", ruzgar = "Rüzgâr")) |>
  ggplot(aes(bolge, value, fill = kaynak)) + geom_col(position = "dodge") +
  scale_fill_manual(values = c("goldenrod", "steelblue")) +
  labs(x = "Net talep çeyrekleri (GWh)", y = "PTF değişimi (TL/MWh)", fill = NULL,
       title = "1 GWh ek üretimin PTF'ye etkisi (gerçekleşen piyasa etkisi)")
ggsave("cikti/10_etki_net_talep.png", g10, width = 9, height = 4.5, dpi = 150)

# ---- 14) Adım 2: Artık analizi ve AR(1) düzeltmesi ---------------------------
gam.check(m_gam)   # konsola k-indeksi ve yakınsama bilgisi
# gam.check'in dört paneli, Türkçe etiketlerle
gc_d <- tibble(tahmin = fitted(m_gam), artik = residuals(m_gam), gercek = egitim$PTF)
gc1 <- ggplot(gc_d, aes(sample = artik)) + stat_qq(size = 0.3, colour = "grey30") + stat_qq_line(colour = "firebrick") +
  labs(x = "Normal dağılım kantilleri", y = "Artık (TL/MWh)", title = "Q-Q grafiği")
gc2 <- ggplot(gc_d, aes(tahmin, artik)) + geom_point(size = 0.2, alpha = 0.2) + geom_hline(yintercept = 0, colour = "firebrick") +
  labs(x = "Tahmin (TL/MWh)", y = "Artık (TL/MWh)", title = "Artık – tahmin")
gc3 <- ggplot(gc_d, aes(artik)) + geom_histogram(bins = 50, fill = "steelblue4") +
  labs(x = "Artık (TL/MWh)", y = "Saat sayısı", title = "Artıkların dağılımı")
gc4 <- ggplot(gc_d, aes(tahmin, gercek)) + geom_point(size = 0.2, alpha = 0.2) + geom_abline(colour = "firebrick") +
  labs(x = "Tahmin (TL/MWh)", y = "Gerçek PTF (TL/MWh)", title = "Gerçek – tahmin")
png("cikti/11_gam_check.png", width = 1500, height = 1050, res = 150)
gridExtra::grid.arrange(gc1, gc2, gc3, gc4, ncol = 2)
dev.off()

rho <- acf(residuals(m_gam), plot = FALSE)$acf[2]
cat("AR(1) katsayısı (rho):", round(rho, 3), "\n")

m_gam_ar <- bam(f_gam("PTF"), data = egitim, knots = kn,
                rho = rho, AR.start = egitim$ar_start, method = "fREML")

lb <- tibble(model = c("GAM", "GAM + AR(1)"),
             LjungBox_24 = c(Box.test(residuals(m_gam), lag = 24, type = "Ljung-Box")$statistic,
                             Box.test(m_gam_ar$std.rsd, lag = 24, type = "Ljung-Box")$statistic),
             acf_1 = c(rho, acf(m_gam_ar$std.rsd, plot = FALSE)$acf[2]),
             acf_24 = c(acf(residuals(m_gam), plot = FALSE)$acf[25], acf(m_gam_ar$std.rsd, plot = FALSE)$acf[25]))
print(lb); write_csv(lb, "cikti/otokorelasyon.csv")

png("cikti/12_acf.png", width = 1500, height = 600, res = 130)
par(mfrow = c(1, 2))
acf(residuals(m_gam), lag.max = 72, main = "GAM artıkları")
acf(m_gam_ar$std.rsd, lag.max = 72, main = "GAM + AR(1) artıkları")
dev.off()

ar_karsilastir <- data.frame(
  terim         = rownames(summary(m_gam)$s.table),
  edf           = round(summary(m_gam)$s.table[, "edf"], 2),
  p_duzeltmesiz = signif(summary(m_gam)$s.table[, "p-value"], 3),
  edf_ar1       = round(summary(m_gam_ar)$s.table[, "edf"], 2),
  p_ar1         = signif(summary(m_gam_ar)$s.table[, "p-value"], 3), row.names = NULL)
print(ar_karsilastir); write_csv(ar_karsilastir, "cikti/ar1_karsilastirma.csv")

# Net talep eğrisi: AR(1) düzeltmesi öncesi ve sonrası
png("cikti/13_ar1_net_talep.png", width = 1400, height = 600, res = 130)
par(mfrow = c(1, 2))
plot(m_gam,    select = 1, shade = TRUE, main = "GAM: net talep")
plot(m_gam_ar, select = 1, shade = TRUE, main = "GAM + AR(1): net talep")
dev.off()

# ---- 15) Ek varsayım kontrolleri: Q-Q, saat bazında ve zamana göre artıklar ----
ar_rsd <- m_gam_ar$std.rsd   # AR(1) ile düzeltilmiş (beyazlatılmış) artıklar

png("cikti/20_qq.png", width = 1800, height = 800, res = 150)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1))
qqnorm(egitim$PTF, main = "PTF", ylab = "PTF (TL/MWh)", xlab = "Normal dağılım kantilleri",
       pch = 16, cex = 0.3, col = "grey30"); qqline(egitim$PTF, col = "firebrick", lwd = 2)
qqnorm(ar_rsd, main = "GAM + AR(1) artıkları", ylab = "AR(1) düzeltilmiş artık", xlab = "Normal dağılım kantilleri",
       pch = 16, cex = 0.3, col = "grey30"); qqline(ar_rsd, col = "firebrick", lwd = 2)
dev.off()

saat_art <- tibble(saat = factor(egitim$saat_num), artik = residuals(m_gam))
saat_ozet <- saat_art |> group_by(saat) |>
  summarise(ortalama = mean(artik), medyan = median(artik), iqr = IQR(artik), .groups = "drop")
print(saat_ozet, n = 24); write_csv(saat_ozet, "cikti/artik_saat.csv")
g_saat <- ggplot(saat_art, aes(saat, artik)) +
  geom_boxplot(outlier.size = 0.3, outlier.alpha = 0.3) +
  geom_hline(yintercept = 0, colour = "firebrick") +
  labs(x = "Saat", y = "Artık (TL/MWh)", title = "Saat bazında GAM artıkları")
ggsave("cikti/21_artik_saat.png", g_saat, width = 12, height = 5, dpi = 150)

g_zaman <- tibble(zaman = egitim$zaman, artik = residuals(m_gam)) |>
  ggplot(aes(zaman, artik)) +
  geom_point(size = 0.2, alpha = 0.25, colour = "grey30") +
  geom_smooth(colour = "firebrick", se = FALSE, method = "gam", formula = y ~ s(x, k = 30)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_x_datetime(date_breaks = "3 months", date_labels = "%m.%Y") +
  labs(x = NULL, y = "Artık (TL/MWh)", title = "GAM artıkları zamana göre",
       subtitle = "Kırmızı: düzleştirilmiş ortalama artık. Sıfırdan uzaklaştığı dönemlerde model sistematik yanılıyor")
ggsave("cikti/22_artik_zaman.png", g_zaman, width = 12, height = 5, dpi = 150)
cat("En büyük artık:", format(egitim$zaman[which.max(abs(residuals(m_gam)))]), round(max(abs(residuals(m_gam)))), "\n")

# Not: AR(1) yalnızca normal (Gaussian) GAM'e uygulanabiliyor (bam + rho).
# Sansürlü GAM'in p değerleri otokorelasyon nedeniyle olduğundan küçük olabilir.

saveRDS(list(tablo = tablo, etki = etki_ozet, etki_bolge = etki_bolge,
             etki_mevsim = etki_mevsim, pol = pol_tablo, s_tablo = s_tablo, ar = ar_karsilastir,
             lb = lb, ozet = ozet, kor_p = kor_p, kor_s = kor_s, rho = rho, r2 = r2,
             n = c(toplam = nrow(veri), egitim = nrow(egitim), test = nrow(test)),
             sansur = c(alt = sum(veri$PTF <= 0), ust = sum(veri$PTF >= veri$ust))),
        "cikti/sonuclar.rds")

# ---- 16) Sunumdaki grafikler: tek klasörde, slayt sırasıyla ------------------
# Yalnızca sunumda kullanılan grafikler cikti/sunum/ klasörüne slayt numarası ve adıyla kopyalanır.
# Böylece sunumdaki görsellerle bu betiğin ürettiği dosyalar tek tek karşılaştırılabilir.
# Sunum 33 slayt. Slayt 4 (arz bloğu) ve 5 (merit-order eğrisi) kavramsal şemalardır; veriden üretilmez, burada yoktur.
unlink("cikti/sunum", recursive = TRUE)            # önceki çalıştırmalardan kalan eski kopyaları temizle
dir.create("cikti/sunum", showWarnings = FALSE)
sunum_grafikleri <- tribble(
  ~slayt, ~slayt_adi,                                   ~dosya,
  9, "Saatlik PTF, ham veri",                       "02_saatlik_ptf.png",
  10, "Kaynak bazında üretimin gün içi dağılımı",    "03c_kaynak_saat.png",
  11, "Kaynak bazında üretim ve PTF",                "03b_kaynak_ptf.png",
  12, "Korelasyon ısı haritası",                     "14_korelasyon_isi.png",
  13, "PTF ve net talep",                            "04_ptf_net_talep.png",
  14, "PTF ve net talep, güneş/rüzgâr renkli",       "15_ptf_net_renkli.png",
  15, "Ekim 2026: PTF ve net talep",                 "16_ekim_zaman.png",
  16, "PTF limit dönemlerine göre dağılım",          "01_ptf_dagilim.png",
  17, "Kutu grafikleri ve uç değerler",              "18_kutu_uc.png",
  20, "GAM: baz fonksiyonları",                      "gam_baz.png",
  21, "Motosiklet örneği",                           "19_motosiklet.png",
  22, "GAM: ceza parametresi",                       "gam_ceza.png",
  25, "Polinom derecesi",                            "05_polinom_derece.png",
  27, "Test dönemi tahminleri",                      "07_test_tahmin.png",
  28, "Net talep eğrileri, dört model",              "08_model_egrileri.png",
  29, "gam.check",                                   "11_gam_check.png",
  30, "ACF ve AR(1) düzeltmesi",                     "12_acf.png",
  31, "1 GWh ek üretimin etkisi",                    "10_etki_net_talep.png")

sunum_grafikleri <- sunum_grafikleri |>
  mutate(hedef = sprintf("cikti/sunum/s%02d_%s", slayt, dosya),
         var_mi = file.exists(file.path("cikti", dosya)),
         kopyalandi = ifelse(var_mi, file.copy(file.path("cikti", dosya), hedef, overwrite = TRUE), FALSE),
         sha256 = ifelse(var_mi, sapply(hedef, function(f) digest::digest(file = f, algo = "sha256")), NA))
print(select(sunum_grafikleri, slayt, slayt_adi, kopyalandi), n = Inf)
write_csv(sunum_grafikleri, "cikti/sunum/sunum_grafikleri.csv")
if (!all(sunum_grafikleri$kopyalandi))         # eksik grafik varsa burada durur
  stop("Eksik grafik: ", paste(sunum_grafikleri$dosya[!sunum_grafikleri$kopyalandi], collapse = ", "),
       ". 19_motosiklet.png için önce gam_ornek_motosiklet.R çalıştırılmalı.")

cat("Bitti.\n")
