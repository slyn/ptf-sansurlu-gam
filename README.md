# ptf-sansurlu-gam
## Veri
 
Kaynak: [EPİAŞ Şeffaflık Platformu](https://seffaflik.epias.com.tr), 01.01.2025 – 10.12.2026, saatlik. Kullanılan veri setleri:
 
- **Piyasa Takas Fiyatı (PTF):** gün öncesi piyasasında oluşan saatlik fiyat (TL/MWh)
- **Yük Tahmin Planı (YTP):** saatlik talep tahmini (MWh)
- **Kesinleşmiş Günlük Üretim Planı (KGÜP), ilk versiyon:** kaynak bazında saatlik planlanan üretim (MWh)
 
Platformdan indirilen dosyalar aşağıdaki adlarla `data/` klasörüne konmalı:
 
- `Piyasa_Takas_Fiyati-01012025-01012026.csv`
- `Piyasa_Takas_Fiyati-01012026-10122026.csv`
- `Yuk_Tahmin_Plani-01012025-01012026.csv`
- `Yuk_Tahmin_Plani-01012026-10122026.csv`
- `Kesinlesmis_Gunluk_Uretim_Plani_(KGUP)-Ilk_Versiyon-01012025-10122026.csv`


## Kullanılan paketler ve sürümleri
 
| Paket | Sürüm | Kullanım |
|---|---|---|
| R | 4.3.3 | |
| mgcv | **1.9-1** | GAM, sansürlü GAM (`cnorm`), AR(1) (`bam`) |
| nlme | 3.1-164 | mgcv bağımlılığı |
| Matrix | 1.6-5 | mgcv bağımlılığı |
| survival | 3.5-8 | Tobit (`survreg`) |
| tidyverse | 2.0.0 | veri işleme ve grafikler |
| ggplot2 | 3.4.4 | grafikler |
| dplyr | 1.1.4 | veri işleme |
| tidyr | 1.3.1 | veri işleme |
| readr | 2.1.5 | CSV okuma ve yazma |
| purrr | 1.0.2 | veri işleme |
| tibble | 3.2.1 | veri işleme |
| forcats | 1.0.0 | faktörler |
| stringr | 1.5.1 | metin işleme |
| lubridate | 1.9.3 | tarih ve saat |
| scales | 1.3.0 | eksen biçimleri |
| gridExtra | 2.3 | çok panelli grafikler |
| digest | 0.6.34 | sunum grafiklerinin sha256 özetleri |
| MASS | 7.3-60.0.1 | motosiklet örneği verisi (`mcycle`) |
