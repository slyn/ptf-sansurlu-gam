# =============================================================================
# GAM'i anlatmak için örnek: motosiklet çarpışma verisi (MASS::mcycle, n = 133)
# Aynı veriye doğrusal, 3. derece polinom ve GAM uydurulur; AIC'leri karşılaştırılır.
# =============================================================================
# Gerekli paketler: tidyverse, mgcv, MASS (yalnızca mcycle verisi; R ile birlikte gelir)

library(tidyverse)
library(mgcv)

dir.create("cikti", showWarnings = FALSE)
theme_set(theme_minimal(base_size = 12) +
            theme(plot.background = element_rect(fill = "white", colour = NA)))   # PNG arka planı beyaz

data(mcycle, package = "MASS")
mc_lin <- lm(accel ~ times, data = mcycle)
mc_pol <- lm(accel ~ poly(times, 3), data = mcycle)
mc_gam <- gam(accel ~ s(times, k = 20), data = mcycle, method = "REML")
mc_x <- data.frame(times = seq(min(mcycle$times), max(mcycle$times), length.out = 300))
mc_eg <- bind_rows(
  tibble(mc_x, y = predict(mc_lin, mc_x), m = paste0("Doğrusal · AIC ", format(round(AIC(mc_lin), 1), decimal.mark = ","))),
  tibble(mc_x, y = predict(mc_pol, mc_x), m = paste0("Polinom (3. derece) · AIC ", format(round(AIC(mc_pol), 1), decimal.mark = ","))),
  tibble(mc_x, y = predict(mc_gam, mc_x), m = paste0("GAM (REML) · AIC ", format(round(AIC(mc_gam), 1), decimal.mark = ","), " · edf ", format(round(sum(mc_gam$edf) - 1, 1), decimal.mark = ","))))
mc_eg$m <- factor(mc_eg$m, levels = unique(mc_eg$m))
g_mc <- ggplot(mcycle, aes(times, accel)) + geom_point(colour = "grey55", size = 1.2) +
  geom_line(data = mc_eg, aes(times, y), colour = "firebrick", linewidth = 1.2) +
  facet_wrap(~ m) +
  labs(x = "Çarpmadan sonra geçen süre (ms)", y = "İvme (g)")
ggsave("cikti/19_motosiklet.png", g_mc, width = 12, height = 4.2, dpi = 150)
