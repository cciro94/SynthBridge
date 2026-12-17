#  Figura 2 del report (7.2): immagini generate per sorgente contro rapporto
#  di distanza tra generate e tra reali.
#
#  Va lanciato DOPO analisi_immagini.R (legge analisi/<dataset>/per_classe.csv).
#  PRIMA DI USARLO: cambia BASE e controlla il vettore DS.  Pacchetto: ggplot2.
#  Output: analisi/figura_riuso.png

library(ggplot2)
BASE <- "/Users/fefy/Desktop/dataset_progetto"
DS <- c(TrashNet = "trash", Food11 = "food", ChestXRay = "chest", COVID19 = "covid")
d <- do.call(rbind, lapply(names(DS), function(n) {
  x <- read.csv(file.path(BASE, "analisi", DS[[n]], "per_classe.csv"))
  x$dataset <- n; x
}))
d$rapporto <- d$med_nn_gen_gen / d$med_nn_reale_reale
p <- ggplot(d, aes(generate_per_sorgente, rapporto, colour = dataset)) +
  geom_hline(yintercept = 1, linetype = 2, colour = "grey50") +
  geom_point(size = 3) +
  geom_text(aes(label = classe), vjust = -0.9, size = 3, show.legend = FALSE) +
  labs(x = "Immagini generate per sorgente",
       y = "Distanza tra generate / distanza tra reali", colour = NULL) +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom")
ggsave(file.path(BASE, "analisi", "figura_riuso.png"), p, width = 8, height = 5, dpi = 200)