#  Figura 3 del report (7.3): recall delle classi minoritarie e macro-F1
#  per dataset e scenario.
#
#  Va lanciato DOPO classificatore.R (legge classificatore_riepilogo.csv).
#  PRIMA DI USARLO: cambia BASE.  Pacchetto: ggplot2.
#  Output: analisi/figura_classificatore.png

library(ggplot2)

BASE <- "/Users/fefy/Desktop/dataset_progetto"
r <- read.csv(file.path(BASE, "analisi", "classificatore_riepilogo.csv"),
              check.names = FALSE)

scen <- c(A_sbilanciato  = "A: solo reale",
          B_bilanciato   = "B: reale + AugLy",
          C_duplicazione = "C: reale + duplicati")
metr <- c(recall_minoritarie = "Recall medio classi minoritarie",
          macro_f1           = "Macro-F1")

long <- do.call(rbind, lapply(names(metr), function(m)
  do.call(rbind, lapply(names(scen), function(s)
    data.frame(dataset  = r$dataset,
               metrica  = metr[[m]],
               scenario = scen[[s]],
               media    = r[[paste0(m, ".m.", s)]],
               sd       = r[[paste0(m, ".s.", s)]])))))

ord <- c("TrashNet", "Food11", "ChestXRay", "COVID19", "Vehicle")
long$dataset  <- factor(long$dataset, levels = ord,
                        labels = c("TrashNet", "Food-11", "Chest X-Ray", "COVID-19", "Vehicle*"))
long$scenario <- factor(long$scenario, levels = unname(scen))
long$metrica  <- factor(long$metrica, levels = unname(metr))

p <- ggplot(long, aes(dataset, media, fill = scenario)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  geom_errorbar(aes(ymin = media - sd, ymax = media + sd),
                position = position_dodge(width = 0.8), width = 0.25) +
  facet_wrap(~metrica) +
  scale_fill_manual(values = c("#9AA0A6", "#1B6EC2", "#E8A33D")) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  labs(x = NULL, y = NULL, fill = NULL,
       title = "Effetto del bilanciamento con AugLy sulla classificazione",
       caption = paste0("Random Forest su feature elementari, test solo reale. ",
                        "Barre di errore: dev. std. sui 5 semi (non include la variabilità dello split).\n",
                        "*Vehicle: il test contiene quasi-duplicati del training, risultati non interpretabili.")) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 25, hjust = 1),
        plot.caption = element_text(hjust = 0, size = 9),
        strip.text = element_text(face = "bold"))

out <- file.path(BASE, "analisi", "figura_classificatore.png")
ggsave(out, p, width = 11, height = 5.5, dpi = 200)
message("Salvata in ", out)
print(p)