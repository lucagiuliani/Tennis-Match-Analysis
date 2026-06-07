# 1. Definiamo i nomi corretti che vogliamo per tutti
nomi_corretti <- c("Rank", "Player", "PrizeMoney", "Tournaments", "GrandSlams", "Anno")

# 2. Applichiamo questi nomi ai tre dataset che già hai in memoria
colnames(dati2004) <- nomi_corretti
colnames(dati2014) <- nomi_corretti
colnames(dati2024) <- nomi_corretti

# 3. Ora che sono perfettamente allineati, uniamoli
dataset_atp <- rbind(dati2004, dati2014, dati2024)

# 4. Verifica il risultato
View(dataset_atp)

# Elimina tutte le righe che contengono almeno un valore NA (vuoto)
dataset_atp_pulito <- na.omit(dataset_atp)

# Verifica il nuovo dataset
View(dataset_atp_pulito)


# Rimuovi i dataset singoli e la versione sporca
rm(dati2004, dati2014, dati2024, dataset_atp)

# Opzionale: rimuovi anche il vettore dei nomi, se non ti serve più
rm(nomi_corretti)




# Analisi della varianza (ANOVA) per vedere se le differenze tra gli anni sono significative
modello_anova <- aov(PrizeMoney ~ as.factor(Anno), data = dataset_atp_pulito)
summary(modello_anova)


# Salva l'ANOVA in un oggetto (se non lo avevi già chiamato così)
modello_anova <- aov(PrizeMoney ~ as.factor(Anno), data = dataset_atp_pulito)

# Fai il test di Tukey
TukeyHSD(modello_anova)




# Assicuriamoci di avere ggplot2
library(ggplot2)

# Filtriamo i dati solo per 2004 e 2024
dati_confronto <- subset(dataset_atp_pulito, Anno %in% c(2004, 2024))

# Creiamo il grafico
ggplot(dati_confronto, aes(x = as.factor(Anno), y = PrizeMoney, fill = as.factor(Anno))) +
  geom_boxplot(alpha = 0.7) +
  theme_minimal() +
  labs(title = "Confronto Guadagni ATP: 2004 vs 2024",
       subtitle = "Distribuzione dei premi nei top 20",
       x = "Anno",
       y = "Prize Money (USD)") +
  scale_fill_brewer(palette = "Set1")


# Analisi ANOVA per testare la significatività
modello_anova <- aov(PrizeMoney ~ as.factor(Anno), data = dataset_atp_pulito)
summary(modello_anova)
