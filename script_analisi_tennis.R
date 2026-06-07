# ==============================================================================
# PUNTO 1: CARICAMENTO E PULIZIA DEI DATI
# ==============================================================================


# ==============================================================================
# INSTALLAZIONE E CARICAMENTO PACCHETTI (Eseguire una sola volta)
# ==============================================================================

# ==============================================================================
# INSTALLAZIONE E CARICAMENTO LIBRERIE COMPLETE
# ==============================================================================

# INSTALLAZIONE (Eseguire una volta sola - togli il # se non le hai mai installate)
 install.packages("tidyverse")
 install.packages("broom")
 install.packages("corrplot")
 install.packages("ggthemes")
 install.packages("car")

# CARICAMENTO (Eseguire ogni volta che apri R)
library(tidyverse) # Include dplyr, ggplot2, tidyr, readr (indispensabili)
library(broom)     # Per trasformare i modelli in tabelle
library(corrplot)  # Per le matrici di correlazione
library(ggthemes)  # Per grafici dallo stile professionale
library(car)       # Utile per test ANOVA avanzati e diagnostica modelli


# --- 1.1 ATTIVAZIONE LIBRERIE ---
library(readr)
library(dplyr)
library(ggplot2)
library(tidyr)

# --- 1.2 CARICAMENTO FILE ---
Dataset <- read_delim("atp_trend_analysis.csv", delim = ";", show_col_types = FALSE)

# --- 1.3 SELEZIONE COLONNE ---
atp_subset <- Dataset %>%
  select(
    surface, tourney_level, best_of, anno,
    winner_name, winner_hand, winner_ht, winner_age, winner_rank,
    w_ace, w_df, w_svpt, w_1stIn, w_1stWon, w_2ndWon, w_SvGms, w_bpSaved, w_bpFaced,
    loser_name, loser_hand, loser_ht, loser_age, loser_rank,
    l_ace, l_df, l_svpt, l_1stIn, l_1stWon, l_2ndWon, l_SvGms, l_bpSaved, l_bpFaced,
    minutes
  )

# --- 1.4 FILTRO VALORI MANCANTI ---
atp_clean <- atp_subset %>%
  filter(!is.na(minutes) & !is.na(w_ace) & !is.na(l_ace) & 
           !is.na(winner_rank) & !is.na(loser_rank) & 
           !is.na(winner_ht) & !is.na(loser_ht))

# --- 1.5 CONVERSIONE CATEGORIE (FATTORI) ---
atp_clean <- atp_clean %>%
  mutate(
    surface = as.factor(surface),
    winner_hand = as.factor(winner_hand),
    loser_hand = as.factor(loser_hand),
    tourney_level = as.factor(tourney_level),
    best_of = as.factor(best_of)
  )

# --- 1.6 PULIZIA MEMORIA RAM ---
rm(Dataset)
rm(atp_subset)

print("--- PUNTO 1 COMPLETATO CON SUCCESSO ---")




# ==============================================================================
# GENERAZIONE TABELLA GRAFICA PERFETTA (Tema LIGHT ufficiale)
# ==============================================================================
if(!require(ggpubr)) install.packages("ggpubr")
if(!require(stringr)) install.packages("stringr")
library(ggpubr)
library(dplyr)
library(stringr)

# 1. Creazione dei dati con testi ottimizzati e senza N/A brutti
tabella_completa <- data.frame(
  Variabile   = c("anno", "winner_ht\nloser_ht", "winner_age\nloser_age", "w_ace\nl_ace", "minutes", "winner_rank\nloser_rank"),
  Tipo        = c("Fattore\n(Cat.)", "Numerica\nContinua", "Numerica\nContinua", "Numerica\nDiscreta", "Numerica\nContinua", "Numerica\nDiscreta"),
  Descrizione = c("Anno di riferimento dei match analizzati per i trend (2004, 2014, 2024).", 
                  "Altezza complessiva dei giocatori espressa in centimetri.", 
                  "Eta cronologica effettiva dei tennisti al momento del match.", 
                  "Numero totale di ace messi a segno dai giocatori nell'incontro.", 
                  "Durata complessiva del match di tennis calcolata in minuti.", 
                  "Posizione ufficiale nel ranking mondiale dei tennisti (classifica ATP)."),
  Media       = c("Fattore di\nControllo", "186.5 cm", "26.5 anni", "6.2 ace", "107.2 min", "59.2"),
  Range       = c("3 livelli\n(04-14-24)", "160 - 211 cm", "16.4 - 43.8 anni", "0 - 52 ace", "4 - 393 min", "1 - 1500")
)

# 2. Mandiamo a capo il testo della descrizione ogni 30 caratteri così non stringe la tabella
tabella_completa$Descrizione <- str_wrap(tabella_completa$Descrizione, width = 30)

# 3. Rinominiamo le colonne con titoli puliti
colnames(tabella_completa) <- c("Variabile", "Tipo di Dato", "Descrizione Operativa", "Valore Medio", "Range (Min - Max)")

# 4. Generazione visiva con tema "light" (supportato al 100% e chiarissimo)
ggtexttable(tabella_completa, rows = NULL, theme = ttheme("light", base_size = 9))





# ==============================================================================
# PUNTO 2.1: ANALISI DESCRITTIVA - DURATA MATCH E ACE (VINCITORI VS PERDENTI)
# ==============================================================================

install.packages("dplyr", dependencies = TRUE)
library(dplyr)

# Calcoliamo media, mediana e deviazione standard per minuti e ace
analisi_gioco <- atp_clean %>%
  summarise(
    # --- Durata dei match ---
    Minuti_Media = mean(minutes),
    Minuti_Mediana = median(minutes),
    Minuti_DevStd = sd(minutes),
    
    # --- Ace del Vincitore ---
    Ace_Vinc_Media = mean(w_ace),
    Ace_Vinc_Mediana = median(w_ace),
    
    # --- Ace del Perdente ---
    Ace_Perd_Media = mean(l_ace),
    Ace_Perd_Mediana = median(l_ace)
  )

print("--- RISULTATI: STRUTTURA DEL GIOCO ---")
print(analisi_gioco)



# ==============================================================================
# PUNTO 2.1: GRAFICI PER DURATA E ACE

library(ggplot2)
# ==============================================================================

# --- GRAFICO 1: ISTOGRAMMA DELLA DURATA DEI MATCH ---
# Questo grafico mostra come si distribuiscono i minuti di gioco
ggplot(atp_clean, aes(x = minutes)) +
  geom_histogram(binwidth = 10, fill = "skyblue", color = "black", alpha = 0.8) +
  geom_vline(aes(xintercept = mean(minutes), color = "Media"), linetype = "dashed", size = 1) +
  geom_vline(aes(xintercept = median(minutes), color = "Mediana"), linetype = "dashed", size = 1) +
  scale_color_manual(name = "Indicatori", values = c("Media" = "red", "Mediana" = "darkblue")) +
  labs(
    title = "Distribuzione della Durata dei Match",
    subtitle = "La linea rossa mostra la media, quella blu la mediana",
    x = "Durata in minuti",
    y = "Numero di Match"
  ) +
  theme_minimal()


# --- GRAFICO 2: BOXPLOT DEGLI ACE (VINCITORI VS PERDENTI) ---
# Per fare questo grafico dobbiamo riorganizzare un attimo i dati degli ace in formato "lungo"
ace_data <- atp_clean %>%
  select(w_ace, l_ace) %>%
  pivot_longer(cols = everything(), names_to = "Esito", values_to = "Ace") %>%
  mutate(Esito = ifelse(Esito == "w_ace", "Vincitori", "Perdenti"))

ggplot(ace_data, aes(x = Esito, y = Ace, fill = Esito)) +
  geom_boxplot(alpha = 0.7, outlier.color = "red", outlier.shape = 1) +
  scale_fill_manual(values = c("Vincitori" = "#2ECC71", "Perdenti" = "#E74C3C")) +
  labs(
    title = "Confronto degli Ace segnati nel Match",
    subtitle = "I Vincitori tendono a registrare un numero maggiore di Ace",
    x = "Esito del Giocatore",
    y = "Numero di Ace"
  ) +
  theme_minimal() +
  theme(legend.position = "none") # Nascondiamo la legenda perché l'asse X è già chiaro







# 1. Installazione e caricamento 
if(!require(corrplot)) install.packages("corrplot")
library(corrplot)


# 2. Creazione del dataset pulito (solo variabili numeriche)
# Selezioniamo le colonne che ci servono per l'analisi
dati_corr <- atp_clean %>%
  select(minutes, w_ace, l_ace, winner_ht, loser_ht, winner_age, loser_age) %>%
  na.omit() # Rimuove le righe con dati mancanti

# 3. Calcolo della matrice di correlazione (il 'cuore' matematico)
matrice_cor <- cor(dati_corr)

# 4. Visualizzazione della Heatmap (Grafico)
corrplot(matrice_cor, 
         method = "color",       # Usa blocchi colorati
         type = "upper",         # Mostra solo il triangolo superiore
         addCoef.col = "black",  # Scrive il numero della correlazione dentro il blocco
         tl.col = "black",       # Colore del testo delle variabili
         tl.srt = 45,            # Ruota le scritte per leggerle meglio
         number.cex = 0.7,       # Dimensione del numero (più piccolo per farlo stare bene)
         diag = FALSE)           # Nasconde la diagonale (che è sempre 1)







# install.packages("ggridges")
library(ggridges)
ggplot(atp_clean, aes(x = w_ace, y = surface, fill = surface)) +
  geom_density_ridges() +
  theme_ridges()

ggplot(atp_clean, aes(x = w_ace, y = surface, fill = surface)) +
  geom_density_ridges() +
  scale_fill_manual(values = c("Clay" = "#d95f02",      # Arancione scuro per la terra
                               "Grass" = "#1b9e77",     # Verde per l'erba
                               "Hard" = "#7570b3")) +   # Blu/Viola per il cemento
  theme_ridges() +
  labs(title = "Distribuzione Ace per Superficie",
       x = "Numero di Ace",
       y = "Superficie")





# Codice per confrontare l'altezza (Vincitori vs Perdenti)
# Dobbiamo mettere i dati in formato lungo per ggplot
df_long_ht <- atp_clean %>%
  select(winner_ht, loser_ht) %>%
  pivot_longer(cols = everything(), names_to = "tipo", values_to = "altezza") %>%
  na.omit()

ggplot(df_long_ht, aes(x = altezza, fill = tipo)) +
  geom_density(alpha = 0.5) +
  labs(title = "Confronto Altezza: Vincitori vs Perdenti",
       x = "Altezza (cm)",
       y = "Densità") +
  theme_minimal()







# Se non lo hai ancora: install.packages("DiagrammeR")
library(DiagrammeR)

grViz("
digraph flowchart {
  # Impostazioni generali dello stile
  node [fontname = 'Helvetica', shape = box, style = filled, fontsize = 12]
  edge [color = '#555555', arrowhead = vee]

  # Definizione dei nodi con i colori tematici del tuo progetto
  A [label = 'Ingresso Dati\n(Dataset ATP)', fillcolor = '#E0E0E0']
  B [label = 'Analisi Descrittiva\n(Distribuzioni/Ace)', fillcolor = '#d95f02', fontcolor = 'white']
  C [label = 'Analisi delle Relazioni\n(Correlazione)', fillcolor = '#7570b3', fontcolor = 'white']
  D [label = 'Analisi Contestuale\n(Superfici & Fisica)', fillcolor = '#1b9e77', fontcolor = 'white']
  E [label = 'Sintesi dei Risultati\n(Conclusioni)', fillcolor = '#333333', fontcolor = 'white']

  # Connessioni logiche
  A -> B -> C -> D -> E
}
")





# ==============================================================================
# INFERENZA 1: ANOVA - ANALISI DELLA VARIANZA PER IL FATTORE TEMPO (ANNO)
# ==============================================================================

# Trasformiamo l'anno in fattore per permettere il confronto tra gruppi
atp_clean$anno_f <- as.factor(atp_clean$anno)

# Test statistico per verificare se la media di Ace cambia tra 2004, 2014 e 2024
modello_anova <- aov(w_ace ~ anno_f, data = atp_clean)

# Visualizzazione dei risultati statistici (p-value)
summary(modello_anova)


# Calcoliamo le medie per anno per fare un bel grafico
medie_anno <- atp_clean %>%
  group_by(anno) %>%
  summarise(Media_Ace = mean(w_ace))

# Grafico dell'ANOVA: visivo e chiaro
ggplot(medie_anno, aes(x = as.factor(anno), y = Media_Ace, fill = as.factor(anno))) +
  geom_col(width = 0.6) +
  labs(title = "Evoluzione degli Ace nel Tempo",
       subtitle = "Il test ANOVA conferma differenze significative (p < 0.001)",
       x = "Anno",
       y = "Media Ace per Match") +
  theme_minimal() +
  scale_fill_brewer(palette = "Set1")






# Violin plot: perfetto per mostrare la distribuzione e densità degli Ace
ggplot(atp_clean, aes(x = as.factor(anno), y = w_ace, fill = as.factor(anno))) +
  geom_violin(trim = FALSE, alpha = 0.6) +
  geom_boxplot(width = 0.1, fill = "white", color = "black", alpha = 0.8) +
  labs(title = "Distribuzione degli Ace per Anno",
       subtitle = "Il violino mostra la densità, il box interno mostra mediana e quartili",
       x = "Anno",
       y = "Numero di Ace") +
  theme_minimal() +
  scale_fill_brewer(palette = "Pastel1") +
  theme(legend.position = "none")









# ==============================================================================
# ANALISI DI REGRESSIONE LINEARE SEMPLICE: ALTEZZA VS ACE
# ==============================================================================

# 1. COSTRUZIONE DEL MODELLO
# Usiamo 'lm' (Linear Model) per calcolare la retta di regressione.
# Formula: w_ace (dipendente) in funzione di winner_ht (indipendente).
modello_semplice <- lm(w_ace ~ winner_ht, data = atp_clean)

# 2. OUTPUT STATISTICO
# 'summary' ci mostra i coefficienti (Beta 0 e Beta 1) e la significatività (p-value).
# Questo è il cuore dell'analisi: ci dice se l'altezza influisce davvero sugli Ace.
summary(modello_semplice)

# 3. VISUALIZZAZIONE GRAFICA
# 'geom_point' crea il grafico a dispersione (nuvola di punti).
# 'geom_smooth' disegna la retta di regressione con il metodo 'lm'.
# Abbiamo usato 'linewidth' per evitare l'avvertimento di deprecazione di ggplot2.
ggplot(atp_clean, aes(x = winner_ht, y = w_ace)) +
  geom_point(alpha = 0.2, color = "darkgrey") +
  geom_smooth(method = "lm", color = "red", linewidth = 1.2) + 
  labs(title = "Impatto dell'altezza sulla produzione di Ace",
       subtitle = "Retta di regressione stimata con il metodo dei minimi quadrati",
       x = "Altezza del giocatore (cm)",
       y = "Numero di Ace per match") +
  theme_minimal()


library(ggplot2)
library(ggridges)

# Creiamo una versione semplificata dell'altezza per non avere 200 righe
atp_clean$ht_group <- cut(atp_clean$winner_ht, breaks = 8)

ggplot(atp_clean, aes(x = w_ace, y = ht_group, fill = ht_group)) +
  geom_density_ridges(alpha = 0.7) +
  theme_minimal() +
  labs(title = "Distribuzione degli Ace per fasce di altezza",
       x = "Numero di Ace",
       y = "Altezza (fasce)")




# Costruzione del modello multiplo
modello_multiplo <- lm(w_ace ~ winner_ht + winner_age + winner_rank + w_1stIn, data = atp_clean)

# Visualizzazione dei risultati
summary(modello_multiplo)

library(car)
avPlots(modello_multiplo)


# ==============================================================================
# CONCLUSIONI DELL'ANALISI
# ==============================================================================
# 1. Il modello di regressione multipla conferma che l'altezza (winner_ht)
#    e la precisione al servizio (w_1stIn) sono i principali driver degli Ace.
#
# 2. Il Ranking ha un impatto negativo: un ranking migliore (valore basso)
#    è associato a una maggiore produzione di Ace.
#
# 3. L'età (winner_age) mostra una significatività limitata, suggerendo che
#    a livello ATP la performance sia più tecnica/fisica che legata all'esperienza.
#
# 4. R-quadrato corretto (0.302) indica una capacità esplicativa del 30%,
#    un risultato solido data la variabilità naturale dello sport.
# ==============================================================================






