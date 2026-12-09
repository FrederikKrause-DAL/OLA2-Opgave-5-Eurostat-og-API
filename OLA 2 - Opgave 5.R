## Opgave 5



# Opgave 5.1 --------------------------------------------------------------
library(eurostat)
library(tidyr)

# 1. Hent data fra Eurostat API (ingen slutdato, så vi får de nyeste tal)
df_euro <- get_eurostat("namq_10_gdp", time_format = "date")

# 2. Filtrér lande, forbrug, enhed og periode
lande_koder <- c("DK", "BE", "NL", "SE", "AT", "DE", "FR", "IT", "ES")

df_filtreret <- subset(df_euro,
     geo %in% lande_koder &
     na_item == "P31_S14" &               # Husholdningernes forbrugsudgifter
     unit == "CLV_I20" &                  # Kædede værdier, indeks 2020 = 100
     s_adj == "SCA" &                     # Sæson- og kalenderkorrigeret
    TIME_PERIOD >= as.Date("1999-01-01")) # 1999 skal med for at beregne vækst i 2000

# Sortér kronologisk pr. land
df_filtreret <- df_filtreret[order(df_filtreret$geo, df_filtreret$TIME_PERIOD), ]

# 3. Lav datoer om til kvartaler (fx 2000-04-01 -> "2000-Q2")
maaned <- as.integer(format(df_filtreret$TIME_PERIOD, "%m"))
df_filtreret$Kvartal <- paste0(format(df_filtreret$TIME_PERIOD, "%Y"), "-Q", (maaned + 2) %/% 3)

# 4. Lav landekoder om til navne
landenavne <- c(DK = "Denmark", BE = "Belgium", NL = "Netherlands", SE = "Sweden",
                AT = "Austria", DE = "Germany", FR = "France", IT = "Italy", ES = "Spain")
df_filtreret$Land <- landenavne[as.character(df_filtreret$geo)]

# 5. Lande i rækker, kvartaler i kolonner
forbrug_wide <- pivot_wider(df_filtreret[, c("Land", "Kvartal", "values")],
                            names_from  = Kvartal,
                            values_from = values)
forbrug_wide <- as.data.frame(forbrug_wide)

# 6. Kvartalsvis årlig realvækst (samme kvartal året før = 4 kolonner tilbage)
forbrug <- as.matrix(forbrug_wide[, -1])
n <- ncol(forbrug)
vaekst <- (forbrug[, 5:n] / forbrug[, 1:(n - 4)] - 1) * 100
realvaekst <- data.frame(Land = forbrug_wide$Land, vaekst, check.names = FALSE)
print(realvaekst)

                                                                              # ====== Figur til opgave 5.1 – realvækst pr. land over tid ======
                                                                              # Indsæt efter at 'realvaekst' er beregnet i 5.1
                                                                              
                                                                              library(tidyr)
                                                                              library(ggplot2)
                                                                              
                                                                              # Danske landenavne (bruges også i 5.2-5.4 – kan stå ét sted i scriptet)
                                                                              dansk <- c(Sweden="Sverige", Spain="Spanien", Denmark="Danmark", Belgium="Belgien",
                                                                                         Netherlands="Holland", Austria="Østrig", France="Frankrig",
                                                                                         Germany="Tyskland", Italy="Italien")
                                                                              
                                                                              # Fra bred til lang: én række pr. land og kvartal
                                                                              realvaekst_long <- pivot_longer(realvaekst, cols = -Land,
                                                                                                              names_to = "Kvartal", values_to = "Vaekst")
                                                                              realvaekst_long$Land_dk <- dansk[realvaekst_long$Land]
                                                                              
                                                                              # Lav kvartal-teksten ("2000-Q1") om til en rigtig dato, så x-aksen bliver kronologisk
                                                                              aar <- as.integer(sub("-Q.*", "", realvaekst_long$Kvartal))
                                                                              kvt <- as.integer(sub(".*-Q", "", realvaekst_long$Kvartal))
                                                                              realvaekst_long$Dato <- as.Date(paste0(aar, "-", (kvt - 1) * 3 + 1, "-01"))
                                                                              
                                                                              # Signaturforklaringen sorteres efter gennemsnitlig vækst (højest først), ikke alfabetisk
                                                                              ordn <- names(sort(tapply(realvaekst_long$Vaekst, realvaekst_long$Land_dk, mean),
                                                                                                 decreasing = TRUE))
                                                                              realvaekst_long$Land_dk <- factor(realvaekst_long$Land_dk, levels = ordn)
                                                                              
                                                                              # Én tydelig farve pr. land (9 forskellige farver, så hvert land kan kendes fra hinanden)
                                                                              farver <- c(Sverige="#1f77b4", Spanien="#d62728", Belgien="#17becf", Frankrig="#ff7f0e",
                                                                                          Danmark="#2ca02c", Østrig="#bcbd22", Tyskland="#8c564b", Holland="#e377c2",
                                                                                          Italien="#9467bd")
                                                                              
                                                                              # Dybeste enkeltkvartal i hele perioden (til den konkluderende overskrift)
                                                                              bund <- realvaekst_long[which.min(realvaekst_long$Vaekst), ]
                                                                              bund_land    <- as.character(bund$Land_dk)
                                                                              bund_vaerdi  <- format(round(bund$Vaekst, 2), decimal.mark = ",", nsmall = 2)
                                                                              bund_kvartal <- paste0(sub(".*-Q", "", bund$Kvartal), ". kvartal ", sub("-Q.*", "", bund$Kvartal))
                                                                              
                                                                              p51 <- ggplot(realvaekst_long, aes(x = Dato, y = Vaekst, colour = Land_dk)) +
                                                                                geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.3) +
                                                                                geom_line(linewidth = 0.6) +
                                                                                scale_colour_manual(values = farver, name = NULL) +
                                                                                scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
                                                                                scale_y_continuous(labels = function(x) format(x, decimal.mark = ",")) +
                                                                                labs(title    = paste0("Det kraftigste fald i hele perioden ramte ", bund_land,
                                                                                                       "\nmed ", bund_vaerdi, " % i ", bund_kvartal),
                                                                                     subtitle = "Kvartalsvis årlig realvækst i husholdningernes forbrugsudgift pr. land, 1. kvartal 2000 til 3. kvartal 2026",
                                                                                     x = NULL,
                                                                                     y = "Kvartalsvis årlig realvækst (%)",
                                                                                     caption = paste0(
                                                                                       "Kilde: Eurostat, namq_10_gdp (kædede værdier, indeks 2020 = 100)\n\n",
                                                                                       "Figur: Hver linje viser ét lands kvartalsvise årlige realvækst (ændringen i forhold til samme kvartal året før).\n",
                                                                                       "Farverne adskiller de ni lande, jf. signaturforklaringen, som er sorteret efter landenes gennemsnitlige vækst.\n",
                                                                                       "Det store udsving i 2020-2021 er Coronakrisen, hvor forbruget først faldt kraftigt og derefter steg igen.\n",
                                                                                       "Data er sæson- og kalenderkorrigeret, men ikke korrigeret for økonomiske kriser.")) +
                                                                                theme_minimal(base_size = 12) +
                                                                                theme(plot.title    = element_text(face = "bold", size = 22),
                                                                                      plot.subtitle = element_text(colour = "grey30", size = 14, margin = margin(b = 10)),
                                                                                      plot.caption  = element_text(hjust = 0, colour = "grey30", size = 9, lineheight = 1.2, margin = margin(t = 12)),
                                                                                      plot.title.position   = "plot",
                                                                                      plot.caption.position = "plot",
                                                                                      legend.position       = "bottom",
                                                                                      panel.grid.minor      = element_blank())
                                                                              
                                                                              p51

                                                                              
                                                                              # Fælles EU-udvikling pr. kvartal (gennemsnit over de 9 lande)
                                                                              eu <- colMeans(realvaekst[, -1])
                                                                              
                                                                              # Hvor godt følger hvert land det fælles gennemsnit?
                                                                              kor <- apply(realvaekst[, -1], 1, function(x) cor(as.numeric(x), eu))
                                                                              
                                                                              # Fælleskorrelation = gennemsnittet af det
                                                                              round(mean(kor), 2)                                                                             
                                                                              
                                                                              
# Opgave 5.2 --------------------------------------------------------------

# Vælg perioden 2000-Q1 til nyeste tal
start <- which(names(realvaekst) == "2000-Q1")
slut  <- ncol(realvaekst)              # sidste tilgængelige kvartal
periode <- realvaekst[, start:slut]

# Gennemsnit pr. land
gns_vaekst <- data.frame(Land = realvaekst$Land,
                         Gns_vaekst = round(rowMeans(periode), 2))

# Sortér fra højest til lavest
gns_vaekst <- gns_vaekst[order(gns_vaekst$Gns_vaekst, decreasing = TRUE), ]
gns_vaekst

library(ggplot2)

# Danske landenavne
dansk <- c(Sweden = "Sverige", Spain = "Spanien", Denmark = "Danmark",
           Belgium = "Belgien", Netherlands = "Holland", Austria = "Østrig",
           France = "Frankrig", Germany = "Tyskland", Italy = "Italien")
gns_vaekst$Land_dk <- dansk[gns_vaekst$Land]

# Markér landet med højest gennemsnit
gns_vaekst$Top <- gns_vaekst$Gns_vaekst == max(gns_vaekst$Gns_vaekst)
top_land   <- gns_vaekst$Land_dk[gns_vaekst$Top]
top_vaerdi <- format(max(gns_vaekst$Gns_vaekst), decimal.mark = ",", nsmall = 2)

                                                                                p <- ggplot(gns_vaekst, aes(x = reorder(Land_dk, -Gns_vaekst), y = Gns_vaekst, fill = Top)) +
                                                                                  geom_col(width = 0.7) +
                                                                                  geom_text(aes(label = format(Gns_vaekst, decimal.mark = ",", nsmall = 2)),
                                                                                            vjust = -0.5, size = 3.8) +
                                                                                  scale_fill_manual(values = c("TRUE" = "#1f5fa8", "FALSE" = "#1f5fa8"), guide = "none") +
                                                                                  scale_y_continuous(labels = function(x) format(x, decimal.mark = ","),
                                                                                                     expand = expansion(mult = c(0, 0.1))) +
                                                                                  labs(title    = paste0("Højest gennemsnitlige kvartalsvise årlige realvækst: ",
                                                                                                         top_land, " ligger i top med ", top_vaerdi, " %"),
                                                                                       subtitle = "I husholdningernes forbrugsudgift i perioden 1. kvartal 2000 til 3. kvartal 2026",
                                                                                       x = NULL,
                                                                                       y = "Gennemsnitlig årlig realvækst (%)",
                                                                                       caption = paste0(
                                                                                         "Kilde: Eurostat, namq_10_gdp (kædede værdier, indeks 2020 = 100)\n\n",
                                                                                         "Figur: Her er en oversigt over de 9 landes gennemsnitlige kvartalsvise årlige realvækst fra 1. kvartal 2000 til\n",
                                                                                         "3. kvartal 2026. Bemærk, at data kun er sæson- og kalenderkorrigeret og ikke korrigeret for økonomiske kriser.")) +
                                                                                  theme_minimal(base_size = 12) +
                                                                                  theme(plot.title    = element_text(face = "bold", size = 22),
                                                                                        plot.subtitle = element_text(colour = "grey30", size = 16, margin = margin(b = 10)),
                                                                                        plot.caption  = element_text(hjust = 0, colour = "grey30", size = 9, margin = margin(t = 12)),
                                                                                        plot.title.position   = "plot",
                                                                                        plot.caption.position = "plot",
                                                                                        panel.grid.major.x = element_blank(),
                                                                                        panel.grid.minor   = element_blank())
                                                                                
                                                                                p #Figuren



                                                                                

                                                                                

# Opgave 5.3 --------------------------------------------------------------

corona <- c("2020-Q1", "2020-Q2", "2020-Q3", "2020-Q4",
            "2021-Q1", "2021-Q2", "2021-Q3", "2021-Q4")

# Fjern coronakvartalerne fra forbrugsindekset, før væksten beregnes.
# Så bliver 2022-Q1 sammenlignet med 2019-Q1 (4 kolonner tilbage), fordi 2020 og 2021 er væk.
forbrug_uden <- forbrug[, !(colnames(forbrug) %in% corona)]

# Kvartalsvis årlig realvækst uden corona
n_uden <- ncol(forbrug_uden)
vaekst_uden <- (forbrug_uden[, 5:n_uden] / forbrug_uden[, 1:(n_uden - 4)] - 1) * 100

# Vælg perioden 2000-Q1 til 2026-Q3
uden_corona <- vaekst_uden[, which(colnames(vaekst_uden) == "2000-Q1"):ncol(vaekst_uden)]

# Sammenlign gennemsnit med og uden corona
sammenligning <- data.frame(Land        = realvaekst$Land,
                            Med_corona  = round(rowMeans(periode), 2),
                            Uden_corona = round(rowMeans(uden_corona), 2))

# Effekten af corona = forskellen i procentpoint
sammenligning$Forskel <- sammenligning$Uden_corona - sammenligning$Med_corona

# Sortér: størst effekt øverst
sammenligning <- sammenligning[order(sammenligning$Forskel, decreasing = TRUE), ]
sammenligning



                                                                                  ## Figur til 5.3 – coronaeffekten som én søjle (differencen)
                                                                                  library(ggplot2)


                                                                                  # Sortér efter effekten i procentpoint (størst først) – gøres HER, så figuren
                                                                                  # ikke afhænger af en tidligere sortering (fx fra procent-versionen)
                                                                                  sammenligning <- sammenligning[order(sammenligning$Forskel, decreasing = TRUE), ]
                                                                                  
                                                                                  fig53 <- sammenligning[, c("Land", "Forskel")]
                                                                                  fig53$Land_dk <- dansk[fig53$Land]
                                                                                  fig53$Land_dk <- factor(fig53$Land_dk, levels = fig53$Land_dk)
                                                                                  
                                                                                  # Farve: størst påvirkning (blå), Italien hvor corona løftede gennemsnittet (orange), resten grå
                                                                                  fig53$Farve <- "Øvrige"
                                                                                  fig53$Farve[fig53$Forskel < 0] <- "Corona løftede gennemsnittet"
                                                                                  fig53$Farve[which.max(fig53$Forskel)] <- "Størst påvirkning"
                                                                                  fig53$Farve <- factor(fig53$Farve,
                                                                                                        levels = c("Størst påvirkning", "Øvrige", "Corona løftede gennemsnittet"))
                                                                                  
                                                                                  # Tal til overskriften (beregnet, så den altid passer)
                                                                                  top_land    <- dansk[sammenligning$Land[1]]
                                                                                  top_forskel <- format(sammenligning$Forskel[1], decimal.mark = ",", nsmall = 2)
                                                                                  
                                                                                  p53 <- ggplot(fig53, aes(x = Land_dk, y = Forskel, fill = Farve)) +
                                                                                    geom_col(width = 0.7) +
                                                                                    geom_hline(yintercept = 0, colour = "grey40") +
                                                                                    geom_text(aes(label = format(Forskel, decimal.mark = ",", nsmall = 2),
                                                                                                  vjust = ifelse(Forskel >= 0, -0.5, 1.4)),
                                                                                              size = 3.8, colour = "grey20") +
                                                                                    scale_fill_manual(values = c("Størst påvirkning" = "#1F5FA8",
                                                                                                                 "Øvrige" = "#B3B3B3",
                                                                                                                 "Corona løftede gennemsnittet" = "#D0603A"),
                                                                                                      guide = "none") +
                                                                                    scale_y_continuous(labels = function(x) format(x, decimal.mark = ","),
                                                                                                       expand = expansion(mult = c(0.12, 0.12))) +
                                                                                    labs(title    = paste0("Gennemsnittet over hele perioden bliver påvirket mest\ni ",
                                                                                                           top_land, " (", top_forskel, " procentpoint)"),
                                                                                         subtitle = "Coronaeffekt = gennemsnitlig kvartalsvis årlig realvækst uden krisen minus med krisen, 1. kvartal 2000 til 3. kvartal 2026",
                                                                                         x = NULL,
                                                                                         y = "Coronaeffekt (procentpoint)",
                                                                                         caption = paste0(
                                                                                           "Kilde: Eurostat, namq_10_gdp (kædede værdier, indeks 2020 = 100)\n\n",
                                                                                           "Figur: Søjlerne viser, hvor meget hvert lands gennemsnitlige kvartalsvise årlige realvækst ændrer sig, når coronakvartalerne\n",
                                                                                           "(1. kvartal 2020 til 4. kvartal 2021) fjernes. En positiv værdi betyder, at gennemsnittet stiger uden corona, altså at krisen\n",
                                                                                           "trak det samlede gennemsnit ned. Blå markerer landet, hvis gennemsnit påvirkes mest, og orange markerer Italien, hvor corona\n",
                                                                                           "i stedet løftede gennemsnittet. Data er sæson- og kalenderkorrigeret, men ikke korrigeret for andre økonomiske kriser.")) +
                                                                                    theme_minimal(base_size = 12) +
                                                                                    theme(plot.title    = element_text(face = "bold", size = 18),
                                                                                          plot.subtitle = element_text(colour = "grey30", size = 12, margin = margin(b = 10)),
                                                                                          plot.caption  = element_text(hjust = 0, colour = "grey30", size = 9, lineheight = 1.2, margin = margin(t = 12)),
                                                                                          plot.title.position   = "plot",
                                                                                          plot.caption.position = "plot",
                                                                                          panel.grid.major.x = element_blank(),
                                                                                          panel.grid.minor   = element_blank())
                                                                                  
                                                                                  p53

                                                                      

# Opgave 5.4 --------------------------------------------------------------

# Lav "2026-Q3" om til "3. kvartal 2026" 
kvartal_dk <- function(k) paste0(sub(".*-Q", "", k), ". kvartal ", sub("-Q.*", "", k))
sidste <- names(realvaekst)[ncol(realvaekst)] 

# To perioder: FØR corona (2000-Q1 til 2019-Q4) og UNDER/efter corona (2020-Q1 til nyeste)
foer  <- realvaekst[, which(names(realvaekst) == "2000-Q1"):which(names(realvaekst) == "2019-Q4")]
under <- realvaekst[, which(names(realvaekst) == "2020-Q1"):ncol(realvaekst)]

# Fald = gennemsnit under corona MINUS gennemsnit før corona (negativ = væksten faldt)
fald <- data.frame(Land      = realvaekst$Land,
                   Gns_foer  = round(rowMeans(foer), 2),
                   Gns_under = round(rowMeans(under), 2))
fald$Fald <- round(fald$Gns_under - fald$Gns_foer, 2)
fald <- fald[order(fald$Fald), ]          
fald
                                                                                # ---- Figur 1-data: det egentlige fald i gennemsnitlig vækst ----

                                                                                  library(ggplot2)
                                                                                  
                                                                                  fig_fald <- fald[, c("Land", "Fald")]
                                                                                  fig_fald$Land_dk <- dansk[fig_fald$Land]
                                                                                  fig_fald$Land_dk <- factor(fig_fald$Land_dk, levels = fig_fald$Land_dk)  # behold rækkefølgen
                                                                                  
                                                                                  # Markér landet der faldt mest (mest negative)
                                                                                  fig_fald$Farve <- "Øvrige"
                                                                                  fig_fald$Farve[which.min(fig_fald$Fald)] <- "Faldt mest"
                                                                                  fig_fald$Farve <- factor(fig_fald$Farve, levels = c("Faldt mest", "Øvrige"))
                                                                                  
                                                                                  # Tal + ord til overskriften (beregnet, så den altid passer med data)
                                                                                  fald_land   <- dansk[fald$Land[1]]
                                                                                  fald_vaerdi <- format(fald$Fald[1], decimal.mark = ",", nsmall = 2)
                                                                                  fald_ord    <- ifelse(fald$Fald[1] < 0, "faldt mest", "steg mindst")
                                                                                  
                                                                                  p_fald <- ggplot(fig_fald, aes(x = Land_dk, y = Fald, fill = Farve)) +
                                                                                    geom_col(width = 0.7) +
                                                                                    geom_hline(yintercept = 0, colour = "grey40") +
                                                                                    geom_text(aes(label = format(Fald, decimal.mark = ",", nsmall = 2),
                                                                                                  vjust = ifelse(Fald >= 0, -0.5, 1.3)),
                                                                                              size = 3.8, colour = "grey20") +
                                                                                    scale_fill_manual(values = c("Faldt mest" = "#D0603A", "Øvrige" = "#B3B3B3"),
                                                                                                      guide = "none") +
                                                                                    scale_y_continuous(labels = function(x) format(x, decimal.mark = ","),
                                                                                                       expand = expansion(mult = c(0.12, 0.12))) +
                                                                                    labs(title    = paste0("Væksten ", fald_ord, " i ", fald_land,
                                                                                                           " (", fald_vaerdi, " procentpoint)"),
                                                                                         subtitle = paste0("Ændring i gennemsnitlig kvartalsvis årlig realvækst: 1. kvartal 2020 til ",
                                                                                                           kvartal_dk(sidste), " minus 1. kvartal 2000 til 4. kvartal 2019"),
                                                                                         x = NULL,
                                                                                         y = "Ændring i gennemsnitlig vækst (procentpoint)",
                                                                                         caption = paste0(
                                                                                           "Kilde: Eurostat, namq_10_gdp (kædede værdier, indeks 2020 = 100)\n\n",
                                                                                           "Figur: Søjlerne viser ændringen i hvert lands gennemsnitlige kvartalsvise årlige realvækst fra perioden før corona\n",
                                                                                           "(1. kvartal 2000 til 4. kvartal 2019) til perioden fra 1. kvartal 2020 til ", kvartal_dk(sidste), ". En negativ værdi\n",
                                                                                           "betyder, at den gennemsnitlige vækst faldt. Landene er sorteret efter faldets størrelse, og landet der faldt mest er\n",
                                                                                           "markeret med orange. Data er sæson- og kalenderkorrigeret, men ikke korrigeret for økonomiske kriser.")) +
                                                                                    theme_minimal(base_size = 12) +
                                                                                    theme(plot.title    = element_text(face = "bold", size = 22),
                                                                                          plot.subtitle = element_text(colour = "grey30", size = 14, margin = margin(b = 10)),
                                                                                          plot.caption  = element_text(hjust = 0, colour = "grey30", size = 9, lineheight = 1.2, margin = margin(t = 12)),
                                                                                          plot.title.position   = "plot",
                                                                                          plot.caption.position = "plot",
                                                                                          panel.grid.major.x = element_blank(),
                                                                                          panel.grid.minor   = element_blank())
                                                                                  
                                                                                  p_fald
                                                                                  
                                                                                  # ---- Figur 2-data: dybeste enkeltkvartal (største enkeltfald) ----  SEPARAT FIGUR
                                                                                  dyb <- data.frame(Land            = realvaekst$Land,
                                                                                                    Laveste_kvartal = round(apply(under, 1, min), 2),
                                                                                                    Kvartal         = names(under)[apply(under, 1, which.min)])
                                                                                  dyb <- dyb[order(dyb$Laveste_kvartal), ]   # dybeste fald først
                                                                                  dyb
                                                                                  
                                                                                  fig_dyb <- dyb
                                                                                  fig_dyb$Land_dk <- dansk[fig_dyb$Land]
                                                                                  fig_dyb$Land_dk <- factor(fig_dyb$Land_dk, levels = rev(fig_dyb$Land_dk))  # dybeste øverst
                                                                                  
                                                                                  fig_dyb$Farve <- "Øvrige"
                                                                                  fig_dyb$Farve[which.min(fig_dyb$Laveste_kvartal)] <- "Dybeste fald"
                                                                                  fig_dyb$Farve <- factor(fig_dyb$Farve, levels = c("Dybeste fald", "Øvrige"))
                                                                                  
                                                                                  dyb_land    <- dansk[dyb$Land[1]]
                                                                                  dyb_vaerdi  <- format(dyb$Laveste_kvartal[1], decimal.mark = ",", nsmall = 2)
                                                                                  dyb_kvartal <- kvartal_dk(dyb$Kvartal[1])
                                                                                  
                                                                                  p_dyb <- ggplot(fig_dyb, aes(x = Laveste_kvartal, y = Land_dk, fill = Farve)) +
                                                                                    geom_col(width = 0.7) +
                                                                                    geom_vline(xintercept = 0, colour = "grey40") +
                                                                                    geom_text(aes(label = format(Laveste_kvartal, decimal.mark = ",", nsmall = 2)),
                                                                                              hjust = 1.15, size = 3.4, colour = "grey20") +
                                                                                    scale_fill_manual(values = c("Dybeste fald" = "#D0603A", "Øvrige" = "#B3B3B3"),
                                                                                                      guide = "none") +
                                                                                    scale_x_continuous(labels = function(x) format(x, decimal.mark = ","),
                                                                                                       expand = expansion(mult = c(0.18, 0.05))) +
                                                                                    labs(title    = paste0("Det dybeste enkeltkvartal ramte ", dyb_land,
                                                                                                           " (", dyb_vaerdi, " % i ", dyb_kvartal, ")"),
                                                                                         subtitle = paste0("Laveste kvartalsvise årlige realvækst pr. land, 1. kvartal 2020 til ", kvartal_dk(sidste)),
                                                                                         x = "Laveste kvartal (procent)",
                                                                                         y = NULL,
                                                                                         caption = paste0(
                                                                                           "Kilde: Eurostat, namq_10_gdp (kædede værdier, indeks 2020 = 100)\n\n",
                                                                                           "Figur: Søjlerne viser hvert lands laveste enkeltkvartal (største enkeltfald) i den kvartalsvise årlige realvækst fra\n",
                                                                                           "1. kvartal 2020 til ", kvartal_dk(sidste), ". Landene er sorteret efter faldets dybde, og det dybeste fald er markeret\n",
                                                                                           "med orange. Data er sæson- og kalenderkorrigeret, men ikke korrigeret for økonomiske kriser.")) +
                                                                                    theme_minimal(base_size = 12) +
                                                                                    theme(plot.title    = element_text(face = "bold", size = 22),
                                                                                          plot.subtitle = element_text(colour = "grey30", size = 14, margin = margin(b = 10)),
                                                                                          plot.caption  = element_text(hjust = 0, colour = "grey30", size = 9, lineheight = 1.2, margin = margin(t = 12)),
                                                                                          plot.title.position   = "plot",
                                                                                          plot.caption.position = "plot",
                                                                                          panel.grid.major.y = element_blank(),
                                                                                          panel.grid.minor   = element_blank())
                                                                                  
                                                                                  p_dyb
                                                                                  
                                                                                  # Gem figurerne (valgfrit) – fjern # for at gemme i din arbejdsmappe
                                                                                  # ggsave("figur_5_4_fald.png",    p_fald, width = 10, height = 6.5, dpi = 300, bg = "white")
                                                                                  # ggsave("figur_5_4_dybeste.png", p_dyb,  width = 10, height = 6.0, dpi = 300, bg = "white")