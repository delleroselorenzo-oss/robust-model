# Regole e soglie della routine

Ogni riga dice cosa fa la pipeline, con che soglia, da dove viene la soglia e se la decisione è AUTO (regola netta), PROPOSTA (serve giudizio) o UTENTE (scelta nel config).

**Fonte:**
- **[C]** procedura del corso (slide e dispense);
- **[F]** letteratura (Hill-Griffiths-Lim, Harrell, Winship & Radbill, Pargent, Kuhn & Johnson…);
- **[E]** euristica della routine, fissata in un collaudo: la lezione indicata tra parentesi dice dove. Le [E] sono le prime da rimettere in discussione se un dataset nuovo le smentisce.

## Cosa ottimizzare (obiettivo)

| Obiettivo | Regola / soglia | Fonte | Tipo |
|---|---|---|---|
| previsivo (default) | dopo ogni passo si misura l'errore sui dati mai visti (MAE, RMSE, Brier o 1 − AUC); modello finale = l'ultimo passo entro il 2% dal migliore. L'errore riportato è lievemente ottimista: è il migliore tra pochi candidati | [E] (140, 141, 145) | AUTO |
| interpretativo | tutti i passi: termini con p ≤ 0,05, influenti tolti con Cook | [C] | AUTO |
| effetto | la x di interesse non si toglie mai; i controlli restano anche se non significativi (toglierli distorce la stima: pre-test bias); 5 specificazioni a confronto | [F] Harrell; Leeb e Pötscher 2005 | AUTO |
| x rilevata in modo diverso | y sì/no: rapporto tra le sd nelle due classi ≥ 2 e la forma a U spiega da sola ≥ 5% della devianza, ΔAIC < −10 | [E] (142) | PROPOSTA |
| valore tetto | massimo ripetuto in ≥ 1% delle righe e oltre 20 volte un valore vicino (10 volte sotto 2000 righe) | [E] (143) | PROPOSTA |

## Gara tra metodi, incertezza, inferenza

| Cosa | Regola / soglia | Fonte | Tipo |
|---|---|---|---|
| concorrenti | elastic net (α 0, 0,5, 1; base, curve, interazioni; scala di y), GAM con penalità che azzera le curve inutili, binomiale negativa se y è un conteggio | [F] Zou e Hastie 2005; Wood 2017; Marra e Wood 2011 | AUTO |
| chi vince | errore almeno 2% più basso **e** vantaggio medio oltre un errore standard della differenza caso per caso (per unità se c'è `gruppo`); due errori standard sotto i 300 casi; entro il 2% dal vincitore il più semplice | [F] regola di un errore standard (Breiman 1984; Hastie, Tibshirani, Friedman 7.10); 300 [E] (151) | AUTO |
| formula già nota | punto fermo: cede solo se un altro metodo sbaglia almeno il 2% in meno **e** il vantaggio supera due errori standard (serie: 20% in meno); poi serve l'approvazione dell'utente (`supera_noto`) | regola dell'utente; 2 errori standard ≈ 95% [F] (167) | PROPOSTA |
| y è un conteggio | intera, ≥ 0, minimo ≤ 1, mediana ≤ 50, asimmetria > 0,5 | [E] (152) | AUTO |
| intervallo di previsione | quantili degli errori sui casi mai visti, per fasce di valore previsto (una ogni 60 casi, massimo 8); copertura ricontrollata su metà dei casi | [F] conformal: Vovk 2005, Lei e altri 2018; fasce [E] | AUTO |
| copertura misurata | a più di 4 punti da quella dichiarata → segnalata | [E] | PROPOSTA |
| p-value onesti | con una verifica: formula ristimata sui soli casi non usati per scegliere; senza: test nel modello con tutte le candidate e forme fissate prima (spline a 3 gradi se ci sono ≥ 10 casi per parametro) | [F] Cox 1975; Harrell 2015 | AUTO |
| ordinale, nominale, durata | curva o log se l'AIC scende di 10; selezione AIC; interazioni se l'SBC scende di 10, massimo 3 | [E], come nella logistica | AUTO |
| errore guida | ordinale: RPS (sbagliare di due gradini costa più che di uno); nominale: log-loss; durata: Brier a tre orizzonti corretto per i casi non finiti | [F] Epstein 1969; Graf e altri 1999 | AUTO |
| modello misto | con `gruppo`, almeno 5 unità e 1,5 righe per unità; parte fissa con l'AIC minimo tra i passi del corso; pendenza casuale se l'AIC scende di 10, tra le 3 x più legate a y che variano dentro le unità; scala di y in convalida interna; stima finale REML. A unità note vince se sbaglia meno, senza soglia del 2% | [F] Raudenbush e Bryk 2002; Gelman e Hill 2007; 10 [E] come nelle altre forme | AUTO |
| unità nuove o note | la verifica imita l'uso: unità intere fuori, oppure righe fuori dentro ogni unità (`prevedi_per`) | [F] Roberts e altri 2017 | UTENTE |
| serie: verifica | origine mobile, fino a 8 origini, orizzonte = quello della domanda; si consegna la media di ETS e ARIMA, salvo che un altro metodo sbagli almeno il 20% in meno | [F] Bates e Granger 1969, Hyndman e Athanasopoulos; 20% [E] (162) | AUTO |
| serie: scala | logaritmo se λ di Guerrero < 0,5 | [F] Guerrero 1993 | AUTO |
| serie: intervalli | limiti del modello riscalati sugli errori veri a origine mobile; copertura misurata lasciando fuori un'origine alla volta, segnalata oltre 7 punti | [F] conformal; 7 [E] | AUTO |
| serie: memoria nei residui | Ljung-Box p < 0,01 | [F] | PROPOSTA |
| autocorrelazione nel lineare | una riga per periodo, Ljung-Box p < 0,01 → errori standard di Newey-West | [F] Newey e West 1987 | PROPOSTA |
| odds proporzionali | confronto fuori campione con la multinomiale: oltre il 2% di errore in meno → segnalato | [E] | PROPOSTA |
| rischi proporzionali | `cox.zph`, p < 0,01 | [F] Grambsch e Therneau 1994 | PROPOSTA |
| casi informativi | meno di 10 eventi per parametro candidato → segnalato | [F] Harrell 2015 | PROPOSTA |

## Preparazione e divisione

| Controllo | Regola / soglia | Fonte | Tipo |
|---|---|---|---|
| x con troppi NA | NA > 20% → elimino la x; sotto il 20% imputo (mice, y esclusa). `soglie.na_max` alza la soglia quando i mancanti sono casuali (lezione 131) | [C] | AUTO / UTENTE |
| Imputazione prima o dopo aver tolto le x | Con `ausiliarie` (x note prima di y ma fuori dal modello) si imputa con e senza di loro; si imputa PRIMA (con le ausiliarie) solo se la convalida a 10 fold del modello con tutte le x migliora oltre il 2% (5% sotto 300 righe). Solo dati di costruzione: i casi nuovi restano a mediana. Per y binaria: sempre dopo (lezione 137) | [E] | AUTO |
| y mancante | righe tolte; oltre l'1% si chiede il perché (MNAR?) | [E] (53) | PROPOSTA |
| NA = assenza | NA quando una colonna gemella vale 0, almeno 20 NA (o 0,5%) → livello "Nessuno" | [E] (16, 70) | PROPOSTA |
| codici numerici finti | 999…, -99999, -1 isolati all'estremo o ≥ 1% delle righe | [E] (18) | PROPOSTA |
| zeri impossibili | zeri < 1% con minimo positivo > 10% della mediana | [E] (62) | PROPOSTA |
| valori estremi isolati | oltre P99 + 3·(P99 − P1), meno dello 0,1% | [E] (62) | PROPOSTA |
| unità ripetute | colonna-codice con valori ripetuti → `deduplica` | [E] (69) | PROPOSTA |
| testo libero | qualitativa con distinti > 30% delle righe → esclusa | [E] (70) | PROPOSTA |
| liste di etichette | separatore in ≥ 30% delle righe, etichette ricorrenti → dummy delle 15 più frequenti | [E] (75) | UTENTE |
| numeri scritti come testo, versioni alternative (prefisso comune, \|cor\| > 0,85) | segnalazione | [E] (83) | PROPOSTA |
| leakage | y ricostruibile (R² > 0,99) da altre colonne; \|cor\| > 0,8 da controllare | [E] (4, 19) | PROPOSTA |
| divisione | costruzione = 40 oss. × parametro candidato (min 2000, max 10000), stratificata per y | [F] Harrell 15-20 oss./parametro; 40 [E] (25) | AUTO |
| copertura dei livelli | ogni livello con ≥ 30 casi nel dataset ne ha ≥ 30 (o la metà) in costruzione; selezione sulle x non distorce l'OLS | [F] Winship & Radbill 1994; 30 [E] (79) | AUTO |
| livelli rari | "Altro" se < 30 casi nel dataset intero o < 10 in costruzione | [F] decisione senza y su tutti i dati (Kuhn & Johnson); soglie [E] (79) | PROPOSTA |
| n piccolo | 80% < 15 oss./parametro → convalida incrociata della procedura (5 fold) | [F] Harrell | AUTO |
| pesi | FGLS: var = a + b/peso stimata dai residui OLS, peso = 1/var | [F] Hill 8.5 | UTENTE |

## Modello lineare (campione di costruzione)

| Passo | Regola / soglia | Fonte | Tipo |
|---|---|---|---|
| collinearità esatta | coefficiente NA → tolgo la x aliasata; fattori annidati → tolgo il grossolano; totale = somma delle parti → si chiede | [C]; annidati [E] (71); totali (19) | PROPOSTA |
| VIF | GVIF^(1/(2Df))² > 5; compagna cercata tra tutte le x; tolgo la meno utile (F parziale; AIC se c'è un fattore) | [C] VIF 5; compagna e AIC [E] (48, 57) | PROPOSTA |
| eccezione di Hill | tengo una x collineare se p del test F parziale < 0,01 e VIF ≤ 20 | [F] Hill 6.4; p e tetto [E] (36, 63) | PROPOSTA |
| qualitative | chi-quadro normalizzato > 0,8 → tolgo una (decide l'AIC) | [C] | AUTO |
| Box-Cox | λ arrotondato a −1, −0,5, 0, 0,5, 1 dentro l'IC al 95%; se l'IC comprende 1, nessuna trasformazione | [C]; "IC comprende 1" [E] | PROPOSTA |
| optimal grouping | fusione dei livelli, AIC minimo (marginale vs residui parziali) | [C] (factorMerger) | AUTO |
| forme delle x | GAM: edf > 1,5 → lin/poly2/poly3/log/sqrt/bin per AIC, la più semplice entro 2 punti; potenze centrate se \|media\| > 3 sd, centro arrotondato in proporzione alla sd | [C]; centratura [E] (72, 144) | AUTO |
| interazioni | a due vie tra le x più forti: ΔSBC < −10, nessun coefficiente NA | [E] | PROPOSTA |
| selezione | stepAIC (AIC, SBC); ibrido = AIC + elimino p > 0,05 con gerarchia | [C] | PROPOSTA |
| influenza | Cook > 4/(n−p−2) (interpretativo) o \|DFFITS\| > 2√(p/n) (previsivo) | [C] (Fox) | PROPOSTA |
| influenti come coda | non elimino se toglierli sposta la media di y di oltre 0,05 sd | [E] (52) | PROPOSTA |
| livello cancellato | non elimino gli influenti di un livello che scenderebbe sotto 10 casi | [E] (64) | AUTO |
| eteroschedasticità | Breusch-Pagan, White; SE HC3 | [C] | AUTO |
| bootstrap | per casi, R = 999-1999; ~200 bastano per gli SE, ~1000 per gli IC | [C]; [F] Efron-Tibshirani | AUTO |

## Verifica (dati mai visti)

| Cosa | Regola / soglia | Fonte | Tipo |
|---|---|---|---|
| x fuori campo | riportate al bordo dell'intervallo di costruzione (tranne il trend) | [E] (65) | AUTO |
| precisione | MAE, RMSE, MASE (< 1 = meglio della mediana), R² fuori campione, distorsione; metrica guida scelta al checkpoint A: `metrica = "tipico"` (MAE) o `"media"` (RMSE) | [E] (55, 85) | UTENTE |
| y non trasformata | se λ ≠ 1, la stessa formula con y originale viene confrontata sulla metrica guida; se vince oltre il 2% → proposta λ = 1 | [E] (89) | PROPOSTA |
| finale vs iniziale | finale peggiore dell'iniziale di oltre il 2% → segnalato | [E] | PROPOSTA |
| stabilità | formula congelata riestimata sulla verifica: ≥ 90% dei significativi con lo stesso segno | [E] | AUTO |
| livelli in "Altro" | test F a posteriori sui livelli con ≥ 30 casi; p < 0,01 → tenerli separati | [E] (80) | PROPOSTA |
| trend | proiettato, congelato o assente: vince il MAE sul futuro (congelato se migliore di oltre il 2%) | [E] (68) | PROPOSTA |
| coefficienti finali | formula scelta sul campione, stima e inferenza su tutti i dati; test H1/H2 informativo | [E] (81) | AUTO |
| forma o informazione | GAM flessibile sulle stesse x e righe: se non fa meglio di 0,02 di R², mancano informazioni | [E] (87) | AUTO |
| colonne escluse | media leave-one-out ristretta (shrinkage) dei residui nello stesso gruppo: R² > 0,02 = informazione utile | [F] Pargent 2022, Gelman-Hill; 0,02 [E] (87) | PROPOSTA |

## Logistica

| Controllo | Regola / soglia | Fonte | Tipo |
|---|---|---|---|
| serve? | soglia sostanziale o `evento`; bimodalità > 0,555 **sulla y trasformata**; 10-90% di zeri | [F] coefficiente di bimodalità; [E] (84) | AUTO / UTENTE |
| soglia | mediana se non c'è una soglia sostanziale | [C] | PROPOSTA |
| separazione | varianza quasi nulla (freqRatio > 19) o nessun evento fuori dalla moda → tolgo la x | [C] | AUTO |
| celle | grouping binomiale; celle con < 5 eventi fuse col livello più simile | [C] | AUTO |
| forma sul logit | GAM logistico su tutte le numeriche prima della selezione; log, log², poly2, poly3 se l'AIC scende di 10 | [E] (73, 84) | AUTO |
| coefficienti esplosi | SE > 5 → tolgo il termine; bootstrap: \|b·sd(x)\| > 10 in oltre il 10% delle repliche → OR non affidabili | [E] (58) | AUTO |
| selezione | step AIC + ibrido LRT p > 0,05 | [C] | PROPOSTA |
| adattamento | McFadden; Hosmer-Lemeshow solo con n < 5000 (con n grande rifiuta sempre: decide la calibrazione) | [C]; [E] (29) | descrittivo |
| verifica | AUC, Brier skill, log-loss, calibrazione, stabilità | [F] | AUTO |

## Conseguenze delle violazioni (per spiegare le scelte)

- **Collinearità**: l'OLS resta corretto ma le varianze esplodono (SE grandi, segni instabili). Con collinearità esatta il coefficiente non è identificato.
- **Forma funzionale sbagliata** (RESET): stimatori distorti e inconsistenti. È il problema più grave.
- **Non normalità**: con n grande l'inferenza resta valida asintoticamente. Residui asimmetrici segnalano una y da trasformare.
- **Outlier influenti**: possono spostare le stime. La regressione robusta (IRLS) li pesa meno invece di toglierli. Se sono la coda del fenomeno, toglierli distorce la media prevista.
- **Eteroschedasticità**: l'OLS resta corretto e consistente ma non efficiente, e gli SE OLS sono distorti → SE di White, oppure FGLS se la varianza segue una forma nota.
- **Trasformazione di y**: il modello insegue il valore tipico (mediana); per la media serve lo smearing, e con code pesanti la y non trasformata può prevedere meglio la media.
- **Logistica**: con separazione la MLE non esiste (coefficienti verso ±∞, SE enormi).
