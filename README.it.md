# robust-model (in italiano)

Pipeline semi-automatica in R che costruisce il miglior **modello statistico per la domanda
posta** (lineare robusto, logistica, conteggi, categorie, durate, dati a gruppi, serie storiche), lo fa gareggiare con altri metodi su dati
mai visti, dice quanto è incerta ogni previsione e spiega ogni decisione in tre report HTML. Il lavoro meccanico è automatico; le scelte di merito restano
all'utente, in tre checkpoint.

- **Procedura completa** (anche per Claude): [`SKILL.md`](SKILL.md)
- **Istruzioni per qualsiasi agente AI**: [`AGENTS.md`](AGENTS.md) (in inglese)
- **Panoramica, avvio rapido e [tutti i 54 dataset usati](README.md#all-the-datasets-used-so-far) con i risultati**: [`README.md`](README.md) (in inglese)
- **Le 169 lezioni apprese** sui dataset di prova: [`references/lezioni_apprese.md`](references/lezioni_apprese.md)

**Si parte da ciò che è già noto.** Una formula pubblicata o usata in passato si scrive in `contesto.formule_note` con la sua
fonte: gareggia sugli stessi casi mai visti e resta il modello consegnato finché una nuova evidenza netta non viene
**approvata dall'utente** (`decisioni.supera_noto`).

Avvio rapido:
```bash
cp scripts/config_template.json mio.json            # "dati", "y", "output"
Rscript scripts/rm_run.R mio.json profilo           # report 0: esplorazione
Rscript scripts/rm_run.R mio.json iniziale          # report 1: modello iniziale
Rscript scripts/rm_run.R mio.json tutto             # report 2: modello finale e gara tra metodi
Rscript scripts/rm_prevedi.R output nuovi.csv       # previsioni con intervallo su casi nuovi
```

Nato come elaborato per il corso di Data Mining e sviluppato insieme a un agente AI (Claude).
Licenza MIT per il codice; i dataset in `data/` mantengono le loro licenze (`data/SOURCES.md`).
