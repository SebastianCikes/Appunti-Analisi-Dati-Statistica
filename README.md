# Appunti di Analisi dei Dati e Statistica

Appunti, dimostrazioni e script in **R** per il corso di **Analisi dei dati per l'ingegneria** (Università di Trento), impaginati in **LaTeX**.

📄 **[Apri o scarica il PDF completo (`Appunti.pdf`)](./Appunti.pdf)**

## Indice degli argomenti

1. **Statistica descrittiva** (`sezioni/Statistica_descrittiva.tex`) — Indici di posizione e dispersione, istogrammi, boxplot, Q-Q plot e test di normalità (Shapiro-Wilk).
2. **Distribuzioni di probabilità** (`sezioni/Distribuzioni.tex`) — Variabili aleatorie discrete e continue (Binomiale, Geometrica, Poisson, Uniforme, Normale, $\chi^2$, $t$ di Student, $F$ di Snedecor).
3. **Statistica inferenziale** (`sezioni/Statistica_inferenziale.tex`) — Stimatori, intervalli di confidenza, test d'ipotesi ($t$-test, test $\chi^2$, potenza del test, ANOVA e confronto multiplo di Tukey).
4. **Bootstrap** (`sezioni/Bootstrap.tex`) — Ricampionamento non parametrico, stima di bias, errore standard e intervalli di confidenza bootstrap.
5. **Teoria della misura** (`sezioni/Misura.tex`) — Propagazione delle incertezze, simulazioni Monte Carlo e analisi dei residui sperimentali.
6. **Regressione** (`sezioni/Regressione.tex`) — Regressione lineare semplice e multipla, bande di confidenza e predizione, overfitting, regressione non lineare (`nls`) e modelli lineari generalizzati (`glm`).
7. **Esempi ed esercizi svolti** (`sezioni/Esempi.tex`) — Applicazioni pratiche e simulazioni numeriche in R.

## Struttura della repository

* `Appunti.tex` / `Appunti.pdf` — Sorgente principale e documento compilato.
* `sezioni/` — Capitoli modulari compilabili singolarmente.
* `scripts/` — Script R per la generazione dei grafici e le simulazioni.
* `img/` — Grafici esportati da R e inclusi nel testo.

## Compilazione

Il sorgente usa `minted` per l'evidenziazione della sintassi R; per compilare localmente è necessario `-shell-escape` (con `Pygments` installato):

## Licenza

* **Appunti, sorgenti LaTeX e grafici:** distribuiti sotto licenza [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/deed.it) (puoi condividere e modificare il materiale citando l'autore, ma non per fini commerciali).
* **Script R (`scripts/`):** distribuiti sotto licenza [MIT](https://opensource.org/licenses/MIT).

```bash
pdflatex -shell-escape Appunti.tex
pdflatex -shell-escape Appunti.tex