# Beyond Green Talk: replication code

Code and derived measures for the paper *"Beyond Green Talk: A Natural Language Processing Analysis of Corporate Narratives and Environmental Performance Across Communication Channels"*.

The paper studies CEO letters and firm-generated Facebook and Instagram posts of 278 retail firms and food and hospitality firms from 2011 to 2023. It relates the environmental topics and the sentiment of each channel to the LSEG (Refinitiv) Environmental Pillar Score using panel regressions with standard errors clustered by firm.

## Repository structure

The folders keep the layout of the original project, so the relative paths inside the scripts still work.

```
00_Descarga_LSEG_controles_USD.py    download of total assets and market capitalization in US dollars (LSEG CodeBook)
01_inputs_congelados/                 empty: place the input data here (see "What is not included")
02_ceo/codigo/                        CEO letters: FinBERT-ESG corpus, dictionary filter, BERTopic (notebooks 01-07)
03_facebook/codigo/                   Facebook posts: same pipeline (notebooks 01-06)
04_instagram/codigo/                  Instagram posts: same pipeline (notebooks 01-06)
05_integracion/codigo/                merge with financial data, regression samples, sentiment audit and samples
modificacion de topicos outliers/codigo/
                                      final topic solution without HDBSCAN noise (core-only), merge with
                                      financial data, topic regressions, financial heterogeneity, tables
00_Puntaje_Sentimiento_GPT4omini.R.R  original GPT-4o mini scoring (first 10,000 characters)
12_Sentimiento_GPT_bloques_y_ambiental.ipynb   main sentiment measure: full text scored in blocks
15_Validacion_Sentimiento_Claude.ipynb         validation: same texts scored with a second model
09_Variacion_within_between_EPS.R     between- and within-firm variance of the variables
16_Sentimiento_Principal_Bloques_R_RStudio.R   sentiment regressions (main models and robustness)
17_Validacion_Claude_vs_GPT_R_RStudio.R        sentiment regressions with the validation score
18_Figura_Tendencias_ESG.py           figure of mean LSEG pillar scores (Supplementary Material)
19_Tamano_en_USD_R_RStudio.R          re-estimation of all models with firm size and market capitalization in US dollars
20_Indice_Economia_Circular_R_RStudio.R  circular economy index: tests of H2 and H4 and sensitivity of the index definition
21_Oraciones_Ambientales_por_Firm_Year_R_RStudio.R  number of environmental sentences per firm-year in each topic sample
22_Entropia_Seleccion_Topicos_R_RStudio.R  normalized topic-size entropy of the candidate topic solutions
identifiers/firms.csv                 the 278 firms (RIC, name, GICS industry, industry group, continent)
results/                              derived measures and the tables reported in the paper
```

Code comments are in Spanish.

## How to run

Software: Python 3 (pandas, pyarrow, sentence-transformers, BERTopic, UMAP, HDBSCAN, requests) and R (data.table, fixest). Each script sets the project folder at the top (`PROJECT_DIR` in R, `BASE` in Python); change it to the folder where this repository is located.

Run the steps in this order:

1. Topic models by channel: `02_ceo/codigo` 01 to 07, `03_facebook/codigo` 01 to 06 and `04_instagram/codigo` 01 to 06. The FinBERT-ESG sentence labels are an input; the notebooks do not run FinBERT again.
2. Merge and samples: `05_integracion/codigo` 01, 02 and 04.
3. Final topic solution: `modificacion de topicos outliers/codigo/00_generar_cuadernos_core_only.py`, then notebooks 01 to 04.
4. Sentiment scores: `12_Sentimiento_GPT_bloques_y_ambiental.ipynb` (GPT-4o mini, `gpt-4o-mini-2024-07-18`) and `15_Validacion_Sentimiento_Claude.ipynb` (Claude Haiku 5.5). Both need an API key in an environment variable (`OPENAI_API_KEY` or `ANTHROPIC_API_KEY`). Results can differ slightly from ours because the models are served by their providers. Our scores are in `results/firm_year_measures`.
5. Regressions and tables (local-currency controls, kept as the reference run): `05_integracion/codigo` 03 and 05, then `modificacion de topicos outliers/codigo` 05, 06, 07, 09, 10 and 11, then `09_Variacion_within_between_EPS.R`, `16_Sentimiento_Principal_Bloques_R_RStudio.R` and `17_Validacion_Claude_vs_GPT_R_RStudio.R`.
6. Controls in US dollars: download total assets and market capitalization in US dollars with `00_Descarga_LSEG_controles_USD.py`, place the file in `01_inputs_congelados/finanzas/`, and run `19_Tamano_en_USD_R_RStudio.R`. The script re-estimates every model of the paper and the Supplementary Material with log total assets and log market capitalization in US dollars, and first reproduces the local-currency estimates as a check. **The coefficients reported in the paper are those of this step.** Return on assets and leverage are ratios and do not depend on the currency.
7. Circular economy index: run `20_Indice_Economia_Circular_R_RStudio.R` after step 6. It uses the same samples and US-dollar controls as step 6, estimates the index for each channel (H2), compares the channels in a stacked model with channel-specific coefficients and fixed effects (H4), repeats this comparison among firms present in both channels, and reports four definitions of the index.
8. Figure of pillar score trends: `18_Figura_Tendencias_ESG.py`. The figure uses the Latin Modern Roman font, as the Supplementary Material does; install it, or matplotlib falls back to its default serif font.
9. Descriptive checks of the topic measures: `21_Oraciones_Ambientales_por_Firm_Year_R_RStudio.R` (environmental sentences per firm-year in the M2 topic sample of each channel) and `22_Entropia_Seleccion_Topicos_R_RStudio.R` (normalized topic-size entropy of each candidate solution, with HDBSCAN noise excluded and with noise assigned). Both read existing outputs of steps 1 to 3 and 5 and estimate no new model.

## Where each result comes from

| Result in the paper | Script | Output in `results/` |
|---|---|---|
| All reported models with controls (topics, aggregate specific content, sentiment, robustness, region fixed effects, environmental-text sentiment, financial heterogeneity), with firm size in US dollars | `19_Tamano_en_USD_R_RStudio.R` | `tables/tamano_en_usd_v1/` (columns `_usd`) |
| Circular economy index by channel (H2), differences between channels (H4), firms present in both channels, and alternative definitions of the index (Table 3 and Supplementary Section S11) | `20_Indice_Economia_Circular_R_RStudio.R` | `indice_economia_circular_v2/` (`H2_indice_por_canal.csv`, `H4_diferencia_entre_canales.csv`, `H4_empresas_comunes.csv`) |
| Environmental topics of each channel | channel notebooks and core-only notebooks 01-03 | `topic_models/`, `firm_year_measures/*_topic_proportions_firm_year.csv` |
| Descriptive statistics and mean topic proportions | `10_Descriptivos_Tabla2_R_RStudio.R`, `16_...R` | `tables/descriptivos_tabla2_v1/`, `tables/sentimiento_principal_bloques_v1/descriptivos_sentimiento_tabla2.csv` |
| Topic regressions (M0 to M3) and robustness | `05_Regresiones_Topicos_Core_Only_R_RStudio.R`, `07_Construir_Tablas_Paper_Core_Only.R` | `tables/regresiones_topicos_core_only_v1/`, `tables/tablas_paper_core_only_v1/` |
| Aggregate specific-content test and sensitivity to HDBSCAN noise | `09_H1_Agregada_y_Sensibilidad_Ruido_R_RStudio.R` | `tables/h1_agregada_y_sensibilidad_ruido_v1/` |
| Sentiment regressions, control robustness, region fixed effects, environmental-text sentiment | `16_Sentimiento_Principal_Bloques_R_RStudio.R` | `tables/sentimiento_principal_bloques_v1/` |
| Financial heterogeneity (interactions and marginal effects) | `06_Guardar_Heterogeneidad_Financiera_Core_Only.R`, `07_...R` | `tables/heterogeneidad_financiera_topicos_core_only_v1/`, `tables/tablas_paper_core_only_v1/` |
| Sample attrition by channel (Supplementary Material) | `11_Atricion_Muestras_R_RStudio.R` | `tables/atricion_muestras_tabla_S7.csv` and `tables/atricion_muestras_largo.csv` (version 2, which adds the stage of documents written in English and long enough to be classified; `tables/atricion_muestras_v1/` is the earlier version) |
| Environmental sentences per firm-year (seventh limitation in the paper) | `21_Oraciones_Ambientales_por_Firm_Year_R_RStudio.R` | `tables/oraciones_ambientales_por_firm_year.csv` |
| Normalized topic-size entropy of the candidate solutions (topic selection table in the Supplementary Material) | `22_Entropia_Seleccion_Topicos_R_RStudio.R` | `tables/entropia_topicos_ruido_excluido_y_asignado.csv` |
| Between- and within-firm variance | `09_Variacion_within_between_EPS.R` | printed in the console |
| Figure of mean pillar scores | `18_Figura_Tendencias_ESG.py` | `fig_tendencia_esg_panel.pdf` |
| Validation of the sentiment score with a second model | `15_...ipynb`, `17_Validacion_Claude_vs_GPT_R_RStudio.R` | `tables/validacion_claude_vs_gpt_v1/`, `run_logs/` |

**Local-currency reference tables.** The following folders were produced with firm size and market capitalization in each firm's reporting currency and are kept only as the reference run: `tables/regresiones_topicos_core_only_v1/`, `tables/tablas_paper_core_only_v1/`, `tables/h1_agregada_y_sensibilidad_ruido_v1/`, `tables/heterogeneidad_financiera_topicos_core_only_v1/`, `tables/sentimiento_principal_bloques_v1/`, the regression files in `tables/validacion_claude_vs_gpt_v1/`, and the firm size row in `tables/descriptivos_tabla2_v1/`. For every model with financial controls, the coefficients reported in the paper are the `_usd` columns in `tables/tamano_en_usd_v1/`. Models without controls (M0), the topic models, the firm-year measures, the sample attrition table, the sentence counts, the topic-size entropy, the between- and within-firm variance and the correlations between sentiment scores do not depend on the currency.

In the data files, the group named food and hospitality in the paper appears with the label `Food Services` in the column `Industry_Group`.

## Derived measures included

- `results/firm_year_measures/`: topic proportions by firm-year for each channel, and sentiment by firm-year (GPT-4o mini and Claude), for the full text and for the environmental sentences.
- `results/topic_models/`: topic profiles (keywords and diagnostics), without text excerpts.
- `results/run_logs/`: model version and dates of the sentiment runs.
- `results/tables/sessionInfo.txt`: R session information of scripts 11, 21 and 22.

## What is not included

- LSEG (Refinitiv) data. The Environmental Pillar Score and the financial variables come from LSEG Workspace, which requires a licence, so we cannot share them. Users must download them with their own LSEG access for the firms in `identifiers/firms.csv` (identified by RIC) for fiscal years 2011-2023. The variables are the Environmental Pillar Score, net income, total assets, total debt and market capitalization. Total assets and market capitalization are also downloaded in US dollars (`00_Descarga_LSEG_controles_USD.py`), which is the version used for the reported results. Place the files in `01_inputs_congelados/`. Our data were downloaded in July 2025, and the US dollar values of total assets and market capitalization in December 2026. LSEG revises historical ESG scores when new company information becomes available or its methodology changes, so data downloaded at a later date may differ from ours and results may not match exactly. For the same reason, the regression samples and the saved model objects are not included.
- The texts of the CEO letters and the Facebook and Instagram posts.
- API keys. The notebooks read them from environment variables.
