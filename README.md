# Indicadors ambientals dels ODS i canvi climàtic

Codi del Treball de Final de Màster del Màster universitari en Ciència de Dades (Universitat Oberta de Catalunya).

El treball analitza si les anomalies climàtiques, les emissions de gasos d'efecte hivernacle i el PIB per càpita expliquen la variació anual de vuit indicadors ambientals dels Objectius de Desenvolupament Sostenible (ODS 6, 7, 12 i 14) dins de cada estat. L'anàlisi cobreix els 193 estats membres de l'ONU entre el 2005 i el 2022 i compara una regressió lineal, un Elastic Net, una màquina de vectors de suport (SVR), un bosc aleatori i XGBoost amb una validació temporal (entrenament 2005-2018, prova 2019-2022). Els models s'interpreten amb coeficients amb errors estàndard robustos i valors SHAP.

**Resultat principal:** les anomalies climàtiques no expliquen la variació anual dels indicadors dins de cada estat. Només la intensitat energètica i la proporció d'energia renovable mostren relacions consistents, sempre amb el PIB per càpita i les emissions.

## Estructura del repositori

```
.
├── R/                      Scripts de R, numerats segons l'ordre d'execució
├── outputs/
│   ├── tables/             Taules de resultats (CSV)
│   └── figures/            Figures de la memòria (PNG)
├── renv.lock               Versions exactes dels paquets de R
└── README.md
```

La carpeta `data/` no s'inclou al repositori: els scripts descarreguen les dades de les fonts originals la primera vegada que s'executen i les desen a `data/raw/` i `data/processed/`.

## Scripts

| Script | Fase | Funció |
| --- | --- | --- |
| `01_cobertura.R` | Obtenció | Descarrega les sèries dels ODS 6, 7, 12, 13, 14 i 15 i en calcula la cobertura |
| `02_seleccio_ods.R` | Integració | Selecciona els indicadors i els integra en una taula estat-any |
| `03_clima_emissions.R` | Integració | Afegeix les anomalies climàtiques (ERA5) i les emissions (EDGAR) |
| `04_preparacio.R` | Preparació | Limita el període, imputa els absents esporàdics i fa l'anàlisi exploratòria |
| `05_dades_model.R` | Preparació | Afegeix el PIB per càpita, aplica les exclusions i calcula la transformació within |
| `06_models.R` | Modelització | Entrena i avalua els models amb la configuració inicial |
| `07_ajust_interpretacio.R` | Modelització i interpretació | Ajusta els hiperparàmetres i interpreta les relacions (coeficients robustos i SHAP) |
| `08_sensibilitat_estres.R` | Interpretació | Analitza la sensibilitat del resultat de l'estrès hídric |
| `09_models_addicionals.R` | Modelització | Ajusta i avalua l'Elastic Net i l'SVR i els compara amb la resta de models |

Cada script indica a la capçalera les entrades que necessita i les sortides que genera.

## Com reproduir l'anàlisi

1. Instal·lar R (versió 4.4 o posterior) i RStudio.
2. Clonar o descarregar aquest repositori i obrir el projecte de RStudio.
3. Restaurar els paquets amb les mateixes versions:
   ```r
   install.packages("renv")
   renv::restore()
   ```
4. Executar els scripts en ordre des de l'arrel del projecte:
   ```r
   scripts <- sprintf("R/%s", c("01_cobertura.R", "02_seleccio_ods.R",
                                "03_clima_emissions.R", "04_preparacio.R",
                                "05_dades_model.R", "06_models.R",
                                "07_ajust_interpretacio.R",
                                "08_sensibilitat_estres.R",
                                "09_models_addicionals.R"))
   for (s in scripts) source(s)
   ```

La primera execució necessita connexió a Internet per descarregar les dades. Els scripts 07 i 08 són els més lents, perquè ajusten els hiperparàmetres de tots els models.

## Fonts de dades

* United Nations Statistics Division. SDG indicators database [Internet]. Nova York: United Nations. Disponible a: https://unstats.un.org/sdgs/indicators/database/archive
* United Nations Statistics Division. SDG API [Internet]. Nova York: United Nations. Disponible a: https://unstats.un.org/SDGAPI/swagger/
* Hersbach H, Bell B, Berrisford P, Hirahara S, Horányi A, Muñoz-Sabater J, et al. The ERA5 global reanalysis. Q J R Meteorol Soc. 2020;146(730):1999-2049. DOI:10.1002/qj.3803
* World Bank Group. Climate Change Knowledge Portal: ERA5 0.25-degree collection [Internet]. Washington DC: World Bank. Disponible a: https://worldbank.github.io/climateknowledgeportal/docs/collections/era5-x0.25.html
* European Commission, Joint Research Centre. EDGAR: GHG emissions of all world countries, 2025 report [Internet]. Ispra: JRC; 2025. Disponible a: https://edgar.jrc.ec.europa.eu/report_2025
* World Bank. GDP per capita, PPP (constant 2021 international $) (NY.GDP.PCAP.PP.KD) [Internet]. Washington DC: World Bank. Disponible a: https://data.worldbank.org/indicator/NY.GDP.PCAP.PP.KD

## Autor

Ferran Conchillo Castillo - Màster universitari en Ciència de Dades, Universitat Oberta de Catalunya, Gener 2027.
