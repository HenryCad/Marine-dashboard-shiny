# Marine-dashboard-shiny

# Dashboard Copernicus marine services

Petit dashboard R (Shiny) pour explorer les données de copernicus marine (CMEMS)
Données explorées : SST, sea_level, waves
Visualisation : Cartes, séries statistiques et temporelles, exportation .csv

## Fonctionalités

-**Cartes** (plotly) 
-**Séries temporelles** : moyenne et écart-type
-**Statistique** : min/max/moyenne à la date et tendance décennale
-**Export .csv** : export des données filtrées

## Variables proposées
| Variable | Produit CMEMS | Dataset ID |
| SST | GLOBAL_ANALYSISFORECAST_PHY_001_024 | `cmems_mod_glo_phy-thetao_anfc_0.083deg_P1D-m` |
| Niveau de mer (zos) | GLOBAL_ANALYSISFORECAST_PHY_001_024 | `cmems_mod_glo_phy_anfc_0.083deg_P1D-m` |
| Anomalie SLA | SEALEVEL_GLO_PHY_L4_MY_008_047 | `cmems_obs-sl_glo_phy-ssh_my_allsat-l4-duacs-0.125deg_P1D-m` |
| Vagues (VHM0) | GLOBAL_ANALYSISFORECAST_WAV_001_027 | `cmems_mod_glo_wav_anfc_0.083deg_PT3H-i` |

Les identifiants peuvent évoluer!
catalogues CMEMS : (https://data.marine.copernicus.eu/products)

## Installation

```r
install.packages(c("shiny", "bslib", "plotly", "DT",
                   "dplyr", "tidyr", "lubridate", "terra"))
```
## Données réelles

1. créer un compte gratuit chez Copernicus : <https://data.marine.copernicus.eu>.
2. installez et authentifiez la toolbox copernicus.
3. Ajustez la zone ('BBOX') et la période dans download_data.r puis:
   Les fichiers NetCDF sont écrits dans data/ (ex : data/thetao.nc)
4. Lancez le dashboard

```r
shiny::runApp("app.R")
```

## Personnalisation

-**Nouvelle variable** : ajoutez une entrée "VARIABLE" dans app.r et "DATASETS" dans download_data.R avec le dataset ID et le nom de variable CMEMS.
-**Nouvelle zone** : ajoutez une entrée "ZONE" dans app.r
-**Résolution/performance** : réduisez la zone ou la période dans download_data.R pour augmenter la vitesse d'exécution.

screenshot d'exemple:

<img width="2534" height="1282" alt="Capture d&#39;écran 2026-12-01 132951" src="https://github.com/user-attachments/assets/bfb7306a-1391-447b-8e79-a6ff858af5fe" />
