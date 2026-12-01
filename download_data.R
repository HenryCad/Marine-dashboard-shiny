#!/usr/bin/env Rscript
# Téléchargement des données Copernicus Marine (CMEMS) pour le dashboard.
# Prérequis : compte gratuit sur data.marine.copernicus.eu, puis :
#   pip install copernicusmarine
#   copernicusmarine login

DATA_DIR <- "data"
dir.create(DATA_DIR, showWarnings = FALSE, recursive = TRUE)

# Zone : bbox c(lonmin, latmin, lonmax, latmax)
BBOX <- c(-6, 30, 36, 46)
START_DATE <- format(Sys.Date() - 365, "%Y-%m-%d")
END_DATE   <- format(Sys.Date(), "%Y-%m-%d")

DATASETS <- list(
  list(
    dataset  = "cmems_mod_glo_phy-thetao_anfc_0.083deg_P1D-m",
    variable = "thetao",
    depth    = c(0.494, 0.494),
    out      = "thetao.nc"
  ),
  list(
    dataset  = "cmems_mod_glo_phy_anfc_0.083deg_P1D-m",
    variable = "zos",
    depth    = NULL,
    out      = "zos.nc"
  ),
  list(
    dataset  = "cmems_obs-sl_glo_phy-ssh_my_allsat-l4-duacs-0.125deg_P1D-m",
    variable = "sla",
    depth    = NULL,
    out      = "sla.nc"
  ),
  list(
    dataset  = "cmems_mod_glo_wav_anfc_0.083deg_PT3H-i",
    variable = "VHM0",
    depth    = NULL,
    out      = "VHM0.nc"
  )
)

tool_path <- Sys.which("copernicusmarine")
if (tool_path == "") {
  stop("Toolbox 'copernicusmarine' introuvable.\n",
       "Installez-la avec : pip install copernicusmarine\n",
       "Puis authentifiez-vous : copernicusmarine login")
}

subset_one <- function(cfg) {
  args <- c(
    "subset",
    "--dataset-id", cfg$dataset,
    "--variable", cfg$variable,
    "--minimum-longitude", BBOX[1], "--maximum-longitude", BBOX[3],
    "--minimum-latitude", BBOX[2], "--maximum-latitude", BBOX[4],
    "--start-datetime", START_DATE, "--end-datetime", END_DATE,
    "--output-directory", DATA_DIR,
    "--output-filename", tools::file_path_sans_ext(cfg$out),
    "--file-format", "netcdf",
    "--overwrite"
  )
  if (!is.null(cfg$depth)) {
    args <- c(args,
              "--minimum-depth", cfg$depth[1],
              "--maximum-depth", cfg$depth[2])
  }
  cat("Téléchargement :", cfg$dataset, "->", cfg$out, "\n")
  status <- system2(tool_path, args)
  if (status != 0) {
    warning("Échec pour ", cfg$dataset, " (code ", status, ")")
  }
  invisible(status)
}

ok <- vapply(DATASETS, subset_one, numeric(1))
cat("\nTerminé :", sum(ok == 0), "/", length(DATASETS),
    "jeu(x) de données téléchargé(s) dans", normalizePath(DATA_DIR), "\n")
cat("Lancez ensuite le dashboard :  shiny::runApp('app.R')\n")
