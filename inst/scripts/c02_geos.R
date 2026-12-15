################################################################################
# Calculate GEOS covariates at unique AQS locations (spatial only).

################################################################################
# Load libraries and source local functions.
library(amadeusdb)

################################################################################
# Import configured variables and inputs.
chr_config_dir <- snakemake@params[["chr_config_dir"]]
list_feat_index_tmpl <- qs2::qs_read(snakemake@input[["list_feat_index_tmpl"]])
chr_feat_stamp_tmpl <- qs2::qs_read(snakemake@input[["chr_feat_stamp_tmpl"]])
sf_train_sites_sp <- qs2::qs_read(snakemake@input[["sf_train_sites_sp"]])

################################################################################
# Dynamic load of GDAL library to be used by SedonaDB.
dyn.load(
  file.path(Sys.getenv("HOME"), ".conda/envs/beethoven/lib/libgdal.so.39"),
  local = FALSE,
  now = TRUE
)

################################################################################
# Define GEOS variables and iteration list.
df_iter_aqc <- data.frame(
  asset = "aqc_tavg_1hr_g1440x721_v1",
  variable = c(
    "CO", # Combustion tracer; already calculated
    "NO2", # Combustion and nitrate precursor; already calculated
    "O3", # Photochemical conditions
    "SO2" # Sulfate precursor
  )
)
df_iter_chm <- data.frame(
  asset = "chm_tavg_1hr_g1440x721_v1",
  variable = c(
    "PM25_RH35_GCC", # Total PM2.5; already calculated
    "PM25_RH35_GOCART", # Alternative modeled total PM2.5
    "PM25bc_RH35_GCC", # Black carbon
    "PM25du_RH35_GCC", # Fine dust
    "PM25ni_RH35_GCC", # Nitrate
    "PM25oc_RH35_GCC", # Organic carbon
    "PM25soa_RH35_GCC", # Secondary organic aerosol
    "PM25ss_RH35_GCC", # Sea salt
    "PM25su_RH35_GCC", # Sulfate
    "NH3", # Ammonia: secondary inorganic aerosol precursor
    "NH4", # Ammonium aerosol
    "HNO3", # Nitric acid: nitrate formation
    "N2O5", # Nighttime nitrate chemistry
    "H2O2", # Oxidant relevant to sulfate formation
    "HCHO", # Indicator of VOC oxidation
    "ISOP", # Biogenic organic aerosol precursor
    "TOLU", # Aromatic organic aerosol precursor
    "XYLE", # Aromatic organic aerosol precursor
    "PAN" # Reactive nitrogen transport and photochemical aging
  )
)
df_iter_geos <- rbind(df_iter_aqc, df_iter_chm)
list_iter_geos <- split(df_iter_geos, seq_len(nrow(df_iter_geos)))

################################################################################
# Extract and join GEOS variables within each initialized time batch.
list_train_feat_geos_sptmpl <- lapply(
  seq_along(list_feat_index_tmpl),
  function(i) {
    chr_batch_hours <- list_feat_index_tmpl[[i]]
    chr_batch_dates <- unique(substr(chr_batch_hours, 1L, 10L))
    message("Processing GEOS batch ", i, "/", length(list_feat_index_tmpl))
    list_batch_geos <- lapply(
      list_iter_geos,
      function(x) {
        amadeusdb::sedona_geos(
          date = beethoven::fl_dates(chr_batch_dates),
          input = file.path(chr_config_dir, "geos", x$asset),
          output = "output/train/feat/geos/raw/",
          variable = x$variable,
          locs = sf_train_sites_sp,
          locs_id = "site_id",
          batch = length(chr_batch_hours),
          radius = 0L
        )
      }
    )
    names(list_batch_geos) <- df_iter_geos$variable
    amadeusdb::join_variables(
      input = list_batch_geos,
      output = file.path(
        "output/train/feat/geos/join",
        chr_feat_stamp_tmpl[i]
      ),
      by = c("site_id", "time", "level")
    )
  }
)
names(list_train_feat_geos_sptmpl) <- chr_feat_stamp_tmpl

################################################################################
# Save the named list of joined Parquet paths for downstream batch merging.
qs2::qs_save(
  list_train_feat_geos_sptmpl,
  snakemake@output[["db_train_feat_geos_sptmpl"]]
)
qs2::qs_save(list_iter_geos, snakemake@output[["list_iter_geos"]])
