#' Create a pax database populated from the MAR database
#'
#' Opens a connection to the Hafro MAR Oracle database and imports all
#' standard pax tables (station, measurement, logbook, landings, sampling,
#' aldist, ldist, lw_coeffs, ocean depth, strata, and strata_stations) into a
#' new pax DuckDB database.
#'
#' Since October 2026 mar reads the landings, logbook and quota data from
#' parquet datasets (DuckDB) and the vessel register from the MFRI AWS
#' Postgres database, instead of the Oracle schemas ``kvoti``, ``agf`` and
#' ``vessel``. The landings tables (``landings`` and the optional
#' ``landings_vessel``, ``landings_stock`` and ``landings_port``) and the
#' ``quotatransfer`` table come from the parquet datasets (see
#' [pax_mar_landings()]), so the mar version must have them
#' (github::mfriops/mar from October 2026, with the duckdb package), and the
#' vessel register (the country of the landings, the ``vessel`` table) needs
#' a connection to the AWS database (``mar::connect_aws()``: the ``RPostgres``
#' package and the credentials of ``mar::aws_credentials()``). The parquet
#' datasets are read from S3, which needs no login on the MFRI network or
#' VPN; elsewhere ``aws sso login`` (see the mar README). The logbook tables
#' still read the Oracle logbook views directly, and the optional
#' ``research_landings`` and ``catch_disposition`` tables the Oracle landings
#' tables, for the gutted weights that the parquet does not have.
#'
#' @param species Integer vector of species codes to import
#' @param year_start Optional integer, earliest year to include
#' @param year_end Optional integer, latest year to include
#' @param sampling_type Integer vector of sampling type codes to include
#' @param landings_year_start Optional integer, earliest year of landings to
#'   include (default \code{year_start}). The landings go back to 1903, e.g.
#'   for figures of the landings history.
#' @param ices_area_like Character vector of SQL LIKE patterns for filtering
#'   ICES areas, e.g. ``"5a%"``
#' @param strata Character vector of strata names to import, from
#'   [pax_def_strata_list()]
#' @param quota_species Quota species codes (``fteg``) of the quotatransfer
#'   table, see [pax_mar_quotatransfer()]. Default ``species``
#' @param sampling_gear Gear codes (``mfdb_gear_code``) of the commercial
#'   samples in the ``sampling`` table, ``NULL`` for all, see
#'   [pax_mar_sampling()]. Default bottom trawl, longline and Danish seine
#' @param skip_trips SQL LIKE patterns of trips to leave out of the station
#'   and sampling tables, see [pax_mar_station()]. By default the
#'   stomach-sampling trips ``MAG*`` and ``MO*``; ``NULL`` keeps all
#' @param only_trips SQL LIKE patterns of trips to keep in the station
#'   table (and the survey tables of ``extra_tables``), ``NULL`` (default)
#'   for all, see [pax_mar_station()]. E.g. the cruises of a survey that
#'   isn't defined by its sampling type alone
#' @param station_columns Extra columns of the station table, see
#'   [pax_station_columns()], e.g. ``c("survey_area", "survey_subarea",
#'   "sample_name")`` for the inshore shrimp survey. None by default
#' @param survey_species Species of the ``ldist_maturity`` and
#'   ``sample_weight`` tables of ``extra_tables``, default ``species``. Add
#'   e.g. by-catch species of a survey (cod and haddock in the shrimp
#'   survey); only the samples of the station table's sampling types and
#'   years are imported
#' @param gridcell_from_position If ``TRUE``, stations without a
#'   rectangle get the gridcell of their position, see [pax_mar_station()]
#' @param logbook_species Species codes of the ``logbook`` table (and of
#'   the optional ``logbook_old``), default ``species``. Add other species for
#'   e.g. CPUE of the tows of another species, or the share of the stock's
#'   catch in them
#' @param logbook_year_start Optional integer, earliest year of the
#'   ``logbook`` table (and ``logbook_old``), default ``year_start``. The
#'   compiled logbooks go back to 1969 for some species
#' @param extra_tables Character vector of optional tables to add, none by
#'   default (see [pax_mar_extra]):
#'   \describe{
#'     \item{``"landings_vessel"``}{landings register by vessel, month,
#'       landings gear code, fishing area and fishing year, from
#'       ``landings_year_start``, [pax_mar_landings_vessel()]}
#'     \item{``"landings_ices"``}{ICES official catch statistics, all
#'       areas and countries, from ``landings_year_start``,
#'       [pax_mar_landings_ices()]}
#'     \item{``"vessel"``}{the vessel register, [pax_mar_vessel()]}
#'     \item{``"logbook_release"``}{logbook catch records with their
#'       condition (released fish), [pax_mar_logbook_release()]}
#'     \item{``"research_landings"``}{landings of the research vessels
#'       during research trips, [pax_mar_research_landings()]}
#'     \item{``"catch_disposition"``}{landed catch by disposition,
#'       [pax_mar_catch_disposition()]}
#'     \item{``"landings_old"``}{the old cod landings,
#'       [pax_mar_landings_old()]}
#'     \item{``"station_skipped"``}{the stations of the trips left out by
#'       ``skip_trips`` (the stomach-sampling trips), with the columns of
#'       ``station``, [pax_mar_station()]}
#'     \item{``"sample"``}{all samples with measurements of the species,
#'       all years and trips, [pax_mar_sample()]}
#'     \item{``"logbook_old"``}{the old logbook tables (``afli.afli``) of
#'       ``logbook_species``, [pax_mar_logbook_old()]}
#'     \item{``"station_env"``}{station records the ``station`` table
#'       leaves out (date, end depth, bottom and surface temperature),
#'       [pax_mar_station_env()]}
#'     \item{``"temperature_logger"``}{trawl temperature logger readings,
#'       [pax_mar_temperature_logger()]}
#'     \item{``"stomach"``, ``"stomach_prey"``,
#'       ``"stomach_prey_length"``}{stomach contents of
#'       ``stomach_species``: predators, prey weights and prey lengths,
#'       [pax_mar_stomach()]}
#'     \item{``"survey_catch"``}{the catch of all species in each sample,
#'       [pax_mar_survey_catch()]}
#'     \item{``"taxonomy"``}{the species register, [pax_mar_taxonomy()]}
#'     \item{``"ldist_maturity"``}{length counts by sex and maturity stage,
#'       not raised, of ``survey_species`` in the samples of the station
#'       table's sampling types and years, [pax_mar_ldist_maturity()]}
#'     \item{``"sample_weight"``}{sample and catch weights and the
#'       measured and counted numbers of the same samples,
#'       [pax_mar_sample_weight()]}
#'     \item{``"landings_stock"``}{landings by stock code (``kfteg``) and
#'       management stock (``agf.aflagrunnur_v``), aggregated without
#'       vessels or names, [pax_mar_landings_stock()]}
#'     \item{``"logbook_adb"``}{the electronic logbooks (ADB) of
#'       ``logbook_species`` from ``logbook_year_start``, station by station
#'       with the number of traps, [pax_mar_logbook_adb()]}
#'     \item{``"landings_port"``}{landings by port of landing (landings
#'       register and ``agf.aflagrunnur_v``), aggregated without vessels or
#'       names, [pax_mar_landings_port()]}
#'     \item{``"video_annotation"``}{annotations of the underwater video
#'       surveys (Hafmynd) of the projects ``annotation_projects``, with a
#'       pseudonymous annotator id instead of the user name,
#'       [pax_mar_video_annotation()]}
#'     \item{``"landings_landing"``}{the landings register landing by
#'       landing (vessel, landing date, AGF stock), from
#'       ``landings_year_start``, [pax_mar_landings_landing()]}
#'     \item{``"logbook_lumpfish"``}{the lumpfish logbooks
#'       (``afli.grasl_sokn`` with the season table ``afli.grasl_stofn``)
#'       from ``logbook_year_start``, without comments,
#'       [pax_mar_logbook_lumpfish()]}
#'     \item{``"whale"``, ``"whale_age"``, ``"whale_ovary"``,
#'       ``"whale_blubber"``, ``"whale_morphometrics"``,
#'       ``"whale_organ_weight"``, ``"whale_stomach"``, ``"whale_prey"``}{the
#'       whale records and biological samples of ``species`` (MFRI numbers,
#'       e.g. 1001 fin whale, 1009 minke whale) from the HVALIR schema, all
#'       years from ``landings_year_start``, see [pax_mar_whaling]}
#'   }
#'   The survey tables (``station_env`` to ``survey_catch``) cover the
#'   ``sampling_type`` and years of the station table, all trips
#' @param commercial If ``FALSE``, the commercial tables (``logbook``,
#'   ``landings``, ``sampling`` and ``quotatransfer``) are left out, for a
#'   survey-only database (e.g. all the species of the groundfish surveys)
#' @param station_samples_only If ``TRUE``, the ``ldist``, ``aldist`` and
#'   ``measurement`` tables hold only the samples of the sampling types and years of the
#'   station table (all trips). By default they hold every sample of the
#'   species, e.g. for [pax_mar_sample()]; for a survey database of many
#'   species that is mostly commercial samples it doesn't use
#' @param stomach_species Predator species of the stomach tables, default
#'   ``species``; ``NULL`` for all
#' @param logbook_old_columns Optional columns of the ``logbook_old`` table,
#'   see [pax_logbook_old_columns()], e.g. ``c("tow_time", "num_traps")``
#'   for the effort of the old logbooks. None by default
#' @param landings_port_by_gear If ``TRUE``, the register rows of the
#'   ``landings_port`` table by gear too, see [pax_mar_landings_port()]
#' @param logbook_adb_columns Optional columns of the ``logbook_adb`` table,
#'   see [pax_logbook_adb_columns()], e.g. ``c("sex", "num_nets")`` for
#'   lumpfish gillnets. None by default
#' @param annotation_projects Hafmynd projects of the ``video_annotation``
#'   table (e.g. ``"Humar"``, the Nephrops UWTV survey), ``NULL`` (default)
#'   for all
#' @param medafli_species Species codes of the old by-catch table
#'   (``afli.medafli``) for the ``logbook_release`` table, e.g. ``2021``
#'   (released halibut)
#' @param foreign_tables Names of the foreign data tables in mar to import
#'   (Greenland and Faroese surveys, catches and samples), see
#'   [pax_foreign_mar_tables()]. None by default
#' @param foreign_files Named list of foreign data files to import, read
#'   from the given paths when the database is built: names are the file
#'   types of [pax_foreign_file()] (e.g. ``list(greenland_logbooks =
#'   "path/to/logbooks_00-25.csv")``), values the paths. None by default
#' @param ger_survey_path Directories or files of the Thünen-Institut
#'   exports of the German (Walther Herwig) Greenland survey, read when the
#'   database is built, see [pax_ger_survey()]. ``NULL`` (default) for none.
#'   Adds the tables ``ger_station``, ``ger_catch``, ``ger_ldist`` and
#'   ``ger_strata`` ([pax_ger_strata()])
#' @param ger_species,ger_species_code The ``species`` and ``species_code``
#'   of [pax_ger_survey()]
#' @param mar_opts Named list of additional options passed to
#'   ``mar::connect_mar()``
#' @param dbdir Path to a DuckDB database file, or ``":memory:"`` for an
#'   in-memory database
#' @return A pax DBI connection containing all imported tables
pax_from_mar <- function(
  species,
  year_start = NULL,
  year_end = NULL,
  sampling_type = c(1, 2, 8, 10, 11, 30, 35),
  ices_area_like = "5a%",
  landings_year_start = year_start,
  strata = pax_def_strata_list(),
  quota_species = species,
  sampling_gear = c("BMT", "LLN", "DSE"),
  skip_trips = c("MAG%", "MO%"),
  only_trips = NULL,
  station_columns = character(0),
  survey_species = species,
  gridcell_from_position = FALSE,
  logbook_species = species,
  logbook_year_start = year_start,
  extra_tables = character(0),
  annotation_projects = NULL,
  logbook_old_columns = character(0),
  logbook_adb_columns = character(0),
  landings_port_by_gear = FALSE,
  medafli_species = NULL,
  stomach_species = species,
  commercial = TRUE,
  station_samples_only = FALSE,
  foreign_tables = character(0),
  foreign_files = list(),
  ger_survey_path = NULL,
  ger_species = NULL,
  ger_species_code = NULL,
  mar_opts = list(),
  dbdir = ":memory:"
) {
  if (!requireNamespace("mar", quietly = TRUE)) {
    stop("mar package not available, cannot import from DB")
  }
  unknown <- setdiff(extra_tables, pax_from_mar_extra_tables())
  if (length(unknown) > 0) {
    stop("Unknown extra_tables: ", paste(unknown, collapse = ", "))
  }
  unknown <- setdiff(foreign_tables, pax_foreign_mar_tables()$name)
  if (length(unknown) > 0) {
    stop("Unknown foreign_tables: ", paste(unknown, collapse = ", "))
  }
  unknown <- setdiff(names(foreign_files), pax_foreign_file_types())
  if (length(unknown) > 0 || (length(foreign_files) > 0 && is.null(names(foreign_files)))) {
    stop("Unknown foreign_files: ", paste(unknown, collapse = ", "))
  }
  # Check the foreign files before the (slow) import from mar
  for (f in c(foreign_files, if (length(ger_survey_path) > 0) list(ger_survey_path))) {
    if (!all(file.exists(f))) {
      stop("Foreign data file(s) not found: ", paste(f[!file.exists(f)], collapse = ", "))
    }
  }

  pcon <- pax_connect(dbdir = dbdir)

  # Open a connection to upstream hafro DB
  mar <- do.call(mar::connect_mar, mar_opts)
  on.exit(DBI::dbDisconnect(mar), add = TRUE, after = TRUE)

  import_defs <- list(
    mar,
    species = species,
    year_start = year_start,
    year_end = year_end
  )

  pax_import(pcon, pax_marmap_ocean_depth())
  # Extract required tables, place into pcon
  for (s in strata) {
    pax_import(pcon, pax_def_strata(s))
  }
  pax_import(
    pcon,
    pax_mar_station(
      mar,
      species = species,
      year_start = year_start,
      year_end = year_end,
      sampling_type = sampling_type,
      skip_trips = skip_trips,
      gridcell_from_position = gridcell_from_position,
      only_trips = only_trips,
      columns = station_columns
    )
  )
  samples <- if (isTRUE(station_samples_only)) {
    mar_station_samples(mar, sampling_type, year_start, year_end) |>
      dplyr::select("synis_id")
  }
  pax_import(
    pcon,
    do.call(pax_mar_measurement, c(import_defs, list(samples = samples)))
  )
  if (isTRUE(commercial)) {
    pax_import(
      pcon,
      pax_mar_logbook(
        mar,
        species = logbook_species,
        year_start = logbook_year_start,
        year_end = year_end
      )
    )
    pax_import(
      pcon,
      pax_mar_landings(
        mar,
        species = import_defs$species,
        ices_area_like = ices_area_like,
        year_start = landings_year_start,
        year_end = import_defs$year_end
      )
    )
    pax_import(
      pcon,
      do.call(
        pax_mar_sampling,
        c(
          import_defs,
          list(mfdb_gear_code = sampling_gear, skip_trips = skip_trips)
        )
      )
    )
  }
  pax_import(
    pcon,
    pax_mar_aldist(mar, species = import_defs$species, samples = samples)
  )
  pax_import(
    pcon,
    pax_mar_ldist(mar, species = import_defs$species, samples = samples)
  )
  pax_import(
    pcon,
    pax_mar_lw_coeffs(mar, species = import_defs$species)
  )
  if (isTRUE(commercial)) {
    pax_import(
      pcon,
      pax_mar_quotatransfer(mar, import_defs$species, quota_species)
    )
  }
  pax_import(pcon, pax_mar_strata_stations(mar))

  # Optional tables
  if ("landings_vessel" %in% extra_tables) {
    pax_import(
      pcon,
      pax_mar_landings_vessel(
        mar,
        species = species,
        year_start = landings_year_start,
        year_end = year_end
      )
    )
  }
  if ("landings_ices" %in% extra_tables) {
    pax_import(
      pcon,
      pax_mar_landings_ices(
        mar,
        species = species,
        year_start = landings_year_start,
        year_end = year_end
      )
    )
  }
  if ("vessel" %in% extra_tables) {
    pax_import(pcon, pax_mar_vessel(mar))
  }
  if ("logbook_release" %in% extra_tables) {
    pax_import(
      pcon,
      pax_mar_logbook_release(
        mar,
        species = species,
        medafli_species = medafli_species
      )
    )
  }
  if ("research_landings" %in% extra_tables) {
    pax_import(pcon, pax_mar_research_landings(mar, species = species))
  }
  if ("catch_disposition" %in% extra_tables) {
    pax_import(pcon, pax_mar_catch_disposition(mar, species = species))
  }
  if ("landings_old" %in% extra_tables) {
    pax_import(pcon, pax_mar_landings_old(mar))
  }
  if ("station_skipped" %in% extra_tables && length(skip_trips) > 0) {
    pax_import(
      pcon,
      pax_mar_station(
        mar,
        year_start = year_start,
        year_end = year_end,
        sampling_type = sampling_type,
        skip_trips = NULL,
        only_trips = skip_trips,
        gridcell_from_position = gridcell_from_position
      ),
      name = "station_skipped"
    )
  }
  if ("sample" %in% extra_tables) {
    pax_import(pcon, pax_mar_sample(mar, species = species))
  }
  survey_args <- list(
    mar,
    species = survey_species,
    sampling_type = sampling_type,
    year_start = year_start,
    year_end = year_end,
    skip_trips = skip_trips,
    only_trips = only_trips
  )
  if ("ldist_maturity" %in% extra_tables) {
    pax_import(pcon, do.call(pax_mar_ldist_maturity, survey_args))
  }
  if ("sample_weight" %in% extra_tables) {
    pax_import(pcon, do.call(pax_mar_sample_weight, survey_args))
  }
  if ("landings_stock" %in% extra_tables) {
    pax_import(
      pcon,
      pax_mar_landings_stock(
        mar,
        species = species,
        year_start = landings_year_start,
        year_end = year_end
      )
    )
  }
  if ("landings_landing" %in% extra_tables) {
    pax_import(
      pcon,
      pax_mar_landings_landing(
        mar,
        species = species,
        year_start = landings_year_start,
        year_end = year_end
      ),
      name = "landings_landing"
    )
  }
  if ("logbook_adb" %in% extra_tables) {
    pax_import(
      pcon,
      pax_mar_logbook_adb(
        mar,
        species = logbook_species,
        year_start = logbook_year_start,
        year_end = year_end,
        columns = logbook_adb_columns
      ),
      name = "logbook_adb"
    )
  }
  if ("landings_port" %in% extra_tables) {
    pax_import(
      pcon,
      pax_mar_landings_port(
        mar,
        species = species,
        year_start = landings_year_start,
        year_end = year_end,
        by_gear = landings_port_by_gear
      ),
      name = "landings_port"
    )
  }
  if ("video_annotation" %in% extra_tables) {
    pax_import(
      pcon,
      pax_mar_video_annotation(mar, project = annotation_projects),
      name = "video_annotation"
    )
  }
  if ("logbook_lumpfish" %in% extra_tables) {
    pax_import(
      pcon,
      pax_mar_logbook_lumpfish(
        mar,
        year_start = logbook_year_start,
        year_end = year_end
      ),
      name = "logbook_lumpfish"
    )
  }
  # Whale tables: called by name, decorate_mar() looks for pax_mar_* in the
  # call stack
  whale_args <- list(species = species, year_start = landings_year_start, year_end = year_end)
  for (t in intersect(pax_whale_tables(), extra_tables)) {
    out <- switch(
      t,
      whale = pax_mar_whale(mar, whale_args$species, whale_args$year_start, whale_args$year_end),
      whale_age = pax_mar_whale_age(mar, whale_args$species, whale_args$year_start, whale_args$year_end),
      whale_ovary = pax_mar_whale_ovary(mar, whale_args$species, whale_args$year_start, whale_args$year_end),
      whale_blubber = pax_mar_whale_blubber(mar, whale_args$species, whale_args$year_start, whale_args$year_end),
      whale_morphometrics = pax_mar_whale_morphometrics(mar, whale_args$species, whale_args$year_start, whale_args$year_end),
      whale_organ_weight = pax_mar_whale_organ_weight(mar, whale_args$species, whale_args$year_start, whale_args$year_end),
      whale_stomach = pax_mar_whale_stomach(mar, whale_args$species, whale_args$year_start, whale_args$year_end),
      whale_prey = pax_mar_whale_prey(mar, whale_args$species, whale_args$year_start, whale_args$year_end)
    )
    pax_import(pcon, out, name = t)
  }
  if ("logbook_old" %in% extra_tables) {
    pax_import(
      pcon,
      pax_mar_logbook_old(
        mar,
        species = logbook_species,
        year_start = logbook_year_start,
        year_end = year_end,
        columns = logbook_old_columns
      )
    )
  }

  # Survey tables, all trips of the sampling types and years
  survey_defs <- list(
    mar,
    sampling_type = sampling_type,
    year_start = year_start,
    year_end = year_end
  )
  if ("station_env" %in% extra_tables) {
    pax_import(pcon, do.call(pax_mar_station_env, survey_defs))
  }
  if ("temperature_logger" %in% extra_tables) {
    pax_import(pcon, do.call(pax_mar_temperature_logger, survey_defs))
  }
  stomach_defs <- c(survey_defs, list(species = stomach_species))
  if ("stomach" %in% extra_tables) {
    pax_import(pcon, do.call(pax_mar_stomach, stomach_defs))
  }
  if ("stomach_prey" %in% extra_tables) {
    pax_import(pcon, do.call(pax_mar_stomach_prey, stomach_defs))
  }
  if ("stomach_prey_length" %in% extra_tables) {
    pax_import(pcon, do.call(pax_mar_stomach_prey_length, stomach_defs))
  }
  if ("survey_catch" %in% extra_tables) {
    pax_import(pcon, do.call(pax_mar_survey_catch, survey_defs))
  }
  if ("taxonomy" %in% extra_tables) {
    pax_import(pcon, pax_mar_taxonomy(mar))
  }

  # Foreign data
  for (t in foreign_tables) {
    pax_import(pcon, pax_mar_foreign(mar, t))
  }
  for (type in names(foreign_files)) {
    pax_import(pcon, pax_foreign_file(foreign_files[[type]], type))
  }
  if (length(ger_survey_path) > 0) {
    ger <- pax_ger_survey(
      ger_survey_path,
      species = ger_species,
      species_code = ger_species_code
    )
    for (t in ger) {
      pax_import(pcon, t)
    }
    pax_import(pcon, pax_ger_strata())
  }
  return(pcon)
}

#' @return \subsection{pax_from_mar_extra_tables}{The names of the optional
#'   tables of [pax_from_mar()] (argument ``extra_tables``)}
#' @rdname pax_from_mar
pax_from_mar_extra_tables <- function() {
  c(
    "landings_vessel",
    "landings_ices",
    "vessel",
    "logbook_release",
    "research_landings",
    "catch_disposition",
    "landings_old",
    "station_skipped",
    "sample",
    "logbook_old",
    "station_env",
    "temperature_logger",
    "stomach",
    "stomach_prey",
    "stomach_prey_length",
    "survey_catch",
    "taxonomy",
    "ldist_maturity",
    "sample_weight",
    "landings_stock",
    "video_annotation",
    "landings_port",
    "logbook_adb",
    "landings_landing",
    "logbook_lumpfish",
    pax_whale_tables()
  )
}

# The whale tables of pax_from_mar(extra_tables = ) and their readers
pax_whale_tables <- function() {
  c(
    "whale",
    "whale_age",
    "whale_ovary",
    "whale_blubber",
    "whale_morphometrics",
    "whale_organ_weight",
    "whale_stomach",
    "whale_prey"
  )
}
