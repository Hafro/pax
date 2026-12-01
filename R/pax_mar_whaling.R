#' Whaling and whale biology tables of mar (schema HVALIR)
#'
#' The whale records of MFRI (catches, scientific takes, bycatch, strandings
#' and biopsies, one row per animal) and the biological samples taken from
#' them, as optional tables of [pax_from_mar()] (``extra_tables``). The
#' species code is the MFRI species number (``hvalategundir.tegund`` + 1000,
#' e.g. 1001 fin whale, 1009 minke whale).
#'
#' No personal data: the comments, the expedition leaders, the readers of
#' the ear plugs and the vessel names are left out.
#'
#' @param mar A MAR database connection, as returned by ``mar::connect_mar()``
#' @param species MFRI species numbers of the whales (e.g. 1001, 1009)
#' @param year_start,year_end First and last year (of the catch, or the
#'   dissection when the catch date is missing), ``NULL`` for all
#' @name pax_mar_whaling
NULL

# Whale ids of the species and years, as a lazy table (whale_id)
mar_whale_ids <- function(mar, species, year_start = NULL, year_end = NULL) {
  tegund_id <- dags_veidi <- dags_krufningar <- id <- NULL
  tegund <- local(species - 1000)
  out <- mar::tbl_mar(mar, "hvalir.hvalir") |>
    dplyr::filter(tegund_id %in% tegund) |>
    dplyr::mutate(
      year = as.numeric(to_char(nvl(dags_veidi, dags_krufningar), "YYYY"))
    )
  if (!is.null(year_start)) {
    out <- dplyr::filter(out, year >= local(year_start))
  }
  if (!is.null(year_end)) {
    out <- dplyr::filter(out, year <= local(year_end))
  }
  dplyr::select(out, whale_id = id)
}

mar_whale_collect <- function(tbl, ids) {
  dplyr::inner_join(tbl, ids, by = "whale_id") |>
    dplyr::collect() |>
    as.data.frame()
}

whale_num <- function(x) suppressWarnings(as.numeric(x))

#' @return \subsection{pax_mar_whale}{One row per animal (``hvalir.hvalir``):
#'   ``whale_id``, ``mother_id`` (the mother of a foetus), ``label``
#'   (``radnumer``), ``species``, ``collection`` (``sofnun``:
#'   ``"atvinnuveiðar"`` commercial, ``"vísindaveiði_86-89"`` and
#'   ``"hrefna_03-07 A,B,C,D"`` scientific, ``"meðafli-*"`` bycatch,
#'   ``"hvalreki*"`` strandings, ...), ``date`` (catch), ``date_dissection``,
#'   ``year`` and ``month`` (of the catch, else the dissection), ``lat``,
#'   ``lon`` (decimal degrees), ``length`` (cm), ``weight`` (t), ``sex`` (1
#'   male, 2 female, 0 unknown), ``maturity_code`` and ``maturity`` (field
#'   maturity, ``feltkynthroski``), ``gonad_maturity`` (the most advanced
#'   stage of the ovaries or testes), ``fetus`` (``TRUE`` for a foetus, by
#'   the maturity stage; ``mother_id`` is not reliable, adult pregnant
#'   females of 2009-2015 have one),
#'   ``has_fetus`` (a female with a foetus recorded), ``age`` and ``age_sd``
#'   (the age in the whale record), ``processing``}
#' @rdname pax_mar_whaling
pax_mar_whale <- function(mar, species, year_start = NULL, year_end = NULL) {
  if (!requireNamespace("mar", quietly = TRUE)) {
    stop("mar package not available, cannot import from DB")
  }
  id <- tegund_id <- heiti <- kodi <- kyn <- modir_id <- NULL
  ids <- mar_whale_ids(mar, species, year_start, year_end)
  whales <- mar::tbl_mar(mar, "hvalir.hvalir") |>
    dplyr::rename(whale_id = id) |>
    mar_whale_collect(ids)
  colnames(whales) <- tolower(colnames(whales))
  code <- function(table, cols) {
    out <- mar::tbl_mar(mar, paste0("hvalir.", table)) |>
      dplyr::select(dplyr::all_of(cols)) |>
      dplyr::collect() |>
      as.data.frame()
    colnames(out) <- tolower(colnames(out))
    out
  }
  felt <- code("feltkynthroski", c("id", "heiti", "kyn", "kodi"))
  sofnun <- code("sofnun", c("id", "heiti"))
  urvinnsla <- code("urvinnsla", c("id", "urvinnsla"))
  # Mothers: the modir_id of the foetuses
  is_fetus <- grepl(
    "fetus",
    felt$heiti[match(whales$feltkynthroski_id, felt$id)],
    ignore.case = TRUE
  )
  mothers <- unique(whales$modir_id[is_fetus & !is.na(whales$modir_id)])
  gonad <- pax_mar_whale_gonad_maturity(mar, ids)

  m <- function(key, table, col) table[[col]][match(key, table$id)]
  date <- as.Date(whales$dags_veidi)
  date_dissection <- as.Date(whales$dags_krufningar)
  date_any <- dplyr::coalesce(date, date_dissection)
  maturity <- m(whales$feltkynthroski_id, felt, "heiti")
  out <- tibble::tibble(
    whale_id = whale_num(whales$whale_id),
    mother_id = whale_num(whales$modir_id),
    label = as.character(whales$radnumer),
    species = whale_num(whales$tegund_id) + 1000,
    collection = m(whales$sofnun_id, sofnun, "heiti"),
    date = date,
    date_dissection = date_dissection,
    year = as.numeric(format(date_any, "%Y")),
    month = as.numeric(format(date_any, "%m")),
    lat = whale_num(whales$veiddur_breidd_dec),
    lon = whale_num(whales$veiddur_lengd_dec),
    length = whale_num(whales$lengd),
    weight = whale_num(whales$thyngd),
    sex = whale_num(m(whales$feltkynthroski_id, felt, "kyn")),
    maturity_code = whale_num(m(whales$feltkynthroski_id, felt, "kodi")),
    maturity = maturity,
    gonad_maturity = gonad$maturity[match(whales$whale_id, gonad$whale_id)],
    # Foetuses by their maturity stage ("fetus male", ...), as the old
    # get_data.R. Not by modir_id: adult pregnant fin whales of 2009-2015
    # have modir_id 60499
    fetus = grepl("fetus", maturity, ignore.case = TRUE),
    has_fetus = whale_num(whales$whale_id) %in% mothers,
    age = whale_num(whales$aldur),
    age_sd = whale_num(whales$aldur_stadalfravik),
    processing = m(whales$urvinnsla_id, urvinnsla, "urvinnsla")
  )
  # Foetuses carry the mother's catch date and position
  out <- out[order(out$whale_id), ]
  decorate_mar(out)
}

# Most advanced maturity stage of the ovaries (females) or testes (males),
# as mar::hvalir_kynthroski(): the stage names start with their number
pax_mar_whale_gonad_maturity <- function(mar, ids) {
  id <- heiti <- hvalur_id <- throski_id <- kynthroski_id <- NULL
  felt <- mar::tbl_mar(mar, "hvalir.feltkynthroski") |>
    dplyr::select(id, heiti)
  one <- function(table, stage_col) {
    mar::tbl_mar(mar, paste0("hvalir.", table)) |>
      dplyr::select(whale_id = hvalur_id, stage_id = !!rlang::sym(stage_col)) |>
      dplyr::left_join(felt, by = c("stage_id" = "id")) |>
      mar_whale_collect(ids)
  }
  g <- rbind(
    one("eggjastokkar", "throski_id"),
    one("eistu", "kynthroski_id")
  )
  colnames(g) <- tolower(colnames(g))
  g <- g[!is.na(g$heiti), ]
  g$order <- suppressWarnings(as.numeric(substr(g$heiti, 1, 1)))
  g <- g[order(g$whale_id, -g$order), ]
  g <- g[!duplicated(g$whale_id), ]
  data.frame(whale_id = whale_num(g$whale_id), maturity = g$heiti)
}

#' @return \subsection{pax_mar_whale_age}{Age readings: ``whale_id``,
#'   ``method`` (``"ear_plug"``, growth layers of the ear plugs, or
#'   ``"eye_lens"``, aspartic acid racemization), ``reading`` (step of the
#'   ear plug reading or lens number), ``plug`` (left or right plug),
#'   ``age``, ``transition`` (ear plugs: the transition phase, an index of
#'   age at maturity), ``readability`` (ear plugs), ``dl`` (eye lenses: the
#'   corrected D/L ratio). Without the readers and the comments}
#' @rdname pax_mar_whaling
pax_mar_whale_age <- function(
  mar,
  species,
  year_start = NULL,
  year_end = NULL
) {
  hvalur_id <- skref <- tappi <- aldur <- breytingaskeid <- lesanleiki <- NULL
  linsunumer <- dl_leidrett <- NULL
  ids <- mar_whale_ids(mar, species, year_start, year_end)
  plugs <- mar::tbl_mar(mar, "hvalir.eyrnatappar") |>
    dplyr::select(
      whale_id = hvalur_id,
      skref,
      tappi,
      aldur,
      breytingaskeid,
      lesanleiki
    ) |>
    mar_whale_collect(ids)
  lenses <- mar::tbl_mar(mar, "hvalir.augnlinsur") |>
    dplyr::select(whale_id = hvalur_id, linsunumer, aldur, dl_leidrett) |>
    mar_whale_collect(ids)
  colnames(plugs) <- tolower(colnames(plugs))
  colnames(lenses) <- tolower(colnames(lenses))
  out <- rbind(
    data.frame(
      whale_id = whale_num(plugs$whale_id),
      method = rep("ear_plug", nrow(plugs)),
      reading = whale_num(plugs$skref),
      plug = whale_num(plugs$tappi),
      age = whale_num(plugs$aldur),
      transition = whale_num(plugs$breytingaskeid),
      readability = whale_num(plugs$lesanleiki),
      dl = rep(NA_real_, nrow(plugs))
    ),
    data.frame(
      whale_id = whale_num(lenses$whale_id),
      method = rep("eye_lens", nrow(lenses)),
      reading = whale_num(lenses$linsunumer),
      plug = rep(NA_real_, nrow(lenses)),
      age = whale_num(lenses$aldur),
      transition = rep(NA_real_, nrow(lenses)),
      readability = rep(NA_real_, nrow(lenses)),
      dl = whale_num(lenses$dl_leidrett)
    )
  )
  decorate_mar(tibble::as_tibble(out))
}

#' @return \subsection{pax_mar_whale_ovary}{Ovaries: ``whale_id``, ``side``
#'   (``"H"`` right, ``"V"`` left), ``maturity``, ``weight`` (g),
#'   ``follicles``, ``corpora_albicantia``, ``corpora_atretica``,
#'   ``corpus_luteum``, ``other_bodies``}
#' @rdname pax_mar_whaling
pax_mar_whale_ovary <- function(
  mar,
  species,
  year_start = NULL,
  year_end = NULL
) {
  id <- heiti <- hvalur_id <- haegri_vinstri <- throski_id <- vigt <- NULL
  follicle_fjoldi <- corpora_albicantia <- corpora_atretica <- NULL
  corpus_luteum <- other_bodies <- NULL
  ids <- mar_whale_ids(mar, species, year_start, year_end)
  out <- mar::tbl_mar(mar, "hvalir.eggjastokkar") |>
    dplyr::left_join(
      mar::tbl_mar(mar, "hvalir.feltkynthroski") |>
        dplyr::select(throski_id = id, maturity = heiti),
      by = "throski_id"
    ) |>
    dplyr::select(
      whale_id = hvalur_id,
      side = haegri_vinstri,
      maturity,
      weight = vigt,
      follicles = follicle_fjoldi,
      corpora_albicantia,
      corpora_atretica,
      corpus_luteum,
      other_bodies
    ) |>
    mar_whale_collect(ids)
  colnames(out) <- tolower(colnames(out))
  for (v in setdiff(colnames(out), c("side", "maturity"))) {
    out[[v]] <- whale_num(out[[v]])
  }
  decorate_mar(tibble::as_tibble(out))
}

#' @return \subsection{pax_mar_whale_blubber}{Blubber thickness and girths
#'   (``hvalir.orkubuskapur``), long: ``whale_id``, ``variable`` (the column
#'   of mar in lower case, e.g. ``ummal_1`` girth at site 1, ``dorsal_4_heild``
#'   total blubber thickness dorsally at site 4, ``thykkt_jugurs``), ``value``
#'   (cm for girths, mm for blubber)}
#' @rdname pax_mar_whaling
pax_mar_whale_blubber <- function(
  mar,
  species,
  year_start = NULL,
  year_end = NULL
) {
  hvalur_id <- NULL
  ids <- mar_whale_ids(mar, species, year_start, year_end)
  wide <- mar::tbl_mar(mar, "hvalir.orkubuskapur") |>
    dplyr::rename(whale_id = hvalur_id) |>
    mar_whale_collect(ids)
  colnames(wide) <- tolower(colnames(wide))
  wide <- wide[,
    setdiff(colnames(wide), c("id", "sng", "snt", "sbg", "sbt")),
    drop = FALSE
  ]
  vars <- setdiff(colnames(wide), "whale_id")
  out <- data.frame(
    whale_id = rep(whale_num(wide$whale_id), times = length(vars)),
    variable = rep(vars, each = nrow(wide)),
    value = unlist(
      lapply(vars, function(v) whale_num(wide[[v]])),
      use.names = FALSE
    )
  )
  out <- out[!is.na(out$value), ]
  decorate_mar(tibble::as_tibble(out))
}

#' @return \subsection{pax_mar_whale_morphometrics}{Body measurements:
#'   ``whale_id``, ``code`` and ``measurement`` (``hvalir.morphology``, e.g.
#'   code 10 standard length), ``value``, ``unit``}
#' @rdname pax_mar_whaling
pax_mar_whale_morphometrics <- function(
  mar,
  species,
  year_start = NULL,
  year_end = NULL
) {
  hvalur_id <- morphology_id <- gildi <- maelieining_id <- id <- heiti <- kodi <- NULL
  ids <- mar_whale_ids(mar, species, year_start, year_end)
  out <- mar::tbl_mar(mar, "hvalir.morphometria") |>
    dplyr::left_join(
      mar::tbl_mar(mar, "hvalir.morphology") |>
        dplyr::select(morphology_id = id, code = kodi, measurement = heiti),
      by = "morphology_id"
    ) |>
    dplyr::left_join(
      mar::tbl_mar(mar, "hvalir.maelieining_magn_synis") |>
        dplyr::select(maelieining_id = id, unit = heiti),
      by = "maelieining_id"
    ) |>
    dplyr::select(
      whale_id = hvalur_id,
      code,
      measurement,
      value = gildi,
      unit
    ) |>
    mar_whale_collect(ids)
  colnames(out) <- tolower(colnames(out))
  out$whale_id <- whale_num(out$whale_id)
  out$code <- whale_num(out$code)
  out$value <- whale_num(out$value)
  decorate_mar(tibble::as_tibble(out))
}

#' @return \subsection{pax_mar_whale_organ_weight}{Organ weights and other
#'   values of ``hvalir.liffaera_thyngdir``: ``whale_id``, ``organ``
#'   (``hvalir.liffaeri``), ``value``, ``unit``}
#' @rdname pax_mar_whaling
pax_mar_whale_organ_weight <- function(
  mar,
  species,
  year_start = NULL,
  year_end = NULL
) {
  hvalur_id <- liffaeri_id <- thyngd <- maelieining_id <- id <- heiti <- NULL
  ids <- mar_whale_ids(mar, species, year_start, year_end)
  out <- mar::tbl_mar(mar, "hvalir.liffaera_thyngdir") |>
    dplyr::left_join(
      mar::tbl_mar(mar, "hvalir.liffaeri") |>
        dplyr::select(liffaeri_id = id, organ = heiti),
      by = "liffaeri_id"
    ) |>
    dplyr::left_join(
      mar::tbl_mar(mar, "hvalir.maelieining_magn_synis") |>
        dplyr::select(maelieining_id = id, unit = heiti),
      by = "maelieining_id"
    ) |>
    dplyr::select(whale_id = hvalur_id, organ, value = thyngd, unit) |>
    mar_whale_collect(ids)
  colnames(out) <- tolower(colnames(out))
  out$whale_id <- whale_num(out$whale_id)
  out$value <- whale_num(out$value)
  decorate_mar(tibble::as_tibble(out))
}

#' @return \subsection{pax_mar_whale_stomach}{Stomach samples
#'   (``hvalir.magasyni``, one row per compartment sampled): ``whale_id``,
#'   ``stomach_id``, ``compartment`` (``magi1`` forestomach, ...),
#'   ``fullness`` (``"1-tómur"`` to ``"5-full"``), ``digestion``,
#'   ``volume`` (l), ``weight`` (kg, whole compartment, ``heildarvigt``
#'   divided by the subsample fraction), ``main_prey`` (MFRI species number,
#'   ``NA`` for prey groups without one) and ``main_prey_name``}
#' @rdname pax_mar_whaling
pax_mar_whale_stomach <- function(
  mar,
  species,
  year_start = NULL,
  year_end = NULL
) {
  ids <- mar_whale_ids(mar, species, year_start, year_end)
  raw <- mar_whale_collect(
    mar::tbl_mar(mar, "hvalir.magasyni") |>
      dplyr::rename(whale_id = "hvalur_id"),
    ids
  )
  colnames(raw) <- tolower(colnames(raw))
  lookup <- function(table) {
    out <- mar::tbl_mar(mar, paste0("hvalir.", table)) |>
      dplyr::select("id", "heiti") |>
      dplyr::collect() |>
      as.data.frame()
    colnames(out) <- tolower(colnames(out))
    out
  }
  m <- function(key, table) table$heiti[match(key, table$id)]
  prey_sp <- whale_prey_species(mar)
  fraction <- whale_num(raw$hlutasyni)
  fraction[is.na(fraction) | fraction == 0] <- 1
  out <- tibble::tibble(
    whale_id = whale_num(raw$whale_id),
    stomach_id = whale_num(raw$id),
    compartment = m(raw$meltingarvegur_id, lookup("meltingarvegur")),
    fullness = m(raw$magafylli_id, lookup("magafylli")),
    digestion = m(raw$meltingarstig_id, lookup("meltingarstig")),
    volume = whale_num(raw$heildarrummal),
    weight = whale_num(raw$heildarvigt) / fraction,
    main_prey = prey_sp$species[match(raw$helsta_faeda_id, prey_sp$id)],
    main_prey_name = prey_sp$name[match(raw$helsta_faeda_id, prey_sp$id)]
  )
  decorate_mar(out)
}

#' @return \subsection{pax_mar_whale_prey}{Prey in the stomach samples
#'   (``hvalir.magagreining``): ``stomach_id``, ``prey`` (MFRI species
#'   number, ``NA`` for prey groups without one), ``prey_name``,
#'   ``prey_latin``, ``digestion``, ``amount`` (kg; grams converted, other
#'   units as recorded), ``unit``, ``number``, and ``amount_sample`` and
#'   ``number_sample`` (divided by the subsample fraction, as
#'   ``mar::hvalir_magagreining()``)}
#' @rdname pax_mar_whaling
pax_mar_whale_prey <- function(
  mar,
  species,
  year_start = NULL,
  year_end = NULL
) {
  ids <- mar_whale_ids(mar, species, year_start, year_end)
  stomachs <- mar::tbl_mar(mar, "hvalir.magasyni") |>
    dplyr::select(stomach_id = "id", whale_id = "hvalur_id")
  raw <- mar::tbl_mar(mar, "hvalir.magagreining") |>
    dplyr::rename(stomach_id = "magasyni_id") |>
    dplyr::inner_join(stomachs, by = "stomach_id") |>
    mar_whale_collect(ids)
  colnames(raw) <- tolower(colnames(raw))
  lookup <- function(table) {
    out <- mar::tbl_mar(mar, paste0("hvalir.", table)) |>
      dplyr::select("id", "heiti") |>
      dplyr::collect() |>
      as.data.frame()
    colnames(out) <- tolower(colnames(out))
    out
  }
  m <- function(key, table) table$heiti[match(key, table$id)]
  prey_sp <- whale_prey_species(mar)
  unit <- m(raw$maelieining_id, lookup("maelieining_magn_synis"))
  amount <- whale_num(raw$magn)
  amount[unit %in% "gr"] <- amount[unit %in% "gr"] / 1000
  unit[unit %in% c("gr", "kg")] <- "kg"
  fraction <- whale_num(raw$hlutasyni)
  fraction[is.na(fraction) | fraction == 0] <- 1
  out <- tibble::tibble(
    stomach_id = whale_num(raw$stomach_id),
    prey = prey_sp$species[match(raw$faedutegund_id, prey_sp$id)],
    prey_name = prey_sp$name[match(raw$faedutegund_id, prey_sp$id)],
    prey_latin = prey_sp$latin[match(raw$faedutegund_id, prey_sp$id)],
    digestion = m(raw$meltingarstig_id, lookup("meltingarstig")),
    amount = amount,
    unit = unit,
    number = whale_num(raw$fjoldi),
    amount_sample = amount / fraction,
    number_sample = whale_num(raw$fjoldi) / fraction
  )
  decorate_mar(out)
}

# Prey species of the stomach tables (hvalir.faedutegundir) with MFRI species
# numbers matched on the Latin name, then the Icelandic name, as
# mar::hvalir_faedutegundir()
whale_prey_species <- function(mar) {
  ft <- mar::tbl_mar(mar, "hvalir.faedutegundir") |>
    dplyr::collect() |>
    as.data.frame()
  colnames(ft) <- tolower(colnames(ft))
  fix <- c(
    "Sebastes marinus" = "Sebastes norvegicus",
    "Crangon almani" = "Crangon allmanni",
    "Pagurus sp." = "Pagurus",
    "Trisopterus esmarki" = "Trisopterus esmarkii",
    "Hyas coarctatus?" = "Hyas coarctatus",
    "Ammodytes sp." = "Ammodytes tobianus"
  )
  latin <- ifelse(ft$lat_heiti %in% names(fix), fix[ft$lat_heiti], ft$lat_heiti)
  sp <- mar::les_tegund(mar) |>
    dplyr::select("tegund_nr", "heiti", "visinda_heiti") |>
    dplyr::collect() |>
    as.data.frame()
  # incomparables: a missing name must not match a species without one
  species <- sp$tegund_nr[match(latin, sp$visinda_heiti, incomparables = NA)]
  by_name <- sp$tegund_nr[match(
    tolower(ft$heiti),
    tolower(sp$heiti),
    incomparables = NA
  )]
  data.frame(
    id = ft$tegund,
    species = whale_num(ifelse(is.na(species), by_name, species)),
    name = tolower(ft$heiti),
    latin = latin
  )
}

# Distance-sampling files of the NASS surveys (foreign_files types
# "nass_sightings" and "nass_effort"): read as they are
foreign_nass <- function(path) {
  do.call(
    rbind,
    lapply(path, function(p) {
      out <- utils::read.csv(
        p,
        stringsAsFactors = FALSE,
        na.strings = c("", "NA")
      )
      out <- out[, colnames(out) != "X", drop = FALSE]
      # DuckDB column names are case-insensitive: of names differing only by
      # case (effort_new.csv has LegID, all NA, and LegId), the earlier ones
      # get the suffix "_dup"
      dup <- duplicated(tolower(colnames(out)), fromLast = TRUE)
      colnames(out)[dup] <- paste0(colnames(out)[dup], "_dup")
      out
    })
  )
}
