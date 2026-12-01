# tests/testthat/test-szenario-berechnung.R
# Tests for Szenario_Berechnung() on a small in-memory DuckDB
# (split layout as produced by Klinikfilter_Funktion)

create_split_layout_db <- function() {
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")

  # G1: two hospitals with identical travel time (tie)
  # G2: one hospital
  # G3: inhabited, but not reachable in the scenario (not covered)
  DBI::dbWriteTable(
    con,
    "Entfernungsdaten_subset",
    data.frame(
      Gitterzellen_ID = c("G1", "G1", "G2", "G2"),
      Krankenhaus_Standortnummer = c("K2", "K1", "K1", "K3"),
      Fahrzeit_Sekunden = c(600, 600, 1200, 300),
      Fahrstrecke_Meter = c(1, 1, 1, 1)
    )
  )

  # G4 and G5 are uninhabited grid cells (no / zero population)
  DBI::dbWriteTable(
    con,
    "Gitterzellen_Gemeinde_Mapping",
    data.frame(
      Gitterzellen_ID = c("G1", "G2", "G3", "G4", "G5"),
      Gemeindeschluessel = "01001000"
    )
  )
  DBI::dbWriteTable(
    con,
    "Gitterzellen_Einwohner_Mapping",
    data.frame(
      Gitterzellen_ID = c("G1", "G2", "G3", "G5"),
      Einwohner = c(100, 300, 50, 0)
    )
  )
  DBI::dbWriteTable(
    con,
    "Verwaltungsgebiete_Mapping",
    data.frame(
      Gemeindeschluessel = "01001000",
      Gemeindename = "Testgemeinde",
      Kreis_ID = "01001",
      Kreis = "Testkreis",
      Regierungsbezirk_ID = "010",
      Regierungsbezirk = "Testbezirk",
      Bundesland_ID = "01",
      Bundesland = "Testland"
    )
  )
  con
}

write_scenario_csv <- function(ids) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
  readr::write_csv(tibble::tibble(Krankenhaus_Standortnummer = ids), path)
  path
}

test_that("Szenario_Berechnung counts tied grid cells only once", {
  con <- create_split_layout_db()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  csv <- write_scenario_csv(c("K1", "K2"))

  grid <- Szenario_Berechnung(
    krankenhaus_standortnummern_csv_path = csv,
    con = con,
    entfernungsdaten_table = "Entfernungsdaten_subset",
    gitterzellen_layout = "Gemeinde_and_Einwohner_mapping_split",
    return_gitterzellen_daten = TRUE
  )

  expect_equal(nrow(grid), 2)
  expect_equal(anyDuplicated(grid$Gitterzellen_ID), 0)
  # tie broken deterministically by Krankenhaus_Standortnummer
  expect_equal(
    grid$Krankenhaus_Standortnummer[grid$Gitterzellen_ID == "G1"],
    "K1"
  )

  result <- Szenario_Berechnung(
    krankenhaus_standortnummern_csv_path = csv,
    con = con,
    Grenzwert_Minuten = NULL,
    entfernungsdaten_table = "Entfernungsdaten_subset",
    gitterzellen_layout = "Gemeinde_and_Einwohner_mapping_split"
  )

  expect_equal(result$Einwohner_Gesamt, 400)
  expect_equal(
    result$Mittlere_Gewichtete_Fahrzeit,
    (100 * 10 + 300 * 20) / 400
  )
})

test_that("Szenario_Berechnung counts only inhabited grid cells for coverage", {
  con <- create_split_layout_db()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  csv <- write_scenario_csv(c("K1", "K2"))

  result <- Szenario_Berechnung(
    krankenhaus_standortnummern_csv_path = csv,
    con = con,
    Grenzwert_Minuten = NULL,
    entfernungsdaten_table = "Entfernungsdaten_subset",
    gitterzellen_layout = "Gemeinde_and_Einwohner_mapping_split"
  )

  # inhabited: G1, G2, G3 (G4 has no population entry, G5 has 0)
  expect_equal(result$Anzahl_bewohnte_Gitterzellen, 3)
  expect_equal(result$Anzahl_Gitterzellen, 2)
  expect_equal(result$Prozent_Abgedeckt_pro_Gemeinde, 2 / 3 * 100)
})

test_that("Szenario_Berechnung ignores missing travel times", {
  con <- create_split_layout_db()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  # G2: missing travel time for K0 must not beat K1;
  # G3: only missing travel times -> not covered
  DBI::dbAppendTable(
    con,
    "Entfernungsdaten_subset",
    data.frame(
      Gitterzellen_ID = c("G2", "G3"),
      Krankenhaus_Standortnummer = c("K0", "K0"),
      Fahrzeit_Sekunden = c(NA_real_, NA_real_),
      Fahrstrecke_Meter = c(NA_real_, NA_real_)
    )
  )
  csv <- write_scenario_csv(c("K0", "K1", "K2"))

  grid <- Szenario_Berechnung(
    krankenhaus_standortnummern_csv_path = csv,
    con = con,
    entfernungsdaten_table = "Entfernungsdaten_subset",
    gitterzellen_layout = "Gemeinde_and_Einwohner_mapping_split",
    return_gitterzellen_daten = TRUE
  )

  expect_setequal(grid$Gitterzellen_ID, c("G1", "G2"))
  expect_false(anyNA(grid$Fahrzeit_Sekunden))
  expect_equal(
    grid$Krankenhaus_Standortnummer[grid$Gitterzellen_ID == "G2"],
    "K1"
  )
})

test_that("load_duckdb_extension loads built-in parquet without INSTALL", {
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))

  expect_no_error(load_duckdb_extension(con, "parquet"))
  loaded <- DBI::dbGetQuery(
    con,
    "SELECT loaded FROM duckdb_extensions() WHERE extension_name = 'parquet'"
  )$loaded
  expect_true(loaded)
})
