# Golden regression: datasets_link() must keep returning exactly the same
# table across the manifest schema normalization (5-tier field coalescing,
# see R/manifest.R and the "Normalizar o schema do manifest" plan), except
# for a handful of DELIBERATE changes:
#
#   1. The column "link" is renamed "url" -- no external contract ever
#      depended on the literal name "link" (see R/manifest.R's header).
#   2. For the ~100 SIDRA-sourced rows (sidra_code not NA), the value that
#      used to sit in "link" was a documentation landing page, never
#      actually downloaded (SIDRA data comes from sidra_code via the
#      sidrar API) -- it now lives in the separate "docs_url" column, and
#      "url" is genuinely NA for these rows. Nothing in R/ ever read
#      datasets_link()'s link/url field for a SIDRA-sourced dataset (they
#      all call sidra_download() directly), so this is a safe behavior
#      change, verified explicitly below and in test-dataset_url.R.
#   3. available_geo is now stored lowercase. check_params.R already
#      lowercased it at read time before comparing against a user-supplied
#      geo_level, so this is a storage-only change with no behavior effect.
#   4. epe/national_energy_balance's url and available_time were updated
#      2026-08-04 (see R/epe.R's header and actions/scrapers/resolve_epe.R):
#      the old SharePoint workbook (2003-2023) was replaced by EPE's
#      consolidated BEN table (1970-2025), verified live to be a strict
#      superset covering the same accounts.
#   5. All 6 PRODES dataset rows' url now resolves to TerraBrasilis' live,
#      year + publish-date stamped filename (see resolve_prodes.R) instead
#      of the stale committed 2023 file -- the manifest was regenerated for
#      real 2026-08-07. Their available_time moves the same way (2023 ->
#      2025 release year).
#   6. ANEEL: energy_development_budget's available_time widens to
#      2017-2024 (new years published), and energy_enterprises_distributed's
#      resource changed extension from .csv to .zip on ANEEL's own server.
#   7. MapBiomas moved from a mix of GCS/WordPress links to the MapBiomas
#      Dataverse archive (data.mapbiomas.org), 2026-08-19 -- see
#      resolve_mapbiomas.R's header for what was investigated and why.
#      mapbiomas_cover, mapbiomas_deforestation_regeneration,
#      mapbiomas_fire, mapbiomas_mining, mapbiomas_transition, and
#      mapbiomas_water all got new base-row urls; the first three also
#      widened to available_time 1985-2024 (Collection 10/10.1's actual
#      span, confirmed via Dataverse's own dataset descriptions). A new
#      dataset, mapbiomas_secondary_vegetation, was added -- Collection 10
#      split what used to be one combined deforestation+regeneration file
#      into two separate ones; this is the regeneration half. mapbiomas
#      rows NOT in this list (mapbiomas_irrigation entirely,
#      mapbiomas_water's own state-level override, mapbiomas_transition's
#      own municipality-level override) are deliberately unchanged --
#      no Dataverse substitute exists for any of them, confirmed live.
#   8. The manifest's base rows were deleted entirely, 2026-08-19 (see
#      R/manifest.R and the "delete manifest base rows" migration):
#      effective_table() now synthesizes ONE display row per dataset by
#      collapsing each dataset's real rows to the value they all AGREE on
#      -- a column any two of a dataset's rows genuinely disagree on
#      collapses to NA instead of keeping whatever the (now deleted) base
#      row happened to say. Delta #7 above patched cover/mining/transition/
#      water's url to a specific value (the base row's) -- that value no
#      longer exists to read, because those four datasets each have
#      exactly one geo_level deliberately pinned to an older Dataverse
#      collection than its siblings (see resolve_mapbiomas.R), so their
#      real rows disagree on url for real, on purpose. This capture-and-
#      replay step (data-raw/capture_resolution_matrix_v2.R,
#      tests/testthat/fixtures/resolution_matrix_keyed.rds and
#      datasets_link_pre_baserow_deletion.rds) also measured ONE more cell
#      neither this migration's own plan nor delta #7 above anticipated:
#      mapbiomas_transition's available_time ALSO disagrees (its
#      municipality row is still sourced from the older, shorter-coverage
#      Collection 9 GCS file) -- 5 cells differ in total, not 3, verified
#      by direct replay rather than assumed.
#   9. 2026-08-24: fixed R/mapbiomas.R's treatment code for Collection 10's
#      restructured workbooks (see NEWS.md and R/mapbiomas.R's
#      mapbiomas_treat()). Two manifest cells changed as part of that fix,
#      both superseding delta #7's values: mapbiomas_cover/municipality's
#      url moved from Dataverse file 535 ("Collection 10.1", which turned
#      out to have no municipality code column at all, verified live) to
#      file 254 ("Collection 10", the same file MapBiomas also serves off
#      GCS) -- doesn't change the fixture comparison below since delta #8
#      already collapses mapbiomas_cover's url to NA regardless. And
#      mapbiomas_deforestation_regeneration's available_time was corrected
#      from "1985-2024" to "1987-2024" -- the DEFORESTATION sheet's first
#      year column is actually 1987, verified live; leaving it at 1985
#      would have made check_params() silently accept time_period = 1985.
#  10. 2026-09-08: epe/energy_state_panel's old source (a discontinued
#      Anuário chapter workbook) was replaced with the same BEN dashboard
#      book national_energy_balance already reads (delta #4) -- its own
#      Chapter 8 page publishes a consolidated, already-tidy generation-by-
#      source table. url and available_time both change (2011-2024 ->
#      2011-2025); see R/epe.R and resolve_epe.R's headers.
#  11. 2026-09-08 (PRODES/BACI resolver audit): a new survey/dataset,
#      baci_dic/product_codes, was added -- the Brazilian COMEX product-code
#      dictionary R/baci.R's load_baci_dic() downloads (balanca.economia.
#      gov.br's NCM_SH.csv) used to be a URL hardcoded straight into that
#      function, off-manifest and unmonitored; it now has a manifest row of
#      its own (kept under its own survey, not "baci", so it can't pass
#      check_params()'s dataset validation for load_baci() -- see
#      R/baci.R's header) and load_baci_dic() reads it via dataset_url()
#      instead of the literal. PRODES' 6 docs_url cells were also fixed
#      (were pointing at a dashboard app, not the real downloads landing
#      page) but docs_url isn't one of datasets_link()'s returned columns,
#      so that change doesn't touch this fixture.
#      Update 2026-10-19 (issue #353): baci_dic/product_codes' url moved from
#      balanca.economia.gov.br, whose TLS certificate expired 2026-10-03, to
#      balanca.mdic.gov.br -- the same file, byte-identical (MD5 checked) --
#      and the row is now owned by the baci resolver (resolve_baci.R). Still
#      one new row, only its expected url changes; docs_url and resolver are
#      not columns of this fixture.
#      Update 2026-10-28: the row is gone again. It was the same file as
#      comex_dic/hs_codes (delta #16: same URL), so load_baci_dic() now reads
#      that row and resolve_comex.R checks it; the fixture below no longer adds
#      a baci_dic row, and the net delta against the pre-audit manifest is zero.
#  12. 2026-09-14: resolve_ips.R stopped being detect-only -- all 8 IPS
#      rows' url moved off the manifest's old Google Drive link (confirmed
#      owned by a personal gmail account, not Datazoom, not in Datazoom's
#      shared Drive folder -- a one-off personal upload) onto IPS
#      Amazônia's own Strapi-hosted workbook (verified live to be a
#      drop-in replacement: identical sheets, row counts, and cleaned
#      column names on all 4 year tabs -- see resolve_ips.R's header).
#      version (not one of this fixture's columns) is now populated too.
#  13. 2026-09-15: resolve_seeg.R stopped being detect-only -- all 6 SEEG
#      rows' url moved off the manifest's old Google Drive link onto
#      seeg.eco.br's own live v13.0 file (verified live by downloading and
#      comparing both workbooks' pivot-cache definitions: a genuine schema
#      restructuring, not just a version bump -- see R/seeg.R's header).
#      available_time widens from 2000-2018 to 1970-2024 (the new file's
#      real year-column span). version and docs_url (not one of this
#      fixture's columns) are now populated too.
#  14. 2026-10: DETER migration (see resolve_deter.R's header). deter_cerrado's
#      url moved to the live "deter-cerrado-nb" slug (the old "deter-cerrado"
#      slug is gone from TerraBrasilis' download API; it kept serving a frozen
#      2018-2021 copy). resolve_deter.R emits https:// links (the API host
#      301-redirects http to https), so deter_amz's url changes scheme too.
#      Two genuinely new datasets, deter_pantanal and deter_non_forest, were
#      added. archive_file and resolver also changed/were populated (not one
#      of this fixture's columns). available_time was re-derived from the
#      real data (min/max year of the raw shapefile's view_date, checked
#      2026-10-06): deter_amz 2016-2022 -> 2016-2026, deter_cerrado
#      2018-2022 -> 2018-2026, and the two new datasets 2023-2026.
#  15. 2026-10-17: COMEX onboarding (see resolve_comex.R's header). The
#      ministry's own open-data page links balanca.mdic.gov.br, not
#      balanca.economia.gov.br, whose TLS certificate expired 2026-10-03; the
#      two hosts serve the same files (identical sizes and Last-Modified,
#      checked live), so all 4 comex rows' url moved to the new host.
#      available_time was re-derived from the real files (a text/csv for
#      every year, every header checked): 1997-2023 -> 1997-2026 for all four
#      datasets (2026 is a partial year, January-September). docs_url (the
#      ministry's open-data page) and resolver also changed/were populated
#      (not columns of this fixture).
#  16. 2026-10-19: two genuinely new rows, comex_dic/hs_codes and
#      comex_dic/ncm_codes -- the two product dictionaries (NCM_SH.csv and
#      NCM.csv) load_br_trade() joins its data with. Their URLs used to be
#      literals in R/comex.R's load_trade_dic(), off-manifest, so they could
#      not be fixed without a package release when the old host's certificate
#      expired; they now live in the manifest, owned by the comex resolver
#      (see resolve_comex.R's header, point 8), under their own survey like
#      baci_dic did (delta #11, since removed) so check_params() does not
#      accept them as datasets of load_br_trade(). Same as delta #14's new
#      rows: a new row, not a changed cell. available_time stays blank (no years);
#      docs_url and resolver are not columns of this fixture.
#
# The fixture was captured right before normalization. Row order is not
# significant (both sides sorted by (survey, dataset) before comparing).
#
# The manifest was later denormalized again (survey-default rows removed,
# every row made self-sufficient -- see data-raw/denormalize_manifest.R);
# that migration only changed STORAGE, not any value datasets_link() (or
# anything else in R/) resolves, so none of the first 6 deltas above
# needed a 7th until the MapBiomas Dataverse migration actually changed
# real content. The base-row deletion (delta #8) is the first migration
# since to change VALUES again, not just storage.

fixture <- readRDS(test_path("fixtures", "datasets_link_pre_normalize.rds")) %>%
  dplyr::rename(url = link) %>%
  dplyr::mutate(
    url = ifelse(!is.na(sidra_code), NA_character_, url),
    available_geo = tolower(available_geo),
    url = ifelse(
      survey == "epe" & dataset == "national_energy_balance",
      "https://dashboard.epe.gov.br/apps/livro-ben/livro/pt/dados/tabela_balanco_energitico_consolidado.xlsx",
      url
    ),
    available_time = ifelse(
      survey == "epe" & dataset == "national_energy_balance",
      "1970-2025",
      available_time
    ),
    url = ifelse(
      survey == "epe" & dataset == "energy_state_panel",
      "https://dashboard.epe.gov.br/apps/livro-ben/livro/pt/dados/tabela_geracao_eletricidade_por_fonte.xlsx",
      url
    ),
    available_time = ifelse(
      survey == "epe" & dataset == "energy_state_panel",
      "2011-2025",
      available_time
    ),
    url = ifelse(
      survey == "prodes",
      "https://terrabrasilis.dpi.inpe.br/download/dataset/legal-amz-prodes/raster/prodes_amazonia_legal_2025_v20261019.zip",
      url
    ),
    url = ifelse(
      survey == "aneel" & dataset == "energy_enterprises_distributed",
      "https://dadosabertos.aneel.gov.br/dataset/5e0fafd2-21b9-4d5b-b622-40438d40aba2/resource/b1bd71e7-d0ad-4214-9053-cbd58e9564a7/download/empreendimento-geracao-distribuida.zip",
      url
    ),
    # Delta #12 -- see file header.
    url = ifelse(
      survey == "ips",
      "https://painel.ipsamazonia.org.br/uploads/IPS_Amazonia_2023_dc7f4721ef.xlsx",
      url
    ),
    # Delta #13 -- see file header.
    url = ifelse(
      survey == "seeg",
      "https://seeg.eco.br/wp-content/uploads/2025/12/Dados-municipais-resumido-CO2e-GWP-AR5-13.0.xlsx",
      url
    ),
    available_time = ifelse(
      survey == "seeg",
      "1970-2024",
      available_time
    ),
    # Delta #14 -- see file header.
    url = ifelse(
      survey == "deter" & dataset == "deter_amz",
      "https://terrabrasilis.dpi.inpe.br/file-delivery/download/deter-amz/shape",
      url
    ),
    url = ifelse(
      survey == "deter" & dataset == "deter_cerrado",
      "https://terrabrasilis.dpi.inpe.br/file-delivery/download/deter-cerrado-nb/shape",
      url
    ),
    available_time = ifelse(
      survey == "deter" & dataset == "deter_amz", "2016-2026",
      ifelse(survey == "deter" & dataset == "deter_cerrado", "2018-2026", available_time)
    ),
    # Delta #15 -- see file header.
    url = dplyr::case_when(
      survey == "comex" & dataset == "export_mun" ~ "https://balanca.mdic.gov.br/balanca/bd/comexstat-bd/mun/EXP_$year$_MUN.csv",
      survey == "comex" & dataset == "export_prod" ~ "https://balanca.mdic.gov.br/balanca/bd/comexstat-bd/ncm/EXP_$year$.csv",
      survey == "comex" & dataset == "import_mun" ~ "https://balanca.mdic.gov.br/balanca/bd/comexstat-bd/mun/IMP_$year$_MUN.csv",
      survey == "comex" & dataset == "import_prod" ~ "https://balanca.mdic.gov.br/balanca/bd/comexstat-bd/ncm/IMP_$year$.csv",
      TRUE ~ url
    ),
    available_time = ifelse(survey == "comex", "1997-2026", available_time),
    available_time = dplyr::case_when(
      survey == "prodes" & dataset == "deforestation" ~ "2007-2025",
      survey == "prodes" & dataset == "residual_deforestation" ~ "2010-2025",
      survey == "prodes" ~ "2025",
      TRUE ~ available_time
    ),
    available_time = ifelse(
      survey == "aneel" & dataset == "energy_development_budget",
      "2017-2024",
      available_time
    ),
    url = dplyr::case_when(
      survey == "mapbiomas" & dataset == "mapbiomas_cover" ~ "https://data.mapbiomas.org/api/access/datafile/254?format=original",
      survey == "mapbiomas" & dataset == "mapbiomas_deforestation_regeneration" ~ "https://data.mapbiomas.org/api/access/datafile/485?format=original",
      survey == "mapbiomas" & dataset == "mapbiomas_fire" ~ "https://data.mapbiomas.org/api/access/datafile/230?format=original",
      survey == "mapbiomas" & dataset == "mapbiomas_mining" ~ "https://data.mapbiomas.org/api/access/datafile/336?format=original",
      survey == "mapbiomas" & dataset == "mapbiomas_transition" ~ "https://data.mapbiomas.org/api/access/datafile/457?format=original",
      survey == "mapbiomas" & dataset == "mapbiomas_water" ~ "https://data.mapbiomas.org/api/access/datafile/344?format=original",
      TRUE ~ url
    ),
    available_time = dplyr::case_when(
      survey == "mapbiomas" & dataset %in% c("mapbiomas_cover", "mapbiomas_transition") ~ "1985-2024",
      # delta #9 -- corrected from 1985-2024, see file header
      survey == "mapbiomas" & dataset == "mapbiomas_deforestation_regeneration" ~ "1987-2024",
      TRUE ~ available_time
    )
  ) %>%
  dplyr::bind_rows(
    # mapbiomas_secondary_vegetation is genuinely new -- Collection 10 split
    # what used to be one combined deforestation+regeneration file into two;
    # this is the regeneration half. See resolve_mapbiomas.R's header.
    tibble::tibble(
      survey = "mapbiomas", dataset = "mapbiomas_secondary_vegetation",
      sidra_code = NA_character_, available_time = "1985-2024",
      available_geo = "municipality",
      url = "https://data.mapbiomas.org/api/access/datafile/310?format=original"
    ),
    # (Delta #11's baci_dic/product_codes row was removed 2026-10-28 -- see the
    # file header: the dictionary is comex_dic/hs_codes, delta #16 below.)
    # Delta #14 -- see file header. Genuinely new rows, not value changes.
    tibble::tibble(
      survey = "deter", dataset = c("deter_pantanal", "deter_non_forest"),
      sidra_code = NA_character_, available_time = "2023-2026",
      available_geo = "municipality",
      url = c(
        "https://terrabrasilis.dpi.inpe.br/file-delivery/download/deter-pantanal/shape",
        "https://terrabrasilis.dpi.inpe.br/file-delivery/download/deter-nf/shape"
      )
    ),
    # Delta #16 -- see file header. Genuinely new rows, not value changes.
    tibble::tibble(
      survey = "comex_dic", dataset = c("hs_codes", "ncm_codes"),
      sidra_code = NA_character_, available_time = NA_character_,
      available_geo = NA_character_,
      url = c(
        "https://balanca.mdic.gov.br/balanca/bd/tabelas/NCM_SH.csv",
        "https://balanca.mdic.gov.br/balanca/bd/tabelas/NCM.csv"
      )
    )
  ) %>%
  dplyr::mutate(
    # Delta #8 -- see the file header. The 5 cells this migration actually
    # changed, enumerated explicitly (not a case_when fudge over a whole
    # column): 4 datasets' url disagrees across their real rows now that
    # there's no base row to silently keep agreeing with one of them, plus
    # mapbiomas_transition's available_time.
    url = dplyr::case_when(
      survey == "aneel" & dataset == "energy_generation" ~ "https://dadosabertos.aneel.gov.br/dataset/6d90b77c-c5f5-4d81-bdec-7bc619494bb9/resource/11ec447d-698d-4ab8-977f-b424d5deee6a/download/siga-empreendimentos-geracao.csv",
      survey == "ibama" & dataset == "embargoed_areas" ~ "https://stibamadadosabertosprd.blob.core.windows.net/dados-abertos/dados/TERMOS_DE_EMBARGO/TERMO_EMBARGO/termo_de_embargo.csv",
      survey == "mapbiomas" & dataset %in% c(
        "mapbiomas_cover", "mapbiomas_mining", "mapbiomas_transition", "mapbiomas_water"
      ) ~ NA_character_,
      TRUE ~ url
    ),
    available_time = dplyr::case_when(
      survey == "mapbiomas" & dataset == "mapbiomas_transition" ~ NA_character_,
      TRUE ~ available_time
    )
  )

# Delta #24 -- population (2026-11-12; see actions/scrapers/resolve_population.R's
# header). One change to an existing row that datasets_link() shows:
#   * available_time: refreshed from IBGE's own data and from the tables of the three
#     years the estimates table does not have ("2001-2021" -> "2001-2022, 2024-2026":
#     the 2022 census, and the estimates of 2024 to 2026; 2023 has no data). Not pinned
#     value by value -- resolve_population.R rewrites it every year -- but by the test
#     further down. The golden comparison below blanks population's available_time on
#     both sides.
# sidra_code stays the bare table number "6579": a bare code now MEANS "this table has
# no classification" (load_population() sends the request without one), which the
# resolver checks. docs_url (the survey page -> the table's own page) and resolver were
# populated too (not datasets_link() columns).

# Delta #25 -- cempre (2026-11-23; see actions/scrapers/resolve_cempre.R's header). Two
# changes to the existing row, both shown by datasets_link():
#   * sidra_code: "6449" -> "9418/c12762/117897". IBGE closed table 6449 with the 2021 data
#     and publishes 2022 onwards in table 9418 (same name, same CNAE classification, same
#     four variables); the manifest now names the open table, with the classification
#     and the Total that load_cempre() sends, and load_cempre() asks the closed table for
#     2006-2021 (cempre_closed_tables in R/cempre.R). Spelled out for the reason PPM's
#     codes are: a bare code now MEANS "this table has no classification".
#   * available_time: "2006-2020" -> "2006-2024", from IBGE's own data (the manifest had
#     stopped at 2020 though 6449 has 2021, and 2022-2024 are in 9418). Not pinned value by
#     value -- resolve_cempre.R rewrites it every year -- but by the test further down. The
#     golden comparison below blanks cempre's available_time on both sides.
# docs_url (the survey page, which answers HTTP 403 behind a bot challenge -> the open
# table's own page) and resolver were populated too (not datasets_link() columns).
fixture <- fixture %>%
  dplyr::mutate(
    sidra_code = dplyr::if_else(survey == "cempre", "9418/c12762/117897", sidra_code)
  )

# Delta #26 -- ibama embargoed_areas (2026-11-28; see actions/scrapers/resolve_ibama.R's
# header). One change to the existing row, shown by datasets_link():
#   * url: the shapefile zip on pamgia.ibama.gov.br, which answers HTTP 404 since at least
#     2026-11-28, -> IBAMA's open-data CSV of embargo terms (Azure Blob Storage), which load_ibama()
#     now reads and returns as an sf object. available_time stays blank (the row is in
#     manifest_validate.R's AVAILABLE_TIME_EXEMPT) and collected_fines / distributed_fines are
#     untouched. docs_url (the portal's dataset page) and resolver were populated too (not
#     datasets_link() columns).
fixture <- fixture %>%
  dplyr::mutate(
    url = dplyr::if_else(
      survey == "ibama" & dataset == "embargoed_areas",
      "https://stibamadadosabertosprd.blob.core.windows.net/dados-abertos/dados/TERMOS_DE_EMBARGO/TERMO_EMBARGO/termo_de_embargo.csv",
      url
    )
  )

# Delta #27 -- ibama collected_fines and distributed_fines (2026-12-02; see
# actions/scrapers/resolve_ibama.R's header). One change to each existing row, shown by
# datasets_link():
#   * url: the per-state `$state$` CSVs on dadosabertos.ibama.gov.br, which IBAMA stopped
#     updating on 2026-04-20, -> IBAMA's national zip of each (Azure Blob Storage), which holds
#     one CSV per state and was current on 2026-12-02. available_time stays blank (the rows are in
#     manifest_validate.R's AVAILABLE_TIME_EXEMPT). docs_url (the portal's dataset page), resolver
#     and archive_file (the name of a state's CSV in the zip) were populated too (not
#     datasets_link() columns, so only the per-field matrix sees them).
fixture <- fixture %>%
  dplyr::mutate(
    url = dplyr::case_when(
      survey == "ibama" & dataset == "collected_fines" ~
        "https://stibamadadosabertosprd.blob.core.windows.net/dados-abertos/dados/ARRECADACAO_DE_MULTAS_AMBIENTAIS_POR_BENS_TUTELADOS/arrecadacao_de_multas_ambientais_por_bens_tutelados_csv.zip",
      survey == "ibama" & dataset == "distributed_fines" ~
        "https://stibamadadosabertosprd.blob.core.windows.net/dados-abertos/dados/MULTAS_AMBIENTAIS_DISTRIBUIDAS_POR_BENS_TUTELADOS/multas_ambientais_distribuidas_por_bens_tutelados_csv.zip",
      TRUE ~ url
    )
  )

# Delta #17 -- terraclimate (2026-10-19). The 14 variables' available_time
# moves from "1958-2022" -- TerraClimate v1.0's span, carried over unchanged
# from the hard-coded table of the pre-manifest releases; the Climatology Lab
# replaced v1.0 with v1.1 in February 2025 -- to "1950-2025", the span the
# server's own dataset.xml reports for the v1.1 aggregate that R/download.R
# has requested since 2026-08-08 (commit 5284ac8). Verified live for all 14
# variables, see actions/scrapers/resolve_terraclimate.R's header. url is
# unchanged; docs_url and resolver were filled in too (not datasets_link()
# columns, so only the per-field matrix sees them).
fixture <- fixture %>%
  dplyr::mutate(
    available_time = dplyr::if_else(survey == "terraclimate", "1950-2025", available_time)
  )

# Delta #19 -- ppm (2026-10-22; see actions/scrapers/resolve_ppm.R's header).
# Two kinds of change, both on existing rows:
#   * sidra_code: the three tables that have a classification now spell it out
#     ("74" -> "74/c80/all", "3940" -> "3940/c654/all", "3939" -> "3939/c79/all").
#     Tables 94 and 95 have none and stay bare, which now MEANS "no
#     classification". sidrar builds the same request either way, but for
#     classific = "all" (what a bare code used to get) it first scrapes an IBGE
#     HTML page that sits behind a bot challenge, and load_ppm() failed for all
#     five datasets with "Error in Download." where that page was challenged.
#   * available_time: refreshed from IBGE's own data (every end year 2023 ->
#     2025). Not pinned value by value -- resolve_ppm.R rewrites it every year --
#     but by the test further down. The golden comparison below blanks ppm's
#     available_time on both sides.
# docs_url (each row's own SIDRA table page) and resolver were populated too (not
# datasets_link() columns).
fixture <- fixture %>%
  dplyr::mutate(
    sidra_code = dplyr::case_when(
      survey == "ppm" & dataset == "ppm_animal_origin_production" ~ "74/c80/all",
      survey == "ppm" & dataset == "ppm_aquaculture" ~ "3940/c654/all",
      survey == "ppm" & dataset == "ppm_livestock_inventory" ~ "3939/c79/all",
      TRUE ~ sidra_code
    )
  )

# Delta #21 -- pibmunic (2026-10-30; see actions/scrapers/resolve_pibmunic.R's
# header). One change to an existing row that datasets_link() shows:
#   * available_time: refreshed from IBGE's own data ("2002-2021" -> "2002-2023").
#     Not pinned value by value -- resolve_pibmunic.R rewrites it every year -- but
#     by the test further down. The golden comparison below blanks pibmunic's
#     available_time on both sides.
# sidra_code stays the bare table number "5938": a bare code now MEANS "this table has
# no classification" (load_pibmunic() sends the request without one), which the
# resolver checks. docs_url (the survey page -> the table's own page) and resolver
# were populated too (not datasets_link() columns).

# Delta #14 -- sigmine (2026-10). sigmine_inactive is a genuinely new row, and
# both sigmine rows now declare available_geo "state, municipality" (the
# geo_level choices load_sigmine() actually supports). See R/sigmine.R.
# The sigmine_active url also moved: the ANM retired SIGMINE/BRASIL.zip (404)
# and now serves the file at SIGMINE/PROCESSOS_MINERARIOS/BRASIL.zip.
#
# Delta #26 -- sigmine onboarding (2026-11-17; see actions/scrapers/resolve_sigmine.R):
# available_time is now populated from each shapefile's DBF `ANO` column
# ("1934-2026" for sigmine_active, "1935-2026" for sigmine_inactive) and
# refreshed by the resolver every run (blanked in the exact-match golden
# comparison below and asserted on its own in the delta #26 test).
# resolver was populated too (not a datasets_link() column).
fixture <- fixture %>%
  dplyr::mutate(
    available_geo = dplyr::if_else(
      survey == "sigmine" & dataset == "sigmine_active",
      "state, municipality", available_geo
    ),
    url = dplyr::if_else(
      survey == "sigmine" & dataset == "sigmine_active",
      "https://dadosabertos.anm.gov.br/SIGMINE/PROCESSOS_MINERARIOS/BRASIL.zip", url
    )
  ) %>%
  dplyr::bind_rows(
    tibble::tibble(
      survey = "sigmine", dataset = "sigmine_inactive",
      sidra_code = NA_character_, available_time = NA_character_,
      available_geo = "state, municipality",
      url = "https://dadosabertos.anm.gov.br/SIGMINE/PROCESSOS_MINERARIOS/PROCESSOS_INATIVOS.zip"
    )
  )

# Delta #22 -- pevs (2026-10-31; see actions/scrapers/resolve_pevs.R's header).
# Two kinds of change, both on existing rows:
#   * sidra_code: the three rows read a whole table ("289" etc.) and now spell the
#     classification out ("289/c193/all"). sidrar builds the same request either
#     way, but for "all" it first scrapes an IBGE HTML page that sits behind a bot
#     challenge, and load_pevs() failed with "Error in Download." where the page was
#     challenged. Pinned below.
#   * available_time: refreshed from IBGE's own data (all three end in 2025, not
#     2023). Not pinned value by value -- resolve_pevs.R rewrites it every year -- but
#     by the test further down. The golden comparison below blanks pevs's
#     available_time on both sides.
# docs_url (the survey page -> each row's own table page) and resolver were populated
# too (not datasets_link() columns).
fixture <- fixture %>%
  dplyr::mutate(
    sidra_code = dplyr::case_when(
      survey == "pevs" & dataset == "pevs_forest_crops" ~ "289/c193/all",
      survey == "pevs" & dataset == "pevs_silviculture" ~ "291/c194/all",
      survey == "pevs" & dataset == "pevs_silviculture_area" ~ "5930/c734/all",
      TRUE ~ sidra_code
    )
  )

# Delta #18 -- pam (2026-10-21; see actions/scrapers/resolve_pam.R's header).
# Two kinds of change, both on existing rows:
#   * sidra_code: the 7 rows that read a whole table ("5457/all/all" etc.) now
#     spell the classification out ("5457/c782/all"). sidrar builds the same
#     request either way, but for "all" it first scrapes an IBGE HTML page
#     that sits behind a bot challenge, and load_pam("all_crops") failed with
#     "Error in Download." where the page was challenged. Pinned below.
#   * available_time: refreshed from IBGE's own data (75 of 79 rows). Not
#     pinned value by value -- resolve_pam.R rewrites it every year -- but by
#     the test further down: start years unchanged except annatto_seeds (1981
#     -> 1988, what IBGE publishes), alfafa/cashew/forage_cane/
#     rubber_liquid_latex still ending in 1987, every other end year >= 2024.
#     The golden comparison below blanks pam's available_time on both sides.
# resolver was populated too, and (2026-10-22) docs_url moved from the survey
# page to each row's own table page (neither is a datasets_link() column).
fixture <- fixture %>%
  dplyr::mutate(
    sidra_code = dplyr::case_when(
      survey == "pam" & dataset == "all_crops" ~ "5457/c782/all",
      survey == "pam" & dataset == "temporary_crops" ~ "1612/c81/all",
      survey == "pam" & dataset == "permanent_crops" ~ "1613/c82/all",
      survey == "pam" & dataset == "beans" ~ "1002/c81/all",
      survey == "pam" & dataset == "corn" ~ "839/c81/all",
      survey == "pam" & dataset == "peanut" ~ "1000/c81/all",
      survey == "pam" & dataset == "potato" ~ "1001/c81/all",
      TRUE ~ sidra_code
    )
  )

# Delta #20 -- imazon (2026-10-30; see actions/scrapers/resolve_imazon.R's header).
# imazon_shp -- a 0-to-3 classification of the municipalities, read from a file on
# a personal Google Drive -- is gone, and load_imazon() now returns Imazon's SAD
# alerts, read from the CSV files behind Imazon's own dashboard: two genuinely new
# rows (like delta #14's and #16's), not changed cells. available_time ("2008-2026";
# "2008-2024, 2026" for the degradation alerts, which have no 2025) is written by
# resolve_imazon.R from the dashboard's own list of periods, so the golden
# comparison below blanks it on both sides and the test after it asserts it.
# docs_url and resolver were populated too (not datasets_link() columns).
# 2026-12-17: a third new row, threat_pressure (Imazon's quarterly Ameaca e Pressao
# rankings of protected areas, from the dashboard next to SAD's). It is one row for all
# of its files: the url is a template, .../download/$year$/$file_name$.csv, whose year
# and quarter load_imazon() fills in from the dashboard's own list of periods.
# available_geo is "protected_area": no municipality exists in that product.
fixture <- fixture %>%
  dplyr::filter(!(survey == "imazon" & dataset == "imazon_shp")) %>%
  dplyr::bind_rows(
    tibble::tibble(
      survey = "imazon", dataset = c("sad_deforestation", "sad_degradation", "threat_pressure"),
      sidra_code = NA_character_, available_time = NA_character_,
      available_geo = c("municipality", "municipality", "protected_area"),
      url = c(
        "https://dashboards.imazongeo.org.br/sad/api/sad/desmatamento/municipios.csv",
        "https://dashboards.imazongeo.org.br/sad/api/sad/degradacao/municipios.csv",
        "https://dashboards.imazongeo.org.br/ap/api/ap/download/$year$/$file_name$.csv"
      )
    )
  )


# Delta #27 -- censoagro (2026-12-13; see actions/scrapers/resolve_censoagro.R):
# The 9 classified tables now spell out their classification in sidra_code
# ("263/c220/all", ..., "6907/c12443/110056") so load_censoagro() avoids
# sidrar's Cloudflare-challenged HTML lookup; table 265 has no classification
# and stays bare ("265"). docs_url (each row's /tabela/<table> page) and
# resolver were populated too (not datasets_link() columns). iema and imazon
# keep their existing url and available_time unchanged.
fixture <- fixture %>%
  dplyr::mutate(
    sidra_code = dplyr::case_when(
      survey == "censoagro" & dataset == "agricultural_area_use" ~ "264/c222/all",
      survey == "censoagro" & dataset == "agricultural_land_area" ~ "263/c220/all",
      survey == "censoagro" & dataset == "agricultural_producer_condition" ~ "280/c12441/all",
      survey == "censoagro" & dataset == "animal_production" ~ "281/c12443/all",
      survey == "censoagro" & dataset == "animal_products" ~ "282/c12444/all",
      survey == "censoagro" & dataset == "livestock_production" ~ "6907/c12443/110056",
      survey == "censoagro" & dataset == "vegetable_production_area" ~ "283/c12445/all",
      survey == "censoagro" & dataset == "vegetable_production_permanent" ~ "1730/c227/all",
      survey == "censoagro" & dataset == "vegetable_production_temporary" ~ "1731/c226/all",
      TRUE ~ sidra_code
    )
  )

# Delta #23 -- available_time coverage (2026-11-01; see resolve_mapbiomas.R,
# resolve_epe.R and resolve_aneel.R). Two changes:
#   * A `geo_level` column, and one line per row for a dataset whose rows
#     genuinely cover different years: mapbiomas_transition (which used to show
#     NA), mapbiomas_mining and mapbiomas_water. Pinned by the tests below; the
#     golden comparison leaves these three out.
#   * available_time now refreshed by the resolvers for EPE's two consumption
#     datasets and aneel/energy_generation. The golden comparison blanks them on
#     both sides; the test further down pins what shouldn't move. Industrial's
#     start changed from 2004 to 2012: the file has no earlier industrial rows.
per_row_datasets <- c("mapbiomas_transition", "mapbiomas_mining", "mapbiomas_water")
refreshed_datasets <- c("consumer_energy_consumption", "industrial_energy_consumption", "energy_generation")

test_that("datasets_link() returns the pre-normalization columns plus geo_level", {
  expect_equal(
    names(datasets_link()),
    c("survey", "dataset", "geo_level", "sidra_code", "available_time", "available_geo", "url")
  )
})

test_that("a dataset whose rows cover different years gets one correct line per row", {
  expect_available_time <- function(dataset, expected) {
    lines <- datasets_link(source = "mapbiomas", dataset = dataset)
    for (geo in names(expected)) {
      expect_equal(lines$available_time[lines$geo_level == geo], expected[[geo]], info = paste(dataset, geo))
      expect_equal(lines$url[lines$geo_level == geo], dataset_url("mapbiomas", dataset, geo_level = geo), info = paste(dataset, geo))
    }
    expect_setequal(lines$geo_level, names(expected))
  }
  # start years and frozen rows only would still pass after a refresh, so these
  # read each row's value from the manifest rather than pinning end years
  for (d in per_row_datasets) {
    geos <- link_table()$geo_level[link_table()$dataset == d]
    expected <- stats::setNames(
      lapply(geos, function(g) dataset_field("mapbiomas", d, "available_time", geo_level = g)),
      geos
    )
    expect_gt(length(unique(unlist(expected))), 1)
    expect_available_time(d, expected)
  }

  # the frozen files never move: these two are safe to pin
  transition <- datasets_link(source = "mapbiomas", dataset = "mapbiomas_transition")
  expect_equal(transition$available_time[transition$geo_level == "municipality"], "1985-2023")
  water <- datasets_link(source = "mapbiomas", dataset = "mapbiomas_water")
  expect_equal(water$available_time[water$geo_level == "state"], "1985-2022")
})

test_that("a dataset whose rows agree on available_time stays on one line, with no geo_level", {
  for (d in c("mapbiomas_cover", "mapbiomas_irrigation")) {
    line <- datasets_link(source = "mapbiomas", dataset = d)
    expect_equal(nrow(line), 1, info = d)
    expect_true(is.na(line$geo_level), info = d)
    expect_false(is.na(line$available_time), info = d)
  }
  expect_equal(nrow(datasets_link(source = "epe", dataset = "consumer_energy_consumption")), 1)

  # only those three datasets ever span several lines
  all_lines <- datasets_link()
  several <- unique(all_lines$dataset[duplicated(all_lines[, c("survey", "dataset")])])
  expect_setequal(several, per_row_datasets)
  # and each dataset's lines stay together
  runs <- rle(paste(all_lines$survey, all_lines$dataset))
  expect_equal(anyDuplicated(runs$values), 0)
})

test_that("refreshed available_time keeps the start years the source publishes (delta #23)", {
  start_year <- function(x) as.integer(sub("-.*", "", x))
  epe <- function(d) datasets_link(source = "epe", dataset = d)$available_time
  expect_equal(start_year(epe("consumer_energy_consumption")), 2004L)
  expect_equal(start_year(epe("industrial_energy_consumption")), 2012L)
  expect_true(max(parse_years(epe("consumer_energy_consumption"))) >= 2026L)
  expect_true(max(parse_years(epe("industrial_energy_consumption"))) >= 2026L)
  expect_true(max(parse_years(datasets_link(source = "aneel", dataset = "energy_generation")$available_time)) >= 2026L)
})

test_that("datasets_link() matches the golden fixture (schema normalization is a no-op beyond the documented changes)", {
  actual <- datasets_link() %>%
    dplyr::filter(!dataset %in% per_row_datasets) %>%
    dplyr::select(-geo_level) %>%
    dplyr::arrange(survey, dataset)
  expected <- fixture %>%
    dplyr::filter(!dataset %in% per_row_datasets) %>%
    dplyr::arrange(survey, dataset)

  # Refreshed by the resolvers, see delta #23 and the test above.
  actual$available_time[actual$dataset %in% refreshed_datasets] <- NA_character_
  expected$available_time[expected$dataset %in% refreshed_datasets] <- NA_character_

  # cempre's available_time is asserted on its own in the test after population's (delta #25).
  actual$available_time[actual$survey == "cempre"] <- NA_character_
  expected$available_time[expected$survey == "cempre"] <- NA_character_
  # population's available_time is asserted on its own in the test after pevs's (delta #24).
  actual$available_time[actual$survey == "population"] <- NA_character_
  expected$available_time[expected$survey == "population"] <- NA_character_
  # pibmunic's available_time is asserted on its own in the test after pam's (delta #21).
  actual$available_time[actual$survey == "pibmunic"] <- NA_character_
  expected$available_time[expected$survey == "pibmunic"] <- NA_character_
  # pam's available_time is asserted on its own in the next test (delta #18).
  actual$available_time[actual$survey == "pam"] <- NA_character_
  expected$available_time[expected$survey == "pam"] <- NA_character_
  # pevs's available_time is asserted on its own in the test after the duplicated-row one (delta #22).
  actual$available_time[actual$survey == "pevs"] <- NA_character_
  expected$available_time[expected$survey == "pevs"] <- NA_character_
  # ppm's available_time is asserted on its own in the next test (delta #19).
  actual$available_time[actual$survey == "ppm"] <- NA_character_
  expected$available_time[expected$survey == "ppm"] <- NA_character_
  # sigmine's available_time is asserted on its own in the delta #26 test.
  actual$available_time[actual$survey == "sigmine"] <- NA_character_
  expected$available_time[expected$survey == "sigmine"] <- NA_character_

  # imazon's available_time is asserted on its own in the test after ppm's (delta #20).
  actual$available_time[actual$survey == "imazon"] <- NA_character_
  expected$available_time[expected$survey == "imazon"] <- NA_character_

  expect_equal(actual, expected)
})

test_that("pam's available_time follows IBGE's coverage: same start years, end years brought up to date (delta #18)", {
  old <- readRDS(test_path("fixtures", "datasets_link_pre_normalize.rds"))
  old <- old[old$survey == "pam", ]
  new <- datasets_link(source = "pam")
  expect_equal(nrow(new), 79)
  expect_setequal(new$dataset, old$dataset)
  new <- new[match(old$dataset, new$dataset), ]

  first_year <- function(x) as.integer(sub("-.*", "", x))
  last_year <- function(x) as.integer(sub(".*-", "", x))

  is_annatto <- old$dataset == "annatto_seeds"
  ended_1987 <- old$dataset %in% c("alfafa", "cashew", "forage_cane", "rubber_liquid_latex")

  # IBGE publishes annatto from 1988, not 1981 (resolve_pam.R header, point 2)
  expect_equal(first_year(old$available_time[is_annatto]), 1981)
  expect_equal(first_year(new$available_time[is_annatto]), 1988)
  expect_equal(first_year(new$available_time[!is_annatto]), first_year(old$available_time[!is_annatto]))

  # series that ended in 1987 still do; everything else reaches at least the 2024 edition
  expect_equal(new$available_time[ended_1987], old$available_time[ended_1987])
  expect_true(all(last_year(new$available_time[!ended_1987]) >= 2024))
  expect_true(all(last_year(old$available_time[!ended_1987]) == 2023))
})

test_that("pibmunic's available_time follows IBGE's coverage: same start year, end year brought up to date (delta #21)", {
  old <- readRDS(test_path("fixtures", "datasets_link_pre_normalize.rds"))
  old <- old[old$survey == "pibmunic", ]
  new <- datasets_link(source = "pibmunic")
  expect_equal(nrow(new), 1)
  expect_setequal(new$dataset, old$dataset)

  first_year <- function(x) as.integer(sub("-.*", "", x))
  last_year <- function(x) as.integer(sub(".*-", "", x))

  # IBGE's table starts where the manifest said (2002), and the old range was two editions behind
  expect_equal(first_year(new$available_time), first_year(old$available_time))
  expect_equal(first_year(new$available_time), 2002)
  expect_equal(last_year(old$available_time), 2021)
  expect_gte(last_year(new$available_time), 2023)
  # and the bare table number is still what it was
  expect_equal(new$sidra_code, old$sidra_code)
})

test_that("ppm's available_time follows IBGE's coverage: same start years, end years brought up to date (delta #19)", {
  old <- readRDS(test_path("fixtures", "datasets_link_pre_normalize.rds"))
  old <- old[old$survey == "ppm", ]
  new <- datasets_link(source = "ppm")
  expect_equal(nrow(new), 5)
  expect_setequal(new$dataset, old$dataset)
  new <- new[match(old$dataset, new$dataset), ]

  first_year <- function(x) as.integer(sub("-.*", "", x))
  last_year <- function(x) as.integer(sub(".*-", "", x))

  # IBGE's tables start where the manifest said (1974; aquaculture 2013) ...
  expect_equal(first_year(new$available_time), first_year(old$available_time))
  expect_equal(first_year(new$available_time[new$dataset == "ppm_aquaculture"]), 2013)
  # ... and the old ranges were two editions behind
  expect_true(all(last_year(old$available_time) == 2023))
  expect_true(all(last_year(new$available_time) >= 2025))
})

test_that("imazon's two SAD datasets start in 2008 and reach at least 2025, its protected-area rankings start in 2020; imazon_shp is gone (delta #20)", {
  new <- datasets_link(source = "imazon")
  expect_setequal(new$dataset, c("sad_deforestation", "sad_degradation", "threat_pressure"))
  expect_false("imazon_shp" %in% datasets_link()$dataset)
  new <- new[order(match(new$dataset, c("sad_deforestation", "sad_degradation", "threat_pressure"))), ]

  first_year <- function(x) as.integer(sub("-.*", "", x))
  last_year <- function(x) as.integer(sub(".*(-|, )", "", x))

  expect_equal(first_year(new$available_time), c(2008L, 2008L, 2020L))
  expect_true(all(last_year(new$available_time) >= 2025))
  expect_equal(new$available_geo, c("municipality", "municipality", "protected_area"))
  expect_true(all(is.na(new$sidra_code)))
})

test_that("the duplicated pam/permanent_crops row stays fixed", {
  expect_equal(nrow(datasets_link(dataset = "permanent_crops")), 1)
})

test_that("pevs's available_time follows IBGE's coverage: same start years, end years brought up to date (delta #22)", {
  old <- readRDS(test_path("fixtures", "datasets_link_pre_normalize.rds"))
  old <- old[old$survey == "pevs", ]
  new <- datasets_link(source = "pevs")
  expect_equal(nrow(new), 3)
  expect_setequal(new$dataset, old$dataset)
  new <- new[match(old$dataset, new$dataset), ]

  first_year <- function(x) as.integer(sub("-.*", "", x))
  last_year <- function(x) as.integer(sub(".*-", "", x))

  # IBGE's tables start where the manifest said (1986; silviculture area 2013) ...
  expect_equal(first_year(new$available_time), first_year(old$available_time))
  expect_equal(first_year(new$available_time[new$dataset == "pevs_silviculture_area"]), 2013)
  # ... and the old ranges were two editions behind
  expect_true(all(last_year(old$available_time) == 2023))
  expect_true(all(last_year(new$available_time) >= 2025))
})

test_that("population's available_time follows IBGE's coverage: same start year, the 2022 census and the newer estimates added, 2023 a gap (delta #24)", {
  old <- readRDS(test_path("fixtures", "datasets_link_pre_normalize.rds"))
  old <- old[old$survey == "population", ]
  new <- datasets_link(source = "population")
  expect_equal(nrow(new), 1)
  expect_equal(new$dataset, old$dataset)

  old_years <- parse_years(old$available_time)
  new_years <- parse_years(new$available_time)
  expect_equal(min(new_years), min(old_years))
  expect_equal(min(new_years), 2001)
  expect_equal(max(old_years), 2021)
  # every year the manifest had is still there, 2007 and 2010 included, with the census of 2022 and the newer estimates
  expect_true(all(old_years %in% new_years))
  expect_true(all(c(2022, 2024) %in% new_years))
  expect_gte(max(new_years), 2026)
  # 2023 is no year of the series: no estimate was published, and the census came the year before
  expect_false(2023 %in% new_years)
  # and the bare table number is still what it was
  expect_equal(new$sidra_code, old$sidra_code)
})

test_that("cempre's available_time follows IBGE's coverage: same start year, 2021 from the closed table and 2022-2024 from its successor, no gap (delta #25)", {
  old <- readRDS(test_path("fixtures", "datasets_link_pre_normalize.rds"))
  old <- old[old$survey == "cempre", ]
  new <- datasets_link(source = "cempre")
  expect_equal(nrow(new), 1)
  expect_equal(new$dataset, old$dataset)

  old_years <- parse_years(old$available_time)
  new_years <- parse_years(new$available_time)
  expect_equal(min(new_years), min(old_years))
  expect_equal(min(new_years), 2006)
  expect_equal(max(old_years), 2020)
  # every year the manifest had is still there, with 2021 (table 6449's last) and 2022 onwards (table 9418)
  expect_true(all(old_years %in% new_years))
  expect_true(all(c(2021, 2022, 2024) %in% new_years))
  expect_gte(max(new_years), 2024)
  # no gap: the two tables join up year by year (their values do not -- see load_cempre()'s help)
  expect_equal(new_years, seq(min(new_years), max(new_years)))
  # the code now names the open table with the classification and the Total the loader sends
  expect_equal(old$sidra_code, "6449")
  expect_equal(new$sidra_code, "9418/c12762/117897")
})

test_that("sigmine's available_time follows the ANM shapefiles' ANO range (delta #26)", {
  sigmine <- datasets_link(source = "sigmine")
  expect_setequal(sigmine$dataset, c("sigmine_active", "sigmine_inactive"))

  first_year <- function(x) as.integer(sub("-.*", "", x))
  last_year <- function(x) as.integer(sub(".*-", "", x))

  active <- sigmine[sigmine$dataset == "sigmine_active", ]
  inactive <- sigmine[sigmine$dataset == "sigmine_inactive", ]

  expect_equal(first_year(active$available_time), 1934L)
  expect_gte(last_year(active$available_time), 2026L)
  expect_equal(first_year(inactive$available_time), 1935L)
  expect_gte(last_year(inactive$available_time), 2026L)
})

test_that("filtering by source narrows correctly", {
  prodes_rows <- datasets_link(source = "prodes")
  expect_true(nrow(prodes_rows) > 0)
  expect_true(all(prodes_rows$survey == "prodes"))
})

test_that("filtering by source + dataset + url = TRUE returns a single string", {
  url <- datasets_link(source = "prodes", dataset = "deforestation", url = TRUE)
  expect_type(url, "character")
  expect_length(url, 1)
  expect_match(url, "^https://terrabrasilis\\.dpi\\.inpe\\.br/")
})

test_that("the internal geo_municipalities link uses raw.githubusercontent.com", {
  url <- datasets_link(source = "internal", dataset = "geo_municipalities", url = TRUE)
  expect_match(url, "^https://raw\\.githubusercontent\\.com/")
  expect_false(grepl("raw\\.github\\.com", url, fixed = FALSE))
})

test_that("a representative sample of url = TRUE values resolve to non-NA strings", {
  samples <- list(
    # mapbiomas_irrigation, not mapbiomas_transition -- transition's
    # collapsed url is NA now (its real rows disagree, see delta #8 in
    # this file's header); irrigation's two real rows still genuinely
    # agree on one url.
    c("mapbiomas", "mapbiomas_irrigation"),
    c("baci", "HS92"),
    c("comex", "export_prod"),
    c("ibama", "distributed_fines"),
    c("aneel", "energy_generation"), # energy_development_budget's base url is intentionally NA -- see test-dataset_url.R
    c("epe", "national_energy_balance"),
    c("degrad", "degrad"),
    c("sigmine", "sigmine_active"),
    c("seeg", "seeg"),
    c("deter", "deter_amz")
  )

  for (s in samples) {
    url <- datasets_link(source = s[1], dataset = s[2], url = TRUE)
    expect_type(url, "character")
    expect_false(is.na(url))
    expect_true(nchar(url) > 0)
  }
})

test_that("SIDRA-sourced datasets have NA url -- their data comes from sidra_code, not a download link", {
  for (s in list(c("pam", "acai"), c("cempre", "cempre"), c("population", "population"))) {
    url <- datasets_link(source = s[1], dataset = s[2], url = TRUE)
    expect_true(is.na(url))
  }
})

test_that("only mapbiomas_cover, whose rows differ on url but not on years, has a NA catalog url", {
  # Pins delta #8 (see file header): one geo_level is deliberately pinned to a
  # different Dataverse collection than its siblings (see resolve_mapbiomas.R),
  # so the rows disagree on url. mapbiomas_cover's rows agree on years, so it
  # stays on one line and its collapsed url is NA -- not "we don't know the url"
  # but "ask for a specific geo_level with dataset_url()" (see
  # test-fase4-metadata.R). The other three datasets like it now get one line per
  # row (delta #23), each with its own real url.
  expect_true(is.na(datasets_link(source = "mapbiomas", dataset = "mapbiomas_cover", url = TRUE)))

  # Every OTHER mapbiomas dataset must have a real, non-NA url -- confirming the
  # NA-ness above is specific, not a blanket regression across the whole survey.
  other_datasets <- setdiff(
    datasets_link(source = "mapbiomas")$dataset,
    "mapbiomas_cover"
  )
  for (d in other_datasets) {
    expect_false(
      anyNA(datasets_link(source = "mapbiomas", dataset = d, url = TRUE)),
      label = paste(d, "url")
    )
  }
})
