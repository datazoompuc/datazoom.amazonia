test_that("IBAMA embargoed_areas renames cleanly in both pt and eng without duplicate uf", {
  sample_df <- tibble::tibble(
    seq_tad = c("1", "2"),
    cod_municipio = c("1500107", "1500206"),
    municipio = c("Abaetetuba", "Acara"),
    uf = c("PA", "PA"),
    code_muni = c(1500107, 1500206),
    name_muni = c("Abaetetuba", "Acara"),
    code_state = c(15, 15),
    abbrev_state = c("PA", "PA"),
    name_state = c("Para", "Para"),
    code_region = c(1, 1),
    name_region = c("Norte", "Norte"),
    code_muni_fonte = c(1500107, 1500206),
    muni_divergent = c(FALSE, FALSE),
    muni_method = c("intersection", "declared"),
    source_area_m2 = c(10000, NA_real_),
    intersection_area_m2 = c(10000, NA_real_),
    is_sliver = c(FALSE, NA),
    legal_amazon = c(1, 1)
  )

  pt_out <- sample_df %>%
    dplyr::mutate(
      muni_method = dplyr::recode(
        muni_method,
        "intersection" = "intersecao",
        "point" = "ponto",
        "declared" = "declarado",
        .default = muni_method
      )
    ) %>%
    dplyr::select(-dplyr::any_of(c("municipio", "cod_municipio", "cod_uf_tad", "uf"))) %>%
    dplyr::rename(dplyr::any_of(c(
      cod_municipio = "code_muni",
      municipio = "name_muni",
      cod_uf = "code_state",
      uf = "abbrev_state",
      nome_uf = "name_state",
      cod_regiao = "code_region",
      regiao = "name_region",
      cod_municipio_fonte = "code_muni_fonte",
      divergencia_municipio = "muni_divergent",
      metodo_municipio = "muni_method",
      area_fonte_m2 = "source_area_m2",
      area_intersecao_m2 = "intersection_area_m2",
      e_lasca = "is_sliver",
      amazonia_legal = "legal_amazon"
    )))

  expect_false(anyDuplicated(names(pt_out)) > 0)
  expect_true(all(c("uf", "cod_municipio", "cod_municipio_fonte", "divergencia_municipio", "metodo_municipio") %in% names(pt_out)))
  expect_equal(pt_out$metodo_municipio, c("intersecao", "declarado"))

  eng_out <- sample_df %>%
    dplyr::select(-dplyr::any_of(c("municipio", "cod_municipio", "cod_uf_tad", "uf"))) %>%
    dplyr::rename(dplyr::any_of(c(
      municipality_code = "code_muni",
      municipality = "name_muni",
      state_code = "code_state",
      state = "abbrev_state",
      state_name = "name_state",
      region_code = "code_region",
      region = "name_region",
      code_muni_source = "code_muni_fonte"
    )))

  expect_false(anyDuplicated(names(eng_out)) > 0)
  expect_true(all(c("state", "municipality_code", "code_muni_source", "muni_divergent", "muni_method") %in% names(eng_out)))
})
