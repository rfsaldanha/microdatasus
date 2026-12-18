sinan_functions <- list(
  chagas = process_sinan_chagas,
  chikungunya = process_sinan_chikungunya,
  dengue = process_sinan_dengue,
  leishmaniose_tegumentar = process_sinan_leishmaniose_tegumentar,
  leishmaniose_visceral = process_sinan_leishmaniose_visceral,
  malaria = process_sinan_malaria,
  zika = process_sinan_zika
)

test_that("process_sinan_* read the three-digit value of NU_IDADE_N", {
  for (name in names(sinan_functions)) {
    res <- sinan_functions[[name]](
      data.frame(NU_IDADE_N = c("4018", "4072", "3009", "2120", "4100")),
      municipality_data = FALSE
    )
    expect_equal(
      as.numeric(res$IDADEanos),
      c(18, 72, NA, NA, 100),
      info = name
    )
    expect_equal(
      as.numeric(res$IDADEmeses),
      c(NA, NA, 9, NA, NA),
      info = name
    )
    expect_equal(
      as.numeric(res$IDADEdias),
      c(NA, NA, NA, 120, NA),
      info = name
    )
  }
})

test_that("process_sinan_* accept NU_IDADE_N as character or numeric", {
  for (name in names(sinan_functions)) {
    res_chr <- sinan_functions[[name]](
      data.frame(NU_IDADE_N = c("4018", "999")),
      municipality_data = FALSE
    )
    res_num <- sinan_functions[[name]](
      data.frame(NU_IDADE_N = c(4018, 999)),
      municipality_data = FALSE
    )
    expect_equal(as.numeric(res_chr$IDADEanos), c(18, NA), info = name)
    expect_equal(as.numeric(res_num$IDADEanos), c(18, NA), info = name)
  }
})

test_that("SOROTIPO and HOSPITALIZ do not overwrite other columns", {
  d <- data.frame(
    RESUL_PCR_ = c("1", "2", "1"),
    SOROTIPO = c("2", NA, "1"),
    IMUNOH_N = c("1", "2", "4"),
    HOSPITALIZ = c("1", "2", "9")
  )

  dengue <- process_sinan_dengue(d, municipality_data = FALSE)
  expect_equal(
    as.character(dengue$RESUL_PCR_),
    as.character(process_sinan_dengue(d["RESUL_PCR_"], FALSE)$RESUL_PCR_)
  )
  expect_equal(as.character(dengue$SOROTIPO), c("DEN 2", NA, "DEN 1"))
  expect_equal(
    as.character(dengue$IMUNOH_N),
    as.character(process_sinan_dengue(d["IMUNOH_N"], FALSE)$IMUNOH_N)
  )
  expect_equal(as.character(dengue$HOSPITALIZ)[1], "Sim")

  chik <- process_sinan_chikungunya(d, municipality_data = FALSE)
  expect_equal(
    as.character(chik$IMUNOH_N),
    as.character(process_sinan_chikungunya(d["IMUNOH_N"], FALSE)$IMUNOH_N)
  )
  expect_equal(as.character(chik$HOSPITALIZ)[1], "Sim")
})
