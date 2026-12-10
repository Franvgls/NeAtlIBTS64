# Datos sintéticos HH/HL con formato DATRAS
fake_hh <- function(dur = c(30, 20, 30, 60), dtype = c("R", "R", "R", "C")) {
  data.frame(Survey = "SP-NORTH", Year = 2024, Quarter = 4, Country = "ES",
             Ship = "29MO", Gear = "BAK", StNo = 1:4, HaulNo = 1:4,
             HaulVal = c("V", "V", "V", "V"), DataType = dtype,
             HaulDur = dur, ShootLat = 43, ShootLong = -5, Depth = 100)
}
fake_hl <- function() {
  rbind(
    # Lance 1: dos categorías (sexos), TotalNo y peso por categoría
    data.frame(HaulNo = 1, Sex = "M", CatIdentifier = 1, SpecVal = 1,
               TotalNo = 10, SubFactor = 2, CatCatchWgt = 1000,
               LngtClass = c(20, 21), HLNoAtLngt = c(2, 3)),
    data.frame(HaulNo = 1, Sex = "F", CatIdentifier = 1, SpecVal = 1,
               TotalNo = 6, SubFactor = 1, CatCatchWgt = 500,
               LngtClass = 25, HLNoAtLngt = 6),
    # Lance 2: sin TotalNo -> sum(HLNoAtLngt) * SubFactor = 4 * 3 = 12
    data.frame(HaulNo = 2, Sex = "U", CatIdentifier = 1, SpecVal = 1,
               TotalNo = -9, SubFactor = 3, CatCatchWgt = 2000,
               LngtClass = c(30, 31), HLNoAtLngt = c(1, 3)),
    # Lance 4: DataType C (por hora)
    data.frame(HaulNo = 4, Sex = "U", CatIdentifier = 1, SpecVal = 1,
               TotalNo = 8, SubFactor = 1, CatCatchWgt = 4000,
               LngtClass = 40, HLNoAtLngt = 8),
    # Otra especie en el lance 3: no debe contar
    data.frame(HaulNo = 3, Sex = "U", CatIdentifier = 1, SpecVal = 1,
               TotalNo = 99, SubFactor = 1, CatCatchWgt = 9999,
               LngtClass = 10, HLNoAtLngt = 99)
  ) -> hl
  hl$Valid_Aphia <- c(rep(126484, 6), 127023)
  cbind(Survey = "SP-NORTH", Year = 2024, Quarter = 4, Country = "ES",
        Ship = "29MO", SpecCodeType = "W", SpecCode = hl$Valid_Aphia,
        LngtCode = "1", hl)
}

test_that("IBTSHaulCatch calcula totales por lance estandarizados", {
  r <- IBTSHaulCatch("SP-NORTH", 2024, 4, aphia = 126484,
                     HH = fake_hh(), HL = fake_hl(), verbose = FALSE)
  expect_equal(nrow(r), 4)                      # incluye el lance con 0
  expect_equal(attr(r, "std_dur"), 30)
  expect_equal(r$N_lance,       c(16, 12, 0, 8))
  expect_equal(r$Peso_kg_lance, c(1.5, 2, 0, 4))
  # Estándar 30 min: lance 2 dura 20 min -> *1.5 ; lance 4 tipo C -> *30/60
  expect_equal(r$Numero,  c(16, 18, 0, 4))
  expect_equal(r$Peso_kg, c(1.5, 3, 0, 2))
})

test_that("IBTSHaulCatch respeta std_dur, zeros y lances no válidos", {
  hh <- fake_hh(); hh$HaulVal[2] <- "I"
  r <- IBTSHaulCatch("SP-ARSA", 2024, 4, aphia = 126484, HH = transform(hh, Survey = "SP-ARSA"),
                     HL = transform(fake_hl(), Survey = "SP-ARSA"),
                     zeros = FALSE, verbose = FALSE)
  expect_equal(attr(r, "std_dur"), 60)
  expect_equal(r$HaulNo, c(1, 4))
  expect_equal(r$Numero, c(32, 8))
})
