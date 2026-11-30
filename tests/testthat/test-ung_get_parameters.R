test_that("parameter lookup returns only the selected model's values", {
  columns <- list(
    Nat1 = c("species", "h10", "h11", "h12", "h20", "h21", "h22",
             "g10", "g11", "g12", "g20", "g21", "g22",
             "v1", "v2", "v3", "CDh", "CDg", "CDv"),
    Nat2 = c("species", "b0", "b1", "b2", "b3", "b4", "b5", "CDv2")
  )
  for (model in names(columns)) {
    expected <- ung_parameters[
      ung_parameters$species == "PICE.MAR", columns[[model]], drop = FALSE
    ]
    rownames(expected) <- NULL
    expect_equal(ung_get_parameters("black spruce", model = model), expected)
  }
  expect_equal(
    ung_get_parameters("black spruce"),
    ung_get_parameters("black spruce", model = "Nat2")
  )
})

test_that("parameter lookup resolves species and preserves order and repeats", {
  out <- ung_get_parameters(c("Jack Pine", "Picea mariana", "PINU.BAN"))
  codes <- c("PINU.BAN", "PICE.MAR", "PINU.BAN")
  expected <- ung_parameters[
    match(codes, ung_parameters$species), names(out), drop = FALSE
  ]
  rownames(expected) <- NULL
  expect_equal(out, expected)
})

test_that("parameter lookup rejects invalid species and models", {
  expect_error(ung_get_parameters("oak"), "unknown species")
  expect_error(ung_get_parameters(NA_character_), "without NA")
  expect_error(ung_get_parameters("black spruce", model = "both"), "model")
  expect_error(
    ung_get_parameters("black spruce", model = c("Nat1", "Nat2")), "model"
  )
})
