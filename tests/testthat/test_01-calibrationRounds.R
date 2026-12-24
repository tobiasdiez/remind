# |  (C) 2006-2024 Potsdam Institute for Climate Impact Research (PIK)
# |  authors, and contributors see CITATION.cff file. This file is part
# |  of REMIND and licensed under AGPL-3.0-or-later. Under Section 7 of
# |  AGPL-3.0, you are granted additional permissions described in the
# |  REMIND License Exception, version 1.0 (see LICENSE file).
# |  Contact: remind@pik-potsdam.de

gmsSettings <- function(regionalRounds, maxRounds = 13, tol = 0.002, optimization = "nash") {
  # settings from scenario_config files arrive as character
  list(c_CES_calibration_regionalRounds = as.character(regionalRounds),
       c_CES_calibration_iterations = as.character(maxRounds),
       c_CES_calibration_tol = as.character(tol),
       optimization = optimization)
}

test_that("a calibration without regional rounds always runs all rounds", {
  settings <- calibrationRoundSettings(gmsSettings(0, maxRounds = 10))
  last <- vapply(1:10, isLastCalibrationRound, logical(1), residual = 0, settings = settings)
  expect_identical(last, 1:10 == 10)
  # configurations from before the switches existed
  old <- calibrationRoundSettings(list(c_CES_calibration_iterations = "10", optimization = "nash"))
  expect_identical(old$regionalRounds, 0)
  expect_false(isLastCalibrationRound(9, NA, old))
  expect_true(isLastCalibrationRound(10, NA, old))
})

test_that("only market rounds below the tolerance end a calibration early", {
  settings <- calibrationRoundSettings(gmsSettings(10))
  expect_false(isLastCalibrationRound(10, 0.0001, settings)) # regional round
  expect_true(isLastCalibrationRound(11, 0.0019, settings))
  expect_false(isLastCalibrationRound(11, 0.0021, settings))
  expect_false(isLastCalibrationRound(11, NA, settings))
  expect_true(isLastCalibrationRound(13, 0.0021, settings))
})

test_that("unsuitable settings are reported", {
  expect_warning(settings <- calibrationRoundSettings(gmsSettings(10, optimization = "testOneRegi")), "nash")
  expect_identical(settings$regionalRounds, 0)
  expect_warning(calibrationRoundSettings(gmsSettings(5)), "industry quantities")
  expect_warning(calibrationRoundSettings(gmsSettings(10, maxRounds = 10)), "No market round")
  expect_no_warning(calibrationRoundSettings(gmsSettings(10)))
})

test_that("round results are read from the gdx and logged", {
  skip_if_not_installed("gamstransfer")
  skip_if_not_installed("gdx2")
  withr::local_dir(withr::local_tempdir())
  m <- gamstransfer::Container$new()
  regi <- m$addSet("all_regi", records = c("CHA", "LAM"))
  m$addParameter("s29_calibrationResidual", records = 0.0015)
  m$addParameter("o_iterationNumber", records = 21)
  m$addParameter("p29_calibrationResidual", regi, records = data.frame(c("CHA", "LAM"), c(0.001, 0.002)))
  m$addParameter("p80_repy", list(regi, "*"),
                 records = data.frame(c("CHA", "CHA", "LAM", "LAM"),
                                      c("solvestat", "modelstat", "solvestat", "modelstat"), c(1, 2, 4, 7)))
  m$write("round.gdx")

  results <- readCalibrationRound("round.gdx")
  expect_equal(results$residual, 0.0015)
  expect_equal(results$residualRegi, c(CHA = 0.001, LAM = 0.002))
  expect_identical(results$notOptimal, "LAM")
  expect_equal(results$nashIterations, 21)

  settings <- calibrationRoundSettings(gmsSettings(6))
  writeLines("from an earlier calibration", "CES_calibration_rounds.csv")
  expect_message(logCalibrationRound(1, results, settings, 3.21), "regional.*0.0015.*not optimal: LAM")
  expect_message(logCalibrationRound(7, results, settings, 60), "market.*tolerance 0.002")
  log <- utils::read.csv("CES_calibration_rounds.csv")
  expect_identical(log$round, c(1L, 7L))
  expect_identical(log$type, c("regional", "market"))
  expect_equal(log$LAM, c(0.002, 0.002))
})
