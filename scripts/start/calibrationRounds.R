# |  (C) 2006-2024 Potsdam Institute for Climate Impact Research (PIK)
# |  authors, and contributors see CITATION.cff file. This file is part
# |  of REMIND and licensed under AGPL-3.0-or-later. Under Section 7 of
# |  AGPL-3.0, you are granted additional permissions described in the
# |  REMIND License Exception, version 1.0 (see LICENSE file).
# |  Contact: remind@pik-potsdam.de

#' Settings of the CES calibration rounds
#'
#' @param gms list with the GAMS settings (\code{cfg$gms})
#' @return list with the number of regional rounds, the maximum number of rounds and the tolerance
#' of the stopping rule. Configurations without the switches get zero regional rounds.
calibrationRoundSettings <- function(gms) {
  numberOr <- function(x, default) if (is.null(x)) default else as.numeric(x)
  settings <- list(regionalRounds = numberOr(gms$c_CES_calibration_regionalRounds, 0),
                   maxRounds = as.numeric(gms$c_CES_calibration_iterations),
                   tol = numberOr(gms$c_CES_calibration_tol, 0))
  if (settings$regionalRounds > 0 && ! identical(gms$optimization, "nash")) {
    warning("c_CES_calibration_regionalRounds is ignored, because it requires optimization = nash.")
    settings$regionalRounds <- 0
  }
  if (settings$regionalRounds > 0 && settings$regionalRounds < 6) {
    warning("Fewer than 6 regional calibration rounds: the bounds on industry quantities are still active in the ",
            "first market round.")
  }
  if (settings$regionalRounds >= settings$maxRounds) {
    warning("No market round will run, because c_CES_calibration_regionalRounds >= c_CES_calibration_iterations. ",
            "The world markets are not cleared with the calibrated parameters.")
  }
  return(settings)
}

#' Read the results of a calibration round with regional rounds
#'
#' @param gdx path to the fulldata.gdx of the round
#' @return list with the size of the next parameter update, overall (\code{residual}) and by region
#' (\code{residualRegi}), the regions without an optimal solution and the number of Nash iterations
readCalibrationRound <- function(gdx) {
  records <- function(name) {
    x <- gdx2::readGDX(gdx, name, format = "raw")[[name]]$records
    if (is.null(x)) stop("No data for ", name, " in ", gdx)
    return(x)
  }
  regi <- records("p29_calibrationResidual")
  status <- records("p80_repy")
  status <- status[status[[2]] == "modelstat", ]
  return(list(residual = records("s29_calibrationResidual")$value,
              residualRegi = stats::setNames(regi$value, as.character(regi[[1]])),
              notOptimal = as.character(status[[1]])[status$value != 2],
              nashIterations = records("o_iterationNumber")$value))
}

#' Decide whether the calibration ends after a round
#'
#' @param round number of the round
#' @param residual size of the next parameter update after this round
#' @param settings list as returned by \code{calibrationRoundSettings}
#' @return TRUE if this is the last possible round, or if it is a market round and the next update
#' is smaller than the tolerance. Regional rounds never end the calibration early.
isLastCalibrationRound <- function(round, residual, settings) {
  if (round >= settings$maxRounds) return(TRUE)
  if (settings$regionalRounds == 0 || round <= settings$regionalRounds) return(FALSE)
  return(isTRUE(residual < settings$tol))
}

#' Report a calibration round in the log and in CES_calibration_rounds.csv
#'
#' @param round number of the round
#' @param results list as returned by \code{readCalibrationRound}
#' @param settings list as returned by \code{calibrationRoundSettings}
#' @param minutes run time of the round
#' @param file path of the csv file, which is started anew in the first round
logCalibrationRound <- function(round, results, settings, minutes, file = "CES_calibration_rounds.csv") {
  type <- if (round <= settings$regionalRounds) "regional" else "market"
  message("CES calibration round ", round, " (", type, "): size of the next parameter update ",
          signif(results$residual, 3),
          if (type == "market") paste0(" (tolerance ", settings$tol, ")"),
          if (length(results$notOptimal) > 0) paste0(", not optimal: ", paste(results$notOptimal, collapse = ", ")))
  row <- data.frame(round = round, type = type, nashIterations = results$nashIterations,
                    minutes = round(minutes, 1), residual = results$residual,
                    notOptimal = paste(results$notOptimal, collapse = " "),
                    as.list(results$residualRegi))
  first <- round == 1 || ! file.exists(file)
  utils::write.table(row, file, sep = ",", row.names = FALSE, col.names = first, append = ! first)
}
