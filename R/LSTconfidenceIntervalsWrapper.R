#
# Copyright (C) 2013-2025 University of Amsterdam
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 2 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.
#

# This is a generated file. Don't change it!

#' Confidence Intervals
#'
#' @param ... options that are not an argument of this function: the options of an older version of the
#'   analysis, to be used together with `version`. They are upgraded to the options of this version.
#' @export
LSTconfidenceIntervals <- function(
          data = NULL,
          version = "1",
          ciFirstOrLastSamples = 7,
          ciFromSample = 1,
          ciSampleShowType = "first",
          ciToSample = 7,
          confidenceIntervalInterval = 0.95,
          convergencePlot = FALSE,
          convergenceZoomIn = FALSE,
          convergenceZoomMargin = 0.2,
          dataPlot = FALSE,
          dataPlotShowN = 3,
          fixAxisLower = -2,
          fixAxisTreePlot = FALSE,
          fixAxisUpper = 2,
          mu = 0,
          n = 10,
          nReps = 100,
          plotHeight = 320,
          plotWidth = 480,
          seed = 1,
          setSeed = FALSE,
          sigma = 1,
          tableTreePlot = FALSE,
          treePlot = TRUE,
          ...) {

   options <- mget(setdiff(names(formals(sys.function())), "..."), envir = environment(), inherits = FALSE)
   options <- c(options, list(...))
   if (!all(nzchar(names(options))) || anyDuplicated(names(options)))
      stop("The extra options given to LSTconfidenceIntervals must be named, each name once.")
   if (...length() > 0L && missing(version))
      stop("LSTconfidenceIntervals has no option ", paste(names(list(...)), collapse = ", "), ". Options of an older version need the `version` they were written for.")
   options[["data"]] <- NULL
   options[["version"]] <- NULL


   if (!jaspBase::jaspResultsCalledFromJasp() && !is.null(data)) {
      jaspBase::storeDataSet(data)
   }

   optionsWithFormula <- c("ciSampleShowType")
   for (name in optionsWithFormula) {
      if ((name %in% optionsWithFormula) && inherits(options[[name]], "formula")) options[[name]] = jaspBase::jaspFormula(options[[name]], data)   }

   # Options not given in the call get their default from the form, which can depend on the other options.
   options <- options[names(options) %in% names(match.call())[-1L]]
   return(jaspBase::runWrappedAnalysis("jaspLearnStats", "LSTconfidenceIntervals", "LSTconfidenceIntervals.qml", options, version, TRUE))
}