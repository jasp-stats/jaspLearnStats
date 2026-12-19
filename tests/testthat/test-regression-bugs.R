test_that("LSeffectSizes delta raincloud renders and delta plots serialize to plotly JSON", {
  opts <- jaspTools::analysisOptions("LSeffectSizes")
  opts$effectSize <- "delta"
  opts$simulateData <- TRUE
  opts$plotDeltaRaincloud <- TRUE
  opts$setSeed <- TRUE
  opts$seed <- 1

  results <- jaspTools::runAnalysis("LSeffectSizes", NULL, opts)
  expect_equal(results[["status"]], "complete")

  figs <- results[["state"]][["figures"]]
  expect_true(length(figs) >= 3)
  for (nm in names(figs)) {
    obj <- figs[[nm]][["obj"]]
    json <- jaspGraphs:::convertGgplotToPlotly(obj, returnJSON = TRUE)
    expect_false(inherits(json, "try-error"), info = paste("Failed plotly conversion for", nm))
  }
})

test_that("LSeffectSizes phi mosaic geometry and labels match cell probabilities", {
  phi <- 0.4
  pX <- 0.3
  pY <- 0.7
  freq <- jaspLearnStats:::.tsPhi2Frequencies(phi = phi, pX = pX, pY = pY)
  expect_false(isTRUE(all.equal(freq$B, freq$C)))

  opts <- list(plotPhiMosaic = TRUE, plotPhiProportions = TRUE)

  # Population mosaic
  pPop <- jaspLearnStats:::.tsPhiMakePopulationPlot(phi = phi, pX = pX, pY = pY, options = opts)
  rectsPop <- pPop$data
  areasPop <- (rectsPop$x_stop - rectsPop$x_start) * (rectsPop$y_stop - rectsPop$y_start)
  names(areasPop) <- rectsPop$Outcome
  expect_equal(areasPop[["P(X=1,Y=1)"]], freq$A, tolerance = 1e-10)
  expect_equal(areasPop[["P(X=1,Y=0)"]], freq$B, tolerance = 1e-10)
  expect_equal(areasPop[["P(X=0,Y=1)"]], freq$C, tolerance = 1e-10)
  expect_equal(areasPop[["P(X=0,Y=0)"]], freq$D, tolerance = 1e-10)
  expect_true(all(rectsPop$y_start >= 0 & rectsPop$y_stop <= 1))

  textLayersPop <- Filter(function(l) inherits(l$geom, "GeomText"), pPop$layers)
  expect_length(textLayersPop, 1)
  labsPop <- textLayersPop[[1]]$data
  expect_equal(labsPop$label, round(c(freq$B, freq$A, freq$D, freq$C), 2))
  expect_equal(labsPop$x, (rectsPop$x_start + rectsPop$x_stop) / 2, tolerance = 1e-10)
  expect_equal(labsPop$y, (rectsPop$y_start + rectsPop$y_stop) / 2, tolerance = 1e-10)

  # Simulation mosaic
  simCounts <- c(A = 20, B = 10, C = 50, D = 20)
  simFreq <- as.list(simCounts / sum(simCounts))
  pSim <- jaspLearnStats:::.tsPhiMakeSimulationPlot(frequencies = simCounts, options = opts)
  rectsSim <- pSim$data
  areasSim <- (rectsSim$x_stop - rectsSim$x_start) * (rectsSim$y_stop - rectsSim$y_start)
  names(areasSim) <- rectsSim$Outcome
  expect_equal(areasSim[["P(X=1,Y=1)"]], simFreq$A, tolerance = 1e-10)
  expect_equal(areasSim[["P(X=1,Y=0)"]], simFreq$B, tolerance = 1e-10)
  expect_equal(areasSim[["P(X=0,Y=1)"]], simFreq$C, tolerance = 1e-10)
  expect_equal(areasSim[["P(X=0,Y=0)"]], simFreq$D, tolerance = 1e-10)

  textLayersSim <- Filter(function(l) inherits(l$geom, "GeomText"), pSim$layers)
  expect_length(textLayersSim, 1)
  labsSim <- textLayersSim[[1]]$data
  expect_equal(labsSim$label, round(c(simFreq$B, simFreq$A, simFreq$D, simFreq$C), 2))

  # Combined mosaic
  pComb <- jaspLearnStats:::.tsPhiMakeCombinedPlot(phi = phi, pX = pX, pY = pY, data = simCounts, options = opts)
  rectsS <- pComb$layers[[1]]$data
  rectsP <- pComb$layers[[2]]$data
  areasS <- (rectsS$x_stop - rectsS$x_start) * (rectsS$y_stop - rectsS$y_start)
  areasP <- (rectsP$x_stop - rectsP$x_start) * (rectsP$y_stop - rectsP$y_start)
  names(areasS) <- rectsS$Outcome
  names(areasP) <- rectsP$Outcome
  expect_equal(areasS[["P(X=1,Y=0)"]], simFreq$B, tolerance = 1e-10)
  expect_equal(areasS[["P(X=0,Y=1)"]], simFreq$C, tolerance = 1e-10)
  expect_equal(areasP[["P(X=1,Y=0)"]], freq$B, tolerance = 1e-10)
  expect_equal(areasP[["P(X=0,Y=1)"]], freq$C, tolerance = 1e-10)
})

test_that("LSeffectSizes rho combined plot uses correct regression intercept and serializes to plotly JSON", {
  mu1 <- 10
  mu2 <- 20
  sigma1 <- 2
  sigma2 <- 4
  rho <- 0.5
  slope <- rho * (sigma2 / sigma1)
  expectedIntercept <- mu2 - slope * mu1

  df <- data.frame(x = c(8, 10, 12), y = c(18, 20, 22))
  p <- jaspLearnStats:::.tsRhoMakeCombinedPlot(
    rho = rho, mu1 = mu1, mu2 = mu2, sigma1 = sigma1, sigma2 = sigma2,
    data = df, options = list(plotRhoRegression = TRUE)
  )

  ablineLayers <- Filter(function(l) inherits(l$geom, "GeomAbline"), p$layers)
  expect_length(ablineLayers, 1)
  expect_equal(ablineLayers[[1]]$data$slope, slope, tolerance = 1e-10)
  expect_equal(ablineLayers[[1]]$data$intercept, expectedIntercept, tolerance = 1e-10)

  json <- jaspGraphs:::convertGgplotToPlotly(p, returnJSON = TRUE)
  expect_false(inherits(json, "try-error"))
})

test_that("LSTconfidenceIntervals treeTable labels n and 1-sample CI correctly", {
  opts <- jaspTools::analysisOptions("LSTconfidenceIntervals")
  opts$treePlot <- TRUE
  opts$tableTreePlot <- TRUE
  opts$setSeed <- TRUE
  opts$seed <- 1

  results <- jaspTools::runAnalysis("LSTconfidenceIntervals", NULL, opts)
  expect_equal(results[["status"]], "complete")

  fields <- results[["results"]][["confidenceContainer"]][["collection"]][["confidenceContainer_containerTreePlot"]][["collection"]][["confidenceContainer_containerTreePlot_treeTable"]][["schema"]][["fields"]]
  fieldByName <- setNames(fields, vapply(fields, `[[`, character(1), "name"))
  expect_equal(fieldByName[["n"]][["title"]], "n")
  expect_equal(fieldByName[["lower"]][["overTitle"]], "95% CI for Mean")
  expect_equal(fieldByName[["upper"]][["overTitle"]], "95% CI for Mean")
})

test_that("LSTdescriptives visual explanations do not reference utils::data", {
  for (st in c("LSdescMean", "LSdescRange", "LSdescQR", "LSdescSD")) {
    opts <- jaspTools::analysisOptions("LSTdescriptives")
    opts$LSdescExplanation <- TRUE
    opts$LSdescStatistics <- st
    results <- jaspTools::runAnalysis("LSTdescriptives", NULL, opts)
    expect_equal(results[["status"]], "complete", info = paste("Failed for", st))
  }
})

test_that("LSTcentralLimitTheorem Doane bin width uses standardized absolute skewness", {
  opts <- list(cltBinWidthType = "doane")
  set.seed(1)
  x <- rnorm(100, mean = 0, sd = 1)
  expect_equal(
    jaspLearnStats:::.getBinWidth(x + 1000, opts),
    jaspLearnStats:::.getBinWidth(x, opts),
    tolerance = 1e-10
  )

  # Matches Wikipedia Doane's formula for skewed data (both signs)
  skewed <- c(1, 1, 1, 1, 2, 3, 10)
  n <- length(skewed)
  sigmaG1 <- sqrt((6 * (n - 2)) / ((n + 1) * (n + 3)))
  centered <- skewed - mean(skewed)
  g1 <- abs(mean(centered^3) / (mean(centered^2)^(3 / 2)))
  expected <- 1 + log2(n) + log2(1 + g1 / sigmaG1)
  expect_equal(jaspLearnStats:::.getBinWidth(skewed, opts), expected, tolerance = 1e-10)
  expect_equal(jaspLearnStats:::.getBinWidth(-skewed, opts), expected, tolerance = 1e-10)

  # Constant and tiny sample guards
  expect_equal(jaspLearnStats:::.getBinWidth(rep(100, 5), opts), 1 + log2(5), tolerance = 1e-10)
  expect_equal(jaspLearnStats:::.getBinWidth(c(1, 2), opts), 1)
  expect_equal(jaspLearnStats:::.getBinWidth(1, opts), 1)
})

test_that("LSTsampleVariability matrix plots convert cleanly to plotly for odd and even counts", {
  p1 <- ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(x, y)) +
    ggplot2::geom_point() +
    jaspGraphs::geom_rangeframe() +
    jaspGraphs::themeJaspRaw()

  for (n in 1:5) {
    for (tbc in c("", "... until Sample Nr. 10")) {
      pm <- jaspLearnStats:::.arrangePlotMat(rep(list(p1), n), tbc = tbc)
      mp <- jaspGraphs::ggMatrixPlot(pm)
      json <- jaspGraphs:::convertGgplotToPlotly(mp, returnJSON = TRUE)
      expect_false(inherits(json, "try-error"), info = sprintf("n=%d tbc=%s", n, tbc))
    }
  }
})

test_that("LSTnormDist and LSTbinomDist use ../../jaspDistributions relative QML import", {
  for (f in c("LSTnormDist.qml", "LSTbinomDist.qml")) {
    path <- system.file("qml", f, package = "jaspLearnStats")
    if (!nzchar(path))
      path <- testthat::test_path("..", "..", "inst", "qml", f)
    lines <- readLines(path)
    expect_true(any(grepl('^import "../../jaspDistributions"$', lines)), info = f)
    expect_false(any(grepl('../../../jaspDistributions', lines, fixed = TRUE)), info = f)
  }
})
