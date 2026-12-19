# jaspLearnStats Changelog

> **HOW TO READ AND UPDATE THIS CHANGELOG:**
> 
> This document follows a modified [Keep a Changelog](https://keepachangelog.com/) format adapted for the R/JASP ecosystem. Releases are listed in reverse chronological order (newest first).
> As an example see [jaspModuleTemplate](https://github.com/jasp-stats/jaspModuleTemplate/blob/master/NEWS.md)
> * **Adding New Changes (For Contributors):** All new commits should be logged at the very top of the file under the `# jaspModuleTemplate (development version)` header. Place your bullet point under the appropriate category (`## Added`, `## Fixed`, etc.). 
> * **Issue References:** Please reference the relevant GitHub Issue (if any) at the end of your line (e.g., `([Issue #19](https://github.com/jasp-stats/jaspModuleTemplate/issues/19)`). 
> * **Format Categories:** >   * **Added:** New template features, QML examples, or build tools.
>   * **Changed:** Updates to default configurations, boilerplate code, or dependencies. 
>   * **Fixed:** Bug fixes in the build pipeline, R wrappers, or QML layouts.
>   * **Deprecated / Removed:** Outdated template components or legacy code.


---

# jaspLearnStats (development version)

## Fixed
* Effect Sizes: pass `testValue = NULL` to `jaspTTests::.descriptivesPlotsRainCloudFill()` to fix a crash when plotting delta rainclouds.
* Effect Sizes: fix swapped `P(X=1,Y=0)` and `P(X=0,Y=1)` cell heights and labels in Phi mosaic plots (population, simulation, and combined).
* Effect Sizes: fix the combined Rho population regression line intercept (`mu2 - slope * mu1` instead of `mu2`).
* Effect Sizes: replace plotmath `expression()` axis labels (`X`, `X[1]`, `X[2]`) with plain/Unicode strings (`X`, `X₁`, `X₂`) so interactive plot JSON serialization no longer fails with `No method asJSON S3 class: expression`.
* Normal and Binomial distribution examples: fix relative QML import path from `"../../../jaspDistributions"` to `"../../jaspDistributions"` for installed modules.
* Confidence Intervals: fix `treeTable` column `n` title (was `"Estimate"`) and 1-sample CI overtitle (was `"%s%% CI for Mean Difference"`, now `"%s%% CI for Mean"`).
* Descriptives: pass `dataset` instead of `data` (which resolved to `utils::data`) in `.descExplanation()`.
* Central Limit Theorem: compute standardized absolute skewness in Doane's bin-width formula (with guards for `n <= 2` and zero variance).
* Sample Variability: leave empty cells as `NULL` in `.arrangePlotMat()` so `jaspGraphs::ggMatrixPlot()` plotly conversion does not fail on odd plot counts (or even counts with a continuation tile).



---

# jaspModuleTemplate 0.2.0
## Added
* Added NEWS.md
* Added workflow to remind users to update their `NEWS.md`.
* Added workflow to auto-bump version when user does not do so.

---

# jaspModuleTemplate 0.1.0

## Added
* Initial examples to showcase JASP module development

## Changed
* Use best practices for checking input ([Issue #19](https://github.com/jasp-stats/jaspModuleTemplate/issues/19)).
* The main results table now defaults to displaying 95% Confidence Intervals for effect sizes.

## Fixed
* Remove deprecated dependencies from qml files ([Issue #14](https://github.com/jasp-stats/jaspModuleTemplate/issues/14)).
