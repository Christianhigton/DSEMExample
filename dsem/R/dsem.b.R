# This file is a generated template, your changes will not be overwritten

dsemClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "dsemClass",
    inherit = dsemBase,
    private = list(
        .prepared = NULL,
        .fit = NULL,
        .fitInfo = NULL,
        .notes = character(0),
        .plotData = NULL,
        .posteriorData = NULL,
        .mermaidCode = NULL,
        .mermaidLibrary = NULL,
        .cache = NULL,
        .cacheHit = FALSE,
        .diagramModeUsed = "expanded",

        .run = function() {

            data <- self$data
            options <- self$options

            private$.notes <- character(0)
            private$.cacheHit <- FALSE
            private$.prepared <- NULL
            private$.fit <- NULL
            private$.fitInfo <- NULL
            private$.plotData <- NULL
            private$.posteriorData <- NULL
            private$.mermaidCode <- NULL

            private$.handleCacheReset()

            if (isTRUE(options$donotrun)) {
                private$.populatePausedState(data)
                return(invisible(NULL))
            }

            if (!requireNamespace("lavaan", quietly = TRUE))
                stop("The 'lavaan' package is required for the dsem module.")

            if (is.null(data) || nrow(data) == 0)
                stop("No data were supplied to the analysis.")

            if (is.null(options$id) || is.null(options$time))
                stop("Please select both an ID variable and a time variable.")

            if (length(options$vars) < 1)
                stop("Please select at least one dynamic variable.")

            cacheKey <- private$.buildCacheKey(data)

            if (isTRUE(options$useCache) &&
                    !is.null(private$.cache) &&
                    identical(private$.cache$key, cacheKey)) {

                prep <- private$.cache$prep
                fitInfo <- private$.cache$fitInfo
                private$.prepared <- prep
                private$.fitInfo <- fitInfo
                private$.fit <- fitInfo$fit
                private$.posteriorData <- private$.cache$posterior
                private$.mermaidCode <- private$.cache$mermaidCode
                private$.plotData <- private$.cache$plotData
                private$.diagramModeUsed <- private$.cache$diagramModeUsed
                private$.cacheHit <- TRUE
                private$.notes <- c(
                    private$.notes,
                    "Cached results were reused because the selected data and options were unchanged."
                )
            } else {
                prep <- private$.prepareData(data)
                fitInfo <- private$.fitModel(prep)

                private$.prepared <- prep
                private$.fitInfo <- fitInfo
                private$.fit <- fitInfo$fit
                private$.posteriorData <- fitInfo$posterior
                private$.mermaidCode <- private$.buildMermaidCode(prep, fitInfo)
                private$.plotData <- private$.buildPlotData(prep)

                if (isTRUE(options$useCache)) {
                    private$.cache <- list(
                        key = cacheKey,
                        prep = prep,
                        fitInfo = fitInfo,
                        posterior = private$.posteriorData,
                        mermaidCode = private$.mermaidCode,
                        plotData = private$.plotData,
                        diagramModeUsed = private$.diagramModeUsed
                    )
                }
            }

            self$results$branding$setVisible(FALSE)
            private$.populateSummary(private$.prepared, private$.fitInfo)
            private$.populateGuides(private$.prepared, private$.fitInfo, paused = FALSE)
            private$.populateFitMeasures(private$.prepared, private$.fitInfo)
            private$.populateEffectTables(private$.prepared, private$.fitInfo)
            private$.populateRandomIntercepts(private$.prepared)
            private$.populateThresholdSummary(private$.prepared)
            private$.populateMermaid(private$.prepared)

            self$results$modelSyntax$setContent(private$.fitInfo$modelSyntax)

            allNotes <- c(private$.notes, private$.fitInfo$notes)
            if (length(allNotes) == 0)
                allNotes <- "No additional notes."
            self$results$notes$setContent(paste(allNotes, collapse = "\n"))

            if (is.null(private$.posteriorData) || nrow(private$.posteriorData) == 0)
                self$results$posteriorPlot$setVisible(FALSE)

            if (!isTRUE(options$showMermaid))
                self$results$mermaidDiagram$setVisible(FALSE)
        },

        .handleCacheReset = function() {
            if (isTRUE(self$options$clearCache)) {
                private$.cache <- NULL
                private$.notes <- c(private$.notes, "The analysis cache was cleared for this run.")
            }
        },

        .populatePausedState = function(data) {
            options <- self$options

            self$results$branding$setVisible(FALSE)
            private$.populateGuides(NULL, NULL, paused = TRUE)

            summaryText <- paste(
                "Status: paused",
                "The 'Do not run' option is enabled.",
                "Use this when selecting variables or configuring a complex model so jamovi does not refit after each edit.",
                sep = "\n"
            )
            self$results$modelSummary$setContent(summaryText)

            nRows <- if (is.null(data)) 0L else nrow(data)
            self$results$fitMeasures$setRow(
                list(
                    backend = "paused",
                    modelType = private$.displayModelType(options$modelType),
                    nIds = NA_integer_,
                    nRows = nRows,
                    nTime = NA_integer_,
                    centering = ifelse(isTRUE(options$personMeanCenter), "on", "off"),
                    cache = ifelse(isTRUE(options$useCache), "enabled", "disabled"),
                    converged = "not run",
                    chi = NA_real_,
                    df = NA_integer_,
                    p = NA_real_,
                    cfi = NA_real_,
                    tli = NA_real_,
                    rmsea = NA_real_,
                    srmr = NA_real_,
                    aic = NA_real_,
                    bic = NA_real_
                ),
                rowNo = 1
            )

            self$results$modelSyntax$setContent(
                "Model syntax will be generated once 'Do not run' is unticked and the analysis is estimated."
            )
            self$results$notes$setContent(
                paste(c(private$.notes, "No model was estimated because the analysis is paused."), collapse = "\n")
            )
        },

        .prepareData = function(data) {
            options <- self$options

            dynOriginal <- unique(options$vars)
            covOriginal <- setdiff(unique(options$covariates), dynOriginal)
            tvOriginal <- setdiff(unique(options$tvPredictors), c(dynOriginal, covOriginal))

            selected <- unique(c(options$id, options$time, dynOriginal, covOriginal, tvOriginal))
            missingCols <- setdiff(selected, names(data))
            if (length(missingCols) > 0)
                stop("The following selected variables are missing from the data: ",
                     paste(missingCols, collapse = ", "))

            dat <- data[, selected, drop = FALSE]
            dat <- dat[!is.na(dat[[options$id]]) & !is.na(dat[[options$time]]), , drop = FALSE]

            if (nrow(dat) == 0)
                stop("No rows remained after removing cases with missing ID or time.")

            mapping <- data.frame(
                role = character(0),
                original = character(0),
                safe = character(0),
                stringsAsFactors = FALSE
            )

            safeId <- "id__"
            safeTime <- "time__"
            names(dat)[names(dat) == options$id] <- safeId
            names(dat)[names(dat) == options$time] <- safeTime

            mapping <- rbind(
                mapping,
                data.frame(role = "id", original = options$id, safe = safeId, stringsAsFactors = FALSE),
                data.frame(role = "time", original = options$time, safe = safeTime, stringsAsFactors = FALSE)
            )

            renameBlock <- function(varNames, prefix, role, dat, mapping) {
                if (length(varNames) == 0)
                    return(list(data = dat, mapping = mapping, safe = character(0)))

                safeNames <- paste0(prefix, seq_along(varNames))
                for (i in seq_along(varNames))
                    names(dat)[names(dat) == varNames[i]] <- safeNames[i]

                mapping <- rbind(
                    mapping,
                    data.frame(role = role, original = varNames, safe = safeNames, stringsAsFactors = FALSE)
                )

                list(data = dat, mapping = mapping, safe = safeNames)
            }

            outDyn <- renameBlock(dynOriginal, "dyn", "dynamic", dat, mapping)
            dat <- outDyn$data
            mapping <- outDyn$mapping

            outCov <- renameBlock(covOriginal, "cov", "covariate", dat, mapping)
            dat <- outCov$data
            mapping <- outCov$mapping

            outTv <- renameBlock(tvOriginal, "tvp", "tvpredictor", dat, mapping)
            dat <- outTv$data
            mapping <- outTv$mapping

            numericVars <- c(outDyn$safe, outCov$safe, outTv$safe)
            for (v in numericVars)
                dat[[v]] <- suppressWarnings(as.numeric(dat[[v]]))

            dat[[safeTime]] <- suppressWarnings(as.numeric(dat[[safeTime]]))
            if (all(is.na(dat[[safeTime]])))
                stop("The selected time variable could not be converted to numeric.")

            if (options$standardize && length(numericVars) > 0) {
                for (v in numericVars) {
                    sdev <- stats::sd(dat[[v]], na.rm = TRUE)
                    if (!is.na(sdev) && sdev > 0)
                        dat[[v]] <- as.numeric(scale(dat[[v]]))
                }
                private$.notes <- c(private$.notes, "Numeric variables were standardized before lag generation.")
            }

            ord <- order(dat[[safeId]], dat[[safeTime]])
            dat <- dat[ord, , drop = FALSE]
            rownames(dat) <- NULL

            dynMeans <- dat |>
                dplyr::group_by(.data[[safeId]]) |>
                dplyr::summarise(
                    dplyr::across(dplyr::all_of(outDyn$safe), ~ mean(.x, na.rm = TRUE), .names = "ri_{.col}"),
                    .groups = "drop"
                )

            dat <- dplyr::left_join(dat, dynMeans, by = safeId)
            for (v in outDyn$safe)
                dat[[paste0("wc_", v)]] <- dat[[v]] - dat[[paste0("ri_", v)]]

            if (length(outTv$safe) > 0) {
                tvMeans <- dat |>
                    dplyr::group_by(.data[[safeId]]) |>
                    dplyr::summarise(
                        dplyr::across(dplyr::all_of(outTv$safe), ~ mean(.x, na.rm = TRUE), .names = "mu_{.col}"),
                        .groups = "drop"
                    )
                dat <- dplyr::left_join(dat, tvMeans, by = safeId)
                for (v in outTv$safe)
                    dat[[paste0("wc_", v)]] <- dat[[v]] - dat[[paste0("mu_", v)]]
            }

            dat <- dat |>
                dplyr::group_by(.data[[safeId]]) |>
                dplyr::arrange(.data[[safeTime]], .by_group = TRUE) |>
                dplyr::mutate(timeTrend = .data[[safeTime]] - mean(.data[[safeTime]], na.rm = TRUE))

            positiveDiffs <- dat |>
                dplyr::mutate(timeDiff = .data[[safeTime]] - dplyr::lag(.data[[safeTime]])) |>
                dplyr::ungroup() |>
                dplyr::pull(timeDiff)
            positiveDiffs <- positiveDiffs[is.finite(positiveDiffs) & positiveDiffs > 0]
            baseInterval <- if (length(positiveDiffs) == 0) 1 else stats::median(positiveDiffs)
            tol <- max(1e-8, abs(baseInterval) * 1e-6)

            lagTargets <- c(
                outDyn$safe,
                if (length(outDyn$safe) > 0) paste0("wc_", outDyn$safe) else character(0),
                outTv$safe,
                if (length(outTv$safe) > 0) paste0("wc_", outTv$safe) else character(0)
            )

            for (lagNo in seq_len(options$nLags)) {
                gapName <- paste0("gap_l", lagNo)

                dat <- dat |>
                    dplyr::mutate(!!gapName := .data[[safeTime]] - dplyr::lag(.data[[safeTime]], n = lagNo))

                if (length(lagTargets) > 0) {
                    dat <- dat |>
                        dplyr::mutate(
                            dplyr::across(
                                dplyr::all_of(lagTargets),
                                ~ dplyr::lag(.x, n = lagNo),
                                .names = paste0("lag", lagNo, "_{.col}")
                            )
                        )
                }

                validGap <- dat[[gapName]] > 0

                if (!options$allowUnequalIntervals) {
                    expectedGap <- lagNo * baseInterval
                    validGap <- validGap & abs(dat[[gapName]] - expectedGap) <= tol
                } else {
                    validGap <- validGap & dat[[gapName]] <= options$maxInterval
                }

                lagCols <- paste0("lag", lagNo, "_", lagTargets)
                for (col in lagCols)
                    dat[[col]][!validGap] <- NA_real_

                if (isTRUE(options$tintervalAdjust) && isTRUE(options$allowUnequalIntervals) && length(lagCols) > 0) {
                    weight <- ifelse(
                        validGap & is.finite(dat[[gapName]]) & dat[[gapName]] > 0,
                        pmin(3, pmax(0.10, baseInterval / dat[[gapName]])),
                        NA_real_
                    )
                    for (col in lagCols)
                        dat[[col]] <- dat[[col]] * weight
                }
            }

            dat <- dplyr::ungroup(dat)

            if (isTRUE(options$tintervalAdjust) && !isTRUE(options$allowUnequalIntervals))
                private$.notes <- c(
                    private$.notes,
                    "Time-gap weighting was requested but ignored because equal-interval mode is active."
                )

            if (isTRUE(options$tintervalAdjust) && isTRUE(options$allowUnequalIntervals))
                private$.notes <- c(
                    private$.notes,
                    "Time-gap weighting was applied to lagged predictors as a teaching approximation to TINTERVAL-style adjustment."
                )

            idCounts <- dat |>
                dplyr::group_by(.data[[safeId]]) |>
                dplyr::summarise(nTime = dplyr::n_distinct(.data[[safeTime]]), .groups = "drop")

            timePoints <- sort(unique(dat[[safeTime]]))
            modelVars <- unique(c(
                outDyn$safe,
                paste0("wc_", outDyn$safe),
                outCov$safe,
                outTv$safe,
                paste0("wc_", outTv$safe),
                unlist(lapply(seq_len(options$nLags), function(lagNo) paste0("lag", lagNo, "_", lagTargets))),
                if (isTRUE(options$includeTrend)) "timeTrend" else character(0)
            ))

            if (options$missingMethod == "listwise")
                dat <- dat[stats::complete.cases(dat[, modelVars[modelVars %in% names(dat)], drop = FALSE]), , drop = FALSE]

            if (nrow(dat) < 10)
                stop("Too few usable rows remained after lag construction and missing-data handling.")

            candidateLagCols <- c(
                paste0("lag1_", outDyn$safe),
                paste0("lag1_wc_", outDyn$safe)
            )
            candidateLagCols <- candidateLagCols[candidateLagCols %in% names(dat)]
            if (length(candidateLagCols) > 0 && !any(stats::complete.cases(dat[, candidateLagCols, drop = FALSE])))
                stop("No valid lagged rows were found. Check the time ordering or interval settings.")

            list(
                data = dat,
                mapping = mapping,
                safeId = safeId,
                safeTime = safeTime,
                dynSafe = outDyn$safe,
                covSafe = outCov$safe,
                tvSafe = outTv$safe,
                nIds = dplyr::n_distinct(dat[[safeId]]),
                nRows = nrow(dat),
                timePoints = timePoints,
                baseInterval = baseInterval,
                modelVars = modelVars,
                riSummary = dynMeans,
                medianTimePerId = stats::median(idCounts$nTime),
                timeRangePerId = range(idCounts$nTime)
            )
        },

        .fitModel = function(prep) {
            options <- self$options
            notes <- character(0)
            profile <- private$.modelProfile(prep)
            notes <- c(notes, profile$notes)
            modelSyntax <- private$.buildModelSyntax(prep, profile)
            modelData <- prep$data

            wantBayes <- identical(options$estimator, "bayesian") ||
                identical(options$missingMethod, "bayesian") ||
                identical(options$estimator, "auto")

            canBayes <- requireNamespace("blavaan", quietly = TRUE)
            useBayes <- wantBayes && canBayes && !identical(options$estimator, "ml")

            if (wantBayes && !canBayes)
                notes <- c(notes, "Package 'blavaan' is not installed. Falling back to lavaan maximum likelihood.")

            fit <- NULL
            backend <- "lavaan"

            if (useBayes) {
                backend <- "blavaan"
                fit <- tryCatch(
                    blavaan::bsem(
                        model = modelSyntax,
                        data = modelData,
                        burnin = options$burnin,
                        sample = max(100, options$iterations - options$burnin),
                        n.chains = 2,
                        meanstructure = TRUE,
                        fixed.x = FALSE
                    ),
                    error = function(e) e
                )

                if (inherits(fit, "error")) {
                    notes <- c(notes, paste0("Bayesian estimation failed and lavaan fallback was used: ", fit$message))
                    useBayes <- FALSE
                    backend <- "lavaan"
                }
            }

            if (!useBayes) {
                missingArg <- if (identical(options$missingMethod, "listwise")) "listwise" else "fiml"
                fit <- tryCatch(
                    lavaan::sem(
                        model = modelSyntax,
                        data = modelData,
                        estimator = "MLR",
                        meanstructure = TRUE,
                        fixed.x = FALSE,
                        cluster = prep$safeId,
                        missing = missingArg
                    ),
                    error = function(e) e
                )
            }

            if (inherits(fit, "error"))
                stop("The dynamic model could not be estimated: ", fit$message)

            pe <- tryCatch(lavaan::parameterEstimates(fit, ci = TRUE, standardized = TRUE), error = function(e) NULL)
            if (is.null(pe))
                stop("Unable to extract model estimates from the fitted model.")

            list(
                fit = fit,
                backend = backend,
                bayesian = useBayes,
                pe = pe,
                fitMeasures = private$.safeFitMeasures(fit),
                modelSyntax = modelSyntax,
                posterior = private$.extractPosteriorData(fit),
                notes = notes,
                converged = tryCatch(lavaan::lavInspect(fit, "converged"), error = function(e) NA),
                profile = profile
            )
        },

        .modelProfile = function(prep) {
            options <- self$options
            notes <- character(0)
            modelType <- options$modelType
            effectiveLags <- options$nLags
            useCentered <- isTRUE(options$personMeanCenter)
            includeCross <- modelType %in% c("riClpm", "clpm", "mlvar")
            includeResidualCov <- isTRUE(options$contemporaneousEffects)

            if (identical(modelType, "riClpm") && !useCentered) {
                useCentered <- TRUE
                notes <- c(notes, "RI-CLPM mode requires within-person centering, so within/between decomposition was turned on automatically.")
            }

            if (identical(modelType, "ar1") && options$nLags > 1) {
                effectiveLags <- 1L
                notes <- c(notes, "AR(1) mode uses only one lag even if a larger lag count was requested.")
            }

            if (identical(modelType, "mlvar") && !includeResidualCov) {
                includeResidualCov <- TRUE
                notes <- c(notes, "Multilevel VAR template mode turned same-time residual covariances on automatically.")
            }

            if (!includeCross)
                notes <- c(notes, "Cross-lagged paths are omitted in the selected autoregressive template.")

            dynTerms <- stats::setNames(
                if (useCentered) paste0("wc_", prep$dynSafe) else prep$dynSafe,
                prep$dynSafe
            )
            tvTerms <- stats::setNames(
                if (useCentered) paste0("wc_", prep$tvSafe) else prep$tvSafe,
                prep$tvSafe
            )

            list(
                modelType = modelType,
                effectiveLags = effectiveLags,
                useCentered = useCentered,
                includeCross = includeCross,
                includeResidualCov = includeResidualCov,
                dynTerms = dynTerms,
                tvTerms = tvTerms,
                notes = notes
            )
        },

        .buildModelSyntax = function(prep, profile) {
            lines <- character(0)

            for (outcome in prep$dynSafe) {
                outcomeTerm <- profile$dynTerms[[outcome]]
                rhs <- character(0)
                for (lagNo in seq_len(profile$effectiveLags)) {
                    rhs <- c(rhs, sprintf("ar_%s_l%d*lag%d_%s", outcome, lagNo, lagNo, outcomeTerm))

                    if (isTRUE(profile$includeCross)) {
                        for (predictor in setdiff(prep$dynSafe, outcome)) {
                            predictorTerm <- profile$dynTerms[[predictor]]
                            rhs <- c(rhs, sprintf("cl_%s_to_%s_l%d*lag%d_%s", predictor, outcome, lagNo, lagNo, predictorTerm))
                        }
                    }
                }
                for (tv in prep$tvSafe) {
                    tvTerm <- profile$tvTerms[[tv]]
                    rhs <- c(rhs, sprintf("tv_%s_to_%s*%s", tv, outcome, tvTerm))
                }
                for (cov in prep$covSafe)
                    rhs <- c(rhs, sprintf("cov_%s_to_%s*%s", cov, outcome, cov))
                if (isTRUE(self$options$includeTrend))
                    rhs <- c(rhs, sprintf("trend_%s*timeTrend", outcome))

                lines <- c(lines, sprintf("%s ~ %s", outcomeTerm, paste(rhs, collapse = " + ")))
            }

            if (isTRUE(profile$includeResidualCov) && length(prep$dynSafe) > 1) {
                comb <- utils::combn(prep$dynSafe, 2)
                for (i in seq_len(ncol(comb))) {
                    left <- profile$dynTerms[[comb[1, i]]]
                    right <- profile$dynTerms[[comb[2, i]]]
                    lines <- c(lines, sprintf("%s ~~ %s", left, right))
                }
            }

            paste(lines, collapse = "\n")
        },

        .safeFitMeasures = function(fit) {
            needed <- c("chisq", "df", "pvalue", "cfi", "tli", "rmsea", "srmr", "aic", "bic")
            vals <- tryCatch(
                lavaan::fitMeasures(fit, needed),
                error = function(e) stats::setNames(as.list(rep(NA_real_, length(needed))), needed)
            )
            as.list(vals)
        },

        .populateBranding = function(prep = NULL, fitInfo = NULL, paused = FALSE) {
            statusText <- if (isTRUE(paused)) "Paused for editing" else "Ready for estimation and teaching"
            statusColor <- if (isTRUE(paused)) "#9a3412" else "#14532d"
            statusBg <- if (isTRUE(paused)) "#ffedd5" else "#dcfce7"

            html <- paste0(
                "<div style='border:1px solid #d4d4d8;border-radius:14px;padding:16px 18px;",
                "background:linear-gradient(135deg,#f8fafc 0%,#eef2ff 100%);'>",
                "<div style='display:flex;gap:16px;align-items:center;flex-wrap:wrap;'>",
                private$.logoMarkup(),
                "<div style='flex:1 1 320px;'>",
                "<div style='font-size:22px;font-weight:700;color:#111827;'>JDSEM</div>",
                "<div style='font-size:14px;color:#374151;margin-top:4px;'>Dynamic structural equation modelling in jamovi for intensive longitudinal teaching examples.</div>",
                "<div style='margin-top:10px;display:inline-block;padding:6px 10px;border-radius:999px;",
                "background:", statusBg, ";color:", statusColor, ";font-size:12px;font-weight:600;'>",
                private$.escapeHtml(statusText),
                "</div>",
                "</div></div></div>"
            )

            self$results$branding$setContent(html)
        },

        .populateGuides = function(prep = NULL, fitInfo = NULL, paused = FALSE) {
            self$results$optionGuide$setContent(private$.buildOptionGuideHtml(prep, fitInfo, paused))
            self$results$outputGuide$setContent(private$.buildOutputGuideHtml(prep, fitInfo, paused))
            self$results$reportingExample$setContent(private$.buildReportingExample(prep, fitInfo, paused))
        },

        .populateSummary = function(prep, fitInfo) {
            profile <- fitInfo$profile
            estimatorText <- if (fitInfo$bayesian) "Bayesian blavaan" else "lavaan MLR"
            unequalText <- if (isTRUE(self$options$allowUnequalIntervals)) {
                paste0("unequal intervals allowed up to a gap of ", self$options$maxInterval)
            } else {
                paste0("equal interval mode using a base interval of ", round(prep$baseInterval, 3))
            }

            if (isTRUE(self$options$tintervalAdjust) && isTRUE(self$options$allowUnequalIntervals))
                unequalText <- paste0(unequalText, "; lagged predictors were time-gap weighted")

            summaryText <- paste(
                paste0("Engine: ", estimatorText),
                paste0("Model type: ", private$.displayModelType(profile$modelType)),
                paste0("Participant IDs: ", prep$nIds),
                paste0("Rows used for estimation: ", prep$nRows),
                paste0("Unique time points: ", length(prep$timePoints)),
                paste0(
                    "Observed time points per participant: median=",
                    round(prep$medianTimePerId, 1),
                    ", range=",
                    paste(prep$timeRangePerId, collapse = " to ")
                ),
                paste0("Dynamic variables: ", paste(private$.originalNames(prep$mapping, prep$dynSafe), collapse = ", ")),
                paste0("Effective lag order: ", profile$effectiveLags),
                paste0("Within/between decomposition: ", ifelse(profile$useCentered, "on", "off")),
                paste0("Cross-lagged paths: ", ifelse(profile$includeCross, "on", "off")),
                paste0("Same-time residual covariances: ", ifelse(profile$includeResidualCov, "on", "off")),
                paste0("Time handling: ", unequalText),
                paste0("Missing data method: ", self$options$missingMethod),
                paste0("Cache: ", ifelse(private$.cacheHit, "reused cached results", "fresh estimation")),
                sep = "\n"
            )

            self$results$modelSummary$setContent(summaryText)
        },

        .populateFitMeasures = function(prep, fitInfo) {
            self$results$fitMeasures$setRow(
                list(
                    backend = fitInfo$backend,
                    modelType = private$.displayModelType(fitInfo$profile$modelType),
                    nIds = prep$nIds,
                    nRows = prep$nRows,
                    nTime = length(prep$timePoints),
                    centering = ifelse(fitInfo$profile$useCentered, "on", "off"),
                    cache = ifelse(private$.cacheHit, "reused", "fresh"),
                    converged = ifelse(isTRUE(fitInfo$converged), "yes", "no"),
                    chi = private$.numOrNA(fitInfo$fitMeasures$chisq),
                    df = private$.intOrNA(fitInfo$fitMeasures$df),
                    p = private$.numOrNA(fitInfo$fitMeasures$pvalue),
                    cfi = private$.numOrNA(fitInfo$fitMeasures$cfi),
                    tli = private$.numOrNA(fitInfo$fitMeasures$tli),
                    rmsea = private$.numOrNA(fitInfo$fitMeasures$rmsea),
                    srmr = private$.numOrNA(fitInfo$fitMeasures$srmr),
                    aic = private$.numOrNA(fitInfo$fitMeasures$aic),
                    bic = private$.numOrNA(fitInfo$fitMeasures$bic)
                ),
                rowNo = 1
            )
        },

        .populateEffectTables = function(prep, fitInfo) {
            pe <- fitInfo$pe
            if (!"label" %in% names(pe))
                pe$label <- NA_character_
            if (!"ci.lower" %in% names(pe))
                pe$ci.lower <- NA_real_
            if (!"ci.upper" %in% names(pe))
                pe$ci.upper <- NA_real_
            if (!"pvalue" %in% names(pe))
                pe$pvalue <- NA_real_
            if (!"std.all" %in% names(pe))
                pe$std.all <- NA_real_

            arRows <- pe[grepl("^ar_", pe$label), , drop = FALSE]
            clRows <- pe[grepl("^cl_", pe$label), , drop = FALSE]
            exRows <- pe[grepl("^(tv_|cov_|trend_)", pe$label), , drop = FALSE]

            if (nrow(arRows) > 0) {
                for (i in seq_len(nrow(arRows))) {
                    parsed <- private$.parseArLabel(arRows$label[i])
                    self$results$effects$autoregressive$addRow(
                        rowKey = arRows$label[i],
                        values = list(
                            outcome = private$.labelFromSafe(prep$mapping, parsed$outcome),
                            lag = parsed$lag,
                            est = private$.numOrNA(arRows$est[i]),
                            se = private$.numOrNA(arRows$se[i]),
                            lower = private$.numOrNA(arRows$ci.lower[i]),
                            upper = private$.numOrNA(arRows$ci.upper[i]),
                            p = private$.numOrNA(arRows$pvalue[i]),
                            std = private$.numOrNA(arRows$std.all[i])
                        )
                    )
                }
            }

            if (nrow(clRows) > 0) {
                for (i in seq_len(nrow(clRows))) {
                    parsed <- private$.parseClLabel(clRows$label[i])
                    self$results$effects$crossLagged$addRow(
                        rowKey = clRows$label[i],
                        values = list(
                            predictor = private$.labelFromSafe(prep$mapping, parsed$predictor),
                            outcome = private$.labelFromSafe(prep$mapping, parsed$outcome),
                            lag = parsed$lag,
                            est = private$.numOrNA(clRows$est[i]),
                            se = private$.numOrNA(clRows$se[i]),
                            lower = private$.numOrNA(clRows$ci.lower[i]),
                            upper = private$.numOrNA(clRows$ci.upper[i]),
                            p = private$.numOrNA(clRows$pvalue[i]),
                            std = private$.numOrNA(clRows$std.all[i])
                        )
                    )
                }
            }

            if (nrow(exRows) > 0) {
                for (i in seq_len(nrow(exRows))) {
                    label <- exRows$label[i]
                    if (startsWith(label, "trend_")) {
                        predType <- "trend"
                        predictor <- "timeTrend"
                        safeOutcome <- sub("^trend_", "", label)
                    } else {
                        typeBits <- strsplit(label, "_to_")[[1]]
                        leftBits <- strsplit(typeBits[1], "_")[[1]]
                        predType <- if (leftBits[1] == "tv") "time-varying" else "covariate"
                        safePredictor <- paste(leftBits[2:length(leftBits)], collapse = "_")
                        predictor <- private$.labelFromSafe(prep$mapping, safePredictor)
                        safeOutcome <- typeBits[2]
                    }

                    self$results$effects$exogenous$addRow(
                        rowKey = label,
                        values = list(
                            predictorType = predType,
                            predictor = predictor,
                            outcome = private$.labelFromSafe(prep$mapping, safeOutcome),
                            est = private$.numOrNA(exRows$est[i]),
                            se = private$.numOrNA(exRows$se[i]),
                            lower = private$.numOrNA(exRows$ci.lower[i]),
                            upper = private$.numOrNA(exRows$ci.upper[i]),
                            p = private$.numOrNA(exRows$pvalue[i]),
                            std = private$.numOrNA(exRows$std.all[i])
                        )
                    )
                }
            }
        },

        .populateRandomIntercepts = function(prep) {
            for (safeVar in prep$dynSafe) {
                riVec <- prep$riSummary[[paste0("ri_", safeVar)]]
                self$results$effects$randomIntercepts$addRow(
                    rowKey = safeVar,
                    values = list(
                        variable = private$.labelFromSafe(prep$mapping, safeVar),
                        mean = private$.numOrNA(mean(riVec, na.rm = TRUE)),
                        variance = private$.numOrNA(stats::var(riVec, na.rm = TRUE)),
                        sd = private$.numOrNA(stats::sd(riVec, na.rm = TRUE))
                    )
                )
            }
        },

        .populateThresholdSummary = function(prep) {
            if (!isTRUE(self$options$thresholdStates))
                return(invisible(NULL))

            thresholdCut <- self$options$thresholdCut
            dat <- prep$data

            for (safeVar in prep$dynSafe) {
                wcName <- paste0("wc_", safeVar)
                lagName <- paste0("lag1_", wcName)
                if (!all(c(wcName, lagName) %in% names(dat)))
                    next

                zVals <- as.numeric(scale(dat[[wcName]]))
                zLag <- as.numeric(scale(dat[[lagName]]))
                highNow <- zVals >= thresholdCut
                highLag <- zLag >= thresholdCut

                denom <- sum(highLag, na.rm = TRUE)
                highToHigh <- if (denom == 0) NA_real_ else mean(highNow[highLag], na.rm = TRUE)

                self$results$effects$thresholdSummary$addRow(
                    rowKey = safeVar,
                    values = list(
                        variable = private$.labelFromSafe(prep$mapping, safeVar),
                        highStateProp = private$.numOrNA(mean(highNow, na.rm = TRUE)),
                        highToHighProp = private$.numOrNA(highToHigh)
                    )
                )
            }
        },

        .populateMermaid = function(prep) {
            if (!isTRUE(self$options$showMermaid))
                return(invisible(NULL))

            code <- private$.mermaidCode
            mermaidJs <- private$.loadMermaidLibrary()
            if (is.null(code) || !nzchar(code)) {
                self$results$mermaidDiagram$setContent("<p>No Mermaid diagram could be generated.</p>")
                self$results$mermaidCode$setContent("No Mermaid diagram could be generated.")
                return(invisible(NULL))
            }

            scriptBlock <- if (!is.null(mermaidJs) && nzchar(mermaidJs)) {
                paste0("<script>", mermaidJs, "</script>")
            } else {
                private$.notes <- c(
                    private$.notes,
                    "Bundled Mermaid library not found; using the jsDelivr CDN for diagram rendering."
                )
                "<script src='https://cdn.jsdelivr.net/npm/mermaid@10/dist/mermaid.min.js'></script>"
            }

            html <- paste0(
                "<div style='overflow-x:auto;'>",
                "<div style='font-size:12px;color:#4b5563;margin-bottom:8px;'>Diagram mode: ",
                private$.escapeHtml(private$.diagramModeUsed),
                "</div>",
                "<div class='mermaid'>", private$.escapeHtml(code), "</div>",
                "<details style='margin-top:12px;'><summary>Raw Mermaid code</summary><pre>",
                private$.escapeHtml(code),
                "</pre></details>",
                scriptBlock,
                "<script>",
                "if (window.mermaid) {",
                "  mermaid.initialize({ startOnLoad: true, securityLevel: 'loose', theme: 'neutral' });",
                "  mermaid.init(undefined, document.querySelectorAll('.mermaid'));",
                "}",
                "</script>",
                "</div>"
            )

            self$results$mermaidDiagram$setContent(html)
            self$results$mermaidCode$setContent(code)
        },

        .buildMermaidCode = function(prep, fitInfo) {
            pe <- fitInfo$pe
            labelToStd <- stats::setNames(pe$std.all, pe$label)
            dynLabels <- private$.originalNames(prep$mapping, prep$dynSafe)
            names(dynLabels) <- prep$dynSafe
            requestedMode <- self$options$diagramStyle
            timeLabels <- prep$timePoints

            if (identical(requestedMode, "expanded") && length(timeLabels) > 40) {
                private$.diagramModeUsed <- "simplified"
                private$.notes <- c(
                    private$.notes,
                    "Expanded Mermaid output was simplified automatically because the dataset contains more than 40 time points."
                )
            } else if (identical(requestedMode, "simplified")) {
                private$.diagramModeUsed <- "simplified"
            } else if (identical(requestedMode, "auto") && length(timeLabels) > 12) {
                private$.diagramModeUsed <- "simplified"
            } else {
                private$.diagramModeUsed <- "expanded"
            }

            nodeId <- function(safeVar, timeValue) {
                paste0(
                    gsub("[^A-Za-z0-9_]", "_", safeVar),
                    "_t_",
                    gsub("[^A-Za-z0-9_]", "_", as.character(timeValue))
                )
            }

            fmt <- function(x, lagNo = NULL) {
                lagTag <- if (!is.null(lagNo) && lagNo > 1) paste0("L", lagNo, " ") else ""
                if (is.na(x))
                    return(paste0(lagTag, "beta=NA"))
                paste0(lagTag, "beta=", format(round(x, 3), nsmall = 3))
            }

            if (identical(private$.diagramModeUsed, "simplified")) {
                lines <- c("graph LR", "  subgraph T0[Time t]")
                for (safeVar in prep$dynSafe)
                    lines <- c(lines, sprintf("    %s_t[%s t]", safeVar, dynLabels[[safeVar]]))
                lines <- c(lines, "  end", "  subgraph T1[Time t1]")
                for (safeVar in prep$dynSafe)
                    lines <- c(lines, sprintf("    %s_t1[%s t+1]", safeVar, dynLabels[[safeVar]]))
                lines <- c(lines, "  end")

                for (outcome in prep$dynSafe) {
                    for (lagNo in seq_len(fitInfo$profile$effectiveLags)) {
                        arLabel <- sprintf("ar_%s_l%d", outcome, lagNo)
                        lines <- c(
                            lines,
                            sprintf(
                                "  %s_t -->|%s| %s_t1",
                                outcome,
                                fmt(labelToStd[[arLabel]], lagNo),
                                outcome
                            )
                        )

                        if (isTRUE(fitInfo$profile$includeCross)) {
                            for (predictor in setdiff(prep$dynSafe, outcome)) {
                                clLabel <- sprintf("cl_%s_to_%s_l%d", predictor, outcome, lagNo)
                                lines <- c(
                                    lines,
                                    sprintf(
                                        "  %s_t -->|%s| %s_t1",
                                        predictor,
                                        fmt(labelToStd[[clLabel]], lagNo),
                                        outcome
                                    )
                                )
                            }
                        }
                    }
                }

                return(paste(lines, collapse = "\n"))
            }

            lines <- c("graph LR")

            for (safeVar in prep$dynSafe) {
                for (tm in timeLabels)
                    lines <- c(lines, sprintf("  %s[%s t=%s]", nodeId(safeVar, tm), dynLabels[[safeVar]], tm))
            }

            if (length(timeLabels) > 1) {
                for (lagNo in seq_len(fitInfo$profile$effectiveLags)) {
                    if (length(timeLabels) <= lagNo)
                        next

                    for (i in seq_len(length(timeLabels) - lagNo)) {
                        fromTime <- timeLabels[i]
                        toTime <- timeLabels[i + lagNo]

                        for (outcome in prep$dynSafe) {
                            arLabel <- sprintf("ar_%s_l%d", outcome, lagNo)
                            lines <- c(
                                lines,
                                sprintf(
                                    "  %s -->|%s| %s",
                                    nodeId(outcome, fromTime),
                                    fmt(labelToStd[[arLabel]], lagNo),
                                    nodeId(outcome, toTime)
                                )
                            )

                            if (isTRUE(fitInfo$profile$includeCross)) {
                                for (predictor in setdiff(prep$dynSafe, outcome)) {
                                    clLabel <- sprintf("cl_%s_to_%s_l%d", predictor, outcome, lagNo)
                                    lines <- c(
                                        lines,
                                        sprintf(
                                            "  %s -->|%s| %s",
                                            nodeId(predictor, fromTime),
                                            fmt(labelToStd[[clLabel]], lagNo),
                                            nodeId(outcome, toTime)
                                        )
                                    )
                                }
                            }
                        }
                    }
                }
            }

            paste(lines, collapse = "\n")
        },

        .buildPlotData = function(prep) {
            dat <- prep$data
            dynSafe <- prep$dynSafe
            timeCol <- prep$safeTime

            plotBase <- dat |>
                dplyr::group_by(.data[[timeCol]]) |>
                dplyr::summarise(
                    dplyr::across(dplyr::all_of(dynSafe), ~ mean(.x, na.rm = TRUE)),
                    .groups = "drop"
                )

            stacked <- utils::stack(plotBase[dynSafe])
            names(stacked) <- c("value", "variable")
            stacked$time <- rep(plotBase[[timeCol]], times = length(dynSafe))
            stacked$variable <- private$.labelFromSafe(prep$mapping, as.character(stacked$variable))
            stacked <- stacked[is.finite(stacked$value) & !is.na(stacked$time), , drop = FALSE]
            rownames(stacked) <- NULL
            stacked
        },

        .extractPosteriorData = function(fit) {
            if (!isTRUE(self$options$showPosterior))
                return(NULL)
            if (!requireNamespace("blavaan", quietly = TRUE))
                return(NULL)
            if (!inherits(fit, "blavaan"))
                return(NULL)

            mcmc <- tryCatch(blavaan::blavInspect(fit, "mcmc"), error = function(e) NULL)
            if (is.null(mcmc))
                return(NULL)

            mat <- tryCatch(as.matrix(mcmc), error = function(e) NULL)
            if (is.null(mat) || is.null(colnames(mat)))
                return(NULL)

            keep <- grep("^(ar_|cl_)", colnames(mat), value = TRUE)
            if (length(keep) == 0)
                return(NULL)

            keep <- keep[seq_len(min(4, length(keep)))]
            do.call(
                rbind,
                lapply(
                    keep,
                    function(k) data.frame(parameter = k, value = mat[, k], stringsAsFactors = FALSE)
                )
            )
        },

        .plotTimeSeries = function(image, ggtheme, theme, ...) {
            if (is.null(private$.plotData) || nrow(private$.plotData) == 0) {
                image$setError("No time series data are available for plotting.")
                return(FALSE)
            }

            palette <- c(
                "#1d4ed8", "#b91c1c", "#047857", "#7c3aed",
                "#ea580c", "#0f766e", "#be123c", "#4338ca"
            )

            plot <- ggplot2::ggplot(
                private$.plotData,
                ggplot2::aes(x = .data$time, y = .data$value, color = .data$variable)
            ) +
                ggplot2::geom_line(linewidth = 1.05, alpha = 0.95) +
                ggplot2::geom_point(size = 2.0, alpha = 0.95) +
                ggplot2::scale_color_manual(
                    values = rep(palette, length.out = length(unique(private$.plotData$variable)))
                ) +
                ggplot2::labs(x = "Time", y = "Observed mean", color = "Variable")

            plot <- private$.addPlotComponent(plot, theme)
            plot <- private$.addPlotComponent(plot, ggtheme)
            plot <- plot +
                ggplot2::theme_minimal(base_size = 12) +
                ggplot2::theme(
                    panel.background = ggplot2::element_rect(fill = "white", color = NA),
                    plot.background = ggplot2::element_rect(fill = "white", color = NA),
                    panel.grid.major = ggplot2::element_line(color = "#d1d5db", linewidth = 0.35),
                    panel.grid.minor = ggplot2::element_blank(),
                    axis.text = ggplot2::element_text(color = "#111827"),
                    axis.title = ggplot2::element_text(color = "#111827"),
                    legend.text = ggplot2::element_text(color = "#111827"),
                    legend.title = ggplot2::element_text(color = "#111827"),
                    legend.background = ggplot2::element_rect(fill = "white", color = "#d1d5db")
                )

            image$setState(plot)
            TRUE
        },

        .plotPosterior = function(image, ggtheme, theme, ...) {
            if (is.null(private$.posteriorData) || nrow(private$.posteriorData) == 0) {
                image$setError("Posterior draws are only available when blavaan is installed and Bayesian estimation is used.")
                return(FALSE)
            }

            plot <- ggplot2::ggplot(
                private$.posteriorData,
                ggplot2::aes(x = .data$value, color = .data$parameter, fill = .data$parameter)
            ) +
                ggplot2::geom_density(alpha = 0.15) +
                ggplot2::labs(x = "Posterior draw", y = "Density", color = "Parameter", fill = "Parameter")

            plot <- private$.addPlotComponent(plot, theme)
            plot <- private$.addPlotComponent(plot, ggtheme)

            image$setState(plot)
            TRUE
        },

        .buildOptionGuideHtml = function(prep, fitInfo, paused) {
            options <- self$options
            modelText <- private$.displayModelType(options$modelType)
            dynText <- if (length(options$vars) == 0) "none selected" else paste(options$vars, collapse = ", ")
            covText <- if (length(options$covariates) == 0) "none selected" else paste(options$covariates, collapse = ", ")
            tvText <- if (length(options$tvPredictors) == 0) "none selected" else paste(options$tvPredictors, collapse = ", ")
            statusText <- if (isTRUE(paused)) {
                "paused; the current options were stored but estimation was not run"
            } else if (isTRUE(private$.cacheHit)) {
                "estimated using cached results from the same specification"
            } else {
                "estimated from the current specification"
            }

            paste0(
                "<details open><summary><strong>What the main options do</strong></summary>",
                "<div style='margin-top:10px;'>",
                private$.htmlCallout(
                    "Variable boxes",
                    "Put <strong>Participant ID</strong> in the person identifier box, <strong>Time Variable</strong> in the numeric day or wave box, and the repeated outcomes of interest in <strong>Dynamic Variables</strong>. Use <strong>Time-Invariant Covariates</strong> for stable person-level predictors such as age, and <strong>Time-Varying Predictors</strong> for changing predictors such as stress or sleep that should predict the dynamic outcomes without becoming full lagged outcomes themselves.",
                    "#f8fafc",
                    "#475569"
                ),
                private$.htmlCallout(
                    "Run control",
                    "Use <strong>Do not run</strong> while setting up the model; it prevents the next fit from starting, but it is <strong>not</strong> a stop button for a model that is already running. Turn on <strong>Reuse Cached Results</strong> to avoid refitting the same specification repeatedly. Use <strong>Clear Cache</strong> when you want to force a fresh fit.",
                    "#eef2ff",
                    "#6366f1"
                ),
                private$.htmlCallout(
                    "Model templates",
                    "AR(1) keeps only one self-lag. AR(p) keeps self-lags up to the selected lag order. CLPM adds cross-lagged paths between the selected dynamic variables. RI-CLPM turns within/between decomposition on automatically so lagged paths are interpreted at the within-person level. Multilevel VAR keeps the same teaching engine but forces same-time residual covariances on.",
                    "#ecfeff",
                    "#0891b2"
                ),
                "<details><summary><strong>Model type examples</strong></summary>",
                "<div style='margin-top:10px;'><ul>",
                "<li><strong>Random-intercept cross-lagged model:</strong> use this when you want the best first general-purpose teaching model for repeated mental-health or behavior data. It separates stable between-person differences from within-person lagged effects.</li>",
                "<li><strong>Cross-lagged panel model:</strong> use this when you want lagged and cross-lagged paths but do not want the within/between decomposition layer.</li>",
                "<li><strong>AR(1) model:</strong> use this when each variable should only predict itself one occasion later, with no cross-lagged effects.</li>",
                "<li><strong>AR(p) model:</strong> use this when you want self-lags only, but across more than one lag order such as lag 1 and lag 2.</li>",
                "<li><strong>Multilevel VAR template:</strong> use this when you want a denser dynamic system with cross-lagged paths and same-time residual associations among the selected dynamic variables.</li>",
                "<li><strong>Rule of thumb:</strong> if you are unsure, start with the random-intercept cross-lagged model.</li>",
                "</ul></div></details>",
                private$.htmlCallout(
                    "Estimation and missing data",
                    "<strong>Auto</strong> prefers <code>blavaan</code> and otherwise falls back to <code>lavaan</code>. <strong>Bayesian</strong> uses <code>blavaan</code> directly. <strong>Maximum likelihood</strong> uses <code>lavaan</code>. For missing data, <strong>FIML</strong> is usually the best first choice under ML, <strong>Listwise</strong> removes incomplete rows, and <strong>Bayesian</strong> is intended for Bayesian fitting.",
                    "#fff7ed",
                    "#c2410c"
                ),
                private$.htmlCallout(
                    "Time handling",
                    "Allow unequal intervals when assessments are irregular. <strong>Maximum Time Gap</strong> removes lagged links that jump across gaps larger than the chosen threshold. <strong>Apply Time-Gap Weighting</strong> uses a simple teaching approximation so larger gaps weaken lagged predictors relative to the base interval. <strong>Include Linear Time Trend</strong> adds a centered time trend predictor.",
                    "#f0fdf4",
                    "#16a34a"
                ),
                private$.htmlCallout(
                    "Other switches",
                    "<strong>Decompose Within/Between Effects</strong> adds person-mean centering for dynamic variables and time-varying predictors. <strong>Include Same-Time Residual Covariances</strong> allows contemporaneous associations among the dynamic outcomes. <strong>Standardize Numeric Predictors</strong> z-scores numeric inputs before lag construction. <strong>Threshold High/Low States</strong> adds a simple high-state summary table for teaching and QCA-style exploration.",
                    "#fdf4ff",
                    "#a21caf"
                ),
                "</div></details>",
                "<details><summary><strong>How to fill the boxes</strong></summary>",
                "<div style='margin-top:10px;'><ul>",
                "<li><strong>Participant ID:</strong> one identifier repeated across rows for the same person.</li>",
                "<li><strong>Time Variable:</strong> a numeric day, occasion, or wave variable. The model sorts data by ID and then by this field.</li>",
                "<li><strong>Dynamic Variables:</strong> the repeated outcomes that get autoregressive and, when relevant, cross-lagged paths.</li>",
                "<li><strong>Time-Invariant Covariates:</strong> stable predictors such as age, sex, or baseline traits.</li>",
                "<li><strong>Time-Varying Predictors:</strong> changing predictors such as daily stress, sleep, or context variables.</li>",
                "<li><strong>Recommendation:</strong> start with scale totals rather than mixing items and totals in the same dynamic model.</li>",
                "</ul></div></details>",
                "<details><summary><strong>Current configuration</strong></summary>",
                "<div style='margin-top:10px;'><ul>",
                "<li><strong>Model type:</strong> ", private$.escapeHtml(modelText), "</li>",
                "<li><strong>Dynamic variables:</strong> ", private$.escapeHtml(dynText), "</li>",
                "<li><strong>Time-invariant covariates:</strong> ", private$.escapeHtml(covText), "</li>",
                "<li><strong>Time-varying predictors:</strong> ", private$.escapeHtml(tvText), "</li>",
                "<li><strong>Lags requested:</strong> ", private$.escapeHtml(as.character(options$nLags)), "</li>",
                "<li><strong>Unequal intervals:</strong> ", private$.escapeHtml(ifelse(isTRUE(options$allowUnequalIntervals), "allowed", "equal-interval mode")), "</li>",
                "<li><strong>Within/between decomposition:</strong> ", private$.escapeHtml(ifelse(isTRUE(options$personMeanCenter), "on", "off")), "</li>",
                "<li><strong>Same-time residual covariances:</strong> ", private$.escapeHtml(ifelse(isTRUE(options$contemporaneousEffects), "on", "off")), "</li>",
                "<li><strong>Estimator:</strong> ", private$.escapeHtml(options$estimator), "</li>",
                "<li><strong>Missing data:</strong> ", private$.escapeHtml(options$missingMethod), "</li>",
                "<li><strong>Cache:</strong> ", private$.escapeHtml(ifelse(private$.cacheHit, "reused on this run", ifelse(isTRUE(options$useCache), "enabled", "disabled"))), "</li>",
                "<li><strong>Status:</strong> ", private$.escapeHtml(statusText), "</li>",
                "</ul></div></details>"
            )
        },

        .buildOutputGuideHtml = function(prep, fitInfo, paused) {
            paste0(
                "<details open><summary><strong>How to read the output</strong></summary>",
                "<div style='margin-top:10px;'><ul>",
                "<li><strong>Model Summary</strong> gives the chosen template, lag order, time handling, engine, and cache status.</li>",
                "<li><strong>Option Guide</strong> explains how the current setup maps onto the model that was built.</li>",
                "<li><strong>Output Guide</strong> is the interpretation panel you are reading now.</li>",
                "<li><strong>Reporting Example</strong> gives a sample paragraph that you can adapt for write-up.</li>",
                "<li><strong>Fit Measures</strong> report global fit when the estimation engine can provide it; treat them as guides rather than a strict pass-fail checklist.</li>",
                "<li><strong>Autoregressive Effects</strong> show whether each variable predicts itself at the next measurement.</li>",
                "<li><strong>Cross-Lagged Effects</strong> show whether one process predicts another process at the next measurement.</li>",
                "<li><strong>Covariate and Trend Effects</strong> show the effects of stable predictors, time-varying predictors, and optional linear time trend terms.</li>",
                "<li><strong>Random Intercept Variances</strong> summarise stable between-person differences across the observed period.</li>",
                "<li><strong>Threshold State Summary</strong> appears only when the threshold option is turned on.</li>",
                "<li><strong>Mean Time Series</strong> shows descriptive trajectories over time.</li>",
                "<li><strong>Posterior Density Plot</strong> is only informative when Bayesian estimation was actually used.</li>",
                "<li><strong>Mermaid Diagram</strong> is the fastest way to confirm that the estimated structure matches the intended structure.</li>",
                "<li><strong>Model Syntax</strong> prints the actual `lavaan` or `blavaan` syntax generated by the module.</li>",
                "</ul></div></details>",
                "<details><summary><strong>What to check first</strong></summary>",
                "<div style='margin-top:10px;'><ul>",
                "<li>Check that the correct variables appear in <strong>Model Summary</strong> and <strong>Fit Measures</strong>.</li>",
                "<li>Check that the model converged and that the requested engine matches the engine actually used.</li>",
                "<li>Check the <strong>Mermaid Diagram</strong> and <strong>Model Syntax</strong> before interpreting coefficients.</li>",
                "<li>Check that the lag order and equal versus unequal interval handling match your design.</li>",
                "<li>Only then move to autoregressive, cross-lagged, and exogenous effects.</li>",
                "</ul></div></details>",
                "<details><summary><strong>Useful fit cutoffs</strong></summary>",
                "<div style='margin-top:10px;'>",
                private$.htmlCallout(
                    "CFI and TLI",
                    "Values near .95 or higher are often taken as good fit; values around .90 can be acceptable in teaching or early model-building stages.",
                    "#eef2ff",
                    "#4f46e5"
                ),
                private$.htmlCallout(
                    "RMSEA and SRMR",
                    "RMSEA around .06 or lower and SRMR around .08 or lower are commonly used rules of thumb.",
                    "#fefce8",
                    "#ca8a04"
                ),
                private$.htmlCallout(
                    "Chi-square",
                    "A non-significant chi-square is desirable in theory, but it is sensitive to sample size and complex longitudinal structure. Always read it together with CFI, TLI, RMSEA, and SRMR.",
                    "#fff7ed",
                    "#ea580c"
                ),
                "</div></details>",
                "<details><summary><strong>Why visualising the model matters</strong></summary>",
                "<div style='margin-top:10px;'>",
                "Model diagrams help you catch specification mistakes that tables alone do not reveal, such as omitted cross-lagged paths, the wrong lag order, incorrect equal-interval assumptions, or a mismatch between centered and uncentered variables. In JDSEM, the Mermaid diagram and generated syntax should be checked together before you treat any coefficient as substantive.",
                "</div></details>",
                "<details><summary><strong>Important caution</strong></summary>",
                "<div style='margin-top:10px;'>",
                if (isTRUE(paused)) {
                    "The model is currently paused, so the help panels describe the setup rather than a live fitted solution."
                } else {
                    "These results come from a teaching-oriented DSEM engine rather than a full Mplus-equivalent latent multilevel DSEM implementation. Use the output to learn, prototype, and check structure, and validate important models in a second package when needed."
                },
                "</div></details>"
            )
        },

        .buildReportingExample = function(prep, fitInfo, paused) {
            template <- self$options$reportingTemplate
            if (identical(template, "none"))
                return("No reporting template selected.")

            if (isTRUE(paused) || is.null(prep) || is.null(fitInfo)) {
                return(
                    paste(
                        "Sample reporting paragraph:",
                        "A dynamic structural equation model was specified for repeated observations nested within participants.",
                        "The model included autoregressive and, where selected, cross-lagged effects, with random-intercept summaries used to describe stable between-person differences.",
                        "Replace this placeholder with the live model results once estimation has been run.",
                        sep = "\n"
                    )
                )
            }

            pe <- fitInfo$pe
            if (!"std.all" %in% names(pe))
                pe$std.all <- NA_real_
            if (!"pvalue" %in% names(pe))
                pe$pvalue <- NA_real_

            arRows <- pe[grepl("^ar_", pe$label), , drop = FALSE]
            clRows <- pe[grepl("^cl_", pe$label), , drop = FALSE]

            arText <- "Autoregressive effects were estimated for the selected dynamic variables."
            if (nrow(arRows) > 0) {
                bestAr <- arRows[which.max(abs(arRows$std.all)), , drop = FALSE]
                parsedAr <- private$.parseArLabel(bestAr$label[1])
                arText <- paste0(
                    "The strongest autoregressive effect was for ",
                    private$.labelFromSafe(prep$mapping, parsedAr$outcome),
                    " at lag ",
                    parsedAr$lag,
                    " (standardized beta = ",
                    private$.fmtNum(bestAr$std.all[1]),
                    ", p = ",
                    private$.fmtP(bestAr$pvalue[1]),
                    ")."
                )
            }

            clText <- "No cross-lagged effects were estimated in the selected template."
            if (nrow(clRows) > 0) {
                bestCl <- clRows[which.max(abs(clRows$std.all)), , drop = FALSE]
                parsedCl <- private$.parseClLabel(bestCl$label[1])
                clText <- paste0(
                    "The largest cross-lagged effect was from ",
                    private$.labelFromSafe(prep$mapping, parsedCl$predictor),
                    " to ",
                    private$.labelFromSafe(prep$mapping, parsedCl$outcome),
                    " at lag ",
                    parsedCl$lag,
                    " (standardized beta = ",
                    private$.fmtNum(bestCl$std.all[1]),
                    ", p = ",
                    private$.fmtP(bestCl$pvalue[1]),
                    ")."
                )
            }

            fitText <- paste0(
                "Global fit was summarised with chi-square = ",
                private$.fmtNum(fitInfo$fitMeasures$chisq),
                ", df = ",
                private$.fmtNum(fitInfo$fitMeasures$df),
                ", CFI = ",
                private$.fmtNum(fitInfo$fitMeasures$cfi),
                ", TLI = ",
                private$.fmtNum(fitInfo$fitMeasures$tli),
                ", RMSEA = ",
                private$.fmtNum(fitInfo$fitMeasures$rmsea),
                ", and SRMR = ",
                private$.fmtNum(fitInfo$fitMeasures$srmr),
                "."
            )

            intro <- switch(
                template,
                sample = paste0(
                    "A ",
                    tolower(private$.displayModelType(fitInfo$profile$modelType)),
                    " was estimated for ",
                    prep$nIds,
                    " participants across ",
                    length(prep$timePoints),
                    " observed time points."
                ),
                apa = paste0(
                    "A dynamic structural equation model was estimated using ",
                    ifelse(fitInfo$bayesian, "Bayesian estimation in blavaan", "robust maximum likelihood in lavaan"),
                    " for ",
                    prep$nIds,
                    " participants."
                ),
                teaching = paste0(
                    "This teaching example used the ",
                    private$.displayModelType(fitInfo$profile$modelType),
                    " template to separate stable between-person variation from within-person lagged associations."
                ),
                paste0(
                    "A dynamic structural equation model was estimated for ",
                    prep$nIds,
                    " participants."
                )
            )

            paste(intro, fitText, arText, clText, sep = " ")
        },

        .logoMarkup = function() {
            logoPath <- system.file("assets", "logo.png", package = "dsem")
            if (!nzchar(logoPath) || !file.exists(logoPath))
                logoPath <- file.path(getwd(), "logo.png")

            if (file.exists(logoPath)) {
                src <- paste0("file:///", gsub(" ", "%20", normalizePath(logoPath, winslash = "/"), fixed = TRUE))
                return(
                    paste0(
                        "<img src='", src, "' alt='JDSEM logo' ",
                        "style='height:72px;width:auto;border-radius:12px;border:1px solid #d4d4d8;background:white;padding:6px;' />"
                    )
                )
            }

            "<div style='width:72px;height:72px;border-radius:12px;background:#111827;color:white;display:flex;align-items:center;justify-content:center;font-weight:700;'>JDSEM</div>"
        },

        .htmlCallout = function(title, body, bg, border) {
            paste0(
                "<div style='margin-bottom:10px;padding:10px 12px;border-left:4px solid ", border, ";background:", bg, ";border-radius:10px;'>",
                "<div style='font-weight:700;margin-bottom:4px;'>", private$.escapeHtml(title), "</div>",
                "<div>", body, "</div>",
                "</div>"
            )
        },

        .parseArLabel = function(label) {
            lag <- as.integer(sub(".*_l([0-9]+)$", "\\1", label))
            outcome <- sub("^ar_", "", label)
            outcome <- sub("_l[0-9]+$", "", outcome)
            list(outcome = outcome, lag = lag)
        },

        .parseClLabel = function(label) {
            tmp <- sub("^cl_", "", label)
            lag <- as.integer(sub(".*_l([0-9]+)$", "\\1", tmp))
            tmp <- sub("_l[0-9]+$", "", tmp)
            splitPoint <- regexpr("_to_", tmp, fixed = TRUE)
            predictor <- substr(tmp, 1, splitPoint - 1)
            outcome <- substr(tmp, splitPoint + 4, nchar(tmp))
            list(predictor = predictor, outcome = outcome, lag = lag)
        },

        .buildCacheKey = function(data) {
            options <- self$options
            selected <- unique(c(options$id, options$time, options$vars, options$covariates, options$tvPredictors))
            selected <- selected[selected %in% names(data)]

            parts <- c(
                paste0("rows=", nrow(data)),
                paste0("cols=", ncol(data)),
                paste0("selected=", paste(selected, collapse = "|")),
                paste0("modelType=", options$modelType),
                paste0("nLags=", options$nLags),
                paste0("estimator=", options$estimator),
                paste0("missing=", options$missingMethod),
                paste0("unequal=", options$allowUnequalIntervals),
                paste0("maxInterval=", options$maxInterval),
                paste0("trend=", options$includeTrend),
                paste0("center=", options$personMeanCenter),
                paste0("contemp=", options$contemporaneousEffects),
                paste0("tinterval=", options$tintervalAdjust),
                paste0("std=", options$standardize),
                paste0("iter=", options$iterations),
                paste0("burnin=", options$burnin),
                paste0("threshold=", options$thresholdStates),
                paste0("cut=", options$thresholdCut)
            )

            for (col in selected) {
                x <- data[[col]]
                if (is.numeric(x)) {
                    parts <- c(
                        parts,
                        paste0(
                            col, ":",
                            round(sum(x, na.rm = TRUE), 6), ":",
                            round(mean(x, na.rm = TRUE), 6), ":",
                            sum(is.na(x))
                        )
                    )
                } else {
                    parts <- c(parts, paste0(col, ":", length(unique(x)), ":", sum(is.na(x))))
                }
            }

            paste(parts, collapse = "||")
        },

        .displayModelType = function(modelType) {
            switch(
                modelType,
                ar1 = "AR(1)",
                arp = "AR(p)",
                clpm = "Cross-lagged panel model",
                riClpm = "Random-intercept cross-lagged model",
                mlvar = "Multilevel VAR template",
                modelType
            )
        },

        .fmtNum = function(x, digits = 3) {
            if (length(x) == 0 || is.na(x) || !is.finite(x))
                return("NA")
            format(round(x, digits), nsmall = digits)
        },

        .fmtP = function(x) {
            if (length(x) == 0 || is.na(x) || !is.finite(x))
                return("NA")
            if (x < .001)
                return("< .001")
            format(round(x, 3), nsmall = 3)
        },

        .labelFromSafe = function(mapping, safeName) {
            hit <- mapping$original[mapping$safe == safeName]
            if (length(hit) == 0)
                return(safeName)
            hit[[1]]
        },

        .originalNames = function(mapping, safeNames) {
            vapply(safeNames, function(x) private$.labelFromSafe(mapping, x), character(1))
        },

        .escapeHtml = function(x) {
            x <- gsub("&", "&amp;", x, fixed = TRUE)
            x <- gsub("<", "&lt;", x, fixed = TRUE)
            x <- gsub(">", "&gt;", x, fixed = TRUE)
            x
        },

        .addPlotComponent = function(plot, component) {
            if (is.null(component))
                return(plot)

            if (is.function(component)) {
                component <- tryCatch(component(), error = function(e) NULL)
                return(private$.addPlotComponent(plot, component))
            }

            if (is.list(component) && !inherits(component, "theme")) {
                for (piece in component)
                    plot <- private$.addPlotComponent(plot, piece)
                return(plot)
            }

            tryCatch(
                plot + component,
                error = function(e) plot
            )
        },

        .loadMermaidLibrary = function() {
            if (!is.null(private$.mermaidLibrary))
                return(private$.mermaidLibrary)

            jsPath <- system.file("assets", "mermaid.min.js", package = "dsem")
            if (!nzchar(jsPath) || !file.exists(jsPath)) {
                private$.mermaidLibrary <- ""
                return(private$.mermaidLibrary)
            }

            private$.mermaidLibrary <- paste(readLines(jsPath, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
            private$.mermaidLibrary
        },

        .numOrNA = function(x) {
            if (length(x) == 0 || is.na(x) || !is.finite(x))
                return(NA_real_)
            as.numeric(x)
        },

        .intOrNA = function(x) {
            if (length(x) == 0 || is.na(x) || !is.finite(x))
                return(NA_integer_)
            as.integer(round(x))
        }
    )
)
