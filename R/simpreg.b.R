# This file is a generated template, your changes will not be overwritten

simpregClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "simpregClass",
    inherit = simpregBase,
    private = list(

        .run = function() {

            formatValue <- function(value, digits=2) {
                if (!is.finite(value))
                    return("")
                fixed <- format(round(value, digits), nsmall=digits, trim=TRUE, scientific=FALSE)
                sub("^(-?)0\\.", "\\1.", fixed)
            }

            formatPre <- function(pre) {
                if (!is.finite(pre))
                    return("")
                formatValue(pre, 3)
            }

            normalizePText <- function(value) {
                raw <- trimws(gsub(",", ".", value))
                if (raw == "")
                    return("")

                compact <- gsub("\\s+", "", raw)
                withoutP <- sub("^p", "", compact, ignore.case=TRUE)

                if (startsWith(withoutP, "<")) {
                    n <- suppressWarnings(as.numeric(sub("^<", "", withoutP)))
                    if (is.finite(n))
                        return(paste0("p < ", formatValue(n, 3)))
                    return(paste0("p < ", sub("^<", "", withoutP)))
                }

                if (startsWith(withoutP, "=")) {
                    n <- suppressWarnings(as.numeric(sub("^=", "", withoutP)))
                    if (is.finite(n))
                        return(paste0("p = ", formatValue(n, 3)))
                    return(paste0("p = ", sub("^=", "", withoutP)))
                }

                n <- suppressWarnings(as.numeric(withoutP))
                if (is.finite(n)) {
                    if (n < 0.001)
                        return("p < .001")
                    return(paste0("p = ", formatValue(n, 3)))
                }

                if (grepl("^[pP]", raw))
                    raw
                else
                    paste("p", raw)
            }

            isSignificantP <- function(value) {
                raw <- trimws(gsub(",", ".", value))
                if (raw == "")
                    return(NA)

                compact <- gsub("\\s+", "", raw)
                withoutP <- sub("^p", "", compact, ignore.case=TRUE)

                if (startsWith(withoutP, "<")) {
                    n <- suppressWarnings(as.numeric(sub("^<", "", withoutP)))
                    if (is.finite(n))
                        return(n <= 0.05)
                    return(NA)
                }

                if (startsWith(withoutP, "=")) {
                    n <- suppressWarnings(as.numeric(sub("^=", "", withoutP)))
                    if (is.finite(n))
                        return(n < 0.05)
                    return(NA)
                }

                n <- suppressWarnings(as.numeric(withoutP))
                if (is.finite(n))
                    return(n < 0.05)

                NA
            }

            computePreFromFValues <- function(f, n, pa, pc) {
                if (!all(is.finite(c(f, n, pa, pc))))
                    return(NA_real_)

                dfEffect <- pa - pc
                dfError <- n - pa

                if (dfEffect <= 0 || dfError <= 0)
                    return(NA_real_)

                (dfEffect * f) / ((dfEffect * f) + dfError)
            }

            resolvePre <- function(method, manual, f, n, pa, pc) {
                if (method == "manual") {
                    if (is.finite(manual))
                        return(manual)
                    return(NA_real_)
                }
                computePreFromFValues(f, n, pa, pc)
            }

            preSuffix <- function(method, manual, f, n, pa, pc) {
                value <- resolvePre(method, manual, f, n, pa, pc)
                if (!is.finite(value))
                    return("")
                paste0(", PRE = ", formatPre(value))
            }

            lowerFirst <- function(x) {
                if (is.na(x) || x == "")
                    return(x)
                paste0(tolower(substr(x, 1, 1)), substring(x, 2))
            }

            predType <- self$options$predType
            predictor <- self$options$predictor
            outcome <- self$options$outcome
            pRaw <- self$options$p

            preMethod <- self$options$preMethod
            preManual <- self$options$preManual
            f <- self$options$f
            n <- self$options$n
            pa <- self$options$pa
            pc <- self$options$pc

            preValue <- resolvePre(preMethod, preManual, f, n, pa, pc)
            preText <- preSuffix(preMethod, preManual, f, n, pa, pc)

            if (preMethod == "auto") {
                if (is.finite(preValue))
                    self$results$preInfo$setContent(
                        paste0("PRE calculé : ", formatPre(preValue),
                               "\nFormule utilisée : PRE = ((PA - PC) × F) / [((PA - PC) × F) + (N - PA)]")
                    )
                else
                    self$results$preInfo$setContent(
                        "Renseigne F, N, PA et PC.\nPA doit être supérieur à PC, et N doit être supérieur à PA."
                    )
            } else {
                if (is.finite(preValue))
                    self$results$preInfo$setContent(
                        paste0("PRE utilisé : ", formatPre(preValue))
                    )
                else
                    self$results$preInfo$setContent(
                        "Renseigne un PRE manuel."
                    )
            }

            pText <- normalizePText(pRaw)
            sig <- isSignificantP(pRaw)

            if (trimws(predictor) == "" || trimws(outcome) == "" || trimws(pRaw) == "" || is.na(sig)) {
                self$results$sentence$setContent("Remplis les champs pour voir la phrase APA.")
                return()
            }

            if (predType == "categorical") {
                m1 <- self$options$m1
                sd1 <- self$options$sd1
                m2 <- self$options$m2
                sd2 <- self$options$sd2
                t <- self$options$tCat
                df <- self$options$dfCat
                group1 <- self$options$group1
                group2 <- self$options$group2

                descriptive <- if (m1 > m2) {
                    paste0(group1, " (M = ", formatValue(m1, 2), ", ET = ", formatValue(sd1, 2),
                           ") présente un score plus élevé que ",
                           group2, " (M = ", formatValue(m2, 2), ", ET = ", formatValue(sd2, 2), ").")
                } else {
                    paste0(group2, " (M = ", formatValue(m2, 2), ", ET = ", formatValue(sd2, 2),
                           ") présente un score plus élevé que ",
                           group1, " (M = ", formatValue(m1, 2), ", ET = ", formatValue(sd1, 2), ").")
                }

                if (sig) {
                    sentence <- paste0(
                        "On observe un effet significatif de ", predictor, " sur ", outcome, ".\n",
                        ", t(", formatValue(df, 0), ") = ", formatValue(t, 2), ", ",
                        pText, preText, ".\n", descriptive
                    )
                } else {
                    sentence <- paste0(
                        "L’effet de ", predictor, " sur ", outcome,
                        " n’est pas significatif, .\n",  "t(", formatValue(df, 0), ") = ", formatValue(t, 2),
                        ", ", pText, preText, ".\n", "Au niveau descriptif, ", lowerFirst(descriptive)
                    )
                }

                self$results$sentence$setContent(sentence)
            }

            if (predType == "continuous") {
                b <- self$options$b
                t <- self$options$tCont
                df <- self$options$dfCont

                direction <- if (b > 0) "positivement " else if (b < 0) "négativement " else ""

                if (sig) {
                    sentence <- paste0(
                        predictor, " prédit ", direction, outcome,
                        ", et cette relation est significative, \n", "b = ", formatValue(b, 3),
                        ", t(", formatValue(df, 0), ") = ", formatValue(t, 3),
                        ", ", pText, preText, "."
                    )
                } else {
                    sentence <- paste0(
                        predictor, " prédit ", direction, outcome,
                        ", mais cette relation est non-significative, \n",  "b = ", formatValue(b, 3),
                        ", t(", formatValue(df, 0), ") = ", formatValue(t, 3),
                        ", ", pText, preText, "."
                    )
                }

                self$results$sentence$setContent(sentence)
            }
        })
)