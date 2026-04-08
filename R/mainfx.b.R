# This file is a generated template, your changes will not be overwritten

mainfxClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "mainfxClass",
    inherit = mainfxBase,
    private = list(

        .run = function() {

            formatValue <- function(value, digits = 2) {
                if (!is.finite(value))
                    return("")
                fixed <- format(round(value, digits), nsmall = digits, trim = TRUE, scientific = FALSE)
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
                withoutP <- sub("^p", "", compact, ignore.case = TRUE)

                if (startsWith(withoutP, "<")) {
                    n <- suppressWarnings(as.numeric(sub("^<", "", withoutP)))
                    return(if (is.finite(n)) paste0("p < ", formatValue(n, 3)) else paste0("p < ", sub("^<", "", withoutP)))
                }

                if (startsWith(withoutP, "=")) {
                    n <- suppressWarnings(as.numeric(sub("^=", "", withoutP)))
                    return(if (is.finite(n)) paste0("p = ", formatValue(n, 3)) else paste0("p = ", sub("^=", "", withoutP)))
                }

                n <- suppressWarnings(as.numeric(withoutP))
                if (is.finite(n)) {
                    if (n < 0.001)
                        return("p < .001")
                    return(paste0("p = ", formatValue(n, 3)))
                }

                if (grepl("^[pP]", raw)) raw else paste("p", raw)
            }

            isSignificantP <- function(value) {
                raw <- trimws(gsub(",", ".", value))
                if (raw == "")
                    return(NA)

                compact <- gsub("\\s+", "", raw)
                withoutP <- sub("^p", "", compact, ignore.case = TRUE)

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

            preLine <- function(label, method, manual, f, n, pa, pc) {
                value <- resolvePre(method, manual, f, n, pa, pc)
                if (is.finite(value))
                    return(paste0(label, " : ", formatPre(value)))
                paste0(label, " : PRE non calculé")
            }

            subtype <- self$options$subtype

            if (subtype == "mixed") {
                outcome <- self$options$mOutcome
                catPred <- self$options$mCatPred
                contPred <- self$options$mContPred

                m1 <- self$options$mM1
                sd1 <- self$options$mSD1
                m2 <- self$options$mM2
                sd2 <- self$options$mSD2
                catT <- self$options$mCatT
                catDf <- self$options$mCatDf
                catP <- self$options$mCatP
                catSig <- isSignificantP(catP)

                b <- self$options$mB
                contT <- self$options$mContT
                contDf <- self$options$mContDf
                contP <- self$options$mContP
                contSig <- isSignificantP(contP)

                if (trimws(catP) == "" || trimws(contP) == "" || is.na(catSig) || is.na(contSig)) {
                    self$results$sentence$setContent("Remplis les champs pour voir la phrase APA.")
                    self$results$preSummary$setContent("")
                    return()
                }

                group1Higher <- m1 > m2
                higherGroup <- if (group1Higher) self$options$mGroup1 else self$options$mGroup2
                lowerGroup <- if (group1Higher) self$options$mGroup2 else self$options$mGroup1
                higherMean <- if (group1Higher) m1 else m2
                lowerMean <- if (group1Higher) m2 else m1
                higherSd <- if (group1Higher) sd1 else sd2
                lowerSd <- if (group1Higher) sd2 else sd1

                catPText <- normalizePText(catP)
                contPText <- normalizePText(contP)

                catPreText <- preSuffix(self$options$mCatPreMethod, self$options$mCatPreManual, self$options$mCatF, self$options$mCatN, self$options$mCatPA, self$options$mCatPC)
                contPreText <- preSuffix(self$options$mContPreMethod, self$options$mContPreManual, self$options$mContF, self$options$mContN, self$options$mContPA, self$options$mContPC)

                catSentence <- if (catSig) {
                    paste0(
                        "Indépendamment de ", contPred, ", les ", higherGroup,
                        " (M = ", formatValue(higherMean, 3), ", ET = ", formatValue(higherSd, 3),
                        ") présentent un score plus élevé sur ", outcome, " que les ", lowerGroup,
                        " (M = ", formatValue(lowerMean, 3), ", ET = ", formatValue(lowerSd, 3), ").\n",
                        "Cette différence est significative, t(",
                        formatValue(catDf, 0), ") = ", formatValue(catT, 3), ", ", catPText, catPreText, "."
                    )
                } else {
                    paste0(
                        "Indépendamment de ", contPred, ", les ", higherGroup,
                        " (M = ", formatValue(higherMean, 3), ", ET = ", formatValue(higherSd, 3),
                        ") présentent un score plus élevé sur ", outcome, " que les ", lowerGroup,
                        " (M = ", formatValue(lowerMean, 3), ", ET = ", formatValue(lowerSd, 3), ").\n",
                        "Mais cette différence est non-significative, t(",
                        formatValue(catDf, 0), ") = ", formatValue(catT, 3), ", ", catPText, catPreText, "."
                    )
                }

                direction <- if (b > 0) "positivement" else if (b < 0) "négativement" else ""

                contSentence <- if (contSig) {
                    paste0(
                        "Indépendamment de ", catPred, ", ", contPred, " prédit ", direction, " ", outcome, ".\n",
                        "b = ", formatValue(b, 3), ", t(", formatValue(contDf, 0), ") = ",
                        formatValue(contT, 3), ", ", contPText, contPreText, "."
                    )
                } else {
                    paste0(
                        "Indépendamment de ", catPred, ", ", contPred, " prédit ", direction, " ", outcome, ".\n",
                        "Mais cette relation est non-significative, b = ", formatValue(b, 3), ", t(",
                        formatValue(contDf, 0), ") = ", formatValue(contT, 3), ", ", contPText, contPreText, "."
                    )
                }

                self$results$sentence$setContent(paste(catSentence, contSentence, sep = "\n\n"))
                self$results$preSummary$setContent(
                    paste(
                        preLine("PRE effet catégoriel", self$options$mCatPreMethod, self$options$mCatPreManual, self$options$mCatF, self$options$mCatN, self$options$mCatPA, self$options$mCatPC),
                        preLine("PRE effet continu", self$options$mContPreMethod, self$options$mContPreManual, self$options$mContF, self$options$mContN, self$options$mContPA, self$options$mContPC),
                        sep = "\n"
                    )
                )
                return()
            }

            if (subtype == "twoContinuous") {
                outcome <- self$options$tcOutcome
                pred1 <- self$options$tcPred1
                pred2 <- self$options$tcPred2

                b1 <- self$options$tcB1
                t1 <- self$options$tcT1
                df1 <- self$options$tcDf1
                p1 <- self$options$tcP1
                sig1 <- isSignificantP(p1)

                b2 <- self$options$tcB2
                t2 <- self$options$tcT2
                df2 <- self$options$tcDf2
                p2 <- self$options$tcP2
                sig2 <- isSignificantP(p2)

                if (trimws(p1) == "" || trimws(p2) == "" || is.na(sig1) || is.na(sig2)) {
                    self$results$sentence$setContent("Remplis les champs pour voir la phrase APA.")
                    self$results$preSummary$setContent("")
                    return()
                }

                pText1 <- normalizePText(p1)
                pText2 <- normalizePText(p2)

                preText1 <- preSuffix(self$options$tcPreMethod1, self$options$tcPreManual1, self$options$tcF1, self$options$tcN1, self$options$tcPA1, self$options$tcPC1)
                preText2 <- preSuffix(self$options$tcPreMethod2, self$options$tcPreManual2, self$options$tcF2, self$options$tcN2, self$options$tcPA2, self$options$tcPC2)

                dir1 <- if (b1 > 0) "positivement" else if (b1 < 0) "négativement" else ""
                dir2 <- if (b2 > 0) "positivement" else if (b2 < 0) "négativement" else ""

                sentence1 <- if (sig1) {
                    paste0(
                        "Indépendamment de ", pred2, ", ", pred1, " prédit ", dir1, " ", outcome, ".\n",
                        "b = ", formatValue(b1, 3), ", t(", formatValue(df1, 0), ") = ",
                        formatValue(t1, 3), ", ", pText1, preText1, "."
                    )
                } else {
                    paste0(
                        "Indépendamment de ", pred2, ", ", pred1, " prédit ", dir1, " ", outcome, ".\n",
                        "Mais cette relation est non-significative, b = ", formatValue(b1, 3), ", t(",
                        formatValue(df1, 0), ") = ", formatValue(t1, 3), ", ", pText1, preText1, "."
                    )
                }

                sentence2 <- if (sig2) {
                    paste0(
                        "Indépendamment de ", pred1, ", ", pred2, " prédit ", dir2, " ", outcome, ".\n",
                        "b = ", formatValue(b2, 3), ", t(", formatValue(df2, 0), ") = ",
                        formatValue(t2, 3), ", ", pText2, preText2, "."
                    )
                } else {
                    paste0(
                        "Indépendamment de ", pred1, ", ", pred2, " prédit ", dir2, " ", outcome, ".\n",
                        "Mais cette relation est non-significative, b = ", formatValue(b2, 3), ", t(",
                        formatValue(df2, 0), ") = ", formatValue(t2, 3), ", ", pText2, preText2, "."
                    )
                }

                self$results$sentence$setContent(paste(sentence1, sentence2, sep = "\n\n"))
                self$results$preSummary$setContent(
                    paste(
                        preLine(paste0("PRE ", pred1), self$options$tcPreMethod1, self$options$tcPreManual1, self$options$tcF1, self$options$tcN1, self$options$tcPA1, self$options$tcPC1),
                        preLine(paste0("PRE ", pred2), self$options$tcPreMethod2, self$options$tcPreManual2, self$options$tcF2, self$options$tcN2, self$options$tcPA2, self$options$tcPC2),
                        sep = "\n"
                    )
                )
                return()
            }

            if (subtype == "twoCategorical") {
                outcome <- self$options$ccOutcome
                factorA <- self$options$ccFactorA
                factorB <- self$options$ccFactorB

                meanA1 <- self$options$ccMeanA1
                sdA1 <- self$options$ccSDA1
                meanA2 <- self$options$ccMeanA2
                sdA2 <- self$options$ccSDA2
                fA <- self$options$ccFA
                df1A <- self$options$ccDf1A
                df2A <- self$options$ccDf2A
                pA <- self$options$ccPA
                sigA <- isSignificantP(pA)

                meanB1 <- self$options$ccMeanB1
                sdB1 <- self$options$ccSDB1
                meanB2 <- self$options$ccMeanB2
                sdB2 <- self$options$ccSDB2
                fB <- self$options$ccFB
                df1B <- self$options$ccDf1B
                df2B <- self$options$ccDf2B
                pB <- self$options$ccPB
                sigB <- isSignificantP(pB)

                if (trimws(pA) == "" || trimws(pB) == "" || is.na(sigA) || is.na(sigB)) {
                    self$results$sentence$setContent("Remplis les champs pour voir la phrase APA.")
                    self$results$preSummary$setContent("")
                    return()
                }

                pAText <- normalizePText(pA)
                pBText <- normalizePText(pB)

                preAText <- preSuffix(self$options$ccPreMethodA, self$options$ccPreManualA, self$options$ccFApre, self$options$ccNA, self$options$ccPAA, self$options$ccPCA)
                preBText <- preSuffix(self$options$ccPreMethodB, self$options$ccPreManualB, self$options$ccFBpre, self$options$ccNB, self$options$ccPAB, self$options$ccPCB)

                higherA <- if (meanA1 > meanA2) self$options$ccLevelA1 else self$options$ccLevelA2
                lowerA <- if (meanA1 > meanA2) self$options$ccLevelA2 else self$options$ccLevelA1
                higherMeanA <- if (meanA1 > meanA2) meanA1 else meanA2
                lowerMeanA <- if (meanA1 > meanA2) meanA2 else meanA1
                higherSdA <- if (meanA1 > meanA2) sdA1 else sdA2
                lowerSdA <- if (meanA1 > meanA2) sdA2 else sdA1

                higherB <- if (meanB1 > meanB2) self$options$ccLevelB1 else self$options$ccLevelB2
                lowerB <- if (meanB1 > meanB2) self$options$ccLevelB2 else self$options$ccLevelB1
                higherMeanB <- if (meanB1 > meanB2) meanB1 else meanB2
                lowerMeanB <- if (meanB1 > meanB2) meanB2 else meanB1
                higherSdB <- if (meanB1 > meanB2) sdB1 else sdB2
                lowerSdB <- if (meanB1 > meanB2) sdB2 else sdB1

                sentenceA <- if (sigA) {
                    paste0(
                        "L’effet principal de ", factorA, " est significatif.\n",
                        "F(", formatValue(df1A, 0), ", ", formatValue(df2A, 0), ") = ",
                        formatValue(fA, 3), ", ", pAText, preAText, ".\n",
                        "Indépendamment de ", factorB, ", les ", higherA, " (M = ", formatValue(higherMeanA, 3),
                        ", ET = ", formatValue(higherSdA, 3), ") présentent un score plus élevé sur ", outcome,
                        " que les ", lowerA, " (M = ", formatValue(lowerMeanA, 3), ", ET = ", formatValue(lowerSdA, 3), ")."
                    )
                } else {
                    paste0(
                        "L’effet principal de ", factorA, " n’est pas significatif.\n",
                        "F(", formatValue(df1A, 0), ", ", formatValue(df2A, 0), ") = ",
                        formatValue(fA, 3), ", ", pAText, preAText, ".\n",
                        "Au niveau descriptif, les ", higherA, " (M = ", formatValue(higherMeanA, 3),
                        ", ET = ", formatValue(higherSdA, 3), ") présentent un score plus élevé sur ", outcome,
                        " que les ", lowerA, " (M = ", formatValue(lowerMeanA, 3), ", ET = ", formatValue(lowerSdA, 3), ")."
                    )
                }

                sentenceB <- if (sigB) {
                    paste0(
                        "L’effet principal de ", factorB, " est significatif.\n",
                        "F(", formatValue(df1B, 0), ", ", formatValue(df2B, 0), ") = ",
                        formatValue(fB, 3), ", ", pBText, preBText, ".\n",
                        "Indépendamment de ", factorA, ", les ", higherB, " (M = ", formatValue(higherMeanB, 3),
                        ", ET = ", formatValue(higherSdB, 3), ") présentent un score plus élevé sur ", outcome,
                        " que les ", lowerB, " (M = ", formatValue(lowerMeanB, 3), ", ET = ", formatValue(lowerSdB, 3), ")."
                    )
                } else {
                    paste0(
                        "L’effet principal de ", factorB, " n’est pas significatif.\n",
                        "F(", formatValue(df1B, 0), ", ", formatValue(df2B, 0), ") = ",
                        formatValue(fB, 3), ", ", pBText, preBText, ".\n",
                        "Au niveau descriptif, les ", higherB, " (M = ", formatValue(higherMeanB, 3),
                        ", ET = ", formatValue(higherSdB, 3), ") présentent un score plus élevé sur ", outcome,
                        " que les ", lowerB, " (M = ", formatValue(lowerMeanB, 3), ", ET = ", formatValue(lowerSdB, 3), ")."
                    )
                }

                self$results$sentence$setContent(paste(sentenceA, sentenceB, sep = "\n\n"))
                self$results$preSummary$setContent(
                    paste(
                        preLine(paste0("PRE ", factorA), self$options$ccPreMethodA, self$options$ccPreManualA, self$options$ccFApre, self$options$ccNA, self$options$ccPAA, self$options$ccPCA),
                        preLine(paste0("PRE ", factorB), self$options$ccPreMethodB, self$options$ccPreManualB, self$options$ccFBpre, self$options$ccNB, self$options$ccPAB, self$options$ccPCB),
                        sep = "\n"
                    )
                )
                return()
            }
        })
)