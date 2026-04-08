# This file is a generated template, your changes will not be overwritten

interfxClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "interfxClass",
    inherit = interfxBase,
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

            if (subtype != "mixed") {
                if (subtype == "twoContinuous") {
                    self$results$sentence$setContent(
                        "Sous-type 2 continues — shell pour l’instant."
                    )
                    self$results$extras$setContent("")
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

                b2 <- self$options$tcB2
                t2 <- self$options$tcT2
                df2 <- self$options$tcDf2
                p2 <- self$options$tcP2

                bInt <- self$options$tcBInt
                tInt <- self$options$tcTInt
                dfInt <- self$options$tcDfInt
                pInt <- self$options$tcPInt

                numericReady <- all(is.finite(c(b1, t1, df1, b2, t2, df2, bInt, tInt, dfInt)))
                if (!numericReady || trimws(p1) == "" || trimws(p2) == "" || trimws(pInt) == "") {
                    self$results$sentence$setContent("Remplis les champs pour voir la phrase APA.")
                    self$results$extras$setContent("")
                    return()
                }

                sig1 <- isSignificantP(p1)
                sig2 <- isSignificantP(p2)
                sigInt <- isSignificantP(pInt)

                if (is.na(sig1) || is.na(sig2) || is.na(sigInt)) {
                    self$results$sentence$setContent("Vérifie les p renseignés.")
                    self$results$extras$setContent("")
                    return()
                }

                pText1 <- normalizePText(p1)
                pText2 <- normalizePText(p2)
                pTextInt <- normalizePText(pInt)

                preText1 <- preSuffix(self$options$tcPreMethod1, self$options$tcPreManual1, self$options$tcPreF1, self$options$tcPreN1, self$options$tcPrePA1, self$options$tcPrePC1)
                preText2 <- preSuffix(self$options$tcPreMethod2, self$options$tcPreManual2, self$options$tcPreF2, self$options$tcPreN2, self$options$tcPrePA2, self$options$tcPrePC2)
                preTextInt <- preSuffix(self$options$tcPreMethodInt, self$options$tcPreManualInt, self$options$tcPreFInt, self$options$tcPreNInt, self$options$tcPrePAInt, self$options$tcPrePCInt)

                dir1 <- if (b1 > 0) "positivement" else if (b1 < 0) "négativement" else ""
                dir2 <- if (b2 > 0) "positivement" else if (b2 < 0) "négativement" else ""

                sentence1 <- if (sig1) {
                    paste0(
                        "L’effet principal de ", pred1, " indique une relation ", dir1, " avec ", outcome, ".\n",
                        "b = ", formatValue(b1, 3), ", t(", formatValue(df1, 0), ") = ",
                        formatValue(t1, 3), ", ", pText1, preText1, "."
                    )
                } else {
                    paste0(
                        "L’effet principal de ", pred1, " indique une relation ", dir1, " avec ", outcome, ", mais elle est non-significative.\n",
                        "b = ", formatValue(b1, 3), ", t(", formatValue(df1, 0), ") = ",
                        formatValue(t1, 3), ", ", pText1, preText1, "."
                    )
                }

                sentence2 <- if (sig2) {
                    paste0(
                        "L’effet principal de ", pred2, " indique une relation ", dir2, " avec ", outcome, ".\n",
                        "b = ", formatValue(b2, 3), ", t(", formatValue(df2, 0), ") = ",
                        formatValue(t2, 3), ", ", pText2, preText2, "."
                    )
                } else {
                    paste0(
                        "L’effet principal de ", pred2, " indique une relation ", dir2, " avec ", outcome, ", mais elle est non-significative.\n",
                        "b = ", formatValue(b2, 3), ", t(", formatValue(df2, 0), ") = ",
                        formatValue(t2, 3), ", ", pText2, preText2, "."
                    )
                }

                intSentence <- if (sigInt) {
                    paste0(
                        "L’interaction entre ", pred1, " et ", pred2, " est significative.\n",
                        "b = ", formatValue(bInt, 3), ", t(", formatValue(dfInt, 0), ") = ",
                        formatValue(tInt, 3), ", ", pTextInt, preTextInt, "."
                    )
                } else {
                    paste0(
                        "L’interaction entre ", pred1, " et ", pred2, " n’est pas significative.\n",
                        "b = ", formatValue(bInt, 3), ", t(", formatValue(dfInt, 0), ") = ",
                        formatValue(tInt, 3), ", ", pTextInt, preTextInt, "."
                    )
                }

                fullSentence <- paste(sentence1, sentence2, intSentence, sep = "\n\n")

                if (isTRUE(self$options$addTwoContSlopes) && isTRUE(sigInt)) {
                    slopesReady <- all(is.finite(c(
                        self$options$tcsB1, self$options$tcsT1, self$options$tcsDf1,
                        self$options$tcsB2, self$options$tcsT2, self$options$tcsDf2
                    ))) &&
                        trimws(self$options$tcsP1) != "" &&
                        trimws(self$options$tcsP2) != ""

                    if (slopesReady) {
                        sb1 <- self$options$tcsB1
                        st1 <- self$options$tcsT1
                        sdf1 <- self$options$tcsDf1
                        sp1 <- self$options$tcsP1

                        sb2 <- self$options$tcsB2
                        st2 <- self$options$tcsT2
                        sdf2 <- self$options$tcsDf2
                        sp2 <- self$options$tcsP2

                        ssig1 <- isSignificantP(sp1)
                        ssig2 <- isSignificantP(sp2)

                        if (!is.na(ssig1) && !is.na(ssig2)) {
                            sPText1 <- normalizePText(sp1)
                            sPText2 <- normalizePText(sp2)

                            sPreText1 <- preSuffix(self$options$tcsPreMethod1, self$options$tcsPreManual1, self$options$tcsPreF1, self$options$tcsPreN1, self$options$tcsPrePA1, self$options$tcsPrePC1)
                            sPreText2 <- preSuffix(self$options$tcsPreMethod2, self$options$tcsPreManual2, self$options$tcsPreF2, self$options$tcsPreN2, self$options$tcsPrePA2, self$options$tcsPrePC2)

                            sdir1 <- if (sb1 > 0) "positive" else if (sb1 < 0) "négative" else "nulle"
                            sdir2 <- if (sb2 > 0) "positive" else if (sb2 < 0) "négative" else "nulle"

                            slopeSentence1 <- if (ssig1) {
                                paste0(
                                    "La pente simple de ", pred1, " est significative lorsque ", pred2, " = ", self$options$tcLevel1, ".\n",
                                    "b = ", formatValue(sb1, 3), ", t(", formatValue(sdf1, 0), ") = ",
                                    formatValue(st1, 2), ", ", sPText1, sPreText1, ".\n",
                                    "La relation est ", sdir1, "."
                                )
                            } else {
                                paste0(
                                    "La pente simple de ", pred1, " n’est pas significative lorsque ", pred2, " = ", self$options$tcLevel1, ".\n",
                                    "b = ", formatValue(sb1, 3), ", t(", formatValue(sdf1, 0), ") = ",
                                    formatValue(st1, 2), ", ", sPText1, sPreText1, ".\n",
                                    "La relation est descriptivement ", sdir1, "."
                                )
                            }

                            slopeSentence2 <- if (ssig2) {
                                paste0(
                                    "La pente simple de ", pred1, " est significative lorsque ", pred2, " = ", self$options$tcLevel2, ".\n",
                                    "b = ", formatValue(sb2, 3), ", t(", formatValue(sdf2, 0), ") = ",
                                    formatValue(st2, 2), ", ", sPText2, sPreText2, ".\n",
                                    "La relation est ", sdir2, "."
                                )
                            } else {
                                paste0(
                                    "La pente simple de ", pred1, " n’est pas significative lorsque ", pred2, " = ", self$options$tcLevel2, ".\n",
                                    "b = ", formatValue(sb2, 3), ", t(", formatValue(sdf2, 0), ") = ",
                                    formatValue(st2, 2), ", ", sPText2, sPreText2, ".\n",
                                    "La relation est descriptivement ", sdir2, "."
                                )
                            }

                            fullSentence <- paste(fullSentence, slopeSentence1, slopeSentence2, sep = "\n\n")
                        }
                    }
                }

                self$results$sentence$setContent(fullSentence)

                extraText <- paste(
                    preLine(paste0("PRE ", pred1), self$options$tcPreMethod1, self$options$tcPreManual1, self$options$tcPreF1, self$options$tcPreN1, self$options$tcPrePA1, self$options$tcPrePC1),
                    preLine(paste0("PRE ", pred2), self$options$tcPreMethod2, self$options$tcPreManual2, self$options$tcPreF2, self$options$tcPreN2, self$options$tcPrePA2, self$options$tcPrePC2),
                    preLine("PRE interaction", self$options$tcPreMethodInt, self$options$tcPreManualInt, self$options$tcPreFInt, self$options$tcPreNInt, self$options$tcPrePAInt, self$options$tcPrePCInt),
                    sep = "\n"
                )

                if (isTRUE(self$options$addTwoContSlopes)) {
                    extraText <- paste(
                        extraText,
                        preLine("PRE pente simple 1", self$options$tcsPreMethod1, self$options$tcsPreManual1, self$options$tcsPreF1, self$options$tcsPreN1, self$options$tcsPrePA1, self$options$tcsPrePC1),
                        preLine("PRE pente simple 2", self$options$tcsPreMethod2, self$options$tcsPreManual2, self$options$tcsPreF2, self$options$tcsPreN2, self$options$tcsPrePA2, self$options$tcsPrePC2),
                        sep = "\n"
                    )
                }

                if (!isTRUE(sigInt)) {
                    extraText <- paste(
                        extraText,
                        "",
                        "Ajoute les pentes simples seulement si l’interaction est significative.",
                        sep = "\n"
                    )
                }

                self$results$extras$setContent(extraText)
                return()
            }

                if (subtype == "twoCategorical") {
                    self$results$sentence$setContent(
                        "Sous-type 2 catégorielles — shell pour l’instant."
                    )
                    self$results$extras$setContent("")
                    return()
                }
            }

            outcome <- self$options$mOutcome
            catPred <- self$options$mCatPred
            contPred <- self$options$mContPred

            m1 <- self$options$mM1
            sd1 <- self$options$mSD1
            m2 <- self$options$mM2
            sd2 <- self$options$mSD2

            catF <- self$options$mCatF
            catDf1 <- self$options$mCatDf1
            catDf2 <- self$options$mCatDf2
            catP <- self$options$mCatP

            b <- self$options$mB
            contT <- self$options$mContT
            contDf <- self$options$mContDf
            contP <- self$options$mContP

            intF <- self$options$mIntF
            intDf1 <- self$options$mIntDf1
            intDf2 <- self$options$mIntDf2
            intP <- self$options$mIntP

            numericReady <- all(is.finite(c(
                m1, sd1, m2, sd2,
                catF, catDf1, catDf2,
                b, contT, contDf,
                intF, intDf1, intDf2
            )))

            if (!numericReady || trimws(catP) == "" || trimws(contP) == "" || trimws(intP) == "") {
                self$results$sentence$setContent("Remplis les champs pour voir la phrase APA.")
                self$results$extras$setContent("")
                return()
            }

            catSig <- isSignificantP(catP)
            contSig <- isSignificantP(contP)
            intSig <- isSignificantP(intP)

            if (is.na(catSig) || is.na(contSig) || is.na(intSig)) {
                self$results$sentence$setContent("Vérifie les p renseignés.")
                self$results$extras$setContent("")
                return()
            }

            catPText <- normalizePText(catP)
            contPText <- normalizePText(contP)
            intPText <- normalizePText(intP)

            catPreText <- preSuffix(self$options$mCatPreMethod, self$options$mCatPreManual, self$options$mCatPreF, self$options$mCatPreN, self$options$mCatPrePA, self$options$mCatPrePC)
            contPreText <- preSuffix(self$options$mContPreMethod, self$options$mContPreManual, self$options$mContPreF, self$options$mContPreN, self$options$mContPrePA, self$options$mContPrePC)
            intPreText <- preSuffix(self$options$mIntPreMethod, self$options$mIntPreManual, self$options$mIntPreF, self$options$mIntPreN, self$options$mIntPrePA, self$options$mIntPrePC)

            higherGroup <- if (m1 > m2) self$options$mGroup1 else self$options$mGroup2
            lowerGroup  <- if (m1 > m2) self$options$mGroup2 else self$options$mGroup1
            higherMean  <- if (m1 > m2) m1 else m2
            lowerMean   <- if (m1 > m2) m2 else m1
            higherSd    <- if (m1 > m2) sd1 else sd2
            lowerSd     <- if (m1 > m2) sd2 else sd1

            catSentence <- if (catSig) {
                paste0(
                    "L’effet principal de ", catPred, " est significatif.\n",
                    "F(", formatValue(catDf1, 0), ", ", formatValue(catDf2, 0), ") = ",
                    formatValue(catF, 3), ", ", catPText, catPreText, ".\n",
                    "Indépendamment de ", contPred, ", les ", higherGroup,
                    " (M = ", formatValue(higherMean, 3), ", ET = ", formatValue(higherSd, 3),
                    ") présentent un score plus élevé sur ", outcome, " que les ", lowerGroup,
                    " (M = ", formatValue(lowerMean, 3), ", ET = ", formatValue(lowerSd, 3), ")."
                )
            } else {
                paste0(
                    "L’effet principal de ", catPred, " n’est pas significatif.\n",
                    "F(", formatValue(catDf1, 0), ", ", formatValue(catDf2, 0), ") = ",
                    formatValue(catF, 3), ", ", catPText, catPreText, ".\n",
                    "Au niveau descriptif, les ", higherGroup,
                    " (M = ", formatValue(higherMean, 3), ", ET = ", formatValue(higherSd, 3),
                    ") présentent un score plus élevé sur ", outcome, " que les ", lowerGroup,
                    " (M = ", formatValue(lowerMean, 3), ", ET = ", formatValue(lowerSd, 3), ")."
                )
            }

            direction <- if (b > 0) "positivement" else if (b < 0) "négativement" else ""

            contSentence <- if (contSig) {
                paste0(
                    "L’effet principal de ", contPred, " est significatif.\n",
                    "b = ", formatValue(b, 3), ", t(", formatValue(contDf, 0), ") = ",
                    formatValue(contT, 3), ", ", contPText, contPreText, ".\n",
                    contPred, " prédit ", direction, " ", outcome, "."
                )
            } else {
                paste0(
                    "L’effet principal de ", contPred, " n’est pas significatif.\n",
                    "b = ", formatValue(b, 3), ", t(", formatValue(contDf, 0), ") = ",
                    formatValue(contT, 3), ", ", contPText, contPreText, ".\n",
                    contPred, " prédit ", direction, " ", outcome, " de façon non-significative."
                )
            }

            intSentence <- if (intSig) {
                paste0(
                    "L’interaction entre ", catPred, " et ", contPred, " est significative.\n",
                    "F(", formatValue(intDf1, 0), ", ", formatValue(intDf2, 0), ") = ",
                    formatValue(intF, 3), ", ", intPText, intPreText, ".\n",
                    "L’examen du graphique ou des effets simples permet ensuite de préciser le motif de l’interaction."
                )
            } else {
                paste0(
                    "L’interaction entre ", catPred, " et ", contPred, " n’est pas significative.\n",
                    "F(", formatValue(intDf1, 0), ", ", formatValue(intDf2, 0), ") = ",
                    formatValue(intF, 3), ", ", intPText, intPreText, "."
                )
            }

            fullSentence <- paste(catSentence, contSentence, intSentence, sep = "\n\n")

            if (isTRUE(self$options$addMixedSlopes) && isTRUE(intSig)) {
                slopesReady <- all(is.finite(c(
                    self$options$msB1, self$options$msT1, self$options$msDf1,
                    self$options$msB2, self$options$msT2, self$options$msDf2
                ))) &&
                    trimws(self$options$msP1) != "" &&
                    trimws(self$options$msP2) != ""

                if (slopesReady) {
                    b1 <- self$options$msB1
                    t1 <- self$options$msT1
                    df1 <- self$options$msDf1
                    b2 <- self$options$msB2
                    t2 <- self$options$msT2
                    df2 <- self$options$msDf2

                    sig1 <- isSignificantP(self$options$msP1)
                    sig2 <- isSignificantP(self$options$msP2)

                    if (!is.na(sig1) && !is.na(sig2)) {
                        pText1 <- normalizePText(self$options$msP1)
                        pText2 <- normalizePText(self$options$msP2)

                        preText1 <- preSuffix(self$options$msPreMethod1, self$options$msPreManual1, self$options$msPreF1, self$options$msPreN1, self$options$msPrePA1, self$options$msPrePC1)
                        preText2 <- preSuffix(self$options$msPreMethod2, self$options$msPreManual2, self$options$msPreF2, self$options$msPreN2, self$options$msPrePA2, self$options$msPrePC2)

                        dir1 <- if (b1 > 0) "positive" else if (b1 < 0) "négative" else "nulle"
                        dir2 <- if (b2 > 0) "positive" else if (b2 < 0) "négative" else "nulle"

                        slopeSentence1 <- if (sig1) {
                            paste0(
                                "La pente simple de ", contPred, " est significative pour ", self$options$mGroup1, ".\n",
                                "b = ", formatValue(b1, 3), ", t(", formatValue(df1, 0), ") = ",
                                formatValue(t1, 2), ", ", pText1, preText1, ".\n",
                                "La relation est ", dir1, "."
                            )
                        } else {
                            paste0(
                                "La pente simple de ", contPred, " n’est pas significative pour ", self$options$mGroup1, ".\n",
                                "b = ", formatValue(b1, 3), ", t(", formatValue(df1, 0), ") = ",
                                formatValue(t1, 2), ", ", pText1, preText1, ".\n",
                                "La relation est descriptivement ", dir1, "."
                            )
                        }

                        slopeSentence2 <- if (sig2) {
                            paste0(
                                "La pente simple de ", contPred, " est significative pour ", self$options$mGroup2, ".\n",
                                "b = ", formatValue(b2, 3), ", t(", formatValue(df2, 0), ") = ",
                                formatValue(t2, 2), ", ", pText2, preText2, ".\n",
                                "La relation est ", dir2, "."
                            )
                        } else {
                            paste0(
                                "La pente simple de ", contPred, " n’est pas significative pour ", self$options$mGroup2, ".\n",
                                "b = ", formatValue(b2, 3), ", t(", formatValue(df2, 0), ") = ",
                                formatValue(t2, 2), ", ", pText2, preText2, ".\n",
                                "La relation est descriptivement ", dir2, "."
                            )
                        }

                        fullSentence <- paste(fullSentence, slopeSentence1, slopeSentence2, sep = "\n\n")
                    }
                }
            }

            self$results$sentence$setContent(fullSentence)

            extraText <- paste(
                preLine("PRE effet catégoriel", self$options$mCatPreMethod, self$options$mCatPreManual, self$options$mCatPreF, self$options$mCatPreN, self$options$mCatPrePA, self$options$mCatPrePC),
                preLine("PRE effet continu", self$options$mContPreMethod, self$options$mContPreManual, self$options$mContPreF, self$options$mContPreN, self$options$mContPrePA, self$options$mContPrePC),
                preLine("PRE interaction", self$options$mIntPreMethod, self$options$mIntPreManual, self$options$mIntPreF, self$options$mIntPreN, self$options$mIntPrePA, self$options$mIntPrePC),
                sep = "\n"
            )

            if (isTRUE(self$options$addMixedSlopes)) {
                extraText <- paste(
                    extraText,
                    preLine("PRE pente simple groupe 1", self$options$msPreMethod1, self$options$msPreManual1, self$options$msPreF1, self$options$msPreN1, self$options$msPrePA1, self$options$msPrePC1),
                    preLine("PRE pente simple groupe 2", self$options$msPreMethod2, self$options$msPreManual2, self$options$msPreF2, self$options$msPreN2, self$options$msPrePA2, self$options$msPrePC2),
                    sep = "\n"
                )
            }

            if (!isTRUE(intSig)) {
                extraText <- paste(
                    extraText,
                    "",
                    "Ajoute les pentes simples seulement si l’interaction est significative.",
                    sep = "\n"
                )
            }

            self$results$extras$setContent(extraText)
        })
)