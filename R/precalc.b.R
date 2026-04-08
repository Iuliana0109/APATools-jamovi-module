# This file is a generated template, your changes will not be overwritten

precalcClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "precalcClass",
    inherit = precalcBase,
    private = list(

        .run = function() {

            table <- self$results$result

            table$setRow(rowNo=1, values=list(
                method = "",
                pre = NA,
                details = ""
            ))

            method <- self$options$method

            if (method == "auto") {

                Fv <- self$options$f
                N  <- self$options$n
                PA <- self$options$pa
                PC <- self$options$pc

                dfEffect <- PA - PC
                dfError  <- N - PA

                if (dfEffect <= 0 || dfError <= 0) {
                    self$results$text$setContent(
                        paste(
                            "Method: auto",
                            "",
                            "Enter valid values so that:",
                            "- PA > PC",
                            "- N > PA",
                            "",
                            "Formula: PRE = ((PA - PC) * F) / [((PA - PC) * F) + (N - PA)]",
                            sep = "\n"
                        )
                    )
                    return()
                }

                pre <- (dfEffect * Fv) / ((dfEffect * Fv) + dfError)

                self$results$text$setContent(
                    paste(
                        "Method: auto",
                        "Formula: PRE = ((PA - PC) * F) / [((PA - PC) * F) + (N - PA)]",
                        sep = "\n"
                    )
                )

                table$setRow(rowNo=1, values=list(
                    method = "auto",
                    pre = round(pre, 3),
                    details = paste0("df effect = ", dfEffect, "; df error = ", dfError)
                ))
            }

            else if (method == "sce") {

                SCEc <- self$options$scec
                SCEa <- self$options$scea

                if (SCEc <= 0 || SCEa < 0 || SCEa > SCEc) {
                    self$results$text$setContent(
                        paste(
                            "Method: sce",
                            "",
                            "Enter valid values so that:",
                            "- SCEc > 0",
                            "- SCEa >= 0",
                            "- SCEa <= SCEc",
                            "",
                            "Formula: PRE = (SCEc - SCEa) / SCEc",
                            sep = "\n"
                        )
                    )
                    return()
                }

                pre <- (SCEc - SCEa) / SCEc

                self$results$text$setContent(
                    paste(
                        "Method: sce",
                        "Formula: PRE = (SCEc - SCEa) / SCEc",
                        sep = "\n"
                    )
                )

                table$setRow(rowNo=1, values=list(
                    method = "sce",
                    pre = round(pre, 3),
                    details = ""
                ))
            }

            else if (method == "manual") {

                pre <- self$options$preManual

                if (pre < 0 || pre > 1) {
                    self$results$text$setContent(
                        paste(
                            "Method: manual",
                            "",
                            "Enter a PRE between 0 and 1.",
                            sep = "\n"
                        )
                    )
                    return()
                }

                self$results$text$setContent(
                    paste(
                        "Method: manual",
                        "PRE entered directly by the user.",
                        sep = "\n"
                    )
                )

                table$setRow(rowNo=1, values=list(
                    method = "manual",
                    pre = round(pre, 3),
                    details = ""
                ))
            }
        })
)