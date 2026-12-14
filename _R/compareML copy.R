compareML = function (model1, model2) 
{
    if ((!"gam" %in% class(model1)) | (!"gam" %in% class(model2))) {
        stop("Models are not gam objects (i.e., build with bam()/gam()).")
    }
    if (model1$method != model2$method) {
        stop(sprintf("Models are incomparable: method model1 = %s, method model2 = %s", 
            model1$method, model2$method))
    }
    type <- model1$method
    ml1 <- model1$gcv.ubre[1]
    ml2 <- model2$gcv.ubre[1]
    names(ml1) <- NULL # NEW
    names(ml2) <- NULL # NEW
    ndf1 <- length(model1$sp) + model1$nsdf + ifelse(length(model1$smooth) > 
        0, sum(sapply(model1$smooth, FUN = function(x) {
        x$null.space.dim
    }, USE.NAMES = FALSE)), 0)
    ndf2 <- length(model2$sp) + model2$nsdf + ifelse(length(model2$smooth) > 
        0, sum(sapply(model2$smooth, FUN = function(x) {
        x$null.space.dim
    }, USE.NAMES = FALSE)), 0)
    if (!model1$method %in% c("fREML", "REML", "ML")) {
        type <- "AIC"
        ml1 <- AIC(model1)
        ml2 <- AIC(model2)
        ndf1 <- length(model1$sp) + model1$nsdf + ifelse(length(model1$smooth) > 
            0, sum(sapply(model1$smooth, FUN = function(x) {
            x$null.space.dim
        }, USE.NAMES = FALSE)), 0)
        ndf2 <- length(model2$sp) + model2$nsdf + ifelse(length(model2$smooth) > 
            0, sum(sapply(model2$smooth, FUN = function(x) {
            x$null.space.dim
        }, USE.NAMES = FALSE)), 0)
        warning(sprintf("\nCompareML is not implemented for smoothing parameter estimation method %s. AIC scores are used for model comparison. Consider running the model with REML, fREML, or ML as method.\n-----\n", 
            model1$method))
    }
    cat(sprintf("%s: ", deparse(substitute(model1))))
    cat(sprintf("%s\n", deparse(model1$formula)))
    cat(sprintf("\n%s: ", deparse(substitute(model2))))
    cat(sprintf("%s\n", deparse(model2$formula)))
    out <- NULL
    if (abs(round(ndf2 - ndf1)) < 0.5) {
        if (ml1 < ml2) {
            cat(sprintf("\nModel %s preferred: lower %s score (%.3f), and equal df (%.3f).\n-----\n", 
                deparse(substitute(model1)), type, ml2 - ml1, 
                ndf2 - ndf1))
            print(out <- data.frame(Model = c(deparse(substitute(model2)), 
                deparse(substitute(model1))), Score = c(ml2, 
                ml1), Edf = c(ndf2, ndf1), Difference = c("", 
                sprintf("%.3f", ml2 - ml1)), Df = c("", sprintf("%.3f", 
                ndf1 - ndf2))))
        }
        else {
            cat(sprintf("\nModel %s preferred: lower %s score (%.3f), and equal df (%.3f).\n-----\n", 
                deparse(substitute(model2)), type, ml1 - ml2, 
                ndf1 - ndf2))
            print(out <- data.frame(Model = c(deparse(substitute(model1)), 
                deparse(substitute(model2))), Score = c(ml1, 
                ml2), Edf = c(ndf1, ndf2), Difference = c("", 
                sprintf("%.3f", ml2 - ml1)), Df = c("", sprintf("%.3f", 
                ndf1 - ndf2))))
        }
    }
    else if ((ml1 < ml2) & (ndf2 < ndf1)) {
        cat(sprintf("\nChi-square test of %s scores\n-----\n", 
            type))
        h1 <- pchisq(2 * (ml2 - ml1), abs(ndf1 - ndf2), lower.tail = F)
        print(out <- data.frame(Model = c(deparse(substitute(model2)), 
            deparse(substitute(model1))), Score = c(ml2, ml1), 
            Edf = c(ndf2, ndf1), Chisq = c("", sprintf("%.3f", 
                ml2 - ml1)), Df = c("", sprintf("%.3f", abs(ndf1 - 
                ndf2))), p.value = c("", ifelse(h1 < 2e-16, sprintf(" < 2e-16"), 
                ifelse(h1 < 0.001, sprintf("%.3e", h1), ifelse(h1 < 
                  0.01, sprintf("%.3f", h1), ifelse(h1 < 0.05, 
                  sprintf("%.3f", h1), sprintf("%.3f", h1)))))), 
            Sig. = c("", ifelse(h1 < 0.001, sprintf("***", h1), 
                ifelse(h1 < 0.01, sprintf("** ", h1), ifelse(h1 < 
                  0.05, sprintf("*  ", h1), sprintf("   ", h1)))))))
    }
    else if ((ml2 < ml1) & (ndf1 < ndf2)) {
        cat(sprintf("\nChi-square test of %s scores\n-----\n", 
            type))
        h1 <- pchisq(2 * (ml1 - ml2), abs(ndf1 - ndf2), lower.tail = F)
        print(out <- data.frame(Model = c(deparse(substitute(model1)), 
            deparse(substitute(model2))), Score = c(ml1, ml2), 
            Edf = c(ndf1, ndf2), Chisq = c("", sprintf("%.3f", 
                ml1 - ml2)), Df = c("", sprintf("%.3f", abs(ndf1 - 
                ndf2))), p.value = c("", ifelse(h1 < 2e-16, sprintf(" < 2e-16"), 
                ifelse(h1 < 0.001, sprintf("%.3e", h1), ifelse(h1 < 
                  0.01, sprintf("%.3f", h1), ifelse(h1 < 0.05, 
                  sprintf("%.3f", h1), sprintf("%.3f", h1)))))), 
            Sig. = c("", ifelse(h1 < 0.001, sprintf("***", h1), 
                ifelse(h1 < 0.01, sprintf("** ", h1), ifelse(h1 < 
                  0.05, sprintf("*  ", h1), sprintf("   ", h1)))))))
    }
    else if ((ml1 < ml2) & (ndf1 < ndf2)) {
        cat(sprintf("\nModel %s preferred: lower %s score (%.3f), and lower df (%.3f).\n-----\n", 
            deparse(substitute(model1)), type, ml2 - ml1, ndf2 - 
                ndf1))
        print(out <- data.frame(Model = c(deparse(substitute(model2)), 
            deparse(substitute(model1))), Score = c(ml2, ml1), 
            Edf = c(ndf2, ndf1), Difference = c("", sprintf("%.3f", 
                ml2 - ml1)), Df = c("", sprintf("%.3f", ndf1 - 
                ndf2))))
    }
    else if ((ml2 < ml1) & (ndf2 < ndf1)) {
        cat(sprintf("\nModel %s preferred: lower %s score (%.3f), and lower df (%.3f).\n-----\n", 
            deparse(substitute(model2)), type, ml1 - ml2, ndf1 - 
                ndf2))
        print(out <- data.frame(Model = c(deparse(substitute(model1)), 
            deparse(substitute(model2))), Score = c(ml1, ml2), 
            Edf = c(ndf1, ndf2), Difference = c("", sprintf("%.3f", 
                ml2 - ml1)), Df = c("", sprintf("%.3f", ndf1 - 
                ndf2))))
    }
    else {
        cat("No preference:\n-----\n")
        print(out <- data.frame(Model = c(deparse(substitute(model1)), 
            deparse(substitute(model2))), Score = c(ml1, ml2), 
            Edf = c(ndf1, ndf2), Difference = c("", sprintf("%.3f", 
                ml2 - ml1)), Df = c("", sprintf("%.3f", ndf1 - 
                ndf2))))
    }
    cat("\n")
    if (type != "AIC") {
        if (is.null(model1$AR1.rho)) {
            rho1 = 0
        }
        else {
            rho1 = model1$AR1.rho
        }
        if (is.null(model2$AR1.rho)) {
            rho2 = 0
        }
        else {
            rho2 = model2$AR1.rho
        }
        if (rho1 == 0 & rho2 == 0) {
            if (AIC(model1) == AIC(model2)) {
                cat(sprintf("AIC difference: 0.\n\n"))
            }
            else {
                cat(sprintf("AIC difference: %.2f, model %s has lower AIC.\n\n", 
                  AIC(model1) - AIC(model2), ifelse(AIC(model1) >= 
                    AIC(model2), deparse(substitute(model2)), 
                    deparse(substitute(model1)))))
            }
        }
        else {
            warning(sprintf(" AIC is not reliable, because an AR1 model is included (rho1 = %f, rho2 = %f). ", 
                rho1, rho2))
        }
    }
    if (abs(ml1 - ml2) <= 5) {
        warning(sprintf("Only small difference in %s...\n", type))
    }
    invisible(list(method = type, m1 = list(Model = model1$formula, 
        Score = ml1, Df = ndf1), m2 = list(Model = model2$formula, 
        Score = ml2, Df = ndf2), table = out))
}
