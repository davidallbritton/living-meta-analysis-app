#######################################################################################
################### A General Tool for BAYESIAN META-ANALYSIS #######################
#######################################################################################
# v.1.6.2 2026.12.26

################### Helper functions #################################################

##################  Functions   ####################################################

# Read a data file in the app's format (.csv, .xls or .xlsx) into a data frame:
# checks for the four marker columns (stops with a message naming any that are
# missing) and makes the selection numerics and the standard numeric columns
# numeric.  Column names are left as they are (removeColons() handles colons).
# Used for uploads, curated files and a configured copy's default data file, so
# all three give the same data frame.
readDataFile <- function(path) {
  if (tolower(tools::file_ext(path)) %in% c("xlsx", "xls")) {
    df <- as.data.frame(readxl::read_excel(path))
  } else {
    # the .csv should use UTF-8 encoding if it has non-ASCII characters
    df <- as.data.frame(readr::read_csv(path, show_col_types = FALSE))
  }
  markers <- c("Begin.Selection.Factors", "End.Selection.Factors",
               "Begin.Selection.Numerics", "End.Selection.Numerics")
  missingMarkers <- setdiff(markers, names(df))
  if (length(missingMarkers))
    stop("it is missing the required marker column(s) ", paste(missingMarkers, collapse = ", "),
         call. = FALSE)
  start_col <- which(names(df) == "Begin.Selection.Numerics")
  end_col <- which(names(df) == "End.Selection.Numerics")
  df[, start_col:end_col] <- lapply(df[, start_col:end_col], function(x) as.numeric(as.character(x)))
  for (col in intersect(c("Publication.Year", "N_Intervention", "N_Control", "N_Total"), names(df)))
    df[[col]] <- as.numeric(as.character(df[[col]]))
  df
}

# The cache entries (bayesmeta models, robustness plots, meta-regression or
# multilevel models) computed from the data set df: those whose every row is a row
# of df, matched on Paper.Number and the original effect size yi (to 10
# significant digits, so platform rounding noise does not matter; aggregated rows
# keep a source row's yi).  Used to save only the current data's results.
entriesForData <- function(entries, df) {
  key <- function(p, y) paste(as.character(p), formatC(as.numeric(y), digits = 10, format = "g"))
  have <- key(df$Paper.Number, df$yi)
  Filter(function(e) {
    m <- e$MA
    !is.null(m) && all(c("Paper.Number", "yi") %in% names(m)) &&
      all(key(m$Paper.Number, m$yi) %in% have)
  }, entries)
}

# The tau prior for bayesmeta(): a density function for "Half cauchy" and "Half
# normal" (with the given scale), else the prior's name ("uniform", "Jeffreys", ...).
# Made here rather than inline in the server so that the function carries only the
# scale: a closure written inside a session would carry the whole session with it,
# and every saved model (download, precomputed file) would hold that session's
# caches -- a few hundred MB.
tauPriorFunction <- function(tauprior, scaletau) {
  force(scaletau)
  if (identical(tauprior, "Half cauchy")) function(t) bayesmeta::dhalfcauchy(t, scale = scaletau)
  else if (identical(tauprior, "Half normal")) function(t) bayesmeta::dhalfnormal(t, scale = scaletau)
  else tauprior
}

# bayesmeta() for the app's settings, called from here rather than from the
# server: bayesmeta keeps some arguments as promises, and a promise made in a
# session would make every saved model carry that session.
fitBayesmeta <- function(MA, tauprior, scaletau, mupriormean, mupriorsd) {
  y <- MA$es; sigma <- sqrt(MA$var); labels <- MA$study
  tp <- tauPriorFunction(tauprior, scaletau)
  mp <- c("mean" = mupriormean, "sd" = mupriorsd)
  bayesmeta::bayesmeta(y = y, sigma = sigma, labels = labels, tau.prior = tp, mu.prior = mp)
}

# ---- Credible intervals for every Bayesian result ----
# The app reports one kind of 95% credible interval, chosen in "Prior
# specifications" (input$intervalType, a display setting that refits nothing):
#   "hdi"  highest-density interval: the shortest interval holding 95% of the
#          posterior (the default; bayesmeta's own "shortest" intervals)
#   "eti"  equal-tailed interval: the 2.5% and 97.5% quantiles
intervalType <- function(type) if (identical(type, "eti")) "eti" else "hdi"
intervalNames <- function(type)
  if (intervalType(type) == "eti") c("2.5%", "97.5%") else c("HDI lower", "HDI upper")
intervalNote <- function(type) {
  if (intervalType(type) == "eti") "Intervals: 95% equal-tailed (the 2.5% and 97.5% quantiles of the posterior)."
  else "Intervals: 95% highest-density (the shortest interval holding 95% of the posterior)."
}
# bayesmeta / bmr name for the same choice
intervalMethod <- function(type) if (intervalType(type) == "eti") "central" else "shortest"

# The interval from posterior draws (HDI: exact for a unimodal posterior)
drawsInterval <- function(x, type = "hdi", level = 0.95) {
  x <- as.numeric(x)
  if (intervalType(type) == "eti")
    return(stats::setNames(unname(stats::quantile(x, c((1 - level) / 2, 1 - (1 - level) / 2))),
                           c("lower", "upper")))
  x <- sort(x); n <- length(x); k <- ceiling(level * n)
  w <- x[k:n] - x[seq_len(n - k + 1)]
  j <- which.min(w)
  c(lower = x[j], upper = x[j + k - 1])
}

# The interval of a distribution given by its CDF (a mixture, for example), with
# `brk` bracketing its support: quantiles by root-finding; the HDI as the
# shortest interval, by minimising its width over the lower tail probability
cdfInterval <- function(cdf, brk, type = "hdi", level = 0.95) {
  qf <- function(p) stats::uniroot(function(x) cdf(x) - p, brk, tol = 1e-10)$root
  if (intervalType(type) == "eti") return(c(lower = qf((1 - level) / 2), upper = qf(1 - (1 - level) / 2)))
  a <- stats::optimize(function(a) qf(a + level) - qf(a), c(1e-6, 1 - level - 1e-6), tol = 1e-8)$minimum
  c(lower = qf(a), upper = qf(a + level))
}

# A bayesmeta fit with its reported 95% intervals of the chosen kind: the summary
# (tau, mu, and theta = the prediction for a new study) and each study's shrunken
# estimate (x$theta, used by the forest plot).  Nothing is refitted.
bayesmetaIntervals <- function(x, type = "hdi") {
  m <- intervalMethod(type)
  if (identical(x$interval.type, m)) return(x)
  r <- c("95% lower", "95% upper")
  x$summary[r, "tau"]   <- x$post.interval(tau.level = .95, method = m)
  x$summary[r, "mu"]    <- x$post.interval(mu.level = .95, method = m)
  x$summary[r, "theta"] <- x$post.interval(theta.level = .95, predict = TRUE, method = m)
  for (i in seq_len(ncol(x$theta)))
    x$theta[r, i] <- x$post.interval(theta.level = .95, individual = i, method = m)
  x$interval.type <- m
  x
}
# its summary table for display, the interval rows named by their kind
bayesmetaSummaryTable <- function(x, type = "hdi") {
  s <- bayesmetaIntervals(x, type)$summary
  rownames(s)[match(c("95% lower", "95% upper"), rownames(s))] <- intervalNames(type)
  s
}

# Reformat the data.  returns a list
reformat.df <- function(df.input) {
  df.original <- df.input
  df <- df.original
  ################## Get list of variable factors from input data file ##############
  Variable.Factor.Names <-  colnames(select(df, Begin.Selection.Factors:End.Selection.Factors & !c(Begin.Selection.Factors, End.Selection.Factors)))
  ################## Get list of numeric selection variables from input data file ##############
  Variable.Numeric.Names <-  colnames(select(df, Begin.Selection.Numerics:End.Selection.Numerics & !c(Begin.Selection.Numerics, End.Selection.Numerics)))
  #
  # Add a column to mark the end of the original data file columns
  # if it does not already exist
  if(!("End.Original.Data" %in% colnames(df))) {df$"End.Original.Data" <- ""}    
  ################## Replace NAs in variable factors with "NA (missing)" string
  df <- dplyr::mutate_at(df, vars(Begin.Selection.Factors:End.Selection.Factors), as.character)
  for (vName in Variable.Factor.Names)  {
    df[is.na(df[,vName]), vName]  <- "NA (missing)"
  }
  ###### Change some columns to factors in case they were not already.  
  # Required columns that should be factors: Paper.and.Exp, Paper, Design
  # variable "Selection.Factors" should be factors as well
  df <- dplyr::mutate_at(df, vars(Paper.and.Exp, Paper, Design, Begin.Selection.Factors:End.Selection.Factors), as.factor)
  #
  ################# Create warnings for NAs in the variable numeric selection columns ####
  na.warning <- ""
  na.warning <- sapply(c(Variable.Numeric.Names, "N_Intervention"), function(nvname){
    if(nna <- sum(is.na(df[,nvname]))) {
      na.warning <- paste0(na.warning, "**WARNING!** ",'"', nvname,'"', " contained ", nna, " NAs (missing values), which have now been recoded as zeroes.")
    }
  })
  ################ Recode NAs in the variable numeric selection columns as zeroes #####
  for (vName in c(Variable.Numeric.Names, "N_Intervention"))  {
    df[is.na(df[,vName]), vName]  <- 0
  }
  #
  #  The input data file should contain columns for Experiment.Number and Effect.Size.Number
  #  for use in aggregating effects within each paper.
  #  The following lines are just in case an input file does not have those columns, perhaps
  #  because the papers each had only one experiment and one measurement.
  #
  if(!("Experiment.Number" %in% colnames(df))) {df$"Experiment.Number" <- 1}    # experiment number within a paper
  if(!("Effect.Size.Number" %in% colnames(df))) {df$"Effect.Size.Number" <- 1}  # effect size number within an experiment
  #
  # copy the "Paper.and.Exp" column to a "study" column.  
  # the study column is used by the aggregation functions
  df$study <- df$Paper.and.Exp
  #
  ###  The calculation functions expect yi and vi instead of g and g_var, so add those columns if needed:
  if(!("yi" %in% colnames(df))) {df$yi <- df$g}
  if(!("vi" %in% colnames(df))) {df$vi <- df$g_var}
  #
  # Check for newlines and other problem characters:
  hasBadCharacters <- check_and_alert_bad_chars(df)
  #
  # the function returns this list:
  dfout <- list(
    df.original = df.original,
    df = df, 
    Variable.Factor.Names = Variable.Factor.Names, 
    Variable.Numeric.Names =Variable.Numeric.Names, 
    na.warning = na.warning
    )
  dfout
}


# Generate function "likelihoodArea1"
## The likelihood function of the mean effect mu, rescaled to area 1 so that it can be
## drawn beside the prior and posterior densities (unscaled, it is of the order of
## 1e-15 for 79 studies and looks like a flat line at zero).  As in bayesmeta, tau is
## integrated out over its prior.  The joint log-likelihood is taken relative to its
## maximum, so many studies cannot underflow to zero.  NA if the area is not finite.
likelihoodArea1 <- function(bma, mu) {
  y <- bma$y
  s2 <- bma$sigma^2
  logJoint <- function(t, m) sum(dnorm(y, m, sqrt(t^2 + s2), log = TRUE))
  top <- logJoint(bma$ML["joint", "tau"], bma$ML["joint", "mu"])
  overTau <- function(f) {
    int <- integrate(Vectorize(function(t) exp(f(t) - top + bma$dprior(tau = t, log = TRUE))),
                     lower = 0, upper = Inf, rel.tol = 1e-6, abs.tol = 0,
                     stop.on.error = FALSE)
    if (int$message == "OK") int$value else NA_real_
  }
  # for a given tau, the integral over mu has a closed form
  area <- overTau(function(t) {
    w <- 1 / (t^2 + s2)
    logJoint(t, sum(w * y) / sum(w)) + 0.5 * log(2 * pi / sum(w))
  })
  vapply(mu, function(m) overTau(function(t) logJoint(t, m)), numeric(1)) / area
}

# Generate function "priorposteriorlikelihood.ggplot"
## Plots the prior and posterior densities and the likelihood function (rescaled to
## area 1).  With a weak prior the likelihood and the posterior nearly coincide, so
## the likelihood is a dashed line on top.
priorposteriorlikelihood.ggplot <- function(bma, lowerbound, upperbound) {
  effect <- seq(lowerbound, upperbound, length = 200)
  likelihood <- likelihoodArea1(bma, effect)
  colors <- c("posterior" = "#D55E00", "prior" = "#009E73", "likelihood" = "#0072B2")
  linetypes <- c("posterior" = "solid", "prior" = "dotted", "likelihood" = "dashed")
  devAskNewPage(ask = FALSE)
  ggplot(data = NULL, aes(x=effect,y=bma$dposterior(mu = effect))) + 
    geom_line(aes(x = effect, y = bma$dposterior(mu = effect), col = "posterior", linetype = "posterior")) + 
    geom_line(aes(x = effect, y = bma$dprior(mu = effect), col = "prior", linetype = "prior")) + 
    geom_line(aes(x = effect, y = likelihood, col = "likelihood", linetype = "likelihood"), na.rm = TRUE) +
    geom_vline(xintercept = 0, col = "gray") + 
    theme_minimal_hgrid(12) + 
    labs(x = "effect μ", y = "density (likelihood rescaled to area 1)", color = "legend", linetype = "legend",
         caption = if (anyNA(likelihood)) "The likelihood could not be rescaled to area 1, so it is not fully drawn.") + 
    scale_color_manual(values = colors) +
    scale_linetype_manual(values = linetypes)
}

# Generate function "tauprior.ggplot"
## Plots tau prior distribution
tauprior.ggplot <- function(bma) {
  effect <- seq(0, 2, length = 200)
  devAskNewPage(ask = FALSE)
  ggplot(data = NULL, aes(x=effect,y=bma$dprior(tau = effect))) + 
    geom_line(aes(x = effect, y = bma$dprior(tau = effect))) + 
    geom_vline(xintercept = 0, col = "gray") + 
    theme_minimal_hgrid(12) + 
    labs(x = "heterogeneity τ", y = "probability density") 
}

# Generate function "robustness"
## Plots Bayes factor robustness BF10 or BF01 depending on which is > 1
robustness  <- function(MA,SD, tauprior) {
  narrow <- bayesmeta(y = MA$es,sigma = sqrt(MA$var), labels = MA$study, 
                      tau.prior = tauprior, 
                      mu.prior = c("mean" = 0, "sd" = (SD/2)))
  default <- bayesmeta(y = MA$es,sigma = sqrt(MA$var), labels = MA$study, 
                       tau.prior = tauprior, 
                       mu.prior = c("mean" = 0, "sd" = 1.5))
  user <- bayesmeta(y = MA$es,sigma = sqrt(MA$var), labels = MA$study, 
                    tau.prior = tauprior, 
                    mu.prior = c("mean" = 0, "sd" = SD))
  wide <- bayesmeta(y = MA$es,sigma = sqrt(MA$var), labels = MA$study, 
                    tau.prior = tauprior, 
                    mu.prior = c("mean" = 0, "sd" = SD+1))
  ultrawide <- bayesmeta(y = MA$es,sigma = sqrt(MA$var), labels = MA$study, 
                         tau.prior = tauprior, 
                         mu.prior = c("mean" = 0, "sd" = SD+2))
  BFS <- if(user$bayesfactor[1,2]  < 1) {  #choosing between plotting BF01 vs. BF10
    defaultBFS <- 1/default$bayesfactor[1,2]
    yLabel <- "BF10"
    firstHypothesis <- "H1"
    secondHypothesis <- "H0"
    c(1/narrow$bayesfactor[1,2], 1/user$bayesfactor[1,2], 1/wide$bayesfactor[1,2], 1/ultrawide$bayesfactor[1,2])
  } else {
    defaultBFS <- default$bayesfactor[1,2]
    yLabel <- "BF01"
    firstHypothesis <- "H0"
    secondHypothesis <- "H1"
    c(narrow$bayesfactor[1,2], user$bayesfactor[1,2], wide$bayesfactor[1,2], ultrawide$bayesfactor[1,2])
  }
  SDS <- c(SD/2,SD,SD+1,SD+2)
  names <- c("Narrow", "User","Wide","Ultrawide")
  deflabel <- data.frame(Ref = "Default", val = 1.5, stringsAsFactors = F)
  ggplot(data = NULL, aes(SDS,BFS)) +
    geom_hline(yintercept = 1, color = "grey", size = 0.3, alpha = .6) + 
    geom_hline(yintercept = 3, color = "grey", size = 0.3, alpha = .6) + 
    geom_hline(yintercept = 10, color = "grey", size = 0.3, alpha = .6) + 
    geom_hline(yintercept = 30, color = "grey", size = 0.3, alpha = .6) + 
    geom_vline(xintercept = 1.5, color = "#D55E00", size = 0.3, alpha = .4) +
    geom_point(aes(SDS,BFS), alpha = .75) + 
    geom_text(aes(label = round(BFS, digits = 2)), hjust = -0.75) +
    geom_point(aes(1.5, defaultBFS), alpha = .75) +
    scale_x_continuous(breaks = c(SDS, 1.5), limits = c(SDS[1]-.5,SDS[4]+3)) +
    scale_y_continuous(limits = c(0,max(BFS)+10)) +
    geom_line(aes(SDS,BFS), alpha = .4) +
    geom_text(aes(label = names),vjust = -1) +
    geom_text(mapping = aes(x = val, y = 0, label = Ref, hjust = -.2, vjust = -1), data = deflabel, color = "#D55E00") +
    labs(x = "standard deviations", y = yLabel) +
    theme_cowplot(12) +
    annotate("text", label = paste("Moderate evidence for", firstHypothesis), x = SDS[4] + 2, y = 6.5) + #3-10
    annotate("text", label = paste("Strong evidence for", firstHypothesis), x = SDS[4] + 2, y = 20) + #10-30
    annotate("text", label = paste("Very strong evidence for", firstHypothesis), x = SDS[4] + 2, y = (BFS[4]+10+30)/2) + #30-100
    annotate("text", label = paste("Anecdotal evidence for", firstHypothesis), x = SDS[4] + 2, y = 2) + #1-3
    annotate("text", label = paste("Anecdotal evidence for", secondHypothesis), x = SDS[4] + 2, y = 0) #0-1
}

# Generate function "is_outlier"
## Check for outliers
is_outlier <- function(x) {
  return(x < quantile(x, 0.25) - 1.5 * IQR(x) | x > quantile(x, 0.75) + 1.5 * IQR(x))
}


################### Helper functions for frequentist analysis ########################

# Generate function "myMareg
## Meta analysis regression with summary, forest and funnel plot
myMareg <- function(formula = es~1,
                    var = var,
                    data,
                    addfit_forest = T) {
  model <- mareg(formula = formula,
                 var = var,
                 data = data,
                 slab = data$study)
  
  result <- list(summary(model),
                 confint(model),
                 metafor::forest.rma(x = model, showweights = T, addfit = addfit_forest,
                                     order = "obs",
                                     xlim=c(-10,8)),
                 funnel(model, xlab = "Observed outcome"))
  listnames <- c("Modelsummary", "Model-Fit", "Forestplot", "Funnelplot")
  names(result) <- listnames
  return(result)
  
}

# Generate function "myCoef"
## Coefficients table
myCoef <- function(coef){
  coef<-round(coef,digits = 3)
  DT::datatable(coef,
                rownames=c("Intercept"),
                colnames=c("b","S.E.","z","lower CI","upper CI","p"))
}

# Generate function "myFit"
## Model fit
myFit <- function(fit){
  fit<-round(fit,digits = 3)
  DT::datatable(fit)
}

# Generate function "myUni"
## Model uniqueness
myUni<-function(rand){
  uni<-as.data.frame(rand)
  uni$estimate<-round(uni$estimate,digits = 2)
  uni$ci.lb<-round(uni$ci.lb,digits = 2)
  uni$ci.ub<-round(uni$ci.ub,digits = 2)
  DT::datatable(uni,
                colnames = c("estimate","lower CI","upper CI"))
}



########################### Functions for users adding a study ##########
# calculate effect size from user input
##
isok <- function(x){
  # returns true if x exists and is truthy; false otherwise
  # useful for validating input fields before using them
  xname <- as.list(sys.call())[[2]]
  if(exists(xname)){isTruthy(x)} else {FALSE}
}
#
getEffectSize <- function(g=NA, g_var=NA, d=NA, d_var=NA, mean_E=NA, mean_C=NA,
                  var_E=NA, var_C=NA, var_type=NA, N_Total=NA, N_Intervention=NA, 
                  N_Control=NA, Design="between", r = r_estimate,
                  reverseCode="No") {
  if  (!isTruthy(g)  |  !isTruthy(g_var)) {
    if (!isTruthy(d) | !isTruthy(d_var) ) {  
      if (!isTruthy(N_Control) |  !isTruthy(N_Intervention)) {
      } #throw an error: must specify Ns
      if (!isTruthy(mean_E) |  !isTruthy(mean_C)) {
        message("Add throwing an error here for means"); return(NA)}   #throw an error: must specify control group SD
      type <- "E-C"
      if (reverseCode =="Yes") {
        type <- "C-E"
        mean_E <- -mean_E
        mean_C <- -mean_C
      }
      if (!isTruthy(var_C)) {
        message("Add throwing an error here; no control SD provided***"); return(NA)} #throw an error: must specify control group SD
      if (var_type == "Standard deviation"){
        sd2i <- var_C
        sd1i <- var_E
      } else if (var_type == "Variance"){
        sd2i <- sqrt(var_C)
        sd1i <- sqrt(var_E)
      } else if (var_type == "Standard error") {
        if (Design == "between") {
          sd2i <- var_C * sqrt(N_Control)
          sd1i <- var_E * sqrt(N_Intervention)
        } else { # within: every participant contributes to both conditions
          sd2i <- var_C * sqrt(N_Total)
          sd1i <- var_E * sqrt(N_Total)
        }
      }
      #
      # calculate g for a between design from group means and SDs
      if (Design == "between"){
        if (!isTruthy(var_E)) { # using control SD only; SDM1 for between groups design
          gcalc <- metafor::escalc (measure = "SMD1", vtype = "LS2",
                           m1i = mean_E, m2i = mean_C,
                           sd2i = sd2i, n1i = N_Intervention, n2i = N_Control)
        } else { # using both control SD and intervention SD;  SMD for between groups design
          gcalc <- metafor::escalc (measure = "SMD", vtype = "LS2",
                           m1i = mean_E, m2i = mean_C, 
                           sd1i = sd1i, sd2i = sd2i, n1i = N_Intervention, n2i = N_Control)   
        }
      }
      else { # for within designs (anything other than "between")
        if (!isTruthy(var_E)) { # using control SD only; SMCR for within group design
          gcalc <- metafor::escalc (measure = "SMCR", vtype = "LS2",
                           m1i = mean_E, m2i = mean_C,
                           sd1i = sd2i, ni = N_Total, ri = r)   # using SD of the control condition sd2i
        } else { # using both control SD and intervention SD; SMCRPH for within group design
          # SMCRPH standardizes by sqrt((sd1i^2 + sd2i^2)/2), so g is on the same raw-score
          # metric as SMD, SMD1 and SMCR and does not depend on r when the SDs differ.
          # (SMCC, used in v1.5.1 and earlier, standardized by the SD of the change scores.)
          # Default vtype "LS": Bonett's (2008) variance for unequal variances at the two occasions.
          gcalc <- metafor::escalc (measure = "SMCRPH",
                           m1i = mean_E, m2i = mean_C,
                           sd1i = sd1i, sd2i = sd2i, ni = N_Total, ri = r)
        }
      }
      g <- gcalc$yi[[1]]
      g_var <- gcalc$vi
    } else {  # if d and d_var were provided by the user
      # calculate g from d, using the functions from Vasilev et al., 2022 
      g <- Hedges_g(d = d, design = Design, N_C = N_Control, N_E = N_Intervention, N = N_Total)
      g_var <- Hedges_g_var(d_var = d_var, design = Design, N_C = N_Control, N_E = N_Intervention, N = N_Total)
    }
  } # should have g and g_var at this point to return in a list
  req(g)
  req(g_var)
  list(yi = g, vi = g_var)
}
###########  End of function for calculating g and g_var from user input #############

########## Relabel tau priors in saved-model files from older app versions ###########
# The half-normal tau prior option was labeled "Half student t" in earlier versions
# (including the published Allbritton et al. and Wolf et al. apps), although the fitted prior was always
# dhalfnormal().  Cached model lists saved under the old label are relabeled here so
# they still match the current "Half normal" cache key when uploaded.
normalizeTauPriorLabels <- function(listPrevious) {
  lapply(listPrevious, function(row) {
    if (identical(row$tauprior, "Half student t")) row$tauprior <- "Half normal"
    row
  })
}

########## Function for checking for previously calculated bma models ###########
## Numeric prior values may arrive as integer or double depending on how the
## browser serialized the input (0 vs 0.0), and saved-model files contain both
## typings for the same setting; compare them by VALUE, not type (a bare
## identical() would refuse to match 0L against 0 and force a needless refit).
## NULL and NA compare equal to themselves (both map through as.numeric()).
samePriorValue <- function(a, b) identical(as.numeric(a), as.numeric(b))

## Is a cached MA table the same data as the current one?  Used by every cache
## lookup in place of identical().  Numeric columns that went through
## aggregation (es, var) can differ in their last bits between R versions,
## math libraries and operating systems, and identical() then silently misses
## the cache and forces a slow refit (the "Papers"-aggregation seeds missed on
## 2 es and 3 var values that printed identically).  So numeric columns
## (integer or double) must agree to a relative tolerance of 1e-10 -- far below
## any difference that could change a fitted model -- while everything else
## (column names and order, row count, character/logical columns, NA
## positions) must match exactly, except that in text NA, "" and "NA" all count
## as missing (a .csv cannot keep them apart).  Factors are compared as character, because
## factor levels are recorded differently on different platforms.
sameMAData <- function(a, b, tolerance = 1e-10) {
  a <- as.data.frame(a) %>% mutate_if(is.factor, as.character)
  b <- as.data.frame(b) %>% mutate_if(is.factor, as.character)
  if (!identical(names(a), names(b)) || nrow(a) != nrow(b)) return(FALSE)
  for (col in names(a)) {
    x <- a[[col]]; y <- b[[col]]
    if (is.numeric(x) && is.numeric(y)) {
      x <- as.numeric(x); y <- as.numeric(y)
      if (!identical(is.na(x), is.na(y))) return(FALSE)
      ok <- !is.na(x) & x != y            # x != y is FALSE for equal values, incl. equal Infs
      if (any(ok) && any(abs(x[ok] - y[ok]) > tolerance * pmax(1, abs(x[ok]), abs(y[ok]))))
        return(FALSE)
    } else {
      # text (or a column that is text in one table and numeric in the other):
      # compared as text, with NA, an empty string and the text "NA" all meaning
      # "missing", as a .csv reader takes them -- so the same data read from a
      # .csv and from an .Rda (the built-in data keeps "" and "NA" as text) match
      x <- as.character(x); y <- as.character(y)
      x[is.na(x) | x == "NA"] <- ""; y[is.na(y) | y == "NA"] <- ""
      if (!identical(unname(x), unname(y))) return(FALSE)
    }
  }
  TRUE
}

##############################################################################
################ Structured sampling covariance (sharing table) ##############
## By default the multilevel models correlate the sampling errors of EVERY pair
## of effect sizes from the same paper at rho (metafor::vcalc, "flat").  A
## sharing table states instead which effect sizes were computed from
## overlapping data, so that only those pairs are correlated.
##
## Format: a .csv with columns ID and unit, one line per membership.  ID is the
## data file's ID column; unit is any label.  An effect size may belong to
## several units (e.g. its own sample AND a control group it shares with other
## treatment arms), which a partition such as vcalc(subgroup =) cannot express.
##
## Rule: two effect sizes have correlated sampling errors (at rho) if and only if
## they belong to at least one unit in common, or have the same ID.  Every other
## pair is independent, including pairs from different experiments of one paper.
## The diagonal is always the effect sizes' own sampling variances.  Effect sizes
## absent from the table are therefore independent of all others.

## Read and check a sharing table.  Returns a data frame with character columns
## ID and unit (blank lines and exact duplicates removed); stops with a message
## the app can show if the file cannot be used.
readSharingTable <- function(path) {
  st <- utils::read.csv(path, colClasses = "character", check.names = FALSE,
                        strip.white = TRUE, na.strings = c("", "NA"))
  names(st) <- trimws(names(st))
  if (!all(c("ID", "unit") %in% names(st)))
    stop("a sharing table needs the columns ID and unit (found: ",
         paste(names(st), collapse = ", "), ")")
  st <- st[!is.na(st$ID) & !is.na(st$unit), c("ID", "unit")]
  if (!nrow(st)) stop("the sharing table has no complete ID/unit lines")
  st <- unique(st)
  rownames(st) <- NULL
  st
}

## The 0/1 "shares data" matrix for effect sizes with the given IDs, in that
## order (diagonal 0).  IDs are compared as character.
sharingAdjacency <- function(ids, sharing) {
  ids <- as.character(ids)
  n <- length(ids)
  st <- sharing[as.character(sharing$ID) %in% ids, , drop = FALSE]
  A <- outer(ids, ids, "==")                       # same ID always shares
  if (nrow(st)) {
    units <- unique(as.character(st$unit))
    ## membership matrix: effect-size rows x units
    M <- matrix(0, n, length(units))
    idRows <- split(seq_len(n), ids)
    for (k in seq_len(nrow(st))) {
      M[idRows[[as.character(st$ID[k])]], match(as.character(st$unit[k]), units)] <- 1
    }
    A <- A | (tcrossprod(M) > 0)
  }
  diag(A) <- FALSE
  A * 1
}

## The largest common rho for which the structured covariance is positive
## definite.  The correlation matrix is I + rho * A, which is positive definite
## exactly when rho < -1 / (smallest eigenvalue of A); scaling by the standard
## errors does not change that.  Dropping effect sizes can only raise the
## ceiling (eigenvalue interlacing).  Inf when nothing is shared.
sharingRhoCeiling <- function(A) {
  if (!any(A != 0)) return(Inf)
  -1 / min(eigen(A, symmetric = TRUE, only.values = TRUE)$values)
}

## Known sampling covariance matrix of the effect sizes in d (columns ID, var,
## Paper), in the row order of d.
##   sharing = NULL: the flat structure, returned exactly as metafor::vcalc()
##     gives it (every within-paper pair at rho).
##   sharing = a table from readSharingTable(): the structured covariance, as a
##     plain matrix with attributes "ids" (the IDs it was built for, in order),
##     "rhoCeiling", "nUnmatched" (effect sizes not in the table) and "nShared"
##     (pairs correlated).  Stops if rho is at or above the ceiling: no joint
##     distribution has those correlations, so the selection, the table or rho
##     must change.
buildSamplingV <- function(d, rho = 0.5, sharing = NULL) {
  n <- nrow(d)
  if (is.null(sharing))
    return(metafor::vcalc(vi = d$var, cluster = d$Paper, obs = seq_len(n), rho = rho))
  ids <- as.character(d$ID)
  A <- sharingAdjacency(ids, sharing)
  ceiling <- sharingRhoCeiling(A)
  if (rho > 0 && rho >= ceiling - 1e-8)
    stop(sprintf(paste("with this sharing table and selection, rho must be below %.3f",
                       "for the sampling covariance matrix to be positive definite",
                       "(rho = %s was set).  Lower rho, or check the sharing table."),
                 ceiling, format(rho)))
  s <- sqrt(as.numeric(d$var))
  V <- (diag(n) + rho * A) * outer(s, s)
  attr(V, "ids") <- ids
  attr(V, "rhoCeiling") <- ceiling
  attr(V, "nUnmatched") <- sum(!ids %in% as.character(sharing$ID))
  attr(V, "nShared") <- sum(A) / 2
  V
}

## brms::fcor() matches a covariance matrix to the data BY POSITION and checks no
## labels, so a misaligned matrix gives plausible-looking wrong results with no
## error.  Check, immediately before fitting, that V is square, symmetric, the
## size of d, and (when it records them) built for d's IDs in d's order.
assertVAligned <- function(V, d) {
  V <- as.matrix(V)
  ok <- nrow(V) == ncol(V) && nrow(V) == nrow(d) &&
        isTRUE(all.equal(unname(V), unname(t(V)), check.attributes = FALSE)) &&
        (is.null(attr(V, "ids")) || identical(attr(V, "ids"), as.character(d$ID)))
  if (!ok) stop("internal error: the sampling covariance matrix does not match the data rows")
  invisible(TRUE)
}

## Summary of how a sharing table applies to a set of effect sizes (columns ID,
## Paper), for the app's status line: rows matched and unmatched, pairs
## correlated, the rho ceiling, and the number of table IDs not in the data.
sharingSummary <- function(d, sharing, allIds = d$ID) {
  ids <- as.character(d$ID)
  A <- sharingAdjacency(ids, sharing)
  list(nRows = length(ids),
       nUnmatched = sum(!ids %in% as.character(sharing$ID)),
       nShared = sum(A) / 2,
       rhoCeiling = sharingRhoCeiling(A),
       nTableIdsNotInData = length(setdiff(unique(as.character(sharing$ID)),
                                           as.character(allIds))))
}

## Cache key for the part of a sharing table that applies to the effect sizes
## with the given IDs: NULL for the flat structure, otherwise the sorted
## memberships of those IDs (character(0) if none apply, which is still the
## structured model -- all of them independent -- and so differs from NULL).
sharingKey <- function(sharing, ids) {
  if (is.null(sharing)) return(NULL)
  st <- sharing[as.character(sharing$ID) %in% as.character(ids), , drop = FALSE]
  sort(paste(as.character(st$ID), as.character(st$unit), sep = "\t"))
}

##############################################################################
################ Restored selections against changed data ####################
## The levels of a data column, as the selection checklists offer them
dataLevels <- function(df, v) {
  lv <- levels(df[[v]])
  if (is.null(lv)) sort(unique(as.character(df[[v]]))) else lv
}

## Filters in a restored selections list that exclude rows of the CURRENT data
## although (as far as the file can tell) nobody chose to exclude them: a range
## slider saved at the full range of the data of the time, which the data now
## extend beyond, and checklist levels that did not exist when the file was saved.
## Files saved before v1.6 have no record of the data at save time
## (atSave = NULL); then every restored filter that excludes rows is listed, since
## deliberate exclusions and new values cannot be told apart.  Returns a data
## frame (one row per filter) with the values that would include those rows.
staleSelectionCases <- function(sel, atSave, df, sliders, checks) {
  out <- list()
  for (v in intersect(sliders, names(sel))) {
    s <- suppressWarnings(as.numeric(unlist(sel[[v]])))
    x <- suppressWarnings(as.numeric(df[[v]]))
    if (length(s) != 2 || anyNA(s) || !length(x)) next
    n <- sum(x < s[1] | x > s[2], na.rm = TRUE)
    if (!n) next
    old <- if (!is.null(atSave)) suppressWarnings(as.numeric(unlist(atSave$ranges[[v]])))
    if (length(old) == 2) {
      tol <- 1e-9 * max(1, abs(old))
      if (!(s[1] <= old[1] + tol && s[2] >= old[2] - tol)) next   # a deliberate range
      what <- sprintf("saved at the full range of the data then (%s to %s); the data now run from %s to %s",
                      format(old[1]), format(old[2]), format(min(x, na.rm = TRUE)), format(max(x, na.rm = TRUE)))
    } else {
      what <- sprintf("saved as %s to %s; the data run from %s to %s",
                      format(s[1]), format(s[2]), format(min(x, na.rm = TRUE)), format(max(x, na.rm = TRUE)))
    }
    out[[length(out) + 1]] <- list(id = v, type = "range", what = what, rows = n,
                                   value = list(c(min(s[1], x, na.rm = TRUE), max(s[2], x, na.rm = TRUE))))
  }
  for (v in intersect(c(checks, "included"), names(sel))) {
    col <- if (v == "included") "Paper.and.Exp" else v
    if (!col %in% names(df)) next
    lv <- dataLevels(df, col)
    saved <- as.character(unlist(sel[[v]]))
    missing <- setdiff(lv, saved)
    if (!is.null(atSave) && !is.null(atSave$levels)) {
      oldLv <- as.character(unlist(atSave$levels[[v]]))
      if (!length(oldLv) && is.null(atSave$levels[[v]])) next    # not recorded for this filter
      missing <- setdiff(missing, oldLv)
    }
    if (!length(missing)) next
    n <- sum(as.character(df[[col]]) %in% missing)
    if (!n) next
    what <- paste0(if (!is.null(atSave)) "new since the save: " else "not ticked: ",
                   paste(utils::head(missing, 6), collapse = "; "),
                   if (length(missing) > 6) sprintf("; and %d more", length(missing) - 6) else "")
    out[[length(out) + 1]] <- list(id = v, type = "levels", what = what, rows = n,
                                   value = list(union(intersect(lv, saved), missing)))
  }
  if (!length(out)) return(NULL)
  data.frame(id = vapply(out, `[[`, "", "id"), type = vapply(out, `[[`, "", "type"),
             what = vapply(out, `[[`, "", "what"), rows = vapply(out, `[[`, 0, "rows"),
             value = I(lapply(out, function(o) o$value[[1]])), stringsAsFactors = FALSE)
}

checkOldModels <- function(listPrevious, MA, tauprior, mupriorsd, scaletau, mupriormean, prevMAsNoFactors) {
  return_bma <- FALSE
  if(length(listPrevious)) {
    MA <- as.data.frame(MA) 
    MA <-  MA %>% mutate_if(is.factor, as.character)
    for (i in seq_along(listPrevious)) {
      ma_previous <- as.data.frame(prevMAsNoFactors[[i]]) 
      if (sameMAData(ma_previous, MA) &&
          identical(listPrevious[[i]]$tauprior, tauprior) &&
          samePriorValue(listPrevious[[i]]$mupriorsd, mupriorsd) &&
          samePriorValue(listPrevious[[i]]$scaletau, scaletau) &&
          samePriorValue(listPrevious[[i]]$mupriormean, mupriormean)
      )  {
        return_bma <- listPrevious[[i]]$bma
        break
      }
    }
  }
  if(isTruthy(return_bma)) return_bma else FALSE
}

########## Function for checking for previously calculated bmr (Bayesian meta-regression) models ###########
# Like checkOldModels(), but the cache key also includes the moderator variable name,
# so that a bmr model is only reused when the data, priors, AND moderator all match.
# (Bayesian meta-regression models are expensive to build, so we never recompute one we already have.)
checkOldBmrModels <- function(listPrevious, MA, tauprior, mupriorsd, scaletau, mupriormean, moderatorName) {
  return_bmr <- FALSE
  if(length(listPrevious)) {
    MA <- as.data.frame(MA)
    MA <-  MA %>% mutate_if(is.factor, as.character)
    for (i in seq_along(listPrevious)) {
      ma_previous <- as.data.frame(listPrevious[[i]]$MA)
      ma_previous <- ma_previous %>% mutate_if(is.factor, as.character)
      if (sameMAData(ma_previous, MA) &&
          identical(listPrevious[[i]]$moderatorName, moderatorName) &&
          identical(listPrevious[[i]]$tauprior, tauprior) &&
          samePriorValue(listPrevious[[i]]$mupriorsd, mupriorsd) &&
          samePriorValue(listPrevious[[i]]$scaletau, scaletau) &&
          samePriorValue(listPrevious[[i]]$mupriormean, mupriormean)
      )  {
        return_bmr <- listPrevious[[i]]$bmr
        break
      }
    }
  }
  if(isTruthy(return_bmr)) return_bmr else FALSE
}

########## Function for checking for previously created BF robust plots ###########
checkOldPlots <- function(listPrevious, MA, tauprior, mupriorsd, scaletau, robust) {
  return_robustggplot <- FALSE
  if(length(listPrevious)) {
    MA <- as.data.frame(MA) 
    MA <-  MA %>% mutate_if(is.factor, as.character)
    for (i in seq_along(listPrevious)) {
      ma_previous <- listPrevious[[i]]$MA 
      if (sameMAData(ma_previous, MA) &&
          samePriorValue(listPrevious[[i]]$mupriorsd, mupriorsd) &&
          samePriorValue(listPrevious[[i]]$scaletau, scaletau) &&
          identical(listPrevious[[i]]$robust , robust)
          )  {
        return_robustggplot <- listPrevious[[i]]$robustggplot
        break
      }
    }
  }
  if(isTruthy(return_robustggplot)) return_robustggplot else FALSE
}

## A study added with "Add a Study" as a one-row data frame, its columns converted to the
## types of the same columns in the data it is added to, so that dplyr::bind_rows() can
## combine them: where the data's column is text (character or factor) the new value
## becomes text, and where it is numeric the new value becomes a number.  For example, a
## data file whose Experiment.Number column holds labels such as "1b" is read as text,
## while the form enters the experiment number as a number.  Columns that are empty in
## the data, or that the data does not have, keep the new value's type.  (v1.6.1)
matchColumnTypes <- function(new, data) {
  for (n in intersect(names(new), names(data))) {
    old <- data[[n]]
    if (all(is.na(old))) next
    if (is.character(old) || is.factor(old)) new[[n]] <- as.character(new[[n]])
    else if (is.numeric(old) && !is.numeric(new[[n]])) new[[n]] <- suppressWarnings(as.numeric(new[[n]]))
  }
  new
}

########## Functions for generating R code

removeColons <- function(df) {
  # the shiny app can't handle colons in the column names, so change them to underscores
  original_colnames <- colnames(df)
  colnames(df) <- gsub(":", "_", colnames(df))
  new_colnames <- colnames(df)
  #
  if(any(new_colnames != original_colnames)) {
    if (shiny::isRunning()) {
      shinyalert(
        title = "Your datafile column names contained colons, which may break the app.  They were changed to underscores.",
        type = "warning",
        showCancelButton = F,
        confirmButtonText = "OK, I understand",
      )
    } else {
      warning("Your datafile column names contained colons, which may break the app.  They were changed to underscores.")
    }
    #
  } 
  return(df)
}

removeBadCharacters  <- function(df) {  # remove newlines, etc.
  chars_to_remove <- c("\\r", "\\n", "\\t", "\\f")
  pattern <- paste(chars_to_remove, collapse = "|")
  #
  df_clean <- as.data.frame(lapply(df, function(column) {
    original_type <- class(column)
    
    if (original_type %in% c("character", "factor")) {
      column_as_char <- as.character(column)
      column_cleaned <- gsub(pattern, "", column_as_char)
      if (original_type == "factor") {
        column_cleaned <- factor(column_cleaned)
      }
      return(column_cleaned)
    } else {
      return(column)  # Keep other types unchanged
    }
  }), stringsAsFactors = FALSE)
  #
  return(df_clean)
}

removeBadCharactersFromString <- function(inputString) {  # remove problematic characters, like " \r \n
  # Define the characters to remove: carriage returns, newlines, tabs, and form feeds
  chars_to_remove <- c("\r", "\n", "\t",  "\f")
  pattern <- paste(chars_to_remove, collapse = "|")
  #
  # Remove the defined characters from the input string
  cleanedString <- gsub(pattern, "", inputString)
  #
  return(cleanedString)
}

replaceBadCharacters <- function(df) {
  chars_to_remove <- c("\\r", "\\n", "\\t", "\\f")
  pattern <- paste(chars_to_remove, collapse = "|")
  #
  df_clean <- as.data.frame(lapply(df, function(column) {
    original_type <- class(column)
    
    if (original_type %in% c("character", "factor")) {
      column_as_char <- as.character(column)
      column_cleaned <- gsub(pattern, " ", column_as_char)
      if (original_type == "factor") {
        column_cleaned <- factor(column_cleaned)
      }
      return(column_cleaned)
    } else {
      return(column)  # Keep other types unchanged
    }
  }), stringsAsFactors = FALSE)
  #
  return(df_clean)
}

replaceBadCharactersFromString <- function(inputString) {  # replace problematic characters, like " \r \n with a space
  # Define the characters to remove: carriage returns, newlines, tabs, and form feeds
  chars_to_remove <- c("\r", "\n", "\t",  "\f")
  pattern <- paste(chars_to_remove, collapse = "|")
  #
  # Remove the defined characters from the input string
  cleanedString <- gsub(pattern, " ", inputString)
  #
  return(cleanedString)
}

check_for_bad_chars <- function(df) {   # check for newlines and other problematic characters
  # Define the pattern to search for bad characters
  # \r - carriage return, \n - newline, \t - tab, \f - form feed
  pattern <- "[\r\n\t\f]"
  #
  # Use apply to check each element of the dataframe
  contains_special_chars <- apply(df, c(1, 2), function(x) {
    # Check if the current element matches the pattern
    return(grepl(pattern, x))
  })
  #
  # If any element contains special (bad) characters, return TRUE
  if (any(contains_special_chars)) {
    return(TRUE)
  } else {
    return(FALSE)
  }
}

# Function to warn of bad characters in the uploaded data in the Shiny app
check_and_alert_bad_chars <- function(df) {
  # Check if any bad characters are present
  contains_bad_chars <- check_for_bad_chars(df)
  #
  # If bad characters are found, display the shinyalert
  if(contains_bad_chars) {
    if (shiny::isRunning()) {
      shinyalert(
        title = "Your datafile contains newlines, carriage returns, or other problematic characters. This probably will not affect the interactive analysis, but it could cause problems in the downloaded R or R Markdown code.",
        type = "warning",
        showCancelButton = F,
        confirmButtonText = "OK, I understand",
      )
    } else {
      warning("Your datafile contains newlines, carriage returns, or other problematic characters. This could cause problems in the downloaded R or R Markdown code.")
    }
    #
    return(TRUE) # Return TRUE to indicate bad characters were found
  } else {
    return(FALSE) # Return FALSE to indicate no bad characters were found
  }
}



#######################################################################################
## choicesWithCounts()  [added 2026-07-14: count badges on selection-factor checkboxes]
#######################################################################################
# Build a NAMED choices vector for checkboxGroupInput so each level's checkbox label
# shows how much data sits behind it, e.g.  "Instruction_NatFreq  [70 ES, 12 studies]".
#
# Key property: the VALUES returned are the plain level strings (identical to the old
# choices = levels(df[,varName])), so input[[varName]] is unchanged and all downstream
# filtering works exactly as before -- only the displayed label gains a count badge.
#
# Counts are static totals over the whole current data set (the count that answers
# "how much data exists for this level", which is the feasibility question this feature
# is for). They do NOT update as you tick/untick other factors.
choicesWithCounts <- function(df, varName, studyCol = "Paper") {
  lvls <- levels(df[[varName]])
  if (is.null(lvls)) lvls <- sort(unique(as.character(df[[varName]])))
  v <- as.character(df[[varName]])
  rowCounts <- vapply(lvls, function(l) sum(v == l, na.rm = TRUE), integer(1))
  if (!is.null(df[[studyCol]])) {
    st <- as.character(df[[studyCol]])
    studyCounts <- vapply(lvls, function(l) length(unique(st[!is.na(v) & v == l])),
                          integer(1))
    labs <- sprintf("%s  [%d ES, %d studies]", lvls, rowCounts, studyCounts)
  } else {
    labs <- sprintf("%s  [%d ES]", lvls, rowCounts)
  }
  stats::setNames(lvls, labs)   # names = display labels, values = level strings
}

#######################################################################################
## applyAllFilters()  [added for the Descriptives tab]
#######################################################################################
# Return the rows of df that pass ALL of the current sidebar study-selection filters
# (Design, Publication.Year, N_Intervention, include/exclude specific studies, and the
# file-defined selection factors and numerics).  Same per-row PASS-vector logic as
# dynamicChoicesAllTargets() below, but with no filter excluded, giving the "currently
# selected" subset LIVE (without waiting for a Recalculate).  Filters whose inputs have
# not rendered yet (NULL) are skipped, matching the badge logic.
applyAllFilters <- function(df, input, factorNames, numericNames) {
  pass <- rep(TRUE, nrow(df))
  and  <- function(ok) { ok[is.na(ok)] <- FALSE; pass <<- pass & ok }
  if (!is.null(input$Design))
    and(as.character(df$Design) %in% input$Design)
  if (!is.null(input$Publication.Year))
    and(df$Publication.Year >= input$Publication.Year[1] &
        df$Publication.Year <= input$Publication.Year[2])
  if (!is.null(input$N_Intervention))
    and(df$N_Intervention >= input$N_Intervention[1] &
        df$N_Intervention <= input$N_Intervention[2])
  if (!is.null(input$included))
    and(as.character(df$Paper.and.Exp) %in% input$included)
  for (vn in factorNames) if (!is.null(input[[vn]]))
    and(as.character(df[[vn]]) %in% input[[vn]])
  for (vn in numericNames) { rng <- input[[vn]]
    if (!is.null(rng)) and(df[[vn]] >= rng[1] & df[[vn]] <= rng[2]) }
  df[pass, , drop = FALSE]
}

#######################################################################################
## Descriptives table builders  [used by the Descriptives tab AND the downloaded
## reproducibility code, so they live here rather than in descriptives_server.R]
#######################################################################################

## Frequency table for one factor: one row per level in `lvls` (typically the
## levels ticked in the sidebar, so zero counts stay visible), with effect-size
## and distinct-study counts, plus a "(missing)" row when NA values are present.
descFreqTable <- function(d, varName, lvls, studyCol = "Paper") {
  st <- as.character(d[[studyCol]])
  x  <- as.character(d[[varName]])
  nES   <- vapply(lvls, function(l) sum(!is.na(x) & x == l), integer(1))
  nStud <- vapply(lvls, function(l) length(unique(st[!is.na(x) & x == l])), integer(1))
  freqTable <- data.frame(Level = lvls, `n ES` = nES, `k studies` = nStud,
                          `% of ES` = if (nrow(d) > 0) 100 * nES / nrow(d) else 0,
                          check.names = FALSE)
  if (any(is.na(x))) {
    freqTable <- rbind(freqTable,
                       data.frame(Level = "(missing)", `n ES` = sum(is.na(x)),
                                  `k studies` = length(unique(st[is.na(x)])),
                                  `% of ES` = 100 * sum(is.na(x)) / nrow(d),
                                  check.names = FALSE))
  }
  freqTable
}

## Summary statistics for numeric variables: one row per variable.
descNumericSummaryTable <- function(d, varNames) {
  do.call(rbind, lapply(varNames, function(v) {
    x <- suppressWarnings(as.numeric(d[[v]]))
    n <- sum(!is.na(x))
    if (n == 0) {
      data.frame(Variable = v, n = 0L, Mean = NA_real_, SD = NA_real_,
                 Median = NA_real_, Min = NA_real_, Max = NA_real_,
                 Missing = sum(is.na(x)), check.names = FALSE)
    } else {
      data.frame(Variable = v, n = n,
                 Mean = mean(x, na.rm = TRUE), SD = sd(x, na.rm = TRUE),
                 Median = median(x, na.rm = TRUE),
                 Min = min(x, na.rm = TRUE), Max = max(x, na.rm = TRUE),
                 Missing = sum(is.na(x)), check.names = FALSE)
    }
  }))
}

## ---- Crosstab wide-table builders --------------------------------------------
## Both crosstab flavors (effect-size counts; cell means of a numeric variable)
## share the same wide display layout: one column per level of the LAST factor,
## one row per combination of the other factors (first factor outermost,
## repeated outer labels blanked, ftable-style).

## row-identity key for matching/comparing row-factor combinations
.ctKey <- function(d) do.call(paste, c(d, list(sep = "\r")))

## order `long` by the row factors and spread `valueCol` across the levels of
## `colVar` (long must hold the complete level grid, as both as.data.frame(table)
## and as.data.frame.table(tapply result) produce)
.ctPivot <- function(long, rowVars, colVar, valueCol) {
  long <- long[do.call(order, long[rowVars]), ]   # first factor outermost
  wide <- unique(long[rowVars])
  for (cl in levels(long[[colVar]])) {
    sub <- long[long[[colVar]] == cl, c(rowVars, valueCol)]
    wide[[cl]] <- sub[[valueCol]][match(.ctKey(wide[rowVars]), .ctKey(sub[rowVars]))]
  }
  wide
}

## blank repeated outer row labels (a label repeats only if everything left of it
## does too); compute all comparison keys BEFORE any blanking, or the first
## column's blanks corrupt the later columns' keys and their label leaks through
## once.  The rowVars columns must already be character.
.ctBlankRepeats <- function(wide, rowVars) {
  if (length(rowVars) < 2) return(wide)
  keys <- lapply(seq_len(length(rowVars) - 1),
                 function(i) .ctKey(wide[rowVars[seq_len(i)]]))
  for (i in seq_len(length(rowVars) - 1)) {
    k <- keys[[i]]
    wide[[rowVars[i]]][c(FALSE, k[-1] == k[-length(k)])] <- ""
  }
  wide
}

## Flatten a 2- to 4-way COUNT crosstab (a `table` object) into the wide display
## layout, plus Sum row and column.
crosstabWideTable <- function(crosstab) {
  vars    <- names(dimnames(crosstab))
  rowVars <- vars[-length(vars)]
  colVar  <- vars[length(vars)]
  long <- as.data.frame(crosstab)
  # as.data.frame() applies make.names() to the dim names, silently renaming
  # non-syntactic variables (e.g. "Meta-analysis.Source" -> "Meta.analysis.Source");
  # restore the true names (columns are in dim order, then the count column)
  names(long) <- c(vars, "Freq")
  # show NA levels as "(missing)"; appearance order preserves each dim's level order
  for (v in vars) {
    x <- as.character(long[[v]]); x[is.na(x)] <- "(missing)"
    long[[v]] <- factor(x, levels = unique(x))
  }
  wide <- .ctPivot(long, rowVars, colVar, "Freq")
  colLevels <- levels(long[[colVar]])
  wide$Sum <- rowSums(wide[colLevels])
  wide[rowVars] <- lapply(wide[rowVars], as.character)
  wide <- .ctBlankRepeats(wide, rowVars)
  totalRow <- wide[1, , drop = FALSE]
  totalRow[rowVars] <- ""; totalRow[[rowVars[1]]] <- "Sum"
  for (cl in c(colLevels, "Sum")) totalRow[[cl]] <- sum(wide[[cl]])
  rbind(wide, totalRow)
}

## Crosstab of cell MEANS: the 1-3 `factorVars` form the table exactly as in
## crosstabWideTable() (last factor supplies the columns when there are two or
## more), but each cell shows the mean of `numericVar` over that cell's
## effect-size rows as "mean (n)", where n counts the rows with a non-missing
## numeric value (empty cells stay blank).  The "All" row/column holds marginal
## means computed from the raw rows -- NOT means of the cell means -- so cells
## of unequal size are weighted correctly.  `lvlsList` names each factor's
## displayed levels (typically the ticked sidebar levels); rows with NA factor
## values appear as "(missing)".
crosstabMeansWideTable <- function(d, factorVars, numericVar, lvlsList, digits = 2) {
  x <- suppressWarnings(as.numeric(d[[numericVar]]))
  dims <- lapply(factorVars, function(v) {
    ch <- as.character(d[[v]])
    lv <- lvlsList[[v]]
    if (anyNA(ch)) { ch[is.na(ch)] <- "(missing)"; lv <- c(lv, "(missing)") }
    factor(ch, levels = lv)
  })
  names(dims) <- factorVars
  fmtCells <- function(m, n) {
    n[is.na(n)] <- 0L
    ifelse(n > 0, sprintf(paste0("%.", digits, "f (%d)"), m, n), "")
  }
  # formatted "mean (n)" for every level combination of a subset of the factors
  cellsFor <- function(dimSubset) {
    m <- tapply(x, dimSubset, mean, na.rm = TRUE)
    n <- tapply(x, dimSubset, function(z) sum(!is.na(z)))
    long <- as.data.frame.table(m, responseName = "Mean")
    names(long)[seq_along(dimSubset)] <- names(dimSubset)  # undo make.names()
    long$Cell <- fmtCells(long$Mean, as.data.frame.table(n)$Freq)
    long
  }
  grandCell <- fmtCells(mean(x, na.rm = TRUE), sum(!is.na(x)))
  if (length(factorVars) == 1) {          # one factor: means down a single column
    long <- cellsFor(dims)
    out <- data.frame(as.character(long[[factorVars]]), long$Cell,
                      stringsAsFactors = FALSE)
    names(out) <- c(factorVars, "Mean (n)")
    allRow <- out[1, , drop = FALSE]
    allRow[[factorVars]] <- "All"; allRow[["Mean (n)"]] <- grandCell
    return(rbind(out, allRow))
  }
  rowVars <- factorVars[-length(factorVars)]
  colVar  <- factorVars[length(factorVars)]
  long <- cellsFor(dims)
  wide <- .ctPivot(long, rowVars, colVar, "Cell")
  colLevels <- levels(long[[colVar]])
  rowLong <- cellsFor(dims[rowVars])      # "All" column: columns pooled per row
  wide$All <- rowLong$Cell[match(.ctKey(wide[rowVars]), .ctKey(rowLong[rowVars]))]
  wide[rowVars] <- lapply(wide[rowVars], as.character)
  wide <- .ctBlankRepeats(wide, rowVars)
  colLong <- cellsFor(dims[colVar])       # "All" row: rows pooled per column
  allRow <- wide[1, , drop = FALSE]
  allRow[rowVars] <- ""; allRow[[rowVars[1]]] <- "All"
  allRow[colLevels] <- as.list(colLong$Cell[match(colLevels, as.character(colLong[[colVar]]))])
  allRow$All <- grandCell
  rbind(wide, allRow)
}

#######################################################################################
## DYNAMIC (filter-aware) count badges  [added 2026-07-14, prototype]
#######################################################################################
# dynamicChoicesAllTargets(): for every target checkbox (Design + the factor columns),
# return a named choices vector whose labels carry "[n ES, k studies]" counts computed
# from the rows passing ALL OTHER current filters (a "faceted" count -- a factor's own
# selection is excluded from its own counts, so ticking within a factor updates the
# OTHER factors' badges, not its own).
#
# Performance: this is written to avoid repeated data-frame subsetting. With ~130 factor
# columns, the naive "subset the data frame once per factor per target" approach is
# O(nFactors^2) data-frame copies and hangs the app. Instead we compute each filter's
# per-row PASS logical vector ONCE, then for each target AND the other filters' vectors
# together (cheap length-n logical ops) and tally with the mask. Levels come from the
# full data so every checkbox stays present (an empty level shows "[0 ES, 0 studies]").
dynamicChoicesAllTargets <- function(df, input, factorNames, numericNames, targets,
                                     studyCol = "Paper") {
  n <- nrow(df)
  pass <- list()  # named list of per-row logical PASS vectors, one per active filter
  add  <- function(name, ok) { ok[is.na(ok)] <- FALSE; pass[[name]] <<- ok }
  if (!is.null(input$Design))
    add("Design", as.character(df$Design) %in% input$Design)
  if (!is.null(input$Publication.Year))
    add("__year", df$Publication.Year >= input$Publication.Year[1] &
                  df$Publication.Year <= input$Publication.Year[2])
  if (!is.null(input$N_Intervention))
    add("__nint", df$N_Intervention >= input$N_Intervention[1] &
                  df$N_Intervention <= input$N_Intervention[2])
  if (!is.null(input$included))
    add("__incl", as.character(df$Paper.and.Exp) %in% input$included)
  for (vn in factorNames) { sel <- input[[vn]]
    if (!is.null(sel)) add(vn, as.character(df[[vn]]) %in% sel) }
  for (vn in numericNames) { rng <- input[[vn]]
    if (!is.null(rng)) add(vn, df[[vn]] >= rng[1] & df[[vn]] <= rng[2]) }

  st <- if (!is.null(df[[studyCol]])) as.character(df[[studyCol]]) else NULL
  allNames <- names(pass)
  out <- vector("list", length(targets)); names(out) <- targets
  for (tv in targets) {
    useNames <- setdiff(allNames, tv)          # all filters except this target's own
    mask <- if (length(useNames)) Reduce(`&`, pass[useNames]) else rep(TRUE, n)
    lvls <- levels(df[[tv]]); if (is.null(lvls)) lvls <- sort(unique(as.character(df[[tv]])))
    v <- as.character(df[[tv]])
    rc <- vapply(lvls, function(l) sum(mask & !is.na(v) & v == l), integer(1))
    if (!is.null(st)) {
      sc <- vapply(lvls, function(l) length(unique(st[mask & !is.na(v) & v == l])), integer(1))
      labs <- sprintf("%s  [%d ES, %d studies]", lvls, rc, sc)
    } else {
      labs <- sprintf("%s  [%d ES]", lvls, rc)
    }
    out[[tv]] <- stats::setNames(lvls, labs)
  }
  out
}
