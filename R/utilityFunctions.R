#' Lookup the matrix element for a give parameter number
#'
#' The \code{lookupTech1Parameter} function identifies the position in the Mplus model
#' matrices corresponding to a given parameter defined in the TECHNICAL 1 PARAMETER
#' SPECIFICATION OUTPUT. The goal of this function is to aid in identifying problematic parameters
#' often printed in the warnings and errors section of Mplus output.
#'
#' @param tech1Output The object corresponding to the TECH1 parameter specification from readModels.
#' @param paramNumber The parameter number to lookup
#' @return A \code{data.frame} containing the row(s) and column(s) of TECH1 parameter specification matching
#' the requested \code{paramNumber}.
#' @author Michael Hallquist
#' @export
#' @keywords interface
#' @seealso \code{\link{readModels}}
#' @examples
#' \dontrun{
#'   models <- readModels("test1.out")
#'   param <- lookupTech1Parameter(models$tech1, 16)
#' }
lookupTech1Parameter <- function(tech1Output, paramNumber) {
  #accept mplus model object
  if (inherits(tech1Output, c("mplus.model"))) {
    tech1Output <- tech1Output$tech1
  }
  
  #or accept $tech1
  if (!inherits(tech1Output, c("mplus.parameterSpecification", "mplus.tech1"))) {
    warning("tech1Output passed into lookupTech1Parameter does not appear to be the right data type.")
    return(NULL)
  }
  
  if (inherits(tech1Output, "mplus.tech1")) tech1Output <- tech1Output$parameterSpecification
  
  matchFound <- FALSE
  for (mat in 1:length(tech1Output)) {
    matchPos <- which(tech1Output[[mat]] == paramNumber, arr.ind=TRUE)
    if (nrow(matchPos) > 0) {
      matchFound <- TRUE
      matName <- names(tech1Output)[mat]
      matchVars <- cbind(row=rownames(tech1Output[[mat]])[matchPos[,"row"]],
          col=colnames(tech1Output[[mat]])[matchPos[,"col"]])
    }
  }
  
  if (matchFound) {
    cat("Matrix name:", matName, "\n\n")
    print(as.data.frame(matchVars))
    return(invisible(as.data.frame(matchVars)))
  } else {
    cat("Unable to find matching parameter in TECH1 output for parameter number:", paramNumber)
    return(invisible(NULL))
  }
}

#' Test inequality-constrained hypothesis for two parameters based on iterations of MCMC chains
#'
#' Tests a simple inequality-constrained hypothesis (van de Schoot, Hoijtink, Hallquist, & Boelen, in press) based on
#' draws from the posterior distribution of the model parameters, which provides information about the proportion
#' of the distribution that is in agreement with a given hypothesis. This function is used for simple hypothesis
#' for two parameters, whereas testBParamCompoundConstraint gives full access to multiple parameters and R's logic
#' syntax.
#' This function accepts a bparameters object containing iterations of the MCMC chains (rows) for each model parameter (columns)
#' and prints out the number and proportion of draws that are consistent with the requested hypothesis test.
#' The \code{coef1}, \code{operator}, and \code{coef2} arguments are appended in sequence, so that the hypothesis test is
#' constructed from left-to-right. e.g., \code{testBParamConstraint(bparamsDF, "MGM.TRT1", ">", "MGM.EX2")}.
#'
#' @param bparams An object containing draws from the posterior distribution (class \code{mplus.model} or \code{mplus.bparameters}).
#'   Obtained by SAVEDATA:BPARAMETERS in Mplus and \code{\link{getSavedata_Bparams}} or \code{\link{readModels}} in \code{MplusAutomation}.
#' @param coef1 The name of the first parameter to be compared. Example: \code{"MGM.TRT1"}
#' @param operator A logical operator to compare the two parameters. Should be one of \code{>=, >, <, or <=}.
#'   Example: \code{">="}
#' @param coef2 The name of the first parameter to be compared. Example: \code{"MGM.EX2"}
#' @return No value is returned by this function. Instead, two summary tables are printed to the screen containing the number and proportion
#' of draws consistent with the hypothesis.
#' @author Michael Hallquist
#' @seealso \link{testBParamCompoundConstraint}
#' @export
#' @keywords interface
#' @examples
#' \dontrun{
#'   #using bparameters directly
#'   btest <- getSavedata_Bparams("model vb1_simpel_b.out"))
#'   testBParametersConstraint(btest, "STDYX_STAITOT.ON.CG", ">", "STDYX_STAITOT.ON.UCG")
#'
#'   #or using readModels
#'   btest <- readModels("model vb1_simpel_b.out"))
#'   testBParametersConstraint(btest, "STDYX_STAITOT.ON.CG", ">", "STDYX_STAITOT.ON.UCG")
#' }
testBParamConstraint <- function(bparams, coef1, operator, coef2) {
  #allow input to be mplus.model
  if (inherits(bparams, "mplus.model")) {
    bparams <- bparams$bparameters
  }
  
  #restrict to valid draws (if not already dropped)
  if (length(bparams) == 2 && names(bparams) == c("burn_in", "valid_draw")) {
    bparams <- bparams$valid_draw
  }
  
  #combine into one data.frame
  bparams <- as.data.frame(do.call(rbind, bparams))
  
  cat("Number of iterations: ", nrow(bparams), "\n")
  ineq <- eval(parse(text=paste("bparams$", coef1, operator, "bparams$", coef2, sep="")))
  counts <- table(ineq)
  names(counts) <- c("Constraint not met", "Constraint met")
  proportions <- prop.table(counts)
  cat("\n---\nFrequency table of constraint test:\n\n")
  print(counts)
  cat("\n---\nProportion table of constraint test:\n\n")
  print(proportions)
}

#' Test inequality-constrained hypothesis for two or more parameters based on iterations of MCMC chains
#'
#' Tests an inequality-constrained hypothesis (van de Schoot, Hoijtink, Hallquist, & Boelen, in press) based on
#' draws from the posterior distribution of the model parameters, which provides information about the proportion
#' of the distribution that is in agreement with a given hypothesis. This function is used for more complex hypotheses
#' about three or more parameters, whereas testBParamConstraint tests a simple two-parameter hypothesis.
#'
#' This function accepts a bparameters object containing iterations of the MCMC chains (rows) for each model parameter (columns)
#' and prints out the number and proportion of draws that are consistent with the requested hypothesis test.
#'
#' The \code{test} argument is evaluated directly as \code{R} code, with the \code{bparams} object attached so that
#' variable names are available directly in the environment. Because the goal is to evaluate the test for each
#' draw from the posterior distribution, remember to use vector-based logic operators, not boolean operators. That is,
#' stick to \code{&} or \code{|} for joining tests of parameters, rather than \code{&&} or \code{||} since the latter will
#' return a single TRUE/FALSE, which is irrelevant.
#'
#' An example test in R logic would be \code{"(STAITOT.ON.CG > STAITOT.ON.UCG) & (BDIM.ON.CG > BDIM.ON.UCG)"}.
#'
#' @param bparams An object containing draws from the posterior distribution (class \code{mplus.model} or \code{mplus.bparameters}).
#'   Obtained by SAVEDATA:BPARAMETERS in Mplus and \code{\link{getSavedata_Bparams}} or \code{\link{readModels}} in \code{MplusAutomation}.
#' @param test The \code{R} code defining the parameter test of three or more parameters. Example:
#'   \code{"(STAITOT.ON.CG > STAITOT.ON.UCG) & (BDIM.ON.CG > BDIM.ON.UCG)"}.
#' @return No value is returned by this function. Instead, two summary tables are printed to the screen containing the number and proportion
#' of draws consistent with the hypothesis.
#' @author Michael Hallquist
#' @seealso \code{\link{testBParamConstraint}}
#' @export
#' @keywords interface
#' @examples
#' \dontrun{
#'   #using bparameters directly
#'   btest <- getSavedata_Bparams("model vb1_simpel_b.out")
#'   testBParametersCompoundConstraint(btest,
#'   "(STDYX_STAITOT.ON.CG > STDYX_STAITOT.ON.UCG) & (STDYX_BDIM.ON.CG > STDYX_BDIM.ON.UCG)")
#'
#'   #or using readModels
#'   btest <- readModels("model vb1_simpel_b.out")
#'   testBParametersCompoundConstraint(btest,
#'   "(STDYX_STAITOT.ON.CG > STDYX_STAITOT.ON.UCG) & (STDYX_BDIM.ON.CG > STDYX_BDIM.ON.UCG)")
#' }
testBParamCompoundConstraint <- function(bparams, test) {
  #allow input to be mplus.model
  if (inherits(bparams, "mplus.model")) {
    bparams <- bparams$bparameters
  }
  
  #restrict to valid draws (if not already dropped)
  if (length(bparams) == 2 && names(bparams) == c("burn_in", "valid_draw")) {
    bparams <- bparams$valid_draw
  }
  
  #combine into one data.frame
  bparams <- as.data.frame(do.call(rbind, bparams))
  
  cat("Number of iterations: ", nrow(bparams), "\n")
  testResult <- with(bparams, eval(parse(text=test)))
  
  counts <- table(testResult)
  names(counts) <- c("Constraint not met", "Constraint met")
  proportions <- prop.table(counts)
  cat("\n---\nFrequency table of constraint test:\n\n")
  print(counts)
  cat("\n---\nProportion table of constraint test:\n\n")
  print(proportions)
}

#' Friendly Regular Expression
#'
#' Creates data frame documenting the start and end of all tags.
#'
#' @param pattern The pattern to search for
#' @param charvector Character vector
#' @param perl A logical whether or not to use perl based
#'   regular expressions.  Defaults to \code{TRUE}.
#' @param include_tag if TRUE, return the match as a character string. This is the default, but
#'   setting to `FALSE` is a bit faster
#' @return A \code{data.frame}
#' @author Michael Hallquist
#' @keywords internal
#' @examples
#' \dontrun{
#'   friendlyGregexpr("(BY|WITH|ON)", 
#'     c("POS_WI BY", "X WITH Y WITH Z")
#'   )
#' } 
friendlyGregexpr <- function(pattern, charvector, perl = TRUE, include_tag = TRUE) {
  regexpMatches <- gregexpr(pattern, charvector, perl = perl)
  
  matches_list <- vector("list", length(regexpMatches))
  index <- 1
  
  for (i in seq_along(regexpMatches)) {
    thisLine <- regexpMatches[[i]]
    if (thisLine[1] != -1) {
      match.lengths <- attr(thisLine, "match.length")
      start <- as.integer(thisLine) # remove attributes
      
      matches_list[[index]] <- matrix(data=c(
        rep(i, length(thisLine)), start, start + match.lengths - 1L),
        ncol=3, dimnames=list(NULL, c("element", "start", "end"))
      )
      
      index <- index + 1
    }
  }
  
  # Combine results if there are matches
  convertMatches <- if (index > 1) as.data.frame(do.call(rbind, matches_list[1:(index - 1)])) else return(NULL)
  
  # Add 'tag' column using vectorized substr()
  if (isTRUE(include_tag)) {
    convertMatches$tag <- mapply(
      function(elem, start, end) substr(charvector[elem], start, end),
      convertMatches$element, convertMatches$start, convertMatches$end
    )
  }
  
  return(convertMatches)
}


#expose as root-level function to be used by model summary extraction
#METHOD NOW DEPRECATED. USING KEYWORD-MATCHING APPROACH BELOW
getSection_Blanklines <- function(sectionHeader, outfiletext) {
  #helper sub-function to extract a model section given a certain header.
  #the logic here is pretty convoluted. In general, Mplus results sections end with two blank lines
  #but there are problematic exceptions, like Example 9.7. Bengt has said that this formatting error will be fixed
  #in the next edition, but I've gone ahead and implemented a more nuanced (but excessively complicated) logic.
  
  #the end of the model results section is demarcated by two blank lines
  #this is not a reliable marker!! See Example 9.7. Breaks down with twolevel model.
  
  #27Aug2010: beginSection may match multiple headers and end up with length > 1.
  #Example: STDYX Standardization appears in the standardized model results section
  #and in the total, direct, and indirect sections.
  #this results in a screwy looping sequence below that will not work.
  #solution: just use the first element (most proximal match)
  beginSection <- grep(sectionHeader, outfiletext)[1]
  
  #if section header cannot be found, then bail out
  if (is.na(beginSection)) return(NULL)
  
  endSection <- 0
  for (row in beginSection+1:length(outfiletext)) {
    #note short circuit && ensures that we will not go outside subscript bounds for outfiletext
    #check for current line and line+1 blank (two consecutive blank lines)
    if (row < length(outfiletext) && outfiletext[row] == "" && outfiletext[row+1] == "") {
      #if there are two blank lines, but no data thereafter, treat this as the end of the section
      if (length(outfiletext) == row+1) {
        endSection <- row
        break
      }
      
      #otherwise, double check that line following the double blank is all baps
      #given problems with example 9.7, also test that row+2 is a line of all capital letters
      #start by deleting all spaces
      capsLine <- gsub("\\s+", "", outfiletext[row+2], perl=TRUE)
      
      #now search for any non-capital letter (also allow for hyphens for R-SQUARE and numbers for TECHNICAL 1 OUTPUT)
      hasLowercase <- regexpr("[^0-9A-Z-]", capsLine, perl=TRUE) #will be -1 if all caps
      
      #actually, the caps check is breaking down for standardized output.
      #for stdyx, the stdy section is next, but begins with "STDY Standardization" (not all caps).
      #adding exception to logic below... getting kind of kludgy, but Mplus output is just not consistent.
      
      #if the next line is not all capitals, then continue reading output
      #even this could choke on a line like FACTOR BY, but that shouldn't happen because the logic requires two blank lines above
      if (hasLowercase < 0 || regexpr("STD[YX]*Standardization", capsLine, perl=TRUE) > 0) {
        endSection <- row
        break
      }
    }
  }
  
  if (!endSection > 0) stop("Could not locate results section end for header:\n  ", outfiletext[beginSection])
  
  modelSection <- outfiletext[(beginSection+1):(endSection-1)]
  
  return(modelSection)
  
}


new_mplus_section <- function(text, lines=NULL, header_line=NULL, alerts=NULL, header=NULL) {
  if (is.null(text)) return(NULL)
  section <- as.character(text)
  class(section) <- c("mplus.section", "character")
  if (!is.null(lines)) attr(section, "lines") <- as.integer(lines)
  if (!is.null(header_line)) attr(section, "header.line") <- as.integer(header_line)
  if (!is.null(alerts) && length(alerts) > 0L) attr(section, "section_alerts") <- alerts
  if (!is.null(header)) attr(section, "header") <- header
  section
}

new_mplus_section_list <- function(sections, matchlines=NULL) {
  sections <- unname(sections)
  class(sections) <- c("mplus.section.list", "list")
  if (!is.null(matchlines)) attr(sections, "matchlines") <- as.integer(matchlines)
  alerts <- lapply(sections, function(x) attr(x, "section_alerts", exact=TRUE))
  if (length(alerts) > 0L && any(lengths(alerts) > 0L)) attr(sections, "section_alerts") <- alerts
  sections
}

section_is_missing <- function(section) {
  is.null(section) || length(section) == 0L
}

section_matchlines <- function(section) {
  attr(section, "matchlines", exact=TRUE)
}

new_mplus_sampstat <- function(x = list()) {
  class(x) <- c("mplus.sampstat", "list")
  x
}

new_mplus_psr <- function(x = data.frame()) {
  class(x) <- c("mplus.psr.data.frame", "data.frame")
  x
}

new_mplus_ess <- function(x = data.frame()) {
  class(x) <- c("mplus.ess.data.frame", "data.frame")
  x
}

new_mplus_tech8 <- function(psr = new_mplus_psr(), psr_pppp = NULL) {
  out <- list(psr = psr)
  if (!is.null(psr_pppp)) out$psr_pppp <- psr_pppp
  class(out) <- c("mplus.tech8", "list")
  out
}

# Base-R PCRE capture helper replacing gsubfn::strapply to avoid tcltk loading
extract_pcre_groups <- function(text, pattern) {
  if (length(text) == 0L) return(list())
  regmatches(text, regexec(pattern, text, perl = TRUE))
}

new_mplus_convergence <- function(converged = NA, reason = NA_character_, message = character()) {
  converged <- as.logical(converged)[1L]
  status <- if (isTRUE(converged)) {
    "converged"
  } else if (identical(converged, FALSE)) {
    "not_converged"
  } else {
    "unknown"
  }
  out <- list(
    converged = converged,
    status = status,
    reason = as.character(reason)[1L],
    message = as.character(message)
  )
  class(out) <- c("mplus.convergence", "list")
  out
}

new_mplus_indirect <- function(overall = data.frame(), specific = data.frame()) {
  out <- list(overall = overall, specific = specific)
  class(out) <- c("mplus.indirect", "list")
  out
}

new_mplus_data_summary <- function(x = list()) {
  class(x) <- c("mplus.data_summary", "list")
  x
}

new_mplus_residuals <- function(x = list()) {
  class(x) <- c("mplus.residuals", "list")
  x
}

new_mplus_parameter_specification <- function(x = list()) {
  class(x) <- c("mplus.parameterSpecification", "list")
  x
}

new_mplus_starting_values <- function(x = list()) {
  class(x) <- c("mplus.startingValues", "list")
  x
}

new_mplus_tech1 <- function(parameterSpecification = new_mplus_parameter_specification(),
                            startingValues = new_mplus_starting_values()) {
  out <- list(
    parameterSpecification = parameterSpecification,
    startingValues = startingValues
  )
  class(out) <- c("mplus.tech1", "list")
  out
}

new_mplus_tech3 <- function(x = list()) {
  class(x) <- c("mplus.tech3", "list")
  x
}

new_mplus_tech4 <- function(x = list()) {
  class(x) <- c("mplus.tech4", "list")
  x
}

new_mplus_tech7 <- function(x = list()) {
  class(x) <- c("mplus.tech7", "list")
  x
}

new_mplus_tech9 <- function(x = list()) {
  class(x) <- c("mplus.tech9", "list")
  x
}

new_mplus_tech12 <- function(x = list()) {
  class(x) <- c("mplus.tech12", "list")
  x
}

new_mplus_tech15 <- function(conditional.probabilities = character()) {
  out <- list(conditional.probabilities = conditional.probabilities)
  class(out) <- c("mplus.tech15", "list")
  out
}

new_mplus_facscorestats <- function(x = list()) {
  class(x) <- c("mplus.facscorestats", "list")
  x
}

#IRT PARAMETERIZATION IN TWO-PARAMETER LOGISTIC (or PROBIT) METRIC
#LOGISTIC REGRESSION ODDS RATIO RESULTS

#' Get an Output Section
#'
#' @param sectionHeader Header section
#' @param outfiletext Output file text
#' @param headers Can pass custom headers but defaults to a standard set.
#' @return Section
#' @keywords internal
#' @examples
#' # make me!!!
getSection <- function(sectionHeader, outfiletext, headers="standard") {
  #encode the top-level major headers here, but allow for custom headers to be passed in
  
  #use cached headers from initial parsing to speed up search for the appropriate section
  h <- attr(outfiletext, "headerlines")
  if (!headers[1L] == "standard") {
    #parse custom headers. form alternation pattern for regular expression (adds leading and trailing spaces permission to each header)
    headerRegexpr <- paste("(", paste(gsub("(.*)", "^\\\\s*\\1\\\\s*$", headers, perl=TRUE), sep="", collapse="|"), ")", sep="")
    h <- grep(headerRegexpr, outfiletext, perl=TRUE)
  } else if (is.null(h)) {
    stop("Standard headers not parsed")
  }
  
  #allow for syntax to include :: to specify a header that spans 2 rows. Example:
  #FINAL CLASS COUNTS AND PROPORTIONS FOR THE LATENT CLASSES
  #BASED ON THE ESTIMATED MODEL
  
  #note that this will identify a unique match for the target sectionHeader, but the search for
  #subsequent headers just uses the one-row list above. For now, this works in all cases I know of.
  if (grepl("::", sectionHeader, fixed=TRUE)) {
    firstLine <- sub("^(.*)::.*$", "\\1", sectionHeader, perl=TRUE)
    nextLine <- sub("^.*::(.*)$", "\\1", sectionHeader, perl=TRUE)
    candidates <- grep(firstLine, outfiletext[h], perl=TRUE) #will return NA if no match
    bothMatch <- grep(nextLine, outfiletext[ h[candidates]+1 ], perl=TRUE)[1] #return first match among candidates
    if (!is.na(bothMatch)) { beginSection <- h[candidates[bothMatch]] + 1 #since it's a two-line header, skip the first to match typical case
    } else { beginSection <- NA } #could not find section with both rows
  } else {
    beginSection <- h[ grep(sectionHeader, outfiletext[h], perl=TRUE)[1] ]
  }
  
  #if section header cannot be found, then bail out
  if (is.na(beginSection)) return(NULL)
  
  #identify headers after this section to find end of section
  subsequentHeaders <- which(h > beginSection)
  
  if (length(subsequentHeaders) == 0) nextHeader <- length(outfiletext) #just return the whole enchilada
  else nextHeader <- h[subsequentHeaders[1]] - 1
  
  section.found <- new_mplus_section(
    outfiletext[seq_len(nextHeader - beginSection) + beginSection],
    lines=beginSection:nextHeader,
    header_line=beginSection,
    header=sectionHeader
  )
  
  return(section.found)
}

#' Normalize output text to UTF-8 where possible
#'
#' Mplus output occasionally contains non-UTF-8 bytes in echoed input blocks,
#' especially when the source syntax was saved with a legacy single-byte
#' encoding. Recover common encodings line-by-line so downstream regex and
#' tokenization logic do not fail on invalid strings.
#'
#' @param text Character vector of file contents
#' @param filename Optional filename used in warnings
#' @return A UTF-8-safe character vector
#' @keywords internal
sanitize_mplus_text <- function(text, filename=NA_character_) {
  if (length(text) == 0L) return(text)
  
  out <- iconv(text, from = "", to = "UTF-8", sub = NA)
  bad <- is.na(out) & !is.na(text)
  if (!any(bad)) return(out)
  
  # Try common legacy encodings seen in Mplus projects before falling back to
  # a byte-preserving representation that keeps parsing stable.
  cp1252 <- iconv(text[bad], from = "CP1252", to = "UTF-8", sub = NA)
  latin1 <- iconv(text[bad], from = "latin1", to = "UTF-8", sub = NA)
  
  recovered <- cp1252
  need_latin1 <- is.na(recovered)
  recovered[need_latin1] <- latin1[need_latin1]
  
  need_bytes <- is.na(recovered)
  if (any(need_bytes)) {
    recovered[need_bytes] <- iconv(text[bad][need_bytes], from = "", to = "UTF-8", sub = "byte")
  }
  
  out[bad] <- recovered
  
  warning(
    "Recovered ", sum(bad), " line(s) with invalid text encoding",
    if (!is.na(filename)) paste0(" in ", filename) else "",
    "."
  )
  
  out
}

#master function to parse text into sections
parse_into_sections <- function(outfiletext) {
  headers <- c("INPUT INSTRUCTIONS", "SUMMARY OF ANALYSIS", "SUMMARY OF DATA",
      "SUMMARY OF DATA FOR THE FIRST DATA SET", "SUMMARY OF DATA FOR THE FIRST REPLICATION",
      "SUMMARY OF MISSING DATA PATTERNS FOR THE FIRST REPLICATION",
      "SUMMARY OF MISSING DATA PATTERNS FOR THE FIRST DATA SET",
      "SUMMARY OF MISSING DATA PATTERNS",
      "SUMMARY OF CATEGORICAL DATA PROPORTIONS",
      "COVARIANCE COVERAGE OF DATA FOR THE FIRST REPLICATION",
      "COVARIANCE COVERAGE OF DATA FOR THE FIRST DATA SET",
      "COVARIANCE COVERAGE OF DATA", "UNIVARIATE SAMPLE STATISTICS",
      "DESCRIPTIVE STATISTICS FOR DATA MISSING",
      "THE MODEL ESTIMATION TERMINATED NORMALLY",
      "SAMPLE STATISTICS", "SAMPLE STATISTICS FOR THE FIRST REPLICATION",
      "RESULTS FOR BASIC ANALYSIS",
      "CROSSTABS FOR CATEGORICAL VARIABLES",
      "UNIVARIATE PROPORTIONS AND COUNTS FOR CATEGORICAL VARIABLES",
      "UNIVARIATE PROPORTIONS FOR CATEGORICAL VARIABLES",
      "SUMMARY OF CENSORED LIMITS", "COUNT PROPORTION OF ZERO, MINIMUM AND MAXIMUM VALUES",
      "RANDOM STARTS RESULTS RANKED FROM THE BEST TO THE WORST FIT FUNCTION VALUES",
      "RANDOM STARTS RESULTS RANKED FROM THE BEST TO THE WORST LOGLIKELIHOOD VALUES",
      "TESTS OF MODEL FIT", "MODEL FIT INFORMATION",
      "MODEL FIT INFORMATION FOR (?!THE LATENT CLASS INDICATOR MODEL PART).*",
      "CLASSIFICATION QUALITY",
      "AVERAGE CLASSIFICATION QUALITY",
      "SUMMARY OF MODEL FIT INFORMATION", "RESULTS FOR EXPLORATORY FACTOR ANALYSIS",
      "MODEL RESULTS USE THE LATENT CLASS VARIABLE ORDER",
      "FINAL CLASS COUNTS AND PROPORTIONS FOR THE LATENT CLASSES",
      "FINAL CLASS COUNTS AND PROPORTIONS FOR THE LATENT CLASS PATTERNS",
      "CLASSIFICATION OF INDIVIDUALS BASED ON THEIR MOST LIKELY LATENT CLASS PATTERN",
      "C-SPECIFIC CLASSIFICATION RESULTS",
      "LATENT CLASS INDICATOR MEANS AND PROBABILITIES FOR EACH LATENT CLASS",
      "Average Latent Class Probabilities for Most Likely Latent Class Pattern \\(Row\\)",
      "LATENT TRANSITION PROBABILITIES BASED ON THE ESTIMATED MODEL",
      "TRANSITION PROBABILITY ODDS",
      "COVARIATE EFFECTS ON TRANSITION PROBABILITY ODDS RATIOS",
      "FINAL CLASS COUNTS AND PROPORTIONS FOR EACH LATENT CLASS VARIABLE",
      "CLASSIFICATION OF INDIVIDUALS BASED ON THEIR MOST LIKELY LATENT CLASS MEMBERSHIP",
      "CLASSIFICATION OF INDIVIDUALS BASED ON THEIR MOST LIKELY",
      "Average Latent Class Probabilities for Most Likely Latent Class Membership \\(Row\\)",
      "Classification Probabilities for the Most Likely Latent Class Membership \\(Row\\)",
      "Classification Probabilities for the Most Likely Latent Class Membership \\(Column\\)",
      "Logits for the Classification Probabilities for the Most Likely Latent Class Membership \\(Row\\)",
      "Logits for the Classification Probabilities for the Most Likely Latent Class Membership \\(Column\\)",
      "MINIMUM ROTATION FUNCTION VALUE\\s+[0-9.\\-]+",
      "RESULTS FOR CLASS \\d+",
      "MODEL RESULTS", "MODEL RESULTS FOR .*", "LOGISTIC REGRESSION ODDS RATIO RESULTS.*", "RESULTS IN PROBABILITY SCALE",
      "EQUALITY TESTS OF (?:MEANS|INTERCEPTS|THRESHOLDS|PROBABILITIES|INTERCEPTS/PROBABILITIES|MEANS/PROBABILITIES) ACROSS THE LATENT CLASSES",
      "LATENT CLASS INDICATOR ODDS RATIOS FOR THE LATENT CLASSES",
      "CONFIDENCE INTERVALS FOR THE LATENT CLASS INDICATOR ODDS RATIOS FOR THE LATENT CLASSES",
      "IRT PARAMETERIZATION IN TWO-PARAMETER LOGISTIC METRIC",
      "IRT PARAMETERIZATION IN TWO-PARAMETER PROBIT METRIC",
      "IRT PARAMETERIZATION",
      "BRANT WALD TEST FOR PROPORTIONAL ODDS",
      "BETWEEN-LEVEL FACTOR SCORE COMPARISONS",
      "ALTERNATIVE PARAMETERIZATIONS FOR THE CATEGORICAL LATENT VARIABLE REGRESSION",
      "ODDS RATIOS? FOR THE ALTERNATIVE PARAMETERIZATIONS FOR THE CATEGORICAL LATENT VARIABLE REGRESSION",
      "ODDS RATIOS FOR (?:TESTS OF )?CATEGORICAL LATENT VARIABLE MULTINOMIAL LOGISTIC REGRESSIONS",
      "LATENT CLASS ODDS RATIO RESULTS", "LOGRANK OUTPUT",
      "STANDARDIZED MODEL RESULTS", "STANDARDIZED SOLUTION",
      "WITHIN-LEVEL STANDARDIZED MODEL RESULTS FOR CLUSTER \\d+",
      "R-SQUARE", "QUALITY OF NUMERICAL RESULTS", "QUALITY OF NUMERICAL RESULTS FOR .*", "TECHNICAL OUTPUT", "TECHNICAL \\d+ OUTPUT",
      "TECHNICAL \\d+ OUTPUT FOR THE .* MODEL", "TECHNICAL 5/6 OUTPUT",
      "TOTAL, TOTAL INDIRECT, SPECIFIC INDIRECT, AND DIRECT EFFECTS",
      "TOTAL, TOTAL INDIRECT, SPECIFIC INDIRECT, AND DIRECT EFFECTS FOR LATENT RESPONSE VARIABLES",
      "TOTAL, INDIRECT, AND DIRECT EFFECTS BASED ON COUNTERFACTUALS \\(CAUSALLY-DEFINED EFFECTS\\)",
      "STANDARDIZED TOTAL, TOTAL INDIRECT, SPECIFIC INDIRECT, AND DIRECT EFFECTS", "CONFIDENCE INTERVALS OF MODEL RESULTS",
      "CONFIDENCE INTERVALS FOR THE LOGISTIC REGRESSION ODDS RATIO RESULTS.*",
      "CONFIDENCE INTERVALS FOR THE (?:ODDS RATIOS FOR THE )?ALTERNATIVE PARAMETERIZATIONS FOR THE(?: CATEGORICAL LATENT VARIABLE REGRESSION)?",
      "CREDIBILITY INTERVALS OF MODEL RESULTS",
      "CONFIDENCE INTERVALS OF STANDARDIZED MODEL RESULTS",
      "CREDIBILITY INTERVALS OF STANDARDIZED MODEL RESULTS",
      "CONFIDENCE INTERVALS IN PROBABILITY SCALE",
      "CREDIBILITY INTERVALS IN PROBABILITY SCALE",
      "CONFIDENCE INTERVALS OF TOTAL, TOTAL INDIRECT, SPECIFIC INDIRECT, AND DIRECT EFFECTS",
      "CONFIDENCE INTERVALS OF STANDARDIZED TOTAL, TOTAL INDIRECT, SPECIFIC INDIRECT,", #omitted "AND DIRECT EFFECTS" in v7
      "CONFIDENCE INTERVALS OF STANDARDIZED TOTAL, TOTAL INDIRECT, SPECIFIC INDIRECT, AND DIRECT EFFECTS", #fit onto 1 line in v8!
      "CONFIDENCE INTERVALS FOR (?:TESTS OF )?CATEGORICAL LATENT VARIABLE MULTINOMIAL LOGISTIC REGRESSIONS", # 3-step output in v8.10 / v9.1
      "CONFIDENCE INTERVALS OF ODDS RATIOS FOR (?:TESTS OF )?CATEGORICAL LATENT VARIABLE MULTINOMIAL", # 3-step output in v8.10 / v9.1
      "EQUALITY TESTS OF MEANS ACROSS CLASSES USING POSTERIOR PROBABILITY-BASED",
      "EQUALITY TESTS OF MEANS ACROSS CLASSES USING THE BCH PROCEDURE",
      "EQUALITY TESTS OF MEANS ACROSS CLASSES USING THE 3-STEP PROCEDURE",
      "EQUALITY TESTS OF MEANS/PROBABILITIES ACROSS CLASSES",
      "(?:TESTS OF )?CATEGORICAL LATENT VARIABLE MULTINOMIAL LOGISTIC REGRESSIONS USING", # 3-step regression (v8 & v9.1)
      "DIFFERENCE OUTPUT", # differences in priors
      "THE FOLLOWING DATA SET\\(S\\) DID NOT RESULT IN A COMPLETED REPLICATION:",
      "RESIDUAL OUTPUT", "RESIDUAL OUTPUT FOR THE.*", 
      "MODEL MODIFICATION INDICES", "MODIFICATION INDICES", 
      "MODEL COMMAND WITH FINAL ESTIMATES USED AS STARTING VALUES",
      "[A-Z0-9_.-]+ MODEL COMMAND FOR INVARIANCE ANALYSIS",
      "SUMMARIES OF PLAUSIBLE VALUES \\(N = NUMBER OF OBSERVATIONS \\* NUMBER OF IMPUTATIONS\\)",
      "SUMMARY OF PLAUSIBLE STANDARD DEVIATION \\(N = NUMBER OF OBSERVATIONS\\)",
      "(?:Other a|A)vailable post-processing tools:?",
      "FACTOR SCORE INFORMATION \\(COMPLETE DATA\\)", "SUMMARY OF FACTOR SCORES", "PLOT INFORMATION", "SAVEDATA INFORMATION",
      "CORRELATIONS AND MEAN SQUARE ERROR OF THE TRUE FACTOR VALUES AND THE FACTOR SCORES",
      "RESULTS SAVING INFORMATION", "SAMPLE STATISTICS FOR ESTIMATED FACTOR SCORES", "DIAGRAM INFORMATION",
      # -- TECH10 SUBSECTIONS NOW HANDLED BY extractTech10 --
      #"BIVARIATE MODEL FIT INFORMATION",
      #"UNIVARIATE MODEL FIT INFORMATION",
      #"UNIVARIATE DISTRIBUTION FIT",
      #"UNIVARIATE DISTRIBUTION FIT FOR CLASS \\d+",
      #"BIVARIATE DISTRIBUTIONS FIT FOR CLASS \\d+",
      "Beginning Time:\\s*\\d+:\\d+:\\d+", "MUTHEN & MUTHEN",
      "EXPLORATORY FACTOR ANALYSIS WITH [1-9]\\d* FACTOR\\(S\\):",
      "EXPLORATORY FACTOR ANALYSIS WITH \\d+ WITHIN FACTOR\\(S\\) AND \\d+ BETWEEN FACTOR\\(S\\):",
      "EXPLORATORY FACTOR ANALYSIS WITH \\d+ WITHIN FACTOR\\(S\\) AND UNRESTRICTED BETWEEN COVARIANCE:",
      "EXPLORATORY FACTOR ANALYSIS WITH UNRESTRICTED WITHIN COVARIANCE AND \\d+ BETWEEN FACTOR\\(S\\):"
  )
  
  #form alternation pattern for regular expression (currently adds leading and trailing spaces permission to each header)
  headerRegexpr <- paste("(", paste(gsub("(.*)", "^\\\\s*\\1\\\\s*$", headers, perl=TRUE), sep="", collapse="|"), ")", sep="")
  headerLines <- grep(headerRegexpr, outfiletext, perl=TRUE)
  
  attr(outfiletext, "headerlines") <- headerLines
  return(outfiletext)
}

#' Extract a multiline section from Mplus output
#'
#' New approach to multiline section: retain spaces and look for next line that has identical indentation.
#'
#' @param header Header section
#' @param outfiletext Output file text
#' @param filename The name of the file
#' @param allowMultiple Logical indicating whether to allow multiple sections. Defaults to \code{FALSE}.
#' @param allowSpace Logical indicating whether to allow spaces. Defaults to \code{TRUE}.
#' @param ignore.case Logical whether or not to ignore the case.  Defaults to \code{FALSE}.
#' @return A list of sections
#' @keywords internal
#' @examples
#' # make me!!!
getMultilineSection <- function(header, outfiletext, filename, allowMultiple=FALSE, allowSpace=TRUE,
    ignore.case=FALSE, continue_on_alert=FALSE,
    alert_pattern="^\\s*(WARNING|ERROR|FATAL ERROR)\\b") {
  # Apr2015: Need greater flexibility in how a section is defined. For certain sections, indentation is unhelpful. Example:
  
  # Chi-Square Test of Model Fit for the Binary and Ordered Categorical
  # (Ordinal) Outcomes
  #
  # Pearson Chi-Square
  #
  # Value                             13.286
  # Degrees of Freedom                     9
  # P-Value                           0.1501
  #
  # Likelihood Ratio Chi-Square
  #
  # Value                             16.731
  # Degrees of Freedom                     9
  # P-Value                           0.0531
  
  # Likewise, in the above example there is a second line to the header that should be skipped before developing the section
  #
  # New syntax:
  # {+2i}Chi-Square Test of Model Fit for the Binary and Ordered Categorical::{+1b}Pearson Chi-Square
  #
  # +X specifies how many lines (after the header line itself) should be skipped prior to searching for the section end
  # i,b specifies whether to use identical indentation {i} (which has been the standard up to now) or to use a blank line {b} to identify the section end
  # If no curly braces are provided, assume {+1i}
  
  #allow for multiple depths (subsections) separated by ::
  #will just extract from deepest depth
  header <- strsplit(header, "::", fixed=TRUE)[[1]]
  
  parse_header_spec <- function(header_text) {
    if ((searchCmd <- regexpr("^\\{(\\+\\d+)*([ib])*\\}", header_text, perl=TRUE)) > 0) {
      if ((o_start <- attr(searchCmd, "capture.start")[1]) > 0) {
        offset <- substr(header_text, o_start, o_start + attr(searchCmd, "capture.length")[1] - 1)
        offset <- as.integer(sub("+", "", offset, fixed=TRUE)) #remove + sign
      } else {
        offset <- 1
      }
      
      if ((s_start <- attr(searchCmd, "capture.start")[2]) > 0) {
        stype <- substr(header_text, s_start, s_start + attr(searchCmd, "capture.length")[2] - 1)
        stopifnot(nchar(stype) == 1 && stype %in% c("i", "b"))
      } else {
        stype <- "i"
      }
      
      #remove search type information from header
      header_text <- substr(header_text, searchCmd[1] + attr(searchCmd, "match.length"), nchar(header_text))
    } else {
      offset <- 1
      stype <- "i"
    }
    
    list(header=header_text, offset=offset, stype=stype)
  }
  
  extract_section_match <- function(targetText, targetLines, headerRow, headerSpec) {
    sectionStart <- headerRow + headerSpec$offset
    if (sectionStart > length(targetText)) {
      return(new_mplus_section(character(0), lines=integer(0),
        header_line=targetLines[headerRow], header=headerSpec$header))
    }
    
    sectionAlerts <- character(0)
    
    if (headerSpec$stype == "i") {
      numSpacesHeader <- regexpr("\\S+.*$", targetText[headerRow], perl=TRUE) - 1
      sameLevelMatch <- FALSE
      readStart <- sectionStart
      while(sameLevelMatch == FALSE) {
        chunkEnd <- min(readStart + 19L, length(targetText))
        firstNonspaceCharacter <- vapply(
          gregexpr("\\S+.*$", targetText[readStart:chunkEnd], perl=TRUE),
          FUN=function(x) as.integer(x[1L]) - 1L,
          FUN.VALUE=integer(1)
        )
        samelevelMatches <- which(firstNonspaceCharacter == numSpacesHeader)
        if (length(samelevelMatches) > 0) {
          candidateLine <- readStart + samelevelMatches[1] - 1L
          
          if (isTRUE(continue_on_alert) &&
              grepl(alert_pattern, targetText[candidateLine], perl=TRUE, ignore.case=TRUE)) {
            alertEnd <- candidateLine
            while (alertEnd < length(targetText) &&
                !grepl("^\\s*$", targetText[alertEnd + 1L], perl=TRUE)) {
              alertEnd <- alertEnd + 1L
            }
            sectionAlerts <- c(sectionAlerts, paste(targetText[candidateLine:alertEnd], collapse="\n"))
            readStart <- alertEnd + 1L
            if (readStart > length(targetText)) {
              sameLevelMatch <- TRUE
              sectionEnd <- length(targetText)
            }
          } else {
            sameLevelMatch <- TRUE
            sectionEnd <- candidateLine - 1L
          }
        } else if (chunkEnd >= length(targetText)) {
          sameLevelMatch <- TRUE
          sectionEnd <- length(targetText)
        } else { readStart <- chunkEnd + 1L }
      }
    } else {
      i <- 0L
      while(sectionStart + i <= length(targetText) &&
          !grepl("^\\s*$", targetText[sectionStart+i], perl=TRUE)) {
        i <- i + 1L
        if (i > 10000L) stop("searched for next blank line on 10000 rows without success.")
      }
      if (i == 0L) sectionEnd <- sectionStart
      else sectionEnd <- sectionStart + i - 1L
    }
    
    if (sectionEnd < sectionStart) {
      sectionText <- character(0)
      sectionLines <- integer(0)
    } else {
      sectionText <- targetText[sectionStart:sectionEnd]
      sectionLines <- targetLines[sectionStart:sectionEnd]
    }
    
    new_mplus_section(
      sectionText,
      lines=sectionLines,
      header_line=targetLines[headerRow],
      alerts=sectionAlerts,
      header=headerSpec$header
    )
  }
  
  currentTargets <- list(list(text=as.character(outfiletext), lines=seq_along(outfiletext)))
  currentMatchlines <- integer(0)
  
  for (level in seq_along(header)) {
    headerSpec <- parse_header_spec(header[level])
    nextTargets <- list()
    matchlines <- integer(0)
    
    for (target in currentTargets) {
      targetText <- target$text
      targetLines <- target$lines
      
      if (allowSpace==TRUE) headerRow <- grep(paste("^\\s*", headerSpec$header, "\\s*$", sep=""), targetText, perl=TRUE, ignore.case=ignore.case)
      else headerRow <- grep(paste("^", headerSpec$header, "$", sep=""), targetText, perl=TRUE, ignore.case=ignore.case)
      
      if (length(headerRow) == 0L) next
      if (!isTRUE(allowMultiple) && length(headerRow) > 1L) {
        warning(paste("Multiple matches for header: ", headerSpec$header, "\n  ", filename, sep=""))
        return(NULL)
      }
      
      for (r in seq_along(headerRow)) {
        section <- extract_section_match(targetText, targetLines, headerRow[r], headerSpec)
        nextTargets[[length(nextTargets) + 1L]] <- list(
          text=section,
          lines=attr(section, "lines", exact=TRUE)
        )
        matchlines <- c(matchlines, attr(section, "header.line", exact=TRUE))
      }
    }
    
    if (length(nextTargets) == 0L) return(NULL)
    if (!isTRUE(allowMultiple) && length(nextTargets) > 1L) {
      warning(paste("Multiple matches for header: ", headerSpec$header, "\n  ", filename, sep=""))
      return(NULL)
    }
    
    currentTargets <- nextTargets
    currentMatchlines <- matchlines
  }
  
  if (isTRUE(allowMultiple)) return(new_mplus_section_list(lapply(currentTargets, `[[`, "text"), matchlines=currentMatchlines))
  currentTargets[[1L]]$text
}


#' Parse Categorical Output
#'
#' Helper function for parsing output with variables and categories.
#'
#' @param text The output to parse.
#' @return The parsed output
#' @author Michael Hallquist
#' @export
#' @keywords interface
#' @examples
#' "
#' Example:
#' UNIVARIATE PROPORTIONS AND COUNTS FOR CATEGORICAL VARIABLES
#'
#' SOP2A
#'   Category 1    0.254      631.000
#'   Category 2    0.425     1056.000
#'   Category 3    0.174      432.000
#'   Category 4    0.147      365.000
#'
#' Or Item Categories in IRT Parameterization
#'
#' Item Categories
#'  U1
#'    Category 1         0.000      0.000      0.000      1.000
#'    Category 2        -0.247      0.045     -5.534      0.000
#'    Category 3         0.699      0.052     13.325      0.000
#'    Category 4        -0.743      0.057    -12.938      0.000
#'    Category 5         0.291      0.052      5.551      0.000
#' "
parseCatOutput <- function(text) {
  hlines <- grep("^\\s*([\\w_\\d+\\.#\\&\\^]+)\\s*$", text, perl=TRUE)
  if (any(grepl("Category", text[hlines]))) {
    stop("Failed to parse categorical output")
  }
  
  reformat <- c()
  for (vv in 1:length(hlines)) {
    vname <- text[hlines[vv]]
    startLine <- hlines[vv]+1
    endLine <- ifelse(hlines[vv] < max(hlines), hlines[vv+1]-1, length(text))
    reformat <- c(reformat, sub("Category (\\d+)", paste0(vname, ".Cat.\\1"), text[startLine:endLine]))
  }
  return(reformat)
}


#' Get Output File List
#'
#' This is a helper function used by extractModelSummaries and extractModelParameters.
#' It determines whether the target is a single file or a directory.
#' If it is a directory, all .out files are returned (perhaps recursively)
#' It also permits the files to be filtered using a certain regular expression.
#'
#' @param target The target file or directory
#' @param recursive A logical value whether to search recursively.
#'   Defaults to \code{FALSE}.
#' @param filefilter A PCRE regular expression passed to \code{grep}
#'   used to filter the output files based on their file names
#' @param pathfilter A PCRE regular expression passed to \code{grep}
#'   used to filter the output files based on their absolute paths
#' @return A character vector of the output files
#' @keywords internal
#' @importFrom checkmate assert_string
getOutFileList <- function(target, recursive=FALSE, filefilter, pathfilter) {
#could this also be used by runModels to locate input files?
#seems like that function would do well to allow for directories and single files, too.
  
  #determine whether target is a file or a directory
  if (file.exists(target)) {
    if (isTRUE(file.info(target)$isdir)) {
      
      # always convert to absolute path for filtering
      target <- normalizePath(target)
      
      #obtain list of all files in the specified directory
      filelist <- list.files(path=target, recursive=recursive, full.names=FALSE)
      
      #retain only .out files
      outfiles <- filelist[grep(".*\\.out$", filelist, ignore.case=TRUE)]
      
      # for filtering paths
      paths <- normalizePath(file.path(target, dirname(outfiles)))
      
      # ensure that outfiles only contains filenames, no directories
      outfiles <- basename(outfiles)
      
      if (missing(filefilter)) {
        good_files <- seq_along(outfiles)
      } else {
        checkmate::assert_string(filefilter)
        # allow filter to include .out, and to specify start (^) and end ($) characters
        firstChar <- ifelse(substr(filefilter, 1, 1) == "^", "^", ".*")
        lastChar <- ".*"
        dropOut <- TRUE
        if (substr(filefilter, nchar(filefilter) - 4, nchar(filefilter)) == "\\.out") {
          lastChar <- "$" # enforce EOL after .out
          dropOut <- FALSE
        } else if (substr(filefilter, nchar(filefilter) - 5, nchar(filefilter)) == "\\.out$") {
          lastChar <- "" # EOL already present
          dropOut <- FALSE
        }
        
        if (dropOut) {
          dropOutExtensions <- sapply(outfiles, function(x) {
            if (nchar(x) >= 4) return(tolower(substr(x, 1, (nchar(x)-4))))
          })
          good_files <- grep(paste(firstChar, filefilter, lastChar, sep=""), dropOutExtensions, ignore.case=TRUE, perl=TRUE)
        } else {
          good_files <- grep(paste(firstChar, filefilter, lastChar, sep=""), outfiles, ignore.case=TRUE, perl=TRUE)
        }
      }
      
      if (missing(pathfilter)) {
        good_paths <- seq_along(outfiles)
      } else {
        checkmate::assert_string(pathfilter)
        
        # allow filter to include .out, and to specify start (^) and end ($) characters
        firstChar <- ".*"
        if (substr(pathfilter, 1, 1) == "^") firstChar <- "^"
        lastChar <- ".*"
        if (substr(pathfilter, nchar(pathfilter), nchar(pathfilter)) == "$") lastChar <- "" # EOL already present

        good_paths <- grep(paste(firstChar, pathfilter, lastChar, sep=""), paths, ignore.case=TRUE, perl=TRUE)
      }
      
      keep <- intersect(good_paths, good_files)
      outfiles <- file.path(paths[keep], outfiles[keep])
    }
    else {
      #ensure that target is a single output file.
      if (nchar(target) >= 4 && !substr(target, nchar(target) - 3, nchar(target)) == ".out") stop("Specified target is not an output file.\n  Target:", target)
      
      #outfiles collection is just one file
      outfiles <- target
    }
  }
  else stop("Specified target does not exist.\n  Target: ", normalizePath(target))
  
  if (length(outfiles) == 0) {
    warning("No output files detected in this directory.")
    return(NULL)
  }
  
  return(outfiles)
}

#' Split File and Path into Separate Parts
#'
#' This is a helper function to split path into path and filename.
#' Code adapted from R.utils filePath command.
#'
#' @param filepath A character string of the file path
#' @return A list with elements for the directory, filename,
#'   and absolute path.
#' @keywords internal
#' @examples
#'   \dontrun{
#'   splitFilePath("dir1/subdir1/mplus1.inp")
#'   }
splitFilePath <- function(filepath, normalize=FALSE) {
  if (!is.character(filepath)) stop("Path not a character string")
  if (nchar(filepath) < 1 || is.na(filepath)) stop("Path is missing or of zero length")
  
  #trailing slash screws up file.exists call on Windows: https://bugs.r-project.org/bugzilla/show_bug.cgi?id=14721
  filepath <- sub("(\\\\|/)?$", "", filepath, perl=TRUE)
  
  components <- strsplit(filepath, split="[\\/]")[[1]]
  lcom <- length(components)
  
  stopifnot(lcom > 0)
  
  #the file is the last element in the list. In the case of length == 1, this will extract the only element.
  relFilename <- components[lcom]
  absolute <- FALSE
  
  if (lcom == 1) {
    dirpart <- NA_character_
  } else if (lcom > 1) {
    #drop the file from the list (the last element)
    components <- components[-lcom]
    dirpart <- do.call("file.path", as.list(components))
    
    #if path begins with C:, /, ~/, //, or \\, then treat as absolute
    if (grepl("^([A-Z]{1}:|~/|/|//|\\\\)+.*$", dirpart, perl=TRUE)) absolute <- TRUE
    
    if (normalize) { #convert to absolute path
      dirpart <- normalizePath(dirpart)
      absolute <- TRUE
    }
  }
  
  return(list(directory=dirpart, filename=relFilename, absolute=absolute))
}


#' Detect Column Names
#'
#' Helper function to detect model results columns.
#'
#' @param filename The file name
#' @param modelSection The model section
#' @param sectionType A character string.  Defaults to \dQuote{model_results}.
#' @return A list with elements for the directory, filename,
#'   and absolute path.
#' @keywords internal
#' @examples
#' # make me!!!
detectColumnNames <- function(filename, modelSection, sectionType="model_results") {
  
  if (all(modelSection=="")) { return(NULL) } #empty section (e.g., R-SQUARE)
  
  detectionFinished <- FALSE
  line <- 1
  while(detectionFinished == FALSE) {
    thisLine <- strsplit(trimws(modelSection[line]), "\\s+", perl=TRUE)[[1]]
    if (line < length(modelSection)) nextLine <- strsplit(trimws(modelSection[line+1]), "\\s+", perl=TRUE)[[1]]
    else nextLine <- NA_character_
    
    if (sectionType == "model_results") {
      nhl <- 2 #default to 2 header lines (more common than 1). Override in specific cases below
      
      #detect common Mplus output formats
      #not especially flexible code, but hard to perfect it when names span two lines and headers have changed over versions
      #Would be ideal to build element-by-element, but not feasible given ambiguity across versions and two-line headers
      
      #Bayesian (ESTIMATOR=BAYES) 6-column output
      if (identical(thisLine, c("Posterior", "One-Tailed", "95%", "C.I.")) &&
          identical(nextLine, c("Estimate", "S.D.", "P-Value", "Lower", "2.5%", "Upper", "2.5%")))        
        varNames <- c("param", "est", "posterior_sd", "pval", "lower_2.5ci", "upper_2.5ci")
      
      #Bayesian 6-column output for R-SQUARE (Just has "Variable" on the front)
      else if (identical(thisLine, c("Posterior", "One-Tailed", "95%", "C.I.")) &&
          identical (nextLine, c("Variable", "Estimate", "S.D.", "P-Value", "Lower", "2.5%", "Upper", "2.5%")))        
        varNames <- c("param", "est", "posterior_sd", "pval", "lower_2.5ci", "upper_2.5ci")
      
      #Bayesian (ESTIMATOR=BAYES) 7-column output (Mplus v7)
      else if (identical(thisLine, c("Posterior", "One-Tailed", "95%", "C.I.")) &&
          identical(nextLine, c("Estimate", "S.D.", "P-Value", "Lower", "2.5%", "Upper", "2.5%", "Significance")))        
        varNames <- c("param", "est", "posterior_sd", "pval", "lower_2.5ci", "upper_2.5ci", "sig")
      
      #Monte Carlo output (e.g., UG ex12.4)
      else if (identical(thisLine, c("ESTIMATES", "S.", "E.", "M.", "S.", "E.", "95%", "%", "Sig")) &&
          identical(nextLine, c("Population", "Average", "Std.", "Dev.", "Average", "Cover", "Coeff")))        
        varNames <- c("param", "population", "average", "population_sd", "average_se", "mse", "cover_95", "pct_sig_coef")
      
      #Monte Carlo output for STD results
      else if (identical(thisLine, c("ESTIMATES", "S.", "E.", "%", "Sig")) &&
          identical(nextLine, c("Average", "Std.", "Dev.", "Average", "Coeff")))        
        varNames <- c("param", "average", "population_sd", "average_se", "pct_sig_coef")
      
      #Multiple imputation output (I think format introduced in v7)
      else if (identical(thisLine, c("Two-Tailed", "Rate", "of")) &&
          identical(nextLine, c("Estimate", "S.E.", "Est./S.E.", "P-Value", "Missing")))        
        varNames <- c("param", "est", "se", "est_se", "pval", "rate_missing")
      
      #Multiple imputation output for R2 including rate of missing (introduced in v8, I think)
      else if ((identical(thisLine, c("Observed", "Two-Tailed", "Rate", "of")) || identical(thisLine, c("Latent", "Two-Tailed", "Rate", "of"))) &&
          identical(nextLine, c("Variable", "Estimate", "S.E.", "Est./S.E.", "P-Value", "Missing")))
        varNames <- c("param", "est", "se", "est_se", "pval", "rate_missing")
      
      #Usual five-column output that applies to most unstandardized and standardized sections in Mplus 5 and later
      else if (identical(thisLine, c("Two-Tailed")) &&
          identical(nextLine, c("Estimate", "S.E.", "Est./S.E.", "P-Value")))
        varNames <- c("param", "est", "se", "est_se", "pval")
      
      #odds ratio parameters
      else if (identical(thisLine, c("(Est.", "-", "1)", "Two-Tailed")) &&
          identical(nextLine, c("Estimate", "S.E.", "/", "S.E.", "P-Value")))
        varNames <- c("param", "est", "se", "est_se", "pval")
      
      # Odds ratios in latent class models
      else if (identical(thisLine, c("95%", "C.I.")) &&
               identical(nextLine, c("Estimate", "S.E.", "Lower", "2.5%", "Upper", "2.5%")))
        varNames <- c("param", "est", "se", "lower_2.5ci", "upper_2.5ci")
      
      #Five-column output for R-Square that applies to most unstandardized and standardized sections in Mplus 5 and later
      else if ((identical(thisLine, c("Observed", "Two-Tailed")) || identical(thisLine, c("Latent", "Two-Tailed"))) &&
          identical(nextLine, c("Variable", "Estimate", "S.E.", "Est./S.E.", "P-Value")))
        varNames <- c("param", "est", "se", "est_se", "pval")
      
      #Five-column output for R-Square used in Monte Carlo outputs (at least in Mplus v8)
      else if (identical(thisLine, c("Observed", "ESTIMATES", "S.", "E.", "%", "Sig")) &&
          identical(nextLine, c("Variable", "Average", "Std.", "Dev.", "Average", "Coeff")))
        varNames <- c("param", "average", "population_sd", "average_se", "pct_sig_coef")
      
      #6-column R-Square output for model with scale factors
      else if ((identical(thisLine, c("Observed", "Two-Tailed", "Scale")) || identical(thisLine, c("Latent", "Two-Tailed", "Scale"))) &&
          identical(nextLine, c("Variable", "Estimate", "S.E.", "Est./S.E.", "P-Value", "Factors")))
        varNames <- c("param", "est", "se", "est_se", "pval", "scale_f")
      
      #6-column R-Square output for model with residual variances
      else if ((identical(thisLine, c("Observed", "Two-Tailed", "Residual")) || identical(thisLine, c("Latent", "Two-Tailed", "Residual"))) &&
          identical(nextLine, c("Variable", "Estimate", "S.E.", "Est./S.E.", "P-Value", "Variance")))
        varNames <- c("param", "est", "se", "est_se", "pval", "resid_var")
      
      #2-column R-Square without estimates of uncertainty and p-values
      else if ((identical(thisLine, c("Observed")) || identical(thisLine, c("Latent"))) &&
          identical(nextLine, c("Variable", "Estimate")))
        varNames <- c("param", "est")
      
      #3-column R-Square output for model with residual variances
      else if ((identical(thisLine, c("Observed", "Scale")) || identical(thisLine, c("Latent", "Scale"))) &&
          identical(nextLine, c("Variable", "Estimate", "Factors")))
        varNames <- c("param", "est", "scale_f")
      
      #3-column R-Square output for model with scale factors (WLSMV)
      else if ((identical(thisLine, c("Observed", "Residual")) || identical(thisLine, c("Latent", "Residual"))) &&
          identical(nextLine, c("Variable", "Estimate", "Variance")))
        varNames <- c("param", "est", "resid_var")
      
      #Just estimate available, such as in cases of nonconverged models
      else if (identical(thisLine, c("Estimate"))) {
        varNames <- c("param", "est")
        nhl <- 1
      }
      
      #Old 5-column standardized output from Mplus 4.2
      else if (identical(thisLine, c("Estimates", "S.E.", "Est./S.E.", "Std", "StdYX"))) {
        #in cases where combined raw and std, should split out results into list form
        varNames <- c("param", "est", "se", "est_se", "std", "stdyx")
        nhl <- 1
      }
      
      #Old 3-column output from Mplus 4.2
      else if (identical(thisLine, c("Estimates", "S.E.", "Est./S.E."))) {
        #in cases where combined raw and std, should split out results into list form
        varNames <- c("param", "est", "se", "est_se")
        nhl <- 1
      }
      
      #MUML estimator or WLS estimators with covariates do not allow std. errors or StdY for standardized output
      #run 9.1b with MUML and OUTPUT:STANDARDIZED
      else if (identical(thisLine, c("StdYX", "Std")) && identical (nextLine, c("Estimate", "Estimate")))
        varNames <- c("param", "stdyx", "std")
      
      #if user specifically requests just stdyx STANDARDIZED(STDYX);
      else if (identical(thisLine, c("StdYX")) && identical (nextLine, c("Estimate")))
        varNames <- c("param", "stdyx")
      
      #if user specifically requests just stdy STANDARDIZED(STDY);
      else if (identical(thisLine, c("StdY")) && identical (nextLine, c("Estimate")))
        varNames <- c("param", "stdy")
      
      #if user specifically requests just std STANDARDIZED(STD);
      else if (identical(thisLine, c("Std")) && identical (nextLine, c("Estimate")))
        varNames <- c("param", "std")
      
      #Also, even with new versions of Mplus (e.g., 6.11), sometimes have stdyx, stdy, and std in old-style column format
      #The current case I'm aware of is the use of bootstrapped confidence intervals (BOOTSTRAP + OUTPUT:CINTERVAL).
      else if (identical(thisLine, c("StdYX", "StdY", "Std")) && identical (nextLine, c("Estimate", "Estimate", "Estimate")))
        varNames <- c("param", "stdyx", "stdy", "std")
      
    } else if (sectionType == "mod_indices") {
      nhl <- 1 #default for mod indices
      if (identical(thisLine, c("M.I.", "E.P.C.", "Std", "E.P.C.", "StdYX", "E.P.C."))) {
        varNames <- c("modV1", "operator", "modV2", "MI", "EPC", "Std_EPC", "StdYX_EPC")
      } else if (identical(thisLine, c("M.I.", "E.P.C."))) {
        varNames <- c("modV1", "operator", "modV2", "MI", "EPC") 
      }
    } else if (sectionType == "confidence_intervals") {
      nhl <- 1 #default for CIs
      if (identical(thisLine, c("Lower",".5%","Lower","2.5%","Lower","5%",
              "Estimate","Upper","5%","Upper","2.5%","Upper",".5%" ))) {
        varNames <- c("param", "low.5", "low2.5", "low5", "est", "up5", "up2.5", "up.5")
      } else if (identical(thisLine, c("Lower",".5%","Lower","2.5%",
              "Estimate","Upper","2.5%","Upper",".5%" ))) {
        varNames <- c("param", "low.5", "low2.5", "est", "up2.5", "up.5")
      }
    } else if (sectionType == "auxe") { #currently unused
      nhl <- 1
      if (identical(thisLine, c("Mean", "S.E.", "Mean", "S.E."))) {
        varNames <- c("Mean", "SE", "Mean", "SE")
      } else if (identical(thisLine, c("Mean", "S.E."))) {
        varNames <- c("Mean", "SE") }
    }
    
    if (exists("varNames")) {
      detectionFinished <- TRUE
      
      #tag location of header lines within section if these need to be parsed out (e.g., in r2 section)
      attr(varNames, "header_lines") <- if(nhl==1) { line } else { line:(line+1) } #either 1 or 2 header lines
    } else if (line > length(modelSection)) {
      warning("Unable to determine column names for section ", sectionType, ".\n  ", filename)
      return(NULL)
    }
    line <- line + 1
  }
  
  return(varNames)
}

#' Trim White Space
#'
#' Helper function to remove white space from a character vector
#'
#' @param string The character vector to trim white space from.
#' @return A character vector with the white space removed.
#' @keywords internal
#' @examples
#' MplusAutomation:::trimSpace(c("    test", "another    "))
trimSpace <- function(string) {
  stringTrim <- sapply(string, function(x) {
        x <- sub("^\\s*", "", x, perl=TRUE)
        x <- sub("\\s*$","", x, perl=TRUE)
        return(x)
      }, USE.NAMES=FALSE)
  return(stringTrim)
}

mplus_version_before <- function(version, threshold) {
  version <- numeric_version(trimws(as.character(version[1L])), strict = FALSE)
  # Use the existing legacy-format fallback when a version is unavailable.
  length(version) == 0L || is.na(version) || version < numeric_version(threshold)
}

#' Convert Mplus Number to Numeric
#'
#' Helper function to convert strings formatted in Mplus
#' Fortran-style scientific notation using D to indicate double.
#'
#' @param vec A character vector of Mplus numbers
#'   to convert to numeric
#' @param expect_sig Whether to expect significance values denoted by asterisk;
#'   yields a 'sig' attribute that will be TRUE/FALSE
#' @return A numeric vector
#' @keywords internal
#' @examples
#' MplusAutomation:::mplus_as.numeric("3.1D2")
mplus_as.numeric <- function(vec, expect_sig=FALSE) {
  vec <- sub("D", "E", vec, fixed=TRUE)
  
  #Allow for significance to be indicated by asterisk. Add as attribute
  if (isTRUE(expect_sig)) {
    sig <- grepl("*", vec, fixed=TRUE)
    vec <- as.numeric(sub("*", "", vec, fixed=TRUE))
    attr(vec, "sig") <- sig
  } else {
    vec <- as.numeric(vec)  
  }
  
  return(vec)
}

#' Separate Hyphenated Variable Strings
#'
#' This code is a simplified form of \code{expandCmd} from the \pkg{lavaan} package.
#' It separates hyphenated variable strings into a list of vectors, while ignoring
#' hyphens that may be used in numbers.
#'
#' Note that this is an internal function only.
#'
#' @param cmd A character string
#' @return The character string if no hyphens, or a list of vectors if there are hyphens.
#' @author Michael Hallquist revised by Joshua Wiley
#' @keywords interface
#' @examples
#'
#' MplusAutomation:::separateHyphens("x1x4")
#' MplusAutomation:::separateHyphens("x1-x4")
#' MplusAutomation:::separateHyphens("x1-x4; x1*-1; v1-v3;")
separateHyphens <- function(cmd) {
  hyphens <- gregexpr(
      "(?!<(\\*|\\.))\\w+(?!(\\*|\\.))\\s*-\\s*(?!<(\\*|\\.))\\w+(?!(\\*|\\.))",
      cmd, perl=TRUE)[[1]]
  if (hyphens[1L] > 0) {
    lapply(seq_along(hyphens), function(v) {
          #match one keyword before and after hyphen
          strsplit(substr(cmd, hyphens[v], hyphens[v] + attr(hyphens, "match.length")[v] - 1),
              "\\s*-\\s*", perl=TRUE)[[1]][1:2]
        }) ## return variables separated by hyphens
  } else {
    return(cmd) ## no hyphens to expand
  }
}


#' Check whether Mplus can be found
#'
#' This is a simple utility to check whether Mplus can be found.
#' Returns 0 if Mplus command can be found by the system.
#' If \code{silent = FALSE}, prints a message to the user
#' to help suggest what to do.
#'
#' @param silent A logical whether to print a message or not.
#'   Defaults to \code{TRUE} for silent operation.
#' @return The status of finding Mplus. Per unix conventions,
#' status 0 indicates Mplus was found (0 problems) and
#' status 1 indicates that Mplus was not found.
#' @author Joshua Wiley
#' @keywords interface
#' @export
#' @examples
#'
#' mplusAvailable(silent = TRUE)
#' mplusAvailable(silent = FALSE)
mplusAvailable <- function(silent = TRUE) {
  res <- tryCatch(
    detectMplus(),
    error = function(e) e)

  if (isTRUE(inherits(res, "error"))) {
    if (isFALSE(silent)) {
      message(res$message)
    }
    return(1L)
  } else {
    if (isFALSE(silent) && isTRUE(is.character(res))) {
      message(sprintf("The command name for Mplus is\n%s", res))
    }
    return(0L)
  }
}

#' Check whether a useable function argument was provided
#'
#' This is a simple utility to check whether a function argument is missing,
#' \code{NULL}, or has only \code{NA}s.
#'
#' @param arg A function argument
#' @return Logical vector of length 1.
#' @keywords internal
#' @examples
#' \dontrun{
#' f1 <- function(x) {
#'   if (!isEmpty(x)) return(mean(x, na.rm = TRUE))
#'   return(NULL)
#' }
#' 
#' f1()                 #> NULL
#' f1(x = NA)           #> NULL
#' f1(x = NULL)         #> NULL
#' f1(x = c(NA, 1:2))   #> 1.5
#' }
isEmpty <- function(arg) {
  missing(arg) || isTRUE(is.na(arg)) || is.null(arg)
}

#' Small helper function to obtain number of factors for an EFA output section
#' 
#' @param headers a vector of EFA section headers from which to parse number of factors
#' @return A vector of the number of factors in each heading, or a matrix if multilevel output
#' @keywords internal
get_efa_nfactors <- function(headers) { 
  ret <- lapply(headers, function(ll) {
    mlefa <- grepl("(WITHIN FAC|BETWEEN FAC|UNRESTRICTED BETWEEN|UNRESTRICTED WITHIN)", ll)
    if (mlefa) {
      wi <- ifelse(grepl("UNRESTRICTED WITHIN COVARIANCE", ll), "0",
                   sub("^\\s*EXPLORATORY FACTOR ANALYSIS WITH (\\d+) WITHIN FACTOR.*", "\\1", ll, perl=TRUE))
      bw <- ifelse(grepl("UNRESTRICTED BETWEEN COVARIANCE", ll), "0",
                   sub("^\\s*EXPLORATORY FACTOR ANALYSIS WITH.*(\\d+) BETWEEN FACTOR.*", "\\1", ll, perl=TRUE))
      
      vv <- c(wi=as.numeric(wi), bw=as.numeric(bw))
    } else {
      vv <- c(f=as.numeric(sub("^\\s*EXPLORATORY FACTOR ANALYSIS WITH (\\d+) FACTOR\\(S\\).*", "\\1", ll, perl=TRUE)))
    }
    
    return(vv)
  })

  do.call(cbind, ret)
}



#' Change directory
#'
#' The function takes a path and changes the current working directory
#' to the path. If the directory specified in the path does not
#' currently exist, it will be created.
#'
#' The function has been designed to be platform independent,
#' although it has had limited testing. Path creation is done using
#' \code{file.path}, the existence of the directory is checked using
#' \code{file.exists} and the directory created with \code{dir.create}.
#' Only the first argument, is required.  The other optional arguments
#' are handy when one wants to create many similar directories with a common base.
#'
#' @param base a character string with the base path to the directory. This is required.
#' @param pre an optional character string with the prefix to add to
#'   the base path. Non character strings will be coerced to character class.
#' @param num an optional character string, prefixed by \code{pre}.
#'   Non character strings will be coerced to character class.
#' @return NULL, changes the current working directory
#' @keywords utilities
#' @export
#' @author Joshua F. Wiley <jwiley.psych@@gmail.com>
#' @examples
#' \dontrun{
#' # an example just using the base
#' cd("~/testdir")
#'
#' # an example using the optional arguments
#' base <- "~/testdir"
#' pre <- "test_"
#'
#' cd(base, pre, 1)
#' cd(base, pre, 2)
#' }
cd <- function(base, pre, num) {
  stopifnot(isTRUE(is.character(base)))
  if (isFALSE(missing(pre)) && isFALSE(missing(num))) {
    pre <- as.character(pre)
    num <- as.character(num)
    newdir <- file.path(base, paste0(pre, num))
  } else {
    newdir <- file.path(base)
  }
  if (isFALSE(file.exists(newdir))) {
    dir.create(newdir)
  }
  setwd(newdir)
  return(invisible(NULL))
}

#' Read in Mplus Output File from HTML on the Mplus Website
#'
#' This is an internal utility function to help with testing MplusAutomation.
#' On the Mplus website, many output files are included, which are good tests.
#' However, they are stored in HTML files. This function reads them in,
#' strips the HTML parts leaving just the output file, and then writes it to
#' disk and returns the file name, which can be used with \code{readModels()}
#' for testing.
#'
#' @param url The url giving an Mplus output file in HTML format.
#' @return A character string that is the filename where the output file was written.
#'   Always a temp file in a temp directory.
#' @keywords internal
#' @author Joshua F. Wiley <jwiley.psych@@gmail.com>
#' @examples
#' 
#' MplusAutomation:::htmlout("https://statmodel.com/usersguide/chap3/ex3.1.html")
htmlout <- function(url) {
  x <- tryCatch(readLines(url, warn = FALSE), error=function(e) { return(NULL) })
  
  # fail gracefully on URL read error, per CRAN guidelines
  if (is.null(x)) { 
    message("Cannot load Mplus output from html file: ", url)
    return(NA_character_)
  }
  start <- which(grepl("<PRE>", x, ignore.case = TRUE))
  end <-  which(grepl("</PRE>", x, ignore.case = TRUE))
  out <- x[(start + 1L):(end - 1L)]
  tdir <- tempdir(check = TRUE)
  fname <- tempfile(pattern = "UserGuide", tmpdir = tempdir(check = TRUE),
                    fileext = ".out")
  writeLines(out, con = fname)
  return(fname)  
}


#' @name OS
#' @rdname OS
#'
#' @title Functions to identify the operating system
#'
#' @return A logical value for the is.* functions and a character string for os()
#' @author Joshua F. Wiley <jwiley.psych@@gmail.com>
#' @keywords internal
NULL

#' @rdname OS
#' @examples
#'
#' MplusAutomation:::is.windows()
is.windows <- function() {
  if (isTRUE(exists("Sys.info"))) {
    os <- Sys.info()[["sysname"]]
  } else {
    os <- .Platform$OS.type
  }
  os <- tolower(os)
  if (isTRUE(grepl("windows", os))) {
    TRUE
  } else {
    FALSE
  }
}

#' @rdname OS
#' @examples
#'
#' MplusAutomation:::is.macos()
is.macos <- function() {
  if (isTRUE(exists("Sys.info"))) {
    os <- Sys.info()[["sysname"]]
  } else {
    os <- R.version$os
  }
  os <- tolower(os)
  if (isTRUE(grepl("darwin", os))) {
    TRUE
  } else {
    FALSE
  }
}

#' @rdname OS
#' @examples
#'
#' MplusAutomation:::is.linux()
is.linux <- function() {
  if (isTRUE(exists("Sys.info"))) {
    os <- Sys.info()[["sysname"]]
  } else {
    os <- R.version$os
  }
  os <- tolower(os)
  if (isTRUE(grepl("linux", os))) {
    TRUE
  } else {
    FALSE
  }
}

#' @rdname OS
#' @examples
#'
#' MplusAutomation:::os()
os <- function() {
  windows <- is.windows()
  macos <- is.macos()
  linux <- is.linux()

  count <- windows + macos + linux

  if (isTRUE(count > 1) || isTRUE(count == 0)) {
    "unknown"
  } else if (windows) {
    "windows"
  } else if (macos) {
    "macos"
  } else if (linux) {
    "linux"
  }
}

#' Detect the location/name of the Mplus command
#'
#' This is an utility function to help detect the correct name/path to Mplus.
#' It tries hard across operating systems to find Mplus and if it cannot find
#' the full version of Mplus to find a demo version of Mplus.
#'
#' It does not require any arguments.
#'
#' @return A character string that is the Mplus command possibly the path to the mplus command or an error if it cannot be found.
#' @author Joshua F. Wiley <jwiley.psych@@gmail.com>
#' @export 
#' @examples
#' 
#' ## if you have Mplus installed, uncomment and run
#' ## this will give an error if it cannot find Mplus.
#' ## detectMplus()
detectMplus <- function() {
  ostype <- os()

  if (identical(ostype, "windows")) {
    ## try to find Mplus command on the path
    suppressWarnings(mplus <- system("where Mplus", intern = TRUE, ignore.stderr = TRUE))

    ## if Mplus command found and is a valid file, then just use "Mplus" as the command
    if (isTRUE(length(mplus) > 0) && isTRUE(file.exists(mplus))) {
      mplus <- "Mplus"
    } else {
      ## if mplus command not found, see if it exists in program files (ie just not on the path)      
      if (isTRUE(file.exists("C:\\Program Files\\Mplus\\Mplus.exe"))) {
        ## if mplus in program files just not path, use full path to mplus to run it
        mplus <- "C:\\Program Files\\Mplus\\Mplus.exe"
      } else {
        ## if Mplus not found on path or program files, see if Mplus demo is available
        suppressWarnings(mplus <- system("where Mpdemo8", intern = TRUE, ignore.stderr = TRUE))

        ## if Mpdemo8 command found and is a valid file, then just use "Mpdemo8" as the command
        if (isTRUE(length(mplus) > 0) && isTRUE(file.exists(mplus))) {
          mplus <- "Mpdemo8"
        } else {
          if (isTRUE(file.exists("C:\\Program Files\\Mplus Demo\\Mpdemo8.exe"))) {
            ## if mplus demo in program files just not path, use full path to mplus demo to run it
            mplus <- "C:\\Program Files\\Mplus Demo\\Mpdemo8.exe"          
          } else {
            note <- paste0(
              "Mplus and Mpdemo8 are either not installed or could not be found\n",
              "Try installing Mplus or Mplus Demo. If Mplus or Mplus Demo are already installed, \n",
              "make sure one can be found on your PATH. The following may help\n\n",
              "Windows 10:\n",
              " (1) In Search, search for and then select: System (Control Panel)\n",
              " (2) Click the Advanced system settings link.\n",
              " (3) Click Environment Variables ...\n",
              " (4) In the Edit System Variable (or New System Variable ) window,\n",
              " (5) specify the value of the PATH environment variable...\n",
              " (6) Close and reopen R and run:\n\n",
              "mplusAvailable(silent=FALSE)",
              "\n")
            stop(note)
          }
        }
      }
    }
  }

  if (identical(ostype, "macos")) {
    ## try to find Mplus command on the path
    suppressWarnings(mplus <- system("which mplus", intern = TRUE, ignore.stderr = TRUE))

    ## if Mplus command found and is a valid file, then just use "mplus" as the command
    if (isTRUE(length(mplus) > 0) && isTRUE(file.exists(mplus))) {
      mplus <- "mplus"
    } else {
      if (isTRUE(file.exists("/Applications/Mplus/mplus"))) {
        mplus <- "/Applications/Mplus/mplus"
      } else {
        ## if Mplus not found on path or in applications, see if Mplus demo is available
        suppressWarnings(mplus <- system("which mpdemo", intern = TRUE, ignore.stderr = TRUE))
        ## if mpdemo command found and is a valid file, then just use "mpdemo" as the command
        if (isTRUE(length(mplus) > 0) && isTRUE(file.exists(mplus))) {
          mplus <- "mpdemo"
        } else {
          if (isTRUE(file.exists("/Applications/MplusDemo/mpdemo"))) {
            mplus <- "/Applications/MplusDemo/mpdemo"
          } else {              
            stop("mplus and mpdemo not found on the system path or in the 'usual' /Applications/Mplus location. Ensure Mplus or the Mplus Demo are installed and that the location of the command is on your system path.")
          }
        }
      }
    }
  }
  
  if (identical(ostype, "linux")) {
    failure_note <- paste0(
      "Mplus is either not installed or could not be found\n",
      "Try installing Mplus or if it already is installed,\n",
      "making sure it can be found by adding it to your PATH or adding a symlink\n\n",
      "To see directories on your PATH, From a terminal, run:\n\n",
      "  echo $PATH",
      "\n\nthen try something along these lines:\n\n",
      "  sudo ln -s /path/to/mplus/on/your/system /directory/on/your/PATH",
      "\n"
    )

    mplus_found <- FALSE

    ## try to find Mplus command on the path
    suppressWarnings(mplus <- system("which mplus", intern = TRUE, ignore.stderr = TRUE))

    ## if Mplus command found and is a valid file, then just use "mplus" as the command
    if (isTRUE(length(mplus) > 0) && isTRUE(file.exists(mplus))) {
      mplus <- "mplus"
      mplus_found <- TRUE
    } else {
      if (isTRUE(dir.exists("/opt/mplus"))) {
        test <- file.path(
          list.dirs("/opt/mplus", recursive = FALSE)[1], # Linux installation defaults to /opt/mplus/<version_num>
          "mplus"
        )
        if (isTRUE(file.exists(test))) {
          mplus <- test
          mplus_found <- TRUE
        }
      } else {
          ## if Mplus not found on path or opt, see if Mplus demo is available
          suppressWarnings(mplus <- system("which mpdemo", intern = TRUE, ignore.stderr = TRUE))

          ## if mpdemo command found and is a valid file, then just use "mpdemo" as the command
          if (isTRUE(length(mplus) > 0) && isTRUE(file.exists(mplus))) {
            mplus <- "mpdemo"
            mplus_found <- TRUE
          }
      }
    }

    if (isFALSE(mplus_found)) {
      stop(failure_note)
    }
  }

  if (identical(ostype, "unknown")) {
    stop("OS Type not known. Cannot auto detect Mplus command name. You must specify it.")
  }

  return(mplus)  
}

# copy elements of append into target. note that data.frames inherit list,
# so could be wonky if append is a data.frame (shouldn't happen here)
appendListElements <- function(target, append) {
  if (!is.list(target)) stop("target is not a list.")
  if (!is.list(append)) stop("append is not a list.")
  
  for (elementName in names(append)) {
    if (!is.null(target[[elementName]])) warning("Element is already present in target list: ", elementName)
    target[[elementName]] <- append[[elementName]]
  }
  
  return(target)
}
