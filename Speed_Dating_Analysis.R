load("SpeedDating.rda")
dat <- SpeedDating

#cleaning data set
clean_data <- function(d) {
  needed <- c("DecisionM","DecisionF","AttractiveM","AttractiveF","FunM","FunF","SincereM","SincereF","IntelligentM","IntelligentF","AmbitiousM","AmbitiousF","SharedInterestsM","SharedInterestsF","LikeM","LikeF")
  d <- d[needed]; d <- na.omit(d)
  d$DecisionM <- as.numeric(d$DecisionM); d$DecisionF <- as.numeric(d$DecisionF)
  d
}

dat_clean <- clean_data(dat)

#Q1
q1_tests <- function(d) {
  male_traits <- c("AttractiveM","FunM","SincereM","IntelligentM","AmbitiousM","SharedInterestsM")
  female_traits <- c("AttractiveF","FunF","SincereF","IntelligentF","AmbitiousF","SharedInterestsF")
  out <- list()
  for (v in male_traits) out[[v]] <- t.test(d[[v]] ~ d$DecisionM)
  for (v in female_traits) out[[v]] <- t.test(d[[v]] ~ d$DecisionF)
  out
}

q1_out <- q1_tests(dat_clean)

#q2
q2_model <- function(d) {
  d$AttractGap <- d$AttractiveM - d$AttractiveF
  glm(DecisionM ~ FunM * AttractGap + SincereM + SharedInterestsM, data = d, family = binomial)
}

q2_out <- q2_model(dat_clean)

#q3
q3_models <- function(d) {
  d$FunDiff <- abs(d$FunM - d$FunF); d$SincereDiff <- abs(d$SincereM - d$SincereF); d$IntelligentDiff <- abs(d$IntelligentM - d$IntelligentF)
  d$SimilarityIndex <- d$FunDiff + d$SincereDiff + d$IntelligentDiff
  list(male = lm(LikeM ~ SimilarityIndex, data = d), female = lm(LikeF ~ SimilarityIndex, data = d))
}

q3_out <- q3_models(dat_clean)

#q4
q4_tests <- function(d) {
  male_traits <- c("AttractiveM","FunM","SincereM","IntelligentM","AmbitiousM","SharedInterestsM")
  female_traits <- c("AttractiveF","FunF","SincereF","IntelligentF","AmbitiousF","SharedInterestsF")
  out <- list()
  for (v in male_traits) out[[v]] <- t.test(d[[v]] ~ d$DecisionM)
  for (v in female_traits) out[[v]] <- t.test(d[[v]] ~ d$DecisionF)
  out
}

q4_out <- q4_tests(dat_clean)


#TEST CASES
#q1
test_clean <- function() { stopifnot(!any(is.na(dat_clean))); stopifnot("DecisionM" %in% names(dat_clean)); stopifnot("FunF" %in% names(dat_clean)) }
test_clean()

#q2
test_q2 <- function() { m <- q2_model(dat_clean); stopifnot(inherits(m,"glm")); stopifnot(any(grepl("AttractGap",names(coef(m))))); stopifnot(any(grepl("FunM:AttractGap",names(coef(m))))) }
test_q2()

#q3
test_q3 <- function() { res <- q3_models(dat_clean); stopifnot(is.list(res)); stopifnot(inherits(res$male,"lm")); stopifnot(inherits(res$female,"lm")) }
test_q3()

#q4
test_q4 <- function() { res <- q4_tests(dat_clean); stopifnot(is.list(res)); stopifnot("FunM" %in% names(res)) }
test_q4()

#TO SEE WHY THE ANSWERS MAKE SENSE
#q1
q1_out <- q1_tests(dat_clean)
q1_out
# q1_out is a list of t-test results. Each t-test compares one trait
# between people who said "Yes" vs "No" to a second date.
# This answers Research Question 1 because t-tests show whether
# the average trait ratings differ between the two groups.


#q2
summary(q2_out)
# summary(q2_out) prints the logistic regression results.
# This answers Research Question 2 because the coefficients and p-values
# tell us whether FunM, AttractGap, and their interaction help predict
# whether the male participant said "Yes" to a second date.



#q3
summary(q3_out$male)
summary(q3_out$female)
# The two summaries show linear models for LikeM and LikeF.
# This answers Research Question 3 because the coefficient of SimilarityIndex
# tells us whether being more similar (or less similar) affects how much
# participants liked each other after the speed date.


#q4
q4_out <- q4_tests(dat_clean)
q4_out
# q4_out lists t-test results for each trait.
# This answers Research Question 4 because the p-values and mean differences
# show which traits differ the most between people who said "Yes" and "No".

