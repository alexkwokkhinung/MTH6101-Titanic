# Part 3 - Titanic survival predictions
part3 <- function() {
  folder <- "R/part3 LLM Classifier.r"
  read_result <- function(name) {
    read.csv(file.path(folder, name), stringsAsFactors = FALSE)
  }

  # Recreate the split independently of the fitted models.
  raw <- read.csv("data/train.csv", na.strings = c("", "NA"),
                  stringsAsFactors = FALSE)
  fields <- c("Survived", "Pclass", "Sex", "Age", "SibSp", "Parch", "Fare", "Embarked")
  passengers <- raw[complete.cases(raw[fields]), ]
  survivors <- which(passengers$Survived == 1)
  deaths <- which(passengers$Survived == 0)

  set.seed(1, kind = "Mersenne-Twister", sample.kind = "Rejection")
  training <- c(sample(survivors, round(0.8 * length(survivors))),
                sample(deaths, round(0.8 * length(deaths))))
  test <- setdiff(seq_len(nrow(passengers)), training)
  stopifnot(nrow(passengers) == 712, length(test) == 143)

  # 12 out of 30 survived, close to the 40.4% rate in the cleaned data.
  set.seed(6103)
  chosen <- c(sample(intersect(test, survivors), 12),
              sample(intersect(test, deaths), 18))
  chosen <- sample(chosen)
  cases <- passengers[chosen, ]
  case_id <- sprintf("C%02d", seq_along(chosen))

  # Only the five predictors in M2 enter the prompt.
  predictors <- c("Pclass", "Sex", "Age", "SibSp", "Fare")
  template <- paste(readLines(file.path(folder, "prompt_template.txt")), collapse = "\n")
  make_prompt <- function(i) {
    prompt <- template
    for (field in predictors) {
      value <- cases[[field]][i]
      if (is.numeric(value)) value <- sprintf("%.12g", value)
      prompt <- gsub(paste0("{", field, "}"), value, prompt, fixed = TRUE)
    }
    prompt
  }
  prompts <- vapply(seq_along(chosen), make_prompt, character(1))
  logged <- read_result("prompts.csv")
  key <- read_result("evaluation_key.csv")
  stopifnot(!anyDuplicated(chosen), all(chosen %in% test),
            sum(cases$Survived) == 12,
            identical(case_id, logged$case),
            identical(prompts, gsub("\r", "", logged$prompt)),
            identical(case_id, key$case),
            identical(cases$PassengerId, key$PassengerId),
            identical(cases$Survived, key$Survived))

  check_predictions <- function(file) {
    x <- read_result(file)
    stopifnot(identical(case_id, x$case),
              all(c("llm_prediction", "explanation") %in% names(x)),
              all(x$llm_prediction %in% 0:1),
              !anyNA(x$explanation), all(nzchar(trimws(x$explanation))))
    x
  }
  list(chosen = chosen, cases = cases, prompts = prompts, key = key,
       responses = check_predictions("llm_predictions.csv"),
       restricted = check_predictions("llm_predictions_restricted.csv"))
}

# Objects used in Part 4
sample3 <- part3()
chosen <- sample3$chosen
cases <- sample3$cases
responses <- sample3$responses
restricted <- sample3$restricted
print(table(LLM_prediction = responses$llm_prediction))
