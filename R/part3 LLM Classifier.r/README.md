# Part 3 — LLM classification

The script recreates the 569/143 split (seed 1), then selects 12 survivors and 18 non-survivors from the test set and shuffles them (seed 6103). The sample survival rate is 40%, compared with 288/712 in the cleaned data.

| File | Purpose |
|---|---|
| prompt_template.txt | Shared wording for the main experiment |
| prompts.csv | The 30 main prompts in order. Only the prompt column is classifier input. |
| llm_predictions.csv | Main binary responses with short explanations |
| evaluation_key.csv | Passenger IDs and outcomes for checking and scoring only |
| llm_predictions_restricted.csv | Additional responses from the restricted experiment |

Each prompt uses the five predictors in the reduced model. Case labels link the files and are outside the prompt. Expected main output is 20 zeros and 10 ones. The script checks both response files against the case order. Part 4 can use chosen, cases, responses and restricted.

