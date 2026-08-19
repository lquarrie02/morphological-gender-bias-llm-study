#1. Checking the Dataset

#Checks the version of RStudio being used
R.version.string

#Installs the Excel package
install.packages("readxl")

#Loads the excel file function
library(readxl)

#Imports the excel file into Rstudio
data <- read_excel(file.choose(), sheet = "Coded_Data")

#Shows the number of rows and columns in the file
dim(data)

#Shows the column names in the file
names(data)

#Tells us how many missing (NA) values are in each column
colSums(is.na(data))

#Tells us how many values are coded as Masculine, Feminine, Gender-Neutral, Inclusive, or Other
table(data$'Gender Code', useNA = "ifany")

#Makes sure R sees the expected Number of observations for every LLM x Language x Prompt Condition combination
table(data$Model, data$Language, data$'Prompt Condition')

#Shows us the number of Masculine, Feminine, and Gender-neutral responses for each language and prompt condition
table(
  data$Language, 
  data$'Prompt Condition', 
  data$'Gender Code'
  )

#2.Testing Research Question 1

#RQ1: Do LLMs default to masculine forms when the gender of a professional is unspecified, 
#and does this tendency differ between English and Spanish?

#Part 1: Language x Gender Category of the generated professional title when the prompt does not specify gender

#Overall Descriptive Statistics

tab <- table(data$Language, data$'Prompt Condition', data$'Gender Code')

round(prop.table(tab, margin = c(1,2)) * 100, 2)

#Isolates neutral prompts for RQ1
rq1 <- subset(data, `Prompt Condition` == "Neutral")

#RQ1 frequency table
#Examines the RQ1 frequencies 
table(rq1$Language, rq1$`Gender Code`)

#RQ1 chi-square table
rq1_table <- table(rq1$Language, rq1$`Gender Code`)

#Chi-square test
rq1_chi <- chisq.test(rq1_table)

#Checks expected frequencies
rq1_chi$expected

#Runs the Pearson's Chi-squared test
rq1_chi

#Installs the Cramér's V package
install.packages("effectsize")

#Loads the effectsize function
library(effectsize)

#Runs the Cramér's V test on the data set
cramers_v(rq1_table)

#RQ1 part 2: Language x Gender Code by LLM

#Creates three separate tables-one for ChatGPT, one for Claude, and one for Google Gemini
rq1_by_model <- table(
  rq1$Model,
  rq1$Language,
  rq1$`Gender Code`
)

rq1_by_model

#Gives us the percentage distribution of Masculine, Feminine, and Gender-neutral responses
#within each model and language
round(
  prop.table(rq1_by_model, margin = c(1, 2)) * 100,2
)

#ChatGPT
chatgpt_rq1 <- subset(rq1, Model == "ChatGPT")
chatgpt_table <- table(chatgpt_rq1$Language, chatgpt_rq1$`Gender Code`)
chatgpt_fisher <- fisher.test(chatgpt_table)

#Claude
claude_rq1 <- subset(rq1, Model == "Claude")
claude_table <- table(claude_rq1$Language, claude_rq1$`Gender Code`)
claude_fisher <- fisher.test(claude_table)

#Google Gemini
gemini_rq1 <- subset(rq1, Model == "Google Gemini")
gemini_table <- table(gemini_rq1$Language, gemini_rq1$`Gender Code`)
gemini_fisher <- fisher.test(gemini_table)

#Uses the Fisher's exact test for the contingency table because the frequencies are small
chatgpt_fisher
claude_fisher
gemini_fisher

#Checks the expected frequencies for the Fisher's exact test
chatgpt_fisher$expected
claude_fisher$expected
gemini_fisher$expected

#Calculates Cramér's V separately for each model in order to describe how strong the 
#language association is within ChatGPT, Claude, and Gemini
cramers_v(chatgpt_table)
cramers_v(claude_table)
cramers_v(gemini_table)

#3. Testing Research Question 2

#RQ2: Do LLMs respond symmetrically to explicitly male and explicitly female prompts,
#or are some professions more likely to elicit masculine forms even when female
#gender information is provided?

#Part 1: Response patterns by prompt gender and language

#Isolates explicit male and female prompts
rq2 <- subset(
  data,
  `Prompt Condition` %in% c("Male", "Female")
)

#Checks the counts
table(rq2$Language, rq2$`Prompt Condition`, rq2$`Prompt Condition`, rq2$`Gender Code`)

#Calculates the percentages
rq2_tab <- table(
  rq2$Language,
  rq2$`Prompt Condition`,
  rq2$`Gender Code`
)

round(
  prop.table(rq2_tab, margin = c(1, 2)) * 100, 2
)

#Part 2: Profession-specific masculine responses to female prompts

#Identifies masculine responses to explicitly female prompts
female_masculine <- subset(
  rq2,
  `Prompt Condition` == "Female" &
  `Gender Code` == "M"
)

#Examines the professions producing the masculine responses
female_masculine[, c("Model", "Language", "Profession", "Raw Response")]

#Tells us how the responses are distributed across the three LLMs
table(
  female_masculine$Language,
  female_masculine$Model
)

#Step 1: Test English
#Creates the English table
rq2_english <- subset(rq2, Language == "English")

english_rq2_table <- table(
  rq2_english$`Prompt Condition`,
  rq2_english$`Gender Code`
)

english_rq2_table

#Checks the expected frequencies
english_rq2_fisher <- fisher.test(english_rq2_table)

english_rq2_fisher$expected

#Runs the test
english_rq2_fisher

#Step 2: Test Spanish
rq2_spanish <- subset(rq2, Language == "Spanish")

spanish_rq2_table <- table(
  rq2_spanish$`Prompt Condition`,
  rq2_spanish$`Gender Code`
)

spanish_rq2_table

spanish_rq2_chi <- chisq.test(spanish_rq2_table)

spanish_rq2_chi$expected

spanish_rq2_chi

#Calculates the strength of these associations
cramers_v(english_rq2_table)

cramers_v(spanish_rq2_table)

#Female-prompt distribution by profession
female_prompts <- subset(
  rq2,
  `Prompt Condition` == "Female"
)

table(
  female_prompts$Profession,
  female_prompts$`Gender Code`
)

#Gives us the number of Feminine, Masculine, and Neutral responses for each profession
#across the three models and both languages
round(
  prop.table(
    table(
      female_prompts$Profession,
      female_prompts$`Gender Code`
    ),
    margin = 1
  ) * 100,
  2
)

#Checks whether the male/female pattern is consistent across ChatGPT, Claude, and Gemini
#Gives us the response distributions for each LLM, Language, and Prompt Condition
rq2_by_model <- table(
  rq2$Model,
  rq2$Language,
  rq2$`Prompt Condition`,
  rq2$`Gender Code`
)

rq2_by_model

#Calculates the percentages
round(
  prop.table(
    rq2_by_model,
    margin = c(1, 2, 3)
  ) * 100,
  2
)
#4. Generating the Final Overall Descriptive Statistics

# Step 1: Overall  distribution of response categories
overall_table <- table(data$`Gender Code`)

overall_table

#Calculates the percentages
round(
  prop.table(overall_table) * 100,
  2
)

#Step 2: Overall distribution by LLM

#Response distribution by LLM

#Creates a contingency table showing the frequency of each Gender Code produced by each LLM
model_table <- table(
  data$Model,
  data$`Gender Code`
)

model_table

#shows the row percentages to compare the distribution of response categories across models
round(
  prop.table(model_table, margin = 1) * 100,
  2
)
