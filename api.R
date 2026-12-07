# Load Required Library
library(plumber)

# Load Trained Linear Regression Model
linear_model <- readRDS("linear_model.rds")


#* Enable CORS
#* @filter cors
function(req, res) {

  res$setHeader("Access-Control-Allow-Origin", "*")
  res$setHeader("Access-Control-Allow-Methods", "GET, POST, OPTIONS")
  res$setHeader("Access-Control-Allow-Headers", "Content-Type")

  if (req$REQUEST_METHOD == "OPTIONS") {
    res$status <- 200
    return(list())
  }

  plumber::forward()
}


#* Predict Password Strength
#* @post /predict
#* @parser json
function(req, res) {

  tryCatch({

    # Receive User Input
    password <- req$body$password
    category <- req$body$category

    # Validate Input
    if (is.null(password) || is.null(category) ||
        length(password) != 1 || length(category) != 1 ||
        is.na(password) || is.na(category) ||
        !nzchar(password) || !nzchar(category)) {

      res$status <- 400
      return(list(error = "Password and category are required."))
    }

    # Feature Engineering

    Password_Length <- nchar(password)

    Character_Diversity <-
      as.integer(grepl("[a-z]", password)) +
      as.integer(grepl("[A-Z]", password)) +
      as.integer(grepl("[0-9]", password)) +
      as.integer(grepl("[^a-zA-Z0-9]", password))

    Character_Pool <-
      26 * grepl("[a-z]", password) +
      26 * grepl("[A-Z]", password) +
      10 * grepl("[0-9]", password) +
      32 * grepl("[^a-zA-Z0-9]", password)

    Entropy_Estimate <-
      Password_Length * log2(Character_Pool)

    Common_Patterns <- as.integer(
      grepl(
        "(.)\\1{2,}|123|234|345|456|567|678|789|987|876|765|654|543|432|321|abc|bcd|cde|qwe|wer|ert|rty|password|admin|welcome|iloveyou",
        tolower(password)
      )
    )

    # Prepare Data for Prediction
    new_data <- data.frame(
      Password_Length = Password_Length,
      Character_Diversity = Character_Diversity,
      Entropy_Estimate = Entropy_Estimate,
      Common_Patterns = Common_Patterns,
      category = factor(category, levels = linear_model$xlevels$category)
    )

    # Check Category
    if (is.na(new_data$category)) {
      res$status <- 400
      return(list(error = "Invalid password category."))
    }

    # Predict Strength
    prediction <- predict(linear_model, newdata = new_data)

    # Return Result
    list(
      predicted_strength = as.numeric(prediction)
    )

  }, error = function(e) {

    res$status <- 500

    list(error = "Prediction failed.")

  })

}