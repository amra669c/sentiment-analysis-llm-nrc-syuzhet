sentiment_deepseek <- function(text){
  # Define the URL
  url <- "https://aidaho-edu.uni-hohenheim.de/ollama/queue"
  
  # here is the base prompt
  base_prompt <- 'You are an advanced AI assistant. You was created to perform sentiment analysis on input text.
                I need you to classify each text you receive and provide your analysis using the following JSON schema:
                {
                "sentiment": {
                "type": "number",
                "description": "A floating-point representation of the sentiment of the text, 
                rounded to two decimal places. Scale ranges from -1.0 (negative) to 1.0 (positive), 
                where 0.0 represents neutral sentiment.",
                "required": true
               },
            "emotions": {
            "type": "array",
            "description": "A list of one or multiple emotions of the NRC dictionary 
            that are most relevant to the text. 
            The possible values are: anger, anticipation, disgust, fear, joy, 
            sadness, surprise, trust. Assign only these emotions!",
            "required": true
            }
        }

          Always respond with a valid JSON object adhering to this schema and never add 
          more to the JSON format. 
          Do not include any other text or messages in your response!
          Exclude markdown. Ignore if the sentence is incomplete or
          contains spelling errors.

        INPUT TEXT is'
  # here you have to run 
  prompt <- paste(base_prompt,text)
  
  
  
  # Construct the request body as a named list
  payload <- list(
    model = "deepseek-r1:32b",
    options = list(seed=42),
    endpoint = "/api/generate",
    data = list(
      stream = FALSE,
      prompt = prompt
    )
  )
  
  # Make the POST request
  response <- httr::POST(
    url = url,
    add_headers("Content-Type" = "application/json"),
    body = payload,
    encode = "json"
  )
  
  content <- httr::content(response, as = "text", encoding = "UTF-8")
  parsed  <- jsonlite::fromJSON(content)
  
  json_str <- stringr::str_extract(parsed$response, "\\{(?:[^{}]|\\{[^{}]*\\})*\\}")
  json_str <- gsub("\\\\\"", "\"", json_str)
  json_str <- gsub("\\\\n", " ", json_str)
  
  # --- debug: guard against invalid or missing API responses ---
  if (is.null(json_str) || is.na(json_str) || nchar(json_str) == 0) {
    return(NA)
  }
  
  # Now safely parse it
  return(jsonlite::fromJSON(json_str))
}
