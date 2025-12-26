key <- readLines('key.txt')[[1]]
schema<-"CREATE TABLE IF NOT EXISTS users (id_transaction INTEGER PRIMARY KEY AUTOINCREMENT,name_user VARCHAR(100),email_user VARCHAR(100),product_name VARCHAR(100),product_price FLOAT,quantity INTEGER,total_price FLOAT,date_transaction DATETIME DEFAULT CURRENT_TIMESTAMP)"
ask_gemini_json <- function(user_prompt) {
  # 1. On définit le schéma attendu pour guider l'IA
  system_instruction <- "Tu es un expert Business Intelligence. 
  Réponds uniquement en JSON avec les clés suivantes : 
  'sql' (la requête SQLite), 
  'viz_type' (table, bar, ou line), 
  'explanation' (résumé en français)."
  system_instruction <- paste0(system_instruction, 
    " Voici le schéma de la base de données : ", schema)

  # 2. Construction de la requête
  req <- request("https://generativelanguage.googleapis.com/v1beta/models/gemini-2.5-flash:generateContent") %>%
    req_url_query(key = key) %>%
    req_body_json(list(
      contents = list(list(parts = list(list(text = user_prompt)))),
      # FORCE LE MODE JSON
      generationConfig = list(
        response_mime_type = "application/json"
      ),
      system_instruction = list(parts = list(list(text = system_instruction)))
    )) %>%
    req_method("POST")
  
  # 3. Exécution
  resp <- req_perform(req)
  content <- resp_body_json(resp)
  
  # 4. Extraction et conversion du texte JSON en liste R
  raw_text <- content$candidates[[1]]$content$parts[[1]]$text
  json_data <- fromJSON(raw_text)
  
  return(json_data)
}
