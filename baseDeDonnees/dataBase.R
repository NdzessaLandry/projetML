library("DBI")
library("RSQLite")

# Connect to the database
con <- dbConnect(RSQLite::SQLite(), "dataBase1.db")
dbExecute(con, 
    "CREATE TABLE IF NOT EXISTS users (
    id_transaction INTEGER PRIMARY KEY AUTOINCREMENT,
    name_user VARCHAR(100),
    email_user VARCHAR(100),
    product_name VARCHAR(100),
    product_price FLOAT,
    quantity INTEGER,
    date_transaction DATETIME DEFAULT CURRENT_TIMESTAMP
    )")
# Test: fetch the table structure
df <- dbGetQuery(con, "SELECT * FROM users LIMIT 1")
print(colnames(df))
dbDisconnect(con)

cleProjet="AIzaSyA5Bb5ieRVOM05akFKGOE2KeFewZv-M_Fo"