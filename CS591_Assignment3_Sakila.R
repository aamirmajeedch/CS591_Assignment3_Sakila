# 1. Install and load packages
# install.packages("RMariaDB")
library(DBI)
library(RMariaDB)
library(data.table) # optional, for analysis
# 2. Connect to your MySQL Workbench database
con <- dbConnect(
  drv = MariaDB(),
  host = "localhost", # same as Workbench
  port = 3306,
  user = "root", # or your MySQL username
  password = "Amc@1122", # enter your MySQL password here
  dbname = "sakila" # replace with your schema/database name
)
# 3. List all available tables
dbListTables(con)
# 4. Read the 'film' table into R
films <- dbGetQuery(con, "SELECT * FROM film LIMIT 10;")
# 5. Convert to data.table (recommended for data analysis)
setDT(films)
# 6. Inspect the data
head(films)
str(films)
# 7. Close the connection when done
# dbDisconnect(con)
#########################################################
q1 <- dbGetQuery(con, "
  SELECT title, rating, rental_duration 
  FROM film 
  WHERE rating = 'PG' AND rental_duration > 5
")
setDT(q1)
q1
###########################################################
library(data.table)

# Assuming films data is loaded into a data.table called films
films_pg <- films[rating == "PG" & rental_duration > 5]
print(films_pg)
###########################################################
q2 <- dbGetQuery(con, "
  SELECT rating, AVG(rental_rate) AS avg_rental_rate
  FROM film
  GROUP BY rating
")
setDT(q2)[, avg_rental_rate := round(avg_rental_rate, 2)]
q2
############################################################
q3 <- dbGetQuery(con, "
  SELECT l.name AS language, COUNT(f.film_id) AS film_count
  FROM film f
  JOIN language l ON f.language_id = l.language_id
  GROUP BY l.name
")
setDT(q3)
q3
#############################################################
q4 <- dbGetQuery(con, "
  SELECT 
    c.first_name || ' ' || c.last_name AS customer_name,
    s.store_id
  FROM customer c
  JOIN store s ON c.store_id = s.store_id
")
setDT(q4)
q4
#######################################################
q5 <- dbGetQuery(con, "
  SELECT 
    p.amount,
    p.payment_date,
    st.first_name || ' ' || st.last_name AS staff_name
  FROM payment p
  JOIN staff st ON p.staff_id = st.staff_id
  LIMIT 10
")
setDT(q5)
q5
#######################################################
q6 <- dbGetQuery(con, "
  SELECT f.title
  FROM film f
  LEFT JOIN inventory i ON f.film_id = i.film_id
  WHERE i.film_id IS NULL
")
setDT(q6)
q6
########################################################
# Plot using ggplot2
q2 <- dbGetQuery(con, "
  SELECT rating, AVG(rental_rate) AS avg_rental_rate
  FROM film
  GROUP BY rating
")
p <- ggplot(q2, aes(x = rating, y = avg_rental_rate, fill = rating)) +
  geom_col() +
  geom_text(aes(label = avg_rental_rate), vjust = -0.5) +
  labs(title = "Average Rental Rate by Film Rating",
       x = "Rating", y = "Avg Rental Rate ($)") +
  theme_minimal()
plot(p)
