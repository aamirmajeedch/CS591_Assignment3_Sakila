library(DBI)
library(RMariaDB)
library(data.table)
library(ggplot2)
con <- dbConnect(
  RMariaDB::MariaDB(),
  dbname   = "sakila",
  host     = "localhost",   # keep as localhost
  user     = "root",        # or your MySQL username
  password = "Amc@1122"
)
class(con)
film      <- as.data.table(dbReadTable(con, "film"))
language  <- as.data.table(dbReadTable(con, "language"))
inventory <- as.data.table(dbReadTable(con, "inventory"))
rental    <- as.data.table(dbReadTable(con, "rental"))
customer  <- as.data.table(dbReadTable(con, "customer"))
store     <- as.data.table(dbReadTable(con, "store"))
payment   <- as.data.table(dbReadTable(con, "payment"))
staff     <- as.data.table(dbReadTable(con, "staff"))
str(film)
head(customer)

# Q1: films with rating 'PG' and rental_duration > 5
q1 <- film[rating == "PG" & rental_duration > 5]
# Show a brief preview
print(head(q1, 20))


# Q2: average rental_rate grouped by rating
q2 <- film[, .(avg_rental_rate = mean(rental_rate, na.rm = TRUE)), by = rating]
setorder(q2, -avg_rental_rate)
print(q2)


# Q3:
film_lang <- merge(film, language, by.x = "language_id", by.y = "language_id", all.x = TRUE)
q3 <- film_lang[, .(num_films = .N), by = name] # 'name' in language table
setnames(q3, c("language", "num_films"))
setorder(q3, -num_films)
print(q3)




# Q4: customers' names and store
# store has store_id and address_id; customer has store_id
cust_store <- merge(customer, store, by = "store_id", suffixes = c("","_store"))
# Build a full name column
cust_store[, customer_name := paste(first_name, last_name)]
q4 <- cust_store[, .(customer_id, customer_name, store_id)]
print(head(q4, 30))




# Q5
pay_staff <- merge(payment, staff[, .(staff_id, first_name, last_name)], by = "staff_id", all.x = TRUE)
pay_staff[, staff_name := paste(first_name, last_name)]
q5 <- pay_staff[, .(payment_id, amount, payment_date, staff_id, staff_name)]
print(head(q5, 30))


# Q6
inv <- inventory[, .(inventory_id, film_id)]
# find inventory items that have rentals
rented_inv_ids <- unique(rental$inventory_id)
inv[, rented := inventory_id %in% rented_inv_ids]
# mark film as rented if any of its inventory rows are rented
film_rent_status <- merge(film[, .(film_id, title)], inv, by = "film_id", all.x = TRUE)
not_rented_films <- film_rent_status[, .(is_rented = any(rented, na.rm = TRUE)), by = .(film_id, title)][is_rented == FALSE]
print(not_rented_films)


# Q7
q7 <- film[, .(count = .N), by = rating]
p <- ggplot(q7, aes(x = rating, y = count)) +
  geom_col() +
  labs(title = "Number of Films per Rating", x = "Rating", y = "Number of Films") +
  theme_minimal()

# Also display
print(p)
