
# Data preparation
# Dataset loading and object creation

base <- "/kaggle/input/datasets/ankitrajmishra/coffee-sales-analysis-dataset/"

cities <- read.csv(paste(base, "city.csv", sep=""))
customers <- read.csv(paste(base, "customers.csv", sep=""))
products <- read.csv(paste(base, "products.csv", sep=""))
sales <- read.csv(paste(base, "sales.csv", sep=""))

sales_city <- merge(sales, customers[, c("customer_id", "city_id")], by="customer_id", all.x = TRUE)
head(sales_city, 14)

pt_sales_city_total <- aggregate(total ~ city_id, data = sales_city, FUN = sum)
head(pt_sales_city_total, 14)

pt_sales_city_rating <- aggregate(rating ~ city_id, data = sales_city, FUN = mean)
head(pt_sales_city_rating, 14)

pt_sales_product <- aggregate(total ~ product_id + city_id, data = sales_city, FUN = sum)
head(pt_sales_product, 14)

pt_sales_final <- merge(pt_sales_city_total, pt_sales_city_rating[, c("city_id", "rating")], by="city_id", all.x = TRUE)

pt_sales_final <- merge(pt_sales_final, cities[, c("city_id", "city_name")], by="city_id", all.x = TRUE)

pt_sales_final <- merge(pt_sales_final, cities[, c("city_id", "population")], by="city_id", all.x = TRUE)

pt_sales_final <- merge(pt_sales_final, cities[, c("city_id", "estimated_rent")], by="city_id", all.x = TRUE)
head(pt_sales_final, 14)