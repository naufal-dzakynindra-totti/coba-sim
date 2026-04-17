library(DBI)
library(odbc)

odbcListDrivers()
odbcListDrivers()


?dbConnect
dbConnect(odbc(),
          Driver = "MySQL ODBC 8.0 ANSI Driver",
          Server = "127.0.0.1",
          UID = "root",
          PWD = "Ochi1808",
          Port = 3306)

con1 = dbConnect(odbc(),
                 Driver = "MySQL ODBC 8.0 ANSI Driver",
                 Server = "127.0.0.1",
                 UID = "root",
                 PWD = "Ochi1808",
                 Port = 3306)

con2 = dbConnect(odbc(),
                 Driver = "MySQL ODBC 8.0 ANSI Driver",
                 Server = "127.0.0.1",
                 UID = "root",
                 PWD = "Ochi1808",
                 Port = 3306,
                 Database = "classicmodels")

dbDisconnect(con1)
?dbListTables

dbListTables(con2)
dbListFields()

?dbListFields

dbListFields(con2,"employees")

?dbReadTable
dbReadTable(con2,"employees")

#eksekusi dengan query
dbGetQuery(con2, "select lastname from employees")
dbGetQuery(con2, "desc employees")
dbGetQuery(con2, "select * from employees")
dbGetQuery(con2, "select quantityordered, priceeach, quantityordered*priceeach from employees
           order by quantityordered*priceeach desc")

df1 = dbGetQuery(con2, "select * from employees")
View(df1)
summary(df1)


######################################
dt1 = dbGetQuery(con2, "SELECT productline, count(*) jumlah from products 
group by productline;")

library(ggplot2)

persen = round(dt1$jumlah/sum(dt1$jumlah)*100,2)
pie = ggplot(data = dt1,mapping = aes(x="", y=jumlah, fill = productline))+
  geom_bar(stat = "identity", width = 1)+ coord_polar("y", start =0 )+
  geom_text(aes(label = paste0(persen, "%")), position = position_stack(vjust = 0.5))+
  scale_fill_manual(values = c("#55DDE0", "#33658A", "#FF00FF", "#2F4858", 
                               "#F6AE2D", "#F26419", "#999999"))+ 
                               labs(x = NULL, y = NULL, fill = NULL, title = "Product Line - Market
                                    Share")+ 
  theme_classic() + theme(axis.line = element_blank(),
                                 axis.text = element_blank(),
                                 axis.ticks = element_blank(),
                                 plot.title = element_text(hjust = 0.5, color = 
                                                             "#666666"))
pie

#######################################
dt2 = dbGetQuery(con2, " SELECT p1.productline,SUM(quantityordered*priceeach) totalSales
 FROM productlines p1
 JOIN products p on p1.productLine=p.productLine
 JOIN orderdetails od ON p.productCode=od.productCode
 group by p1.productLine;")

bar = ggplot(dt2, aes(x = reorder(productline, -totalSales), y = totalSales)) +
  geom_bar(stat = "identity", fill = "lightgreen") +
  theme_minimal() +
  labs(title = "Total Penjualan per Lini Produk",
       x = "Lini Produk",
       y = "Total Penjualan (USD)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
bar

#######################################
dt3 = dbGetQuery(con2, 'select date_format(orderdate, "%Y-%m") orderMonth,
sum(quantityordered*priceeach) monthlySales
from orders o
join orderdetails od on o.ordernumber = od.ordernumber
group by orderMonth;')

dt3$orderMonth=as.Date(paste0(dt3$orderMonth,"-01"))

ggplot(dt3, aes(x = orderMonth, y = monthlySales)) +
  geom_line(color = "black") +
  theme_minimal() +
  labs(title = "Tren Penjualan Bulanan",
       x = "Bulan",
       y = "Total Penjualan (USD)")

#######################################
query6 <- "SELECT productName, buyPrice FROM products"
dt6 <- dbGetQuery(con2, query6)

ggplot(dt6, aes(x = buyPrice)) +
  geom_histogram(binwidth = 5, fill = "coral", color = "black", alpha = 0.7,aes(y=..density..))+
geom_density(color="blue")+
  theme_minimal() +
  labs(title = "Distribusi Harga Produk",
       x = "Harga Beli (USD)",
       y = "Frekuensi")

######################################PR
#1
data_scale <- dbGetQuery(con2, "SELECT productScale, COUNT(*) AS jumlah_items
FROM products
GROUP BY productScale")

library(ggplot2)

ggplot(data_scale, aes(x = productScale, y = jumlah_items)) +
  geom_bar(stat = "identity", fill = "blue") +
  labs(title = "Jumlah Items untuk Setiap Product Scale",
       x = "Product Scale",
       y = "Jumlah Items") +
  theme_minimal()

#2
data_payment2004 <- dbGetQuery(con2, "
SELECT MONTH(paymentDate) AS bulan, SUM(amount) AS total_payment
FROM payments
WHERE YEAR(paymentDate) = 2004
GROUP BY MONTH(paymentDate)
ORDER BY bulan")

library(ggplot2)

ggplot(data_payment2004, aes(x = bulan, y = total_payment)) +
  geom_line(color = "blue", size = 1) +
  geom_point(color = "red", size = 2) +
  labs(title = "Total Payments per Bulan Tahun 2004",
       x = "Bulan",
       y = "Total Payments") +
  theme_minimal()

#3
data_orders <- dbGetQuery(con2,"
SELECT c.country, o.orderNumber, SUM(od.quantityOrdered * od.priceEach) AS order_value
FROM customers c
JOIN orders o 
ON c.customerNumber = o.customerNumber
JOIN orderdetails od 
ON o.orderNumber = od.orderNumber
WHERE c.country IN ('Denmark','Finland','Norway','Sweden')
GROUP BY o.orderNumber, c.country;
                          ")
ggplot(data_orders, aes(x = order_value)) +
  geom_histogram(bins = 10) +
  labs(
    title = "Histogram of Order Values from Nordic Countries",
    x = "Order Value",
    y = "Frequency"
  )

#4
data_norway_heatmap <- dbGetQuery(con2, "
SELECT c.city, p.productLine, SUM(od.quantityOrdered) AS total_quantity
FROM customers c
JOIN orders o 
    ON c.customerNumber = o.customerNumber
JOIN orderdetails od 
    ON o.orderNumber = od.orderNumber
JOIN products p 
    ON od.productCode = p.productCode
WHERE c.country = 'Norway'
GROUP BY c.city, p.productLine
ORDER BY c.city, p.productLine")

library(ggplot2)

ggplot(data_norway_heatmap, aes(x = productLine, y = city, fill = total_quantity)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "lightblue", high = "darkblue") +
  labs(title = "Heatmap Product Lines vs Cities in Norway",
       x = "Product Line",
       y = "City",
       fill = "Total Quantity") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#5
data_parallel <- dbGetQuery(con2, "
SELECT c.country,COUNT(DISTINCT o.orderNumber) AS total_orders,SUM(od.quantityOrdered) AS total_quantity,SUM(od.quantityOrdered * od.priceEach) AS total_sales
FROM customers c
JOIN orders o 
    ON c.customerNumber = o.customerNumber
JOIN orderdetails od 
    ON o.orderNumber = od.orderNumber
GROUP BY c.country
ORDER BY total_sales DESC
")

library(ggplot2)
library(GGally)

ggparcoord(data_parallel,
           columns = 2:4,
           groupColumn = 1,
           scale = "uniminmax") +
  labs(title = "Parallel Coordinates Plot of Orders, Quantity, and Sales by Country") +
  theme_minimal()

#6
data_scatter <- dbGetQuery(con2, "
SELECT p.productName, p.buyPrice, p.MSRP
FROM products p")

library(ggplot2)
ggplot(data_scatter, aes(x = buyPrice, y = MSRP)) +
  geom_point(color = "blue", size = 2) +
  labs(title = "Scatter Plot of Buy Price vs MSRP",
       x = "Buy Price",
       y = "MSRP") +
  theme_minimal()

#7
data_classiccars <- dbGetQuery(con2, "
SELECT productName, quantityInStock
FROM products
WHERE productLine = 'Classic Cars'")

t.test(data_classiccars$quantityInStock, mu = 5000)

#8
data_vendors <- dbGetQuery(con2, "
SELECT productVendor, buyPrice
FROM products
WHERE productVendor IN ('Highway 66 Mini Classics', 'Gearbox Collectibles')")

t.test(buyPrice ~ productVendor, data = data_vendors)

#9
data_payment_jan <- dbGetQuery(con2, "
SELECT YEAR(paymentDate) AS year,amount
FROM payments
WHERE MONTH(paymentDate) = 1
AND YEAR(paymentDate) IN (2004, 2005)")

payment_2004 <- data_payment_jan$amount[data_payment_jan$year == 2004]
payment_2005 <- data_payment_jan$amount[data_payment_jan$year == 2005]

t.test(payment_2004, payment_2005, paired = TRUE)

#10
data_margin <- dbGetQuery(con2, "
SELECT productName,MSRP - buyPrice AS margin
FROM products")

t.test(data_margin$margin, mu = 40, alternative = "greater")







