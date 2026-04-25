library(ggplot2)
library(dplyr)

df<-read.csv("C:\\Users\\Fathima shifla P\\Desktop\\project\\main_project\\US_superstore_data_clean.csv")
df

str(df)
head(df)
summary(df)



# 1, Correlation Analysis
cor(df$Price, df$Quantity)#Higher price reduces quantity purchased


#  low 5 sales products
df %>%
  group_by(Product.Name) %>%
  summarise(Sales = sum(Sales)) %>%
  arrange(Sales) %>%
  head(5)


# Customer Segmentation(RFM)
rfm <- df %>%
  group_by(Customer.ID) %>%
  summarise(
    Recency = max(Order.Date),
    Frequency = n(),
    Monetary = sum(Sales)
  )%>%
  arrange(desc(Frequency))


# Sales by Region
ggplot(df, aes(x = reorder(Region, Sales, FUN = sum), y = Sales)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(title = "Sales by Region") +
  theme_minimal()

# total Orders by Category
ggplot(df, aes(x = Category)) +
  geom_bar(fill = "lightgreen",color="black") +
  theme_minimal() +
  labs(title = "Number of Orders by Category")

# Discount analysis
df <- df %>%
  mutate(Discount_Group = cut(Discount,
                              breaks = c(0, 0.2, 0.5, 1),
                              labels = c("Low", "Medium", "High")))
df %>%
  group_by(Discount_Group) %>%
  summarise(Profit = mean(Profit))    #to know which discount level is safe

# Loss analysis
df %>%
  filter(Profit < 0) %>%
  group_by(Category, Region) %>%
  summarise(Loss = sum(Profit))


# Average Order value by segment
df %>%
  group_by(Segment) %>%
  summarise(
    AOV=sum(Sales)/n_distinct('Order.ID')
    )
