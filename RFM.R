library(dplyr)
library(readr)
library(lubridate)
file.choose()
orders <-  read.csv("C:\\BI\\de thi\\du kien\\Orders.csv")
orders_completed <-  filter(orders, OrderStatus =="Completed") %>% 
  mutate(Revenue = Quantity*UnitPrice*(1-Discount))

snapshot_date <-  as_date("2026-06-30") # mốc ngày cuối cùng Q2
orders_completed$OrderDate <- as_date(orders_completed$OrderDate)
# Tinh R, F, M 
rfm <- orders_completed %>% 
  group_by(CustomerID) %>% 
  summarise( Recency = as.numeric(snapshot_date-max(OrderDate)),
            Frequency = n(),
            Monetary = sum(Revenue)) %>% 
  ungroup()
# Chấm điểm 1-5 riêng Recency chấm ngược vì càng nhỏ càng tốt
rfm <- rfm %>% 
  mutate( R_score = 6 - ntile(Recency, 5),   
          F_score = ntile(Frequency, 5), 
          M_score = ntile(Monetary, 5)
  )
rfm
#Gắn Segment
rfm <- rfm %>% 
  mutate( Segment1= case_when(
    R_score>=4&F_score>=4&M_score>=4 ~"Champions",
    R_score>=3&F_score>=3&M_score>=3 ~"loyal",
    R_score >= 4 & F_score <= 2 ~ "New/Promising",
    R_score <= 2 & F_score >= 4 & M_score >= 4  ~ "At Risk",
    R_score <= 2 & F_score <= 2 & M_score <= 2  ~ "Lost/Hibernating",
    TRUE ~ "Need Attention"
  ))
rfm
summary(rfm)
write.csv(rfm, "C:/BI/rfm.csv", row.names = FALSE)
