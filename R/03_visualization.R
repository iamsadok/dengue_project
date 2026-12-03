library(ggplot2)
library(dplyr)
dengue_clean<-read.csv(
  "data/processed/dengue_clean.csv"
)
dengue_clean$date<-as.Date(dengue_clean$date) #日期欄位轉換成Date格式

#1.製作年度病例長條圖
annual_summary<-dengue_clean%>%
  group_by(year)%>%
  summarise(
    annual_cases=sum(confirmed_cases)
  )#計算年度病例總數

annual_plot<-ggplot(
  annual_summary,
  aes(x=year, y=annual_cases)
)+
  geom_col()+
  labs(
    title="Annual Dengue Cases in Taiwan",
    x="Year",
    y="Confirmed Cases" 
  )+
  theme_minimal()
print(annual_plot)

#2.製作每月病例趨勢圖
monthly_plot<-ggplot(
  dengue_clean,
  aes(x=date,y=confirmed_cases)
)+
  geom_line()+
  labs(
    title="Monthly Dengue Cases in Taiwan",
    x="Date",
    y="Confirmed Cases"
  )+
  theme_minimal()
print(monthly_plot)

#3.儲存圖表
dir.create(
  "output/figures",
  showWarnings=FALSE
)
ggsave(
  "output/figures/annual_cases.png",
  plot=annual_plot,
  width=10,
  height=6
)
ggsave(
  "output/figures/monthly_cases.png",
  plot=monthly_plot,
  width=10,
  height=6
)