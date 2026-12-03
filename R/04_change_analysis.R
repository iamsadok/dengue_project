library(dplyr)
library(ggplot2)
dengue_clean<-read.csv(
  "data/processed/dengue_clean.csv"
)
#1.計算年度病例總數
annual_summary<-dengue_clean%>%
  group_by(year)%>%
  summarise(
    annual_cases=sum(confirmed_cases)
  )
#2.計算前一年度病例數
annual_change<-annual_summary%>%
  mutate(
    previous_cases=lag(annual_cases)
  )
#3.計算年度病例變化數
annual_change<-annual_change%>%
  mutate(
    case_change=annual_cases-previous_cases
  )
#4.計算變化率
annual_change<-annual_change%>%
  mutate(
    change_rate=round(
      case_change/previous_cases
    *100)
  )

print(annual_change)

#5.輸出計算結果
write.csv(
  annual_change,
  "output/tables/annual_change.csv",
  row.names = FALSE
)

#6.製作變化率折線圖
change_plot<-ggplot(
  annual_change,
  aes(x=year, y=change_rate)
)+
  geom_line()+
  geom_point()+

  labs(
    title="Annual Change Rate of Dengue Cases",
    x="Year",
    y="Change Rate (%)"
  )+
  theme_minimal()
print(change_plot)

#7.輸出圖表
ggsave(
  "output/figures/annual_change_rate.png",
  plot=change_plot,
  width=10,
  height=6
)