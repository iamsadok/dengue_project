library(dplyr)

#讀取原始資料
dengue_raw<-read.csv(
  "data/dengue_data.csv",
  skip=2,
  header=TRUE,
  check.names=FALSE
)

#查看原始資料
head(dengue_raw) #前六筆
str(dengue_raw) #結構
names(dengue_raw) #欄位名稱
nrow(dengue_raw) #筆數

#檢查資料品質
colSums(is.na(dengue_raw)) #缺失直
sum(duplicated(dengue_raw$發病年月)) #重複月份
sum(dengue_raw$確定病例數<0, na.rm=TRUE) #是否有負數病例

#整理欄位名稱
dengue<-dengue_raw%>%
  rename(
    month_id=發病年月,
    excluded_cases=已排除病例數,
    pending_cases=檢驗中病例數,
    confirmed_cases=確定病例數
  )

#建立月分與年份欄位
dengue<-dengue%>%
  mutate(
    year=as.integer(substr(as.character(month_id),1,4)),
    month=as.integer(substr(as.character(month_id),5,6))
  )

#建立完整日期欄位
dengue<-dengue%>%
  mutate(
    date=as.Date(paste(year,month,"01",sep="-"))
  )

#檢查整理後資料
sum(dengue$month<1|dengue$month>12, na.rm=TRUE) #月份是否介於1至12
sum(is.na(dengue$date)) #日期是否缺失
sum(duplicated(dengue$month_id)) #月份是否重複

#建立分析用資料集
dengue_clean<-dengue%>%
  select(date,year,month,confirmed_cases)

#查看整理後資料
head(dengue_clean)
str(dengue_clean)
summary(dengue_clean)
nrow(dengue_clean)

#輸出整理後資料
dir.create("data/processed", showWarnings=FALSE) #建立輸出資料夾
write.csv(
  dengue_clean,
  "data/processed/dengue_clean.csv",
  row.names=FALSE
) #輸出csv
