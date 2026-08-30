## О проекте
В рамках учебного курса "Статистика в экономике" проведено маркетинговое исследование по методу идеальной точки. 

**Цель** — определить, какая из 3 марок вина наиболее соответствует ожиданиям потребителей, и выявить портрет "идеального" продукта.

## Структура репозитория

<pre>
README.md           # Описание проекта
wine-preference-analysis/
├── run_analysis.R  # Главный исполняемый скрипт
├── data/           # Исходные данные (.RData)
└── outputs/
    ├── tables/     # Результаты расчетов (CSV)
    └── figures/    # Все графики (PNG)
</pre>

**Задачи:**
1. Расчет отклонений альтернатив от идеальной точки
```r
Deviation<-data.frame(matrix(nrow = nrow(Result), ncol = 3))
row.names(Deviation)<-row.names(Result)
colnames(Deviation)<-c("Cantine Diomede", "Maglari", "Charles de Fere")
```
2. Расчет показателей центра распределений
```r
Indicators <- data.frame(matrix(nrow = length(Indicators_names), ncol = 3))
row.names(Indicators)<-Indicators_names
colnames(Indicators)<-c("Cantine Diomede", "Maglari", "Charles de Fere")

find_mode<-function(x){
  freq <- table(x)
  max_freq <-max(freq)
  Moda <-as.numeric(names(freq[freq == max_freq]))
  return(Moda)}

for (var_name in colnames(Deviation)) {
  print (var_name)
  n<-length(row.names(Deviation))
  n1<-(n^2)-2*n+3
  n2<-(n-1)*(n-2)*(n-3)
  Indicators[1,var_name]<-mean(Deviation[,var_name])
  Indicators[2,var_name]<-median(Deviation[,var_name])
  Indicators[3,var_name]<-var(Deviation[, var_name])
``` 
3. Расчет показателей вариации и размаха баллов
```r
Indicators[4,var_name]<-sd(Deviation[, var_name])
Indicators[5,var_name]<-Indicators[4,var_name]/ abs(Indicators[1,var_name])*100
Indicators[6,var_name]<-max(Deviation[, var_name])
Indicators[7,var_name]<-min(Deviation[, var_name])
Indicators[8,var_name]<-Indicators[6, var_name]- Indicators[7, var_name]
```
4. Расчет показателей характера распределений
```r
Indicators[9,var_name]<-(n/((n-1)*(n-2)))*sum(((Deviation[, var_name]-Indicators[1,var_name])/Indicators[4,var_name])^3)
Indicators[10,var_name]<-(n1*(sum((Deviation[, var_name]-Indicators[1,var_name])^4))
                            +3*(2*n-3)*sum((Deviation[,var_name]-Indicators[1, var_name])^2))/(n2*((Indicators[4,var_name])^4))-3
Indicators[11:12, var_name]<-quantile(Deviation[, var_name], probs = c(0.25, 0.75))
Indicators[13, var_name]<-Indicators[12, var_name]/Indicators[11, var_name]
Indicators[14, var_name]<- paste0(find_mode(Deviation[, var_name]), collapse = ", ")
}
```
5. Расчет средних характеристик и разброса значений от идеального продукта
```r
Ideal_values<-data.frame(matrix(nrow = nrow(Result), ncol = 10))
row.names(Ideal_values)<-row.names(Result)
colnames(Ideal_values)<-c("Мероприятия","Крепость", "Сладость","Кислотность","Танины","Тельность","Объем",
                          "Сорт винограда","Цена", "Выдержка")
Ideal_values[, 1:10]<- Result[, 1:10]
```           

## Визуализации
### 1. Идеальный профиль продукта (паутинчатая диаграмма)
```r
library(fmsb)
radarchart(Table2,
           pco1 = c("blue4",
                "deeppink",
                "darkorange"),
           plwd = 2,
           plty = 1,
           title = "Паутинчатая диаграмма")
legend ("topright",
        legend = c("Среднее", "Медиана", "Мода"),
        col = c("blue4",
                "deeppink",
                "darkorange"), pch = 15, pt.cex = 1)
```
[Радарная диаграмма](wine_preference_analysis/outputs/figures/spider_diagram.png)

---

### 2. Сравнение средних характеристик (столбчатая диаграмма)
```r
par(mar= c(10, 4,4,2))
barplot(as.matrix(Table1), beside = TRUE, col = c("blue4", "brown", "darkorange"),
         main = "Средние характеристики",
        ylab = "Значения", las =2)
legend ("bottomright"
        , legend = c("Среднее"
                     , "Медиана" , "Мода") ,
        co1 = c("blue4", "brown", "darkorange"), pch = 15, pt.cex = 1)
```
[Столбчатая диаграмма](wine_preference_analysis/outputs/figures/average_characteristics.png)

---

### 3. Распределение отклонений от идеала (линейный график)
```r
inds <- order(Deviation$'Cantine Diomede', decreasing = TRUE)
ods <- order(Deviation$'Maglari', decreasing = TRUE)
rds <- order(Deviation$'Charles de Fere', decreasing = TRUE)

plot(x = Deviation$'Cantine Diomede'[inds],
        main= "Сравнение вин",
        ylab = "Значения",
        xlab= "Респонденты",
        col = "blue", lwd = 2, type = "l",
        ylin = c(min(c(Deviation$'Cantine Diomede', Deviation$'Charles de Fere', 
               Deviation$'Maglari')) - 10, max(c(Deviation$'Cantine Diomede', Deviation$'Charles de Fere', 
               Deviation$'Maglari'))+10))
lines(x = Deviation$Maglari[ods], col = "deeppink", lwd = 2, type = "l")
lines(x = Deviation$'Charles de Fere'[rds], col = "darkorange", lwd = 2, type = "l")
legend (x = "topright", legend = c("Cantine Diomede","Charles de Fere", 
                                   "Maglari"), col = c("blue3", "deeppink", "darkorange"), lwd = 2,type = "l") 
```
[Линейный график](wine_preference_analysis/outputs/figures/wine_comparison_chart.png)

---

### 4. Разброс оценок (ящик с усами / boxplot)
```r
boxplot(Deviation$'Cantine Diomede', Deviation$'Charles de Fere', 
        Deviation$'Maglari',
        names = c('Cantine Diomede','Charles de Fere','Maglari'),
        main = "Сравнение вин",
        ylab = "Оценки",
        col = c("lightblue", "lightpink3","mediumpurple"),
border = "black")
```
[Диаграмма размаха](wine_preference_analysis/outputs/figures/boxplot.png)
