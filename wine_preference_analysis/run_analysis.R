#Задание 1: Ищем отклонения альтернатив от идеальной точки
Deviation<-data.frame(matrix(nrow = nrow(Result), ncol = 3))
row.names(Deviation)<-row.names(Result)
colnames(Deviation)<-c("Cantine Diomede", "Maglari", "Charles de Fere")
for (var_name in row.names(Result)){
  print(var_name)
  Deviation[var_name, 1] <- sum(Result[var_name, 11]* abs(Result[var_name, 1]- Result[var_name,21]),
                                Result[var_name, 12]* abs(Result[var_name, 2]- Result[var_name,22]),
                                Result[var_name, 13]* abs(Result[var_name, 3]- Result[var_name,23]),
                                Result[var_name, 14]* abs(Result[var_name, 4]- Result[var_name,24]),
                                Result[var_name, 15]* abs(Result[var_name, 5]- Result[var_name,25]),
                                Result[var_name, 16]* abs(Result[var_name, 6]- Result[var_name,26]),
                                Result[var_name, 17]* abs(Result[var_name, 7]- Result[var_name,27]),
                                Result[var_name, 18]* abs(Result[var_name, 8]- Result[var_name,28]),
                                Result[var_name, 19]* abs(Result[var_name, 9]- Result[var_name,29]),
                                Result[var_name, 20]* abs(Result[var_name, 10]- Result[var_name,30])
  )
  Deviation[var_name, 2] <- sum(Result[var_name, 11]* abs(Result[var_name, 1]- Result[var_name,31]),
                                Result[var_name, 12]* abs(Result[var_name, 2]- Result[var_name,32]),
                                Result[var_name, 13]* abs(Result[var_name, 3]- Result[var_name,33]),
                                Result[var_name, 14]* abs(Result[var_name, 4]- Result[var_name,34]),
                                Result[var_name, 15]* abs(Result[var_name, 5]- Result[var_name,35]),
                                Result[var_name, 16]* abs(Result[var_name, 6]- Result[var_name,36]),
                                Result[var_name, 17]* abs(Result[var_name, 7]- Result[var_name,37]),
                                Result[var_name, 18]* abs(Result[var_name, 8]- Result[var_name,38]),
                                Result[var_name, 19]* abs(Result[var_name, 9]- Result[var_name,39]),
                                Result[var_name, 20]* abs(Result[var_name, 10]- Result[var_name,40])
  ) 
  Deviation[var_name, 3] <- sum(Result[var_name, 11]* abs(Result[var_name, 1]- Result[var_name,41]),
                                Result[var_name, 12]* abs(Result[var_name, 2]- Result[var_name,42]),
                                Result[var_name, 13]* abs(Result[var_name, 3]- Result[var_name,43]),
                                Result[var_name, 14]* abs(Result[var_name, 4]- Result[var_name,44]),
                                Result[var_name, 15]* abs(Result[var_name, 5]- Result[var_name,45]),
                                Result[var_name, 16]* abs(Result[var_name, 6]- Result[var_name,46]),
                                Result[var_name, 17]* abs(Result[var_name, 7]- Result[var_name,47]),
                                Result[var_name, 18]* abs(Result[var_name, 8]- Result[var_name,48]),
                                Result[var_name, 19]* abs(Result[var_name, 9]- Result[var_name,49]),
                                Result[var_name, 20]* abs(Result[var_name, 10]- Result[var_name,50])
  )
}

#Задание 2: Расчет показателей центра распределений 
Indicators_names<-c("Среднее", "Медиана","Дисперсия", "Стандартное отклонение", "Коэффициент вариации", 
                    "Максимальное значение", "Минимальное значение", "Размах", "Коэффициент ассиметрии",
                    "Коэффициент эксцесса", "Нижний квартиль", "Верхний квартиль", "Коэффициент дифференциации", "Мода")  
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
  
  #Задание 3: Расчет показателей вариации и размаха баллов
  Indicators[4,var_name]<-sd(Deviation[, var_name])
  Indicators[5,var_name]<-Indicators[4,var_name]/ abs(Indicators[1,var_name])*100
  Indicators[6,var_name]<-max(Deviation[, var_name])
  Indicators[7,var_name]<-min(Deviation[, var_name])
  Indicators[8,var_name]<-Indicators[6, var_name]- Indicators[7, var_name]
  
  #Задание 4: Расчет показателей характера распределений 
  Indicators[9,var_name]<-(n/((n-1)*(n-2)))*sum(((Deviation[, var_name]-Indicators[1,var_name])/Indicators[4,var_name])^3)
  Indicators[10,var_name]<-(n1*(sum((Deviation[, var_name]-Indicators[1,var_name])^4))
                            +3*(2*n-3)*sum((Deviation[,var_name]-Indicators[1, var_name])^2))/(n2*((Indicators[4,var_name])^4))-3
  Indicators[11:12, var_name]<-quantile(Deviation[, var_name], probs = c(0.25, 0.75))
  Indicators[13, var_name]<-Indicators[12, var_name]/Indicators[11, var_name]
  Indicators[14, var_name]<- paste0(find_mode(Deviation[, var_name]), collapse = ", ")
}

#Задание 5: Расчет средних характеристик и разброса значений от идеального продукта

Ideal_values<-data.frame(matrix(nrow = nrow(Result), ncol = 10))
row.names(Ideal_values)<-row.names(Result)
colnames(Ideal_values)<-c("Мероприятия","Крепость", "Сладость","Кислотность","Танины","Тельность","Объем",
                          "Сорт винограда","Цена", "Выдержка")
Ideal_values[, 1:10]<- Result[, 1:10]

#Задание 6: Визуализация
Central_measures<-data.frame(matrix(nrow= 4, ncol= ncol(Ideal_values)))
row.names(Central_measures)<-c("Среднее отклонение","Среднее","Медиана", "Мода")
colnames(Central_measures)<-colnames(Ideal_values)

for (var_name in colnames(Ideal_values)) {
  print(var_name)
  Central_measures[1,var_name]<- sd(Ideal_values[,var_name])
  Central_measures[2, var_name]<- mean(Ideal_values[,var_name])
  Central_measures[3, var_name]<- median(Ideal_values[,var_name])
  Central_measures[4, var_name]<- which.max(tabulate(Ideal_values[, var_name]))
}
#Столбчатая диаграмма
Table1<-data.frame(matrix(nrow= 3, ncol= 10))
row.names(Table1)<-c("Среднее","Медиана", "Мода")
colnames(Table1)<-c("Мероприятия","Крепость", "Сладость","Кислотность","Танины","Тельность","Объем",
                    "Сорт винограда","Цена", "Выдержка")

for (var_name in colnames(Ideal_values)) {
  print(var_name)
  Table1[1, var_name]<- mean(Ideal_values[,var_name])
  Table1[2, var_name]<- median(Ideal_values[,var_name])
  Table1[3, var_name]<- which.max(tabulate(Ideal_values[, var_name]))
}

#Паутинчатая диаграмма
Table2<-data.frame(matrix(nrow= 5, ncol= 10))
row.names(Table2)<-c("Максимум", "Минимум","Среднее","Медиана", "Мода")
colnames(Table2)<-c("Мероприятия","Крепость", "Сладость","Кислотность","Танины","Тельность","Объем",
                    "Сорт винограда","Цена", "Выдержка")
for (var_name in colnames(Ideal_values)) {
  print(var_name)
  Table2[1, var_name]<- max(Ideal_values[,var_name])
  Table2[2, var_name]<- min(Ideal_values[,var_name])
  Table2[3, var_name]<- mean(Ideal_values[,var_name])
  Table2[4, var_name]<- median(Ideal_values[,var_name])
  Table2[5, var_name]<- which.max(tabulate(Ideal_values[, var_name]))
}
par(mar= c(10, 4,4,2))
barplot(as.matrix(Table1), beside = TRUE, col = c("blue4", "brown", "darkorange"),
         main = "Средние характеристики",
        ylab = "Значения", las =2)
legend ("bottomright"
        , legend = c("Среднее"
                     , "Медиана" , "Мода") ,
        co1 = c("blue4", "brown", "darkorange"), pch = 15, pt.cex = 1)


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
              
              
boxplot(Deviation$'Cantine Diomede', Deviation$'Charles de Fere', 
        Deviation$'Maglari',
        names = c('Cantine Diomede','Charles de Fere','Maglari'),
        main = "Сравнение вин",
        ylab = "Оценки",
        col = c("lightblue", "lightpink3","mediumpurple"),
border = "black")
