#### Pipeline of Connectedness Valuation ###
############################################
# 1. Установка пакетов
############################################
install.packages("readxl")
install.packages("dplyr")
install.packages("tidyr")
install.packages("xts")
install.packages("ConnectednessApproach")
install.packages("tseries")
install.packages("urca")
install.packages("moments")
install.packages("FinTS")
install.packages("officer")
install.packages("flextable")
install.packages("openxlsx")
install.packages("igraph")
install.packages("corrplot")

library(readxl)
library(tidyr)
library(xts)
library(ConnectednessApproach)
library(tseries) # ADF, PP, Jarque-Bera
library(urca) # ERS (DF-GLS)
library(moments) # skewness, kurtosis
library(FinTS)
library(strucchange) # breakpoints (для ADF-breaks)
library(officer)
library(flextable)
library(vars)
library(dplyr)
library(openxlsx)
library(igraph)
library(corrplot)

############################################
# 2. Загрузка данных из Excel
############################################
# Выбираем файл ручками
path <- file.choose()

# При желании можно посмотреть листы
print(excel_sheets(path))

# Читаем 2-й лист
df <- read_excel(path, sheet = 1)

############################################
# 3. Подготовка данных: цены -> лог-доходности
############################################

# Вычленияем три столбца (дата,название,цена закрытия)
df_clean <- df %>%
  select(DATE, TICKER, CLOSE) %>%
  mutate(DATE = as.Date(DATE)) %>%
  arrange(DATE) %>%
  filter(!is.na(CLOSE))

# Удаляем MOEXRE, MOEXIT из выборки, так как по ним мало данных
sectors <- c("MOEXCH", "MOEXCN", "MOEXEU", "MOEXFN",
             "MOEXMM", "MOEXOG", "MOEXTL", "MOEXTN")

# Отфильтровали выборку
df_clean2 <- df_clean %>%
  filter(TICKER %in% sectors)

# Перевод данных по индексам на дату
wide2 <- df_clean2 %>%
  pivot_wider(
    names_from  = TICKER,
    values_from = CLOSE
  ) %>%
  arrange(DATE) # сортировка строк по возрастанию

price_mat2 <- as.matrix(wide2[, -1]) # преобразование в числовой формат,после удаления первого столбца
                                     #(строки - даты; столбцы - названия секторов)
rownames(price_mat2) <- wide2$DATE # возвращение первого столбца с датами в виде индекса строк

prices_xts2 <- xts(price_mat2, order.by = wide2$DATE) # создание объекта - матрица временных рядов:числовые данные + временной индекс

# Лог-доходности
diff_ln_prices <- na.omit(diff(log(prices_xts2))*100)# переход к логарифмической доходности + чистка пустых строк

# Проверка данных перед моделированием
cat("Доходности с", as.character(start(diff_ln_prices)),
    "по", as.character(end(diff_ln_prices)), "\n")
print(colnames(diff_ln_prices))

# Волатильность (|ln(I_t) - ln(I_{t-1})|)
ads_diff_ln_volatility <- abs(diff_ln_prices)

# Проверка данных перед моделированием (волатильность)
cat("Волатильность с", as.character(start(ads_diff_ln_volatility)),
    "по", as.character(end(ads_diff_ln_volatility)), "\n")
print(colnames(ads_diff_ln_volatility))


############################################
# 4. Проверка качества данных доходностей  
############################################

# 4.1 Проверка пропусков
cat("\nКоличество NA в данных:\n")
print(colSums(is.na(diff_ln_prices)))

 # 4.2 Проверка бесконечных значений
cat("\nКоличество Inf:\n")
print(colSums(is.infinite(diff_ln_prices))) #заметим много пропусков

start_dates <- sapply(colnames(diff_ln_prices), function(col) { #вывели даты начала каждого ряда
  idx <- index(diff_ln_prices)
  x   <- diff_ln_prices[, col]
  idx[which(!is.na(x))[1]]
})

start_dates <- as.Date(start_dates, origin = "1970-01-01") # вернули числам статус даты
print(start_dates)
X <- diff_ln_prices[index(diff_ln_prices) >= as.Date("2011-03-01"), ]
X <- X[complete.cases(X), ]
start(X)
end(X)
nrow(X)
sum(is.na(X)) # проверка наличия пропусков
sum(is.infinite(X)) # проверка наличия бесконечных значений

# 4.3 Описательная статистика (TEST STATISTICS, не p-value)
# Функция для добавления звёздочек по критическим значениям
add_stars <- function(stat, crit_1, crit_5, crit_10){
  if(stat < crit_1){
    return(paste0(round(stat, 2), " ***"))
  } else if(stat < crit_5){
    return(paste0(round(stat, 2), " **"))
  } else if(stat < crit_10){
    return(paste0(round(stat, 2), " *"))
  } else {
    return(round(stat, 2))
  }
}

add_stars_right <- function(stat, crit_1, crit_5, crit_10){
  if(stat > crit_1){
    return(paste0(round(stat, 2), " ***"))
  } else if(stat > crit_5){
    return(paste0(round(stat, 2), " **"))
  } else if(stat > crit_10){
    return(paste0(round(stat, 2), " *"))
  } else {
    return(round(stat, 2))
  }
}

# Расчёт статистик
desc_stats <- data.frame(
  Mean     = apply(X, 2, mean, na.rm = TRUE),
  Median   = apply(X, 2, median, na.rm = TRUE),
  Maximum  = apply(X, 2, max, na.rm = TRUE),
  Minimum  = apply(X, 2, min, na.rm = TRUE),
  Std_Dev  = apply(X, 2, sd, na.rm = TRUE),
  Skewness = apply(X, 2, function(x) moments::skewness(na.omit(as.numeric(x)))),
  Kurtosis = apply(X, 2, function(x) moments::kurtosis(na.omit(as.numeric(x))))
)

# Jarque–Bera (test statistic)
jb_stat <- apply(X, 2, function(x){
  tseries::jarque.bera.test(na.omit(as.numeric(x)))$statistic
})

# χ²(2) критические значения
jb_crit_1  <- 9.21
jb_crit_5  <- 5.99
jb_crit_10 <- 4.61

# ADF (test statistic)
adf_obj <- lapply(as.data.frame(X), function(x)
  urca::ur.df(na.omit(as.numeric(x)), type = "drift", selectlags = "AIC")
)

adf_stat <- sapply(adf_obj, function(x) x@teststat[1])

# Критические значения 1%, 5%, 10%
adf_crit <- adf_obj[[1]]@cval[1, ]

# PP (test statistic)
pp_obj <- lapply(as.data.frame(X), function(x)
  urca::ur.pp(na.omit(as.numeric(x)), type = "Z-tau", model = "constant")
)

pp_stat <- sapply(pp_obj, function(x) x@teststat)

pp_crit <- pp_obj[[1]]@cval[1, ]

# ERS (DF-GLS)

ers_obj <- lapply(as.data.frame(X), function(x)
  urca::ur.ers(na.omit(as.numeric(x)), type = "DF-GLS", model = "constant")
)

ers_stat <- sapply(ers_obj, function(x) x@teststat)

ers_crit <- ers_obj[[1]]@cval[1, ]

# Добавляем всё в таблицу

desc_stats_out <- desc_stats

# Округляем числовые показатели
num_cols <- c("Mean","Median","Maximum","Minimum","Std_Dev","Skewness","Kurtosis")
desc_stats_out[num_cols] <- lapply(desc_stats_out[num_cols], function(x) round(x, 2))

# Добавляем тестовые статистики со звёздочками
desc_stats_out$Jarque_Bera <- mapply(add_stars_right, jb_stat,
                                     MoreArgs = list(
                                       crit_1  = jb_crit_1,
                                       crit_5  = jb_crit_5,
                                       crit_10 = jb_crit_10))

desc_stats_out$ADF <- mapply(add_stars, adf_stat,
                             MoreArgs = list(
                               crit_1  = adf_crit["1pct"],
                               crit_5  = adf_crit["5pct"],
                               crit_10 = adf_crit["10pct"]))

desc_stats_out$PP <- mapply(add_stars, pp_stat,
                            MoreArgs = list(
                              crit_1  = pp_crit["1pct"],
                              crit_5  = pp_crit["5pct"],
                              crit_10 = pp_crit["10pct"]))

desc_stats_out$ERS <- mapply(add_stars, ers_stat,
                             MoreArgs = list(
                               crit_1  = ers_crit["1pct"],
                               crit_5  = ers_crit["5pct"],
                               crit_10 = ers_crit["10pct"]))

cat("\nОписательная статистика:\n")
print(desc_stats_out)

# Перенос в ворд
# Транспонируем
table_for_word <- as.data.frame(t(desc_stats_out))

# Добавляем название строки как первый столбец
table_for_word <- cbind(Statistic = rownames(table_for_word), table_for_word)
rownames(table_for_word) <- NULL
doc <- read_docx()
ft <- flextable(table_for_word)
ft <- autofit(ft)
doc <- body_add_par(doc, "Описательные статистики доходности отраслевых индексов Московской Биржи", style = "heading 1")
doc <- body_add_flextable(doc, ft)
print(doc, target = "Descriptive_statistics1.docx")

# Тесты на выбор оптимального лага

var_fit <- vars::VAR(X, p = 1, type = "const")  # p=1 как в connectedness
serial.test(var_fit, lags.pt = 5, type = "PT.asymptotic") #p оч маленькое, есть автокорр
VARselect(X, lag.max = 10, type = "const")$selection
# Проверка корреляционной зависимости 
# Корреляционная матрица волатильностей

# считаем корреляции
cor_matrix_vol <- cor(coredata(X),
                      use = "pairwise.complete.obs",
                      method = "pearson")

# строим и сохр
png("correlation_matrix_returns.png",
    width = 2000,
    height = 1800,
    res = 300)

corrplot(cor_matrix_vol,
         method = "color",
         type = "upper",
         addCoef.col = "black",
         number.cex = 0.8,
         tl.col = "black",
         tl.cex = 1,
         diag = FALSE,
         col = colorRampPalette(c("blue","white","red"))(200))

png("correlation_matrix_returns.png",
    width = 2000,
    height = 1800,
    res = 300)

corrplot(cor_matrix_vol,
         method = "color",
         type = "upper",
         addCoef.col = "black",
         number.cex = 0.8,
         tl.col = "black",
         tl.cex = 1,
         diag = FALSE,
         col = colorRampPalette(c("blue","white","red"))(200))

dev.off() 

# Проверка устойчивости результатов
XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX

############################################
# 5. Проверка качества данных волатильностей
############################################
# 5.1 Проверка пропусков
cat("\nКоличество NA в данных:\n")
print(colSums(is.na(ads_diff_ln_volatility)))

# 5.2 Проверка бесконечных значений
cat("\nКоличество Inf:\n")
print(colSums(is.infinite(ads_diff_ln_volatility))) #заметим много пропусков

start_dates2 <- sapply(colnames(ads_diff_ln_volatility), function(col) {
  idx <- index(ads_diff_ln_volatility)
  x   <- ads_diff_ln_volatility[, col]
  idx[which(!is.na(x))[1]]
})

start_dates2 <- as.Date(start_dates2, origin = "1970-01-01") # вернули числам статус даты
print(start_dates2)

X2 <- ads_diff_ln_volatility[index(ads_diff_ln_volatility) >= as.Date("2011-03-01"), ]
X2 <- X2[complete.cases(X2), ]
start(X2)
end(X2)
nrow(X2)
sum(is.na(X2)) # проверка наличия пропусков
sum(is.infinite(X2)) # проверка наличия бесконечных значений

# 5.3 Описательная статистика (TEST STATISTICS, не p-value)
# Функция для добавления звёздочек по критическим значениям
add_stars2 <- function(stat, crit_1, crit_5, crit_10){
  if(stat < crit_1){
    return(paste0(round(stat, 2), " ***"))
  } else if(stat < crit_5){
    return(paste0(round(stat, 2), " **"))
  } else if(stat < crit_10){
    return(paste0(round(stat, 2), " *"))
  } else {
    return(round(stat, 2))
  }
}

add_stars_right2 <- function(stat, crit_1, crit_5, crit_10){
  if(stat > crit_1){
    return(paste0(round(stat, 2), " ***"))
  } else if(stat > crit_5){
    return(paste0(round(stat, 2), " **"))
  } else if(stat > crit_10){
    return(paste0(round(stat, 2), " *"))
  } else {
    return(round(stat, 2))
  }
}

# Расчёт статистик
desc_stats2 <- data.frame(
  Mean     = apply(X2, 2, mean, na.rm = TRUE),
  Median   = apply(X2, 2, median, na.rm = TRUE),
  Maximum  = apply(X2, 2, max, na.rm = TRUE),
  Minimum  = apply(X2, 2, min, na.rm = TRUE),
  Std_Dev  = apply(X2, 2, sd, na.rm = TRUE),
  Skewness = apply(X2, 2, function(x) moments::skewness(na.omit(as.numeric(x)))),
  Kurtosis = apply(X2, 2, function(x) moments::kurtosis(na.omit(as.numeric(x))))
)

# Jarque–Bera (test statistic)
jb_stat2 <- apply(X2, 2, function(x){
  tseries::jarque.bera.test(na.omit(as.numeric(x)))$statistic
})

# χ²(2) критические значения
jb_crit_1  <- 9.21
jb_crit_5  <- 5.99
jb_crit_10 <- 4.61

# ADF (test statistic)
adf_obj2 <- lapply(as.data.frame(X2), function(x)
  urca::ur.df(na.omit(as.numeric(x)), type = "drift", selectlags = "AIC")
)

adf_stat2 <- sapply(adf_obj2, function(x) x@teststat[1])

# Критические значения 1%, 5%, 10%
adf_crit2 <- adf_obj2[[1]]@cval[1, ]

# PP (test statistic)
pp_obj2 <- lapply(as.data.frame(X2), function(x)
  urca::ur.pp(na.omit(as.numeric(x)), type = "Z-tau", model = "constant")
)

pp_stat2 <- sapply(pp_obj2, function(x) x@teststat)

pp_crit2 <- pp_obj2[[1]]@cval[1, ]

# ERS (DF-GLS)

ers_obj2 <- lapply(as.data.frame(X2), function(x)
  urca::ur.ers(na.omit(as.numeric(x)), type = "DF-GLS", model = "constant")
)

ers_stat2 <- sapply(ers_obj2, function(x) x@teststat)

ers_crit2 <- ers_obj2[[1]]@cval[1, ]

# Добавляем всё в таблицу

desc_stats_out2 <- desc_stats2

# Округляем числовые показатели
num_cols2 <- c("Mean","Median","Maximum","Minimum","Std_Dev","Skewness","Kurtosis")
desc_stats_out2[num_cols2] <- lapply(desc_stats_out2[num_cols2], function(x) round(x, 2))

# Добавляем тестовые статистики со звёздочками
desc_stats_out2$Jarque_Bera <- mapply(add_stars_right2, jb_stat2,
                                     MoreArgs = list(
                                       crit_1  = jb_crit_1,
                                       crit_5  = jb_crit_5,
                                       crit_10 = jb_crit_10))

desc_stats_out2$ADF <- mapply(add_stars2, adf_stat2,
                             MoreArgs = list(
                               crit_1  = adf_crit2["1pct"],
                               crit_5  = adf_crit2["5pct"],
                               crit_10 = adf_crit2["10pct"]))

desc_stats_out2$PP <- mapply(add_stars2, pp_stat2,
                            MoreArgs = list(
                              crit_1  = pp_crit2["1pct"],
                              crit_5  = pp_crit2["5pct"],
                              crit_10 = pp_crit2["10pct"]))

desc_stats_out2$ERS <- mapply(add_stars2, ers_stat2,
                             MoreArgs = list(
                               crit_1  = ers_crit2["1pct"],
                               crit_5  = ers_crit2["5pct"],
                               crit_10 = ers_crit2["10pct"]))

cat("\nОписательная статистика2:\n")
print(desc_stats_out2)

summary(X2)
# Перенос в ворд
# Транспонируем
table_for_word2 <- as.data.frame(t(desc_stats_out2))

# Добавляем название строки как первый столбец
table_for_word2 <- cbind(Statistic = rownames(table_for_word2), table_for_word2)
rownames(table_for_word2) <- NULL
doc2 <- read_docx()
ft2 <- flextable(table_for_word2)
ft2 <- autofit(ft2)
doc2 <- body_add_par(doc2, "Описательные статистики волатильности
                     отраслевых индексов Московской Биржи", style = "heading 1")
doc2 <- body_add_flextable(doc2, ft2)
print(doc2, target = "Descriptive_statistics2.docx")

# Тесты на выбор оптимального лага (Portmanteau Test)

lag_select2 <- vars::VARselect(X2, lag.max = 10, type = "const")
print(lag_select2$selection)

var_fit2_p1 <- vars::VAR(X2, p = 1, type = "const")
serial.test(var_fit2_p1, lags.pt = 5, type = "PT.asymptotic")

var_fit2_p2 <- vars::VAR(X2, p = 4, type = "const")
serial.test(var_fit2_p2, lags.pt = 5, type = "PT.asymptotic")

var_fit2_p8 <- vars::VAR(X2, p = 8, type = "const")
serial.test(var_fit2_p8, lags.pt = 16, type = "PT.asymptotic")

# Тесты на выбор оптимального лага (Breusch–Godfrey)

lag_select2 <- vars::VARselect(X2, lag.max = 10, type = "const")
print(lag_select2$selection)

var_fit2_p1 <- vars::VAR(X2, p = 1, type = "const")
serial.test(var_fit2_p1, lags.bg = 5, type = "BG")

var_fit2_p2 <- vars::VAR(X2, p = 4, type = "const")
serial.test(var_fit2_p2, lags.bg = 5, type = "BG")

var_fit2_p8 <- vars::VAR(X2, p = 8, type = "const")
serial.test(var_fit2_p8, lags.bg = 16, type = "BG")

# Проверка корреляционной зависимости 
# Корреляционная матрица волатильностей

# считаем корреляции
cor_matrix_vol <- cor(coredata(X2),
                      use = "pairwise.complete.obs",
                      method = "pearson")

# строим и сохр
png("correlation_matrix_volatility.png",
    width = 2000,
    height = 1800,
    res = 300)

corrplot(cor_matrix_vol,
         method = "color",
         type = "upper",
         addCoef.col = "black",
         number.cex = 0.8,
         tl.col = "black",
         tl.cex = 1,
         diag = FALSE,
         col = colorRampPalette(c("blue","white","red"))(200))

png("correlation_matrix_volatility.png",
    width = 2000,
    height = 1800,
    res = 300)

corrplot(cor_matrix_vol,
         method = "color",
         type = "upper",
         addCoef.col = "black",
         number.cex = 0.8,
         tl.col = "black",
         tl.cex = 1,
         diag = FALSE,
         col = colorRampPalette(c("blue","white","red"))(200))

dev.off() 

###Сводная таблица на стационарность
# 5.4 Выбор оптимального лага по информационным критериям
lag_selection2 <- vars::VARselect(X2, lag.max = 10, type = "const")

cat("\nОптимальный лаг по информационным критериям:\n")
print(lag_selection2$selection)

ic_table2 <- data.frame(
  Lag = 1:ncol(lag_selection2$criteria),
  AIC = as.numeric(lag_selection2$criteria["AIC(n)", ]),
  BIC = as.numeric(lag_selection2$criteria["SC(n)", ]),
  HQ  = as.numeric(lag_selection2$criteria["HQ(n)", ])
)

cat("\nЗначения информационных критериев:\n")
print(ic_table2)

best_aic2 <- ic_table2$Lag[which.min(ic_table2$AIC)]
best_bic2 <- ic_table2$Lag[which.min(ic_table2$BIC)]
best_hq2  <- ic_table2$Lag[which.min(ic_table2$HQ)]

cat("\nОптимальный лаг по AIC:", best_aic2)
cat("\nОптимальный лаг по BIC:", best_bic2)
cat("\nОптимальный лаг по HQ :", best_hq2, "\n")

############################################
# 6. Расчёт Connectedness по волатильности/доходности
############################################

ca2 <- ConnectednessApproach(
  X2,
  nlag = 1,
  nfore = 10,
  model = "TVP-VAR",
  connectedness = "Time")
str(ca2)

ca <- ConnectednessApproach(
  X,
  nlag = 1,
  nfore = 10,
  model = "TVP-VAR",
  connectedness = "Time")
str(ca)

####### устойчивость
ca2_lag2 <- ConnectednessApproach(
  X2,
  nlag = 2,
  nfore = 8,
  model = "TVP-VAR",
  connectedness = "Time")
str(ca2_lag2)

ca2_lag4 <- ConnectednessApproach(
  X2,
  nlag = 4,
  nfore = 5,
  model = "TVP-VAR",
  connectedness = "Time")
str(ca2_lag4)

ca2_lag8 <- ConnectednessApproach(
  X2,
  nlag = 8,
  nfore = 10,
  model = "TVP-VAR",
  connectedness = "Time")
str(ca2_lag8)

############################################
# 7. Графики по волатильности/доходности
############################################

#Привязка индексов ко времени
# 7.1.1 TCI (Total Connectedness Index)
# TCI хранится в ca2$TCI, даты — в rownames
TCI_matrix  <- as.matrix(ca2$TCI)
dates_TCI <- as.Date(rownames(TCI_matrix)) #соотнесение с датами
TCI_vector   <- as.numeric(TCI_matrix[, 1])

png("TCI_daily_volatility.png",
    width  = 2600,
    height = 1200,
    res    = 300)

par(mar = c(6.2, 6.0, 1.5, 1.0),
    mgp = c(2.2, 0.7, 0),  # подписи осей ближе к графику
    cex.axis = 0.85,
    cex.lab  = 0.95,
    col.axis = "grey35",   # годы и цифры чуть светлее
    col.lab  = "grey20")    # подписи осей мягче чёрного)\

plot(dates_TCI, TCI_vector,
     type = "l",
     xlab = "",
     ylab = "Индекс перетока волатильности",
     lwd = 1.5,
     xaxt = "n",
     xaxs = "i",
     xaxs = "i")

mtext("Год", side = 1, line = 2.0, cex = 0.9, col = "grey20")

years <- seq(from = as.Date(format(min(dates_TCI), "%Y-01-01")),
             to   = as.Date(format(max(dates_TCI), "%Y-01-01")) + 365,
             by   = "year")
axis(1, at = years, labels = format(years, "%Y"))

dev.off()

event_dates <- as.Date(c("2014-03-18",
                         "2018-04-06",
                         "2020-03-11",
                         "2022-02-24"))

event_values <- sapply(event_dates, function(d) {
  idx <- which.min(abs(dates_TCI - d))
  TCI_vector[idx]
})

data.frame(
  Event_Date  = event_dates,
  TCI_percent = round(event_values, 2)
)

# локальные максимумы TCI
local_max_idx <- which(diff(sign(diff(TCI_vector))) == -2) + 1

peaks <- data.frame(
  idx  = local_max_idx,
  date = dates_TCI[local_max_idx],
  TCI  = round(TCI_vector[local_max_idx], 2)
)

# сортировка по высоте пика
peaks <- peaks[order(-peaks$TCI), ]

# отбор крупных пиков с минимальной дистанцией 180 дней
min_gap <- 180
selected <- peaks[0, ]

for (i in 1:nrow(peaks)) {
  if (nrow(selected) == 0 ||
      all(abs(as.numeric(peaks$date[i] - selected$date)) >= min_gap)) {
    selected <- rbind(selected, peaks[i, ])
  }
  if (nrow(selected) == 4) break
}

selected[order(selected$date), c("date", "TCI")]

## 7.1.2 NET по секторам
net_obj <- ca2$NET
net_mat <- as.matrix(net_obj)

rn <- rownames(net_mat)

dates_NET <- tryCatch(
  {
    idx <- zoo::index(net_obj)
    d <- as.Date(idx)
    
    # если index превратился в 1970/NA (т.е. это был 1:T), используем rownames
    if (all(is.na(d)) || min(d, na.rm = TRUE) < as.Date("1990-01-01")) {
      as.Date(rn)
    } else {
      d
    }
  },
  error = function(e) as.Date(rn)
)

sector_names <- colnames(net_mat)

# 7.1.3. NET графики

png("NET_volatility.png",
    width  = 2400,
    height = 3200,
    res    = 300)

par(mfrow = c(4, 2),
    mar = c(3.5, 4.5, 2.2, 1),
    oma = c(0, 0, 2, 0),
    cex.main = 1.5,
    cex.axis = 1.2,
    las = 1)

y_max <- max(abs(net_mat), na.rm = TRUE)
y_max <- ceiling(y_max / 5) * 5
y_lim <- c(-y_max, y_max)
y_ticks <- pretty(y_lim, n = 5)

for (i in 1:ncol(net_mat)) {
  
  y <- net_mat[, i]
  
  plot(dates_NET, y, type = "n",
       main = paste0("NET_", sector_names[i]),
       xlab = "",
       ylab = "",
       ylim = y_lim,
       xaxt = "n",
       yaxt = "n",
       xaxs = "i")
  
  polygon(c(dates_NET, rev(dates_NET)),
          c(y, rep(0, length(y))),
          col = "blue",
          border = NA)
  
  abline(h = 0, lwd = 1.2)
  
  axis.Date(1,
            at = seq(from = as.Date(format(min(dates_NET), "%Y-01-01")),
                     to   = as.Date(format(max(dates_NET), "%Y-01-01")),
                     by   = "1 years"),
            format = "%Y",
            cex.axis = 0.8)
  
  axis(2, at = y_ticks, cex.axis = 0.8)
  
  box()
}

dev.off()
####
# 7.2.1.
TCI_matrix <- as.matrix(ca$TCI)
dates_TCI  <- as.Date(rownames(TCI_matrix))
TCI_vector <- as.numeric(TCI_matrix[, 1])

png("TCI_daily_returns.png",
    width  = 2600,
    height = 1200,
    res    = 300)

par(mar = c(6.2, 6.0, 1.5, 1.0),
    mgp = c(2.2, 0.7, 0),
    cex.axis = 0.85,
    cex.lab  = 0.95,
    col.axis = "grey35",
    col.lab  = "grey20")

plot(dates_TCI, TCI_vector,
     type = "l",
     xlab = "",
     ylab = "Индекс взаимосвязанности доходностей",
     lwd = 1.5,
     xaxt = "n",
     xaxs = "i")

mtext("Год", side = 1, line = 2.0, cex = 0.9, col = "grey20")

years <- seq(from = as.Date(format(min(dates_TCI), "%Y-01-01")),
             to   = as.Date(format(max(dates_TCI), "%Y-01-01")) + 365,
             by   = "year")
axis(1, at = years, labels = format(years, "%Y"))

dev.off()

# 7.2.2. Значения TCI в даты событий
event_dates <- as.Date(c("2014-03-18",
                         "2018-04-06",
                         "2020-03-11",
                         "2022-02-24"))

event_values <- sapply(event_dates, function(d) {
  idx <- which.min(abs(dates_TCI - d))
  TCI_vector[idx]
})

event_table <- data.frame(
  Event_Date  = event_dates,
  TCI_percent = round(event_values, 2)
)

print(event_table)

# Крупнейшие локальные максимумы TCI
local_max_idx <- which(diff(sign(diff(TCI_vector))) == -2) + 1

peaks <- data.frame(
  idx  = local_max_idx,
  date = dates_TCI[local_max_idx],
  TCI  = round(TCI_vector[local_max_idx], 2)
)

peaks <- peaks[order(-peaks$TCI), ]

# оставляем 4 крупнейших пика, разнесённых минимум на 180 дней
min_gap <- 180
selected <- peaks[0, ]

for (i in 1:nrow(peaks)) {
  if (nrow(selected) == 0 ||
      all(abs(as.numeric(peaks$date[i] - selected$date)) >= min_gap)) {
    selected <- rbind(selected, peaks[i, ])
  }
  if (nrow(selected) == 4) break
}

selected <- selected[order(selected$date), c("date", "TCI")]
print(selected)

# 7.2.3. NET spillovers по секторам (доходности)
net_obj <- ca$NET
net_mat <- as.matrix(net_obj)

rn <- rownames(net_mat)

dates_NET <- tryCatch(
  {
    idx <- zoo::index(net_obj)
    d <- as.Date(idx)
    
    if (all(is.na(d)) || min(d, na.rm = TRUE) < as.Date("1990-01-01")) {
      as.Date(rn)
    } else {
      d
    }
  },
  error = function(e) as.Date(rn)
)

sector_names <- colnames(net_mat)

## 7.2.4. Графики NET доходностей
op <- par(no.readonly = TRUE)

par(mfrow = c(4, 2),
    mar = c(3.5, 4.5, 2.2, 1),
    oma = c(0, 0, 2, 0),
    cex.main = 1.5,
    cex.axis = 1.2,
    las = 1)

y_max <- max(abs(net_mat), na.rm = TRUE)
y_max <- ceiling(y_max / 5) * 5
y_lim <- c(-y_max, y_max)
y_ticks <- pretty(y_lim, n = 5)

for (i in 1:ncol(net_mat)) {
  
  y <- net_mat[, i]
  
  plot(dates_NET, y, type = "n",
       main = paste0("NET_", sector_names[i]),
       xlab = "",
       ylab = "",
       ylim = y_lim,
       xaxt = "n",
       yaxt = "n",
       xaxs = "i")
  
  polygon(c(dates_NET, rev(dates_NET)),
          c(y, rep(0, length(y))),
          col = "red",
          border = NA)
  
  abline(h = 0, lwd = 1.2)
  
  axis.Date(1,
            at = seq(from = as.Date(format(min(dates_NET), "%Y-01-01")),
                     to   = as.Date(format(max(dates_NET), "%Y-01-01")),
                     by   = "1 years"),
            format = "%Y",
            cex.axis = 0.8)
  
  axis(2, at = y_ticks, cex.axis = 0.8)
  
  box()
}

par(op)

# 7.2.5. Сохранение NET-графиков доходностей в PNG
png("NET_returns.png",
    width  = 2400,
    height = 3200,
    res    = 300)

par(mfrow = c(4, 2),
    mar = c(3.5, 4.5, 2.2, 1),
    oma = c(0, 0, 2, 0),
    cex.main = 1.5,
    cex.axis = 1.2,
    las = 1)

for (i in 1:ncol(net_mat)) {
  
  y <- net_mat[, i]
  
  plot(dates_NET, y, type = "n",
       main = paste0("NET_", sector_names[i]),
       xlab = "",
       ylab = "",
       ylim = y_lim,
       xaxt = "n",
       yaxt = "n",
       xaxs = "i")
  
  polygon(c(dates_NET, rev(dates_NET)),
          c(y, rep(0, length(y))),
          col = "red",
          border = NA)
  
  abline(h = 0, lwd = 1.2)
  
  axis.Date(1,
            at = seq(from = as.Date(format(min(dates_NET), "%Y-01-01")),
                     to   = as.Date(format(max(dates_NET), "%Y-01-01")),
                     by   = "1 years"),
            format = "%Y",
            cex.axis = 0.8)
  
  axis(2, at = y_ticks, cex.axis = 0.8)
  
  box()
}

dev.off()

############################################
# 8. Таблица
############################################

tab <- as.data.frame(ca2$TABLE)
write.xlsx(tab, file = "connectedness_table.xlsx", rowNames = TRUE)
getwd()

####устойчивость
tab2 <- as.data.frame(ca2_lag2$TABLE)
write.xlsx(tab2, file = "connectedness_table2.xlsx", rowNames = TRUE)
getwd()

tab4 <- as.data.frame(ca2_lag4$TABLE)
write.xlsx(tab4, file = "connectedness_table4.xlsx", rowNames = TRUE)
getwd()

tab8 <- as.data.frame(ca2_lag8$TABLE)
write.xlsx(tab8, file = "connectedness_table8.xlsx", rowNames = TRUE)
getwd()

############################################
# 9. Граф-3 СВО
############################################
# 9.1. Подпериоды
p1_start <- as.Date("2019-02-22")
p1_end   <- as.Date("2022-02-22")

p2_start <- as.Date("2022-02-24")
p2_end   <- as.Date("2025-02-24")

# 9.2. Даты и массив NPDC из уже оценённой модели ca2
NPDC_array <- ca2$NPDC # извлекаем трёхмерный массив (8 x 8 x T / число отраслейX2 x число дат)
dates_all  <- as.Date(dimnames(NPDC_array)[[3]]) # извлекаем даты и возварщаем формат

#создаём индексы дат
idx_p1 <- dates_all >= p1_start & dates_all <= p1_end 
idx_p2 <- dates_all >= p2_start & dates_all <= p2_end

p1_start %in% dates_all
p1_end   %in% dates_all

p2_start %in% dates_all
p2_end   %in% dates_all

sum(idx_p1)
sum(idx_p2)
#проверяем каждую дату двух периодов
if (!any(idx_p1)) stop("В Period 1 нет наблюдений.")
if (!any(idx_p2)) stop("В Period 2 нет наблюдений.")

# 9.3. Средние матрицы NPDC по периодам
NPDC_p1 <- apply(NPDC_array[, , idx_p1], c(1, 2), mean, na.rm = TRUE) #усреднили все строки и столбцы за первый период
NPDC_p2 <- apply(NPDC_array[, , idx_p2], c(1, 2), mean, na.rm = TRUE) #то же самое

diag(NPDC_p1) <- 0 #обнулили диагональ (влияние сектора на самого себя)
diag(NPDC_p2) <- 0

# 9.4. Перевод NPDC в ориентированную матрицу смежности
# Если NPDC[i,j] > 0, то j -> i
# Если NPDC[i,j] < 0, то i -> j

npdc_to_adj <- function(M) {
  n <- nrow(M)
  A <- matrix(0, n, n, dimnames = dimnames(M)) #пустая матрица
  
  for (i in 1:(n - 1)) { #двойной цикл
    for (j in (i + 1):n) {
      v <- M[i, j] #берём значение чистого перетока между секторами
      if (is.na(v) || v == 0) next
      
      if (v > 0) { #если значение положительное, значит j-сектор передаёт волатильность i
        A[j, i] <- v
      } else { #еслт отрицательное, то i-сектор передаёт волатильность j
        A[i, j] <- -v
      }
    }
  }
  
  diag(A) <- 0 #обнуление диагонали
  A
}

A_p1 <- npdc_to_adj(NPDC_p1)
A_p2 <- npdc_to_adj(NPDC_p2)

# 9.5. Фильтр слабых связей
# edge_q = 0.30 -> оставить самые сильные 70%

filter_adj <- function(A, edge_q = 0.30) {
  w <- A[A > 0] # извлекаем все положительные веса связей 
  if (length(w) == 0) return(A)
  
  thr <- quantile(w, probs = edge_q, na.rm = TRUE) # находим порог силы связи (квантиль распределения весов)
  Af <- A #удаление слабых связей
  Af[Af < thr] <- 0
  Af
}

edge_q <- 0.30 # находится 30-й процентиль
A_p1_f <- filter_adj(A_p1, edge_q = edge_q)
A_p2_f <- filter_adj(A_p2, edge_q = edge_q)

# 9.6. Фиксированный layout для сопоставимости графов

A_union <- A_p1_f + A_p2_f #объединение сетей двух периодов
#создание графа из сетей двух периодов
graph_union <- graph_from_adjacency_matrix(A_union,
                                       mode = "directed", #сеть ориентированная
                                       weighted = TRUE, #учёт весов ребёр
                                       diag = FALSE) # игнорируется диагональ

# добавим изолированные вершины, если их нет в union-графе
all_sectors <- rownames(A_p1) # список всех секторов
missing_vertices <- setdiff(all_sectors, V(graph_union)$name) #ищем изолированные отрасли, у которых после фильтрации не осталось рёбер
if (length(missing_vertices) > 0) { #eсли такие отрасли есть — добавляем их
  graph_union <- add_vertices(graph_union, nv = length(missing_vertices), name = missing_vertices)
}

# построение координат расположения узлов
L_fixed <- layout_in_circle(graph_union)
rownames(L_fixed) <- V(graph_union)$name #присваивание имён строкам координатной матрицы

#9.7 Построение графов
plot_npdc_graph <- function(A, layout_matrix) {
  
  g <- graph_from_adjacency_matrix(A,
                                   mode = "directed",
                                   weighted = TRUE,
                                   diag = FALSE)
  
  # добавим изолированные вершины
  missing_vertices <- setdiff(rownames(A), V(g)$name)
  if (length(missing_vertices) > 0) {
    g <- add_vertices(g, nv = length(missing_vertices), name = missing_vertices)
  }
  
  # координаты в правильном порядке
  coords <- layout_matrix[V(g)$name, , drop = FALSE]
  
  # NET effect
  # ВНИМАНИЕ:
  # здесь A — это adjacency matrix графа, где A[i,j] = i -> j
  # поэтому rowSums = outgoing, colSums = incoming
  TO_t   <- rowSums(A, na.rm = TRUE)   # волатильность переданная
  FROM_t <- colSums(A, na.rm = TRUE)   # волатильность полученная
  NET_t  <- TO_t - FROM_t              # чистый эффект
  abs_NET <- abs(NET_t)
  
  # размеры узлов
  if (max(abs_NET) == 0) {
    vsize <- rep(18, length(abs_NET))
  } else {
    vsize <- 18 + 20 * abs_NET / max(abs_NET)
  }
  
  V(g)$size <- vsize[match(V(g)$name, names(vsize))]
  V(g)$label <- V(g)$name
  V(g)$label.cex <- 0.90
  V(g)$label.color <- "black"
  V(g)$label.family <- "serif"
  
  # цвет узлов: доноры = красные, реципиенты = синие
  node_names <- V(g)$name
  net_plot <- NET_t[node_names]
  max_abs_net <- max(abs(NET_t), na.rm = TRUE)
  
  if (max_abs_net == 0) {
    V(g)$color <- "grey70"
  } else {
    donor_pal <- colorRampPalette(c("#FDE0DD", "#CB181D"))
    receiver_pal <- colorRampPalette(c("#DEEBF7", "#2171B5"))
    
    V(g)$color <- sapply(net_plot, function(x) {
      intensity <- abs(x) / max_abs_net
      idx <- max(1, min(100, round(intensity * 99) + 1))
      
      if (x > 0) {
        donor_pal(100)[idx]
      } else if (x < 0) {
        receiver_pal(100)[idx]
      } else {
        "grey85"
      }
    })
  }
  
  V(g)$frame.color <- "grey35"
  
  if (ecount(g) > 0) {
    ew <- E(g)$weight
    E(g)$width <- 0.7 + 8 * ew / max(ew)
    E(g)$arrow.size <- 0.70
    E(g)$color <- "grey30"
  }
  
  plot(g,
       layout = coords)
}


# 9.8. Вывод в окно RStudio ПО ОТДЕЛЬНОСТИ

op <- par(no.readonly = TRUE)

par(mar = c(1, 1, 3, 1))
plot_npdc_graph(A_p1_f,
                L_fixed)

par(mar = c(1, 1, 3, 1))
plot_npdc_graph(A_p2_f,
                L_fixed)

par(op)

# 9.9. Сохранение в PNG ПО ОТДЕЛЬНОСТИ

png("СВО_period1.11.png", width = 1800, height = 1800, res = 220)
par(mar = c(1, 1, 3, 1))
plot_npdc_graph(A_p1_f,
                L_fixed)
dev.off()

png("СВО_period2.11.png", width = 1800, height = 1800, res = 220)
par(mar = c(1, 1, 3, 1))
plot_npdc_graph(A_p2_f,
                L_fixed)
dev.off()

############################################
# 10. Граф-2 COVID 31.01.2020
############################################
# 9.1. Подпериоды
p1.2_start <- as.Date("2019-01-03")
p1.2_end   <- as.Date("2020-01-03")

p2.2_start <- as.Date("2020-01-31")
p2.2_end   <- as.Date("2021-01-04")

# 9.2. Даты и массив NPDC из уже оценённой модели ca2
NPDC_array_2 <- ca2$NPDC # извлекаем трёхмерный массив (8 x 8 x T / число отраслейX2 x число дат)
dates_all_2  <- as.Date(dimnames(NPDC_array_2)[[3]]) # извлекаем даты и возварщаем формат

#создаём индексы дат
idx_p1.2 <- dates_all_2 >= p1.2_start & dates_all_2 <= p1.2_end 
idx_p2.2 <- dates_all_2 >= p2.2_start & dates_all_2 <= p2.2_end

p1.2_start %in% dates_all_2
p1.2_end   %in% dates_all_2

p2.2_start %in% dates_all_2
p2.2_end   %in% dates_all_2

sum(idx_p1.2)
sum(idx_p2.2)

#проверяем каждую дату двух периодов
if (!any(idx_p1.2)) stop("В Period 1 нет наблюдений.")
if (!any(idx_p2.2)) stop("В Period 2 нет наблюдений.")

# 9.3. Средние матрицы NPDC по периодам
NPDC_p1.2 <- apply(NPDC_array_2[, , idx_p1.2], c(1, 2), mean, na.rm = TRUE) #усреднили все строки и столбцы за первый период
NPDC_p2.2 <- apply(NPDC_array_2[, , idx_p2.2], c(1, 2), mean, na.rm = TRUE) #то же самое

diag(NPDC_p1.2) <- 0 #обнулили диагональ (влияние сектора на самого себя)
diag(NPDC_p2.2) <- 0

# 9.4. Перевод NPDC в ориентированную матрицу смежности
# Если NPDC[i,j] > 0, то j -> i
# Если NPDC[i,j] < 0, то i -> j

npdc_to_adj_2 <- function(M) {
  n <- nrow(M)
  A <- matrix(0, n, n, dimnames = dimnames(M)) #пустая матрица
  
  for (i in 1:(n - 1)) { #двойной цикл
    for (j in (i + 1):n) {
      v <- M[i, j] #берём значение чистого перетока между секторами
      if (is.na(v) || v == 0) next
      
      if (v > 0) { #если значение положительное, значит j-сектор передаёт волатильность i
        A[j, i] <- v
      } else { #еслт отрицательное, то i-сектор передаёт волатильность j
        A[i, j] <- -v
      }
    }
  }
  
  diag(A) <- 0 #обнуление диагонали
  A
}

A_p1.2 <- npdc_to_adj_2(NPDC_p1.2)
A_p2.2 <- npdc_to_adj_2(NPDC_p2.2)

# 9.5. Фильтр слабых связей
# edge_q = 0.30 -> оставить самые сильные 70%

filter_adj_2 <- function(A, edge_q = 0.30) {
  w <- A[A > 0] # извлекаем все положительные веса связей 
  if (length(w) == 0) return(A)
  
  thr <- quantile(w, probs = edge_q, na.rm = TRUE) # находим порог силы связи (квантиль распределения весов)
  Af <- A #удаление слабых связей
  Af[Af < thr] <- 0
  Af
}

edge_q <- 0.30 # находится 30-й процентиль
A_p1_f.2 <- filter_adj_2(A_p1.2, edge_q = edge_q)
A_p2_f.2 <- filter_adj_2(A_p2.2, edge_q = edge_q)

# 9.6. Фиксированный layout для сопоставимости графов

A_union_2 <- A_p1_f.2 + A_p2_f.2 #объединение сетей двух периодов
#создание графа из сетей двух периодов
graph_union_2 <- graph_from_adjacency_matrix(A_union_2,
                                           mode = "directed", #сеть ориентированная
                                           weighted = TRUE, #учёт весов ребёр
                                           diag = FALSE) # игнорируется диагональ

# добавим изолированные вершины, если их нет в union-графе
all_sectors_2 <- rownames(A_p1.2) # список всех секторов
missing_vertices_2 <- setdiff(all_sectors_2, V(graph_union_2)$name) #ищем изолированные отрасли, у которых после фильтрации не осталось рёбер
if (length(missing_vertices_2) > 0) { #eсли такие отрасли есть — добавляем их
  graph_union_2 <- add_vertices(graph_union_2, nv = length(missing_vertices_2), name = missing_vertices_2)
}

# построение координат расположения узлов
L_fixed_2 <- layout_in_circle(graph_union_2)
rownames(L_fixed_2) <- V(graph_union_2)$name #присваивание имён строкам координатной матрицы

# 9.7. Функция построения графа
plot_npdc_graph_2 <- function(A_plot, layout_matrix) {
  
  g_2 <- graph_from_adjacency_matrix(A_plot,
                                     mode = "directed",
                                     weighted = TRUE,
                                     diag = FALSE)
  
  missing_vertices_2 <- setdiff(rownames(A_plot), V(g_2)$name)
  if (length(missing_vertices_2) > 0) {
    g_2 <- add_vertices(g_2, nv = length(missing_vertices_2), name = missing_vertices_2)
  }
  
  coords_2 <- layout_matrix[V(g_2)$name, , drop = FALSE]
  
  # NET
  TO_t   <- rowSums(A_plot, na.rm = TRUE)
  FROM_t <- colSums(A_plot, na.rm = TRUE)
  NET_t  <- TO_t - FROM_t
  abs_NET <- abs(NET_t)
  
  # размеры узлов
  if (max(abs_NET, na.rm = TRUE) == 0) {
    vsize <- rep(18, length(abs_NET))
  } else {
    vsize <- 18 + 20 * abs_NET / max(abs_NET, na.rm = TRUE)
  }
  
  V(g_2)$size <- vsize[match(V(g_2)$name, names(vsize))]
  V(g_2)$label <- V(g_2)$name
  V(g_2)$label.cex <- 0.90
  V(g_2)$label.color <- "black"
  V(g_2)$label.family <- "serif"
  
  # цвет узлов: доноры = красные, реципиенты = синие
  node_names_2 <- V(g_2)$name
  net_plot_2 <- NET_t[node_names_2]
  max_abs_net_2 <- max(abs(NET_t), na.rm = TRUE)
  
  if (max_abs_net_2 == 0) {
    V(g_2)$color <- "grey70"
  } else {
    donor_pal <- colorRampPalette(c("#FDE0DD", "#CB181D"))
    receiver_pal <- colorRampPalette(c("#DEEBF7", "#2171B5"))
    
    V(g_2)$color <- sapply(net_plot_2, function(x) {
      intensity <- abs(x) / max_abs_net_2
      idx <- max(1, min(100, round(intensity * 99) + 1))
      
      if (x > 0) {
        donor_pal(100)[idx]
      } else if (x < 0) {
        receiver_pal(100)[idx]
      } else {
        "grey85"
      }
    })
  }
  
  V(g_2)$frame.color <- "grey35"
  
  if (ecount(g_2) > 0) {
    ew <- E(g_2)$weight
    if (max(ew, na.rm = TRUE) > 0) {
      E(g_2)$width <- 0.7 + 8 * ew / max(ew, na.rm = TRUE)
    } else {
      E(g_2)$width <- 1
    }
    E(g_2)$arrow.size <- 0.70
    E(g_2)$color <- "grey30"
  }
  
  plot(g_2, layout = coords_2)
}

# 9.8. Вывод в окно 

op <- par(no.readonly = TRUE)

par(mar = c(1, 1, 3, 1))
plot_npdc_graph_2(A_p1_f.2,L_fixed_2)

par(mar = c(1, 1, 3, 1))
plot_npdc_graph_2(A_p2_f.2, L_fixed_2)

par(op)

# 9.9. Сохранение в PNG ПО ОТДЕЛЬНОСТИ

png("COVID_period1.11.png", width = 1800, height = 1800, res = 220)
par(mar = c(1, 1, 3, 1))
plot_npdc_graph_2(A_p1_f.2, L_fixed_2)
dev.off()

png("COVID_period2.11.png", width = 1800, height = 1800, res = 220)
par(mar = c(1, 1, 3, 1))
plot_npdc_graph_2(A_p2_f.2, L_fixed_2)

dev.off()
############################################
# 10. Граф-3 Крым
############################################

# 10.1. Подпериоды
p1_3_start <- as.Date("2013-03-01")
p1_3_end   <- as.Date("2014-02-26")

p2_3_start <- as.Date("2014-03-18")
p2_3_end   <- as.Date("2015-03-18")

# 10.2. Даты и массив NPDC из уже оценённой модели ca2
NPDC_array_3 <- ca2$NPDC
dates_all_3  <- as.Date(dimnames(NPDC_array_3)[[3]])

# создаём индексы дат
idx_p1_3 <- dates_all_3 >= p1_3_start & dates_all_3 <= p1_3_end
idx_p2_3 <- dates_all_3 >= p2_3_start & dates_all_3 <= p2_3_end

p1_3_start %in% dates_all_3
p1_3_end   %in% dates_all_3

p2_3_start %in% dates_all_3
p2_3_end   %in% dates_all_3

sum(idx_p1_3)
sum(idx_p2_3)

# проверяем каждую дату двух периодов
if (!any(idx_p1_3)) stop("В Period 1 нет наблюдений.")
if (!any(idx_p2_3)) stop("В Period 2 нет наблюдений.")

# 10.3. Средние матрицы NPDC по периодам
NPDC_p1_3 <- apply(NPDC_array_3[, , idx_p1_3], c(1, 2), mean, na.rm = TRUE)
NPDC_p2_3 <- apply(NPDC_array_3[, , idx_p2_3], c(1, 2), mean, na.rm = TRUE)

diag(NPDC_p1_3) <- 0
diag(NPDC_p2_3) <- 0

# 10.4. Перевод NPDC в ориентированную матрицу смежности
# Если NPDC[i,j] > 0, то j -> i
# Если NPDC[i,j] < 0, то i -> j

npdc_to_adj_3 <- function(M) {
  n <- nrow(M)
  A <- matrix(0, n, n, dimnames = dimnames(M)) #пустая матрица
  
  for (i in 1:(n - 1)) { #двойной цикл
    for (j in (i + 1):n) {
      v <- M[i, j] #берём значение чистого перетока между секторами
      if (is.na(v) || v == 0) next
      
      if (v > 0) { #если значение положительное, значит j-сектор передаёт волатильность i
        A[j, i] <- v
      } else { #еслт отрицательное, то i-сектор передаёт волатильность j
        A[i, j] <- -v
      }
    }
  }
  
  diag(A) <- 0 #обнуление диагонали
  A
}

A_p1_3 <- npdc_to_adj_3(NPDC_p1_3)
A_p2_3 <- npdc_to_adj_3(NPDC_p2_3)

# 10.5. Фильтр слабых связей
# edge_q = 0.30 -> оставить самые сильные 70%

filter_adj_3 <- function(A, edge_q = 0.30) {
  w <- A[A > 0]
  if (length(w) == 0) return(A)
  
  thr <- quantile(w, probs = edge_q, na.rm = TRUE)
  Af <- A
  Af[Af < thr] <- 0
  Af
}

edge_q_3 <- 0.30
A_p1_f_3 <- filter_adj_3(A_p1_3, edge_q = edge_q_3)
A_p2_f_3 <- filter_adj_3(A_p2_3, edge_q = edge_q_3)

# общий максимум по модулю NET для двух периодов
TO_p1_3   <- rowSums(A_p1_3, na.rm = TRUE)
FROM_p1_3 <- colSums(A_p1_3, na.rm = TRUE)
NET_p1_3  <- TO_p1_3 - FROM_p1_3

TO_p2_3   <- rowSums(A_p2_3, na.rm = TRUE)
FROM_p2_3 <- colSums(A_p2_3, na.rm = TRUE)
NET_p2_3  <- TO_p2_3 - FROM_p2_3

global_max_net_3 <- max(abs(c(NET_p1_3, NET_p2_3)), na.rm = TRUE)

# 10.6. Фиксированный layout для сопоставимости графов

A_union_3 <- A_p1_f_3 + A_p2_f_3

graph_union_3 <- graph_from_adjacency_matrix(
  A_union_3,
  mode = "directed",
  weighted = TRUE,
  diag = FALSE
)

# добавим изолированные вершины, если их нет в union-графе
all_sectors_3 <- rownames(A_p1_3)
missing_vertices_3 <- setdiff(all_sectors_3, V(graph_union_3)$name)

if (length(missing_vertices_3) > 0) {
  graph_union_3 <- add_vertices(
    graph_union_3,
    nv = length(missing_vertices_3),
    name = missing_vertices_3
  )
}

# построение координат расположения узлов
L_fixed_3 <- layout_in_circle(graph_union_3)
rownames(L_fixed_3) <- V(graph_union_3)$name

# 10.7. Функция построения графа
plot_npdc_graph_3 <- function(A_plot, layout_matrix, global_max_net) {
  
  g_3 <- graph_from_adjacency_matrix(
    A_plot,
    mode = "directed",
    weighted = TRUE,
    diag = FALSE
  )
  
  missing_vertices_3 <- setdiff(rownames(A_plot), V(g_3)$name)
  if (length(missing_vertices_3) > 0) {
    g_3 <- add_vertices(g_3, nv = length(missing_vertices_3), name = missing_vertices_3)
  }
  
  coords_3 <- layout_matrix[V(g_3)$name, , drop = FALSE]
  
  # NET
  TO_t_3   <- rowSums(A_plot, na.rm = TRUE)
  FROM_t_3 <- colSums(A_plot, na.rm = TRUE)
  NET_t_3  <- TO_t_3 - FROM_t_3
  abs_NET_3 <- abs(NET_t_3)
  
  # размеры узлов: общая шкала для двух периодов
  if (global_max_net == 0) {
    vsize_3 <- rep(18, length(abs_NET_3))
  } else {
    vsize_3 <- 18 + 20 * abs_NET_3 / global_max_net
  }
  
  V(g_3)$size <- vsize_3[match(V(g_3)$name, names(vsize_3))]
  V(g_3)$label <- V(g_3)$name
  V(g_3)$label.cex <- 0.90
  V(g_3)$label.color <- "black"
  V(g_3)$label.family <- "serif"
  
  # цвета узлов: общая шкала для двух периодов
  node_names_3 <- V(g_3)$name
  net_plot_3 <- NET_t_3[node_names_3]
  
  if (global_max_net == 0) {
    V(g_3)$color <- "grey70"
  } else {
    donor_pal <- colorRampPalette(c("#FDE0DD", "#CB181D"))
    receiver_pal <- colorRampPalette(c("#DEEBF7", "#2171B5"))
    
    V(g_3)$color <- sapply(net_plot_3, function(x) {
      intensity <- abs(x) / global_max_net
      idx <- max(1, min(100, round(intensity * 99) + 1))
      
      if (x > 0) {
        donor_pal(100)[idx]
      } else if (x < 0) {
        receiver_pal(100)[idx]
      } else {
        "grey85"
      }
    })
  }
  
  V(g_3)$frame.color <- "grey35"
  
  if (ecount(g_3) > 0) {
    ew_3 <- E(g_3)$weight
    if (max(ew_3, na.rm = TRUE) > 0) {
      E(g_3)$width <- 0.7 + 8 * ew_3 / max(ew_3, na.rm = TRUE)
    } else {
      E(g_3)$width <- 1
    }
    E(g_3)$arrow.size <- 0.70
    E(g_3)$color <- "grey30"
  }
  
  plot(g_3, layout = coords_3)
}
# 10.8. Вывод в окно

op_3 <- par(no.readonly = TRUE)

par(mar = c(1, 1, 3, 1))
plot_npdc_graph_3(A_p1_f_3, L_fixed_3, global_max_net_3)

par(mar = c(1, 1, 3, 1))
plot_npdc_graph_3(A_p2_f_3, L_fixed_3, global_max_net_3)

par(op_3)

# 10.9. Сохранение в PNG по отдельности

png("Крым_period1.11.png", width = 1800, height = 1800, res = 220)
par(mar = c(1, 1, 3, 1))
plot_npdc_graph_3(A_p1_f_3, L_fixed_3, global_max_net_3)
dev.off()

png("Крым_period2.11.png", width = 1800, height = 1800, res = 220)
par(mar = c(1, 1, 3, 1))
plot_npdc_graph_3(A_p2_f_3, L_fixed_3, global_max_net_3)
dev.off()
