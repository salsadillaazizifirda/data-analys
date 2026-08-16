library(readr)
library(readxl)
library(dplyr)
data <- read_csv("D:/sertifikasi data analys unib/2/Ai_student_impact_dataset.csv")
dim(data)
#Melihat struktur data
str(data)
head(data)

#Statistika deskriptif variabel numerik
data %>%
  select(where(is.numeric)) %>%
  summary()

#statistika deskriptif variabel kategorik
lapply(data[sapply(data, is.character)], table, useNA = "ifany")

#-----------Menelaah Missing Value--------------------
#Jumlah missing value tiap variabel
colSums(is.na(data))
missing_info <- data.frame(
  Variabel = names(data),
  Baris_Missing = sapply(data, function(x)
    paste(which(is.na(x)), collapse = ", "))
)
missing_info

#penanganan data menumpuk
dataa<-read_excel("D:/sertifikasi data analys unib/2/Ai_student_impact_dataset 1.xlsx")
summary(dataa)
colSums(is.na(dataa))
missing_infoo <- data.frame(
  Variabel = names(dataa),
  Baris_Missing = sapply(dataa, function(x)
    paste(which(is.na(x)), collapse = ", "))
)
missing_infoo

#penanganan missing value variabel Primary_Use_Case (baris 465)
#Primary_Use_Case (kategorik)
table(dataa$Primary_Use_Case, useNA = "ifany") #mengetahui frekuensi
#imputasi dengan nilai modus
modus <- function(x) {
  uniq_val <- unique(x[!is.na(x)])
  uniq_val[which.max(tabulate(match(x, uniq_val)))]
}
dataa$Primary_Use_Case[is.na(dataa$Primary_Use_Case)] <- 
  modus(dataa$Primary_Use_Case)
#cek missing value kembali
colSums(is.na(dataa))
View(dataa)

#penanganan missing value variabel Post_Semester_GPA
dataa$Post_Semester_GPA[is.na(dataa$Post_Semester_GPA)] <- 
  median(dataa$Post_Semester_GPA, na.rm = TRUE)
median(dataa$Post_Semester_GPA, na.rm = TRUE)
#cek missing value kembali
colSums(is.na(dataa))


#==================================================
# 3. Visualisasi Missing Value
#==================================================
library(naniar)

vis_miss(data)

#==================================================
# 4. Menelaah Data Duplikat
#==================================================

sum(duplicated(data))

# Menampilkan data yang duplikat
data[duplicated(data), ]

#==================================================
# 5. Menelaah Tipe Data
#==================================================

sapply(data, class)

#==================================================
# 6. Menelaah Outlier (Numerik)
#==================================================

numerik <- sapply(data, is.numeric)

boxplot(data[, numerik],
        main = "Deteksi Outlier")

#==================================================
# 7. Mengatasi Missing Value
#==================================================

# A. Menghapus baris yang memiliki missing value
data1 <- na.omit(data)

#--------------------------------------------------
# B. Imputasi Mean (variabel numerik)
#--------------------------------------------------

for(i in names(data)){
  if(is.numeric(data[[i]])){
    data[[i]][is.na(data[[i]])] <- mean(data[[i]], na.rm = TRUE)
  }
}

#--------------------------------------------------
# C. Imputasi Median (lebih baik jika ada outlier)
#--------------------------------------------------

for(i in names(data)){
  if(is.numeric(data[[i]])){
    data[[i]][is.na(data[[i]])] <- median(data[[i]], na.rm = TRUE)
  }
}

#--------------------------------------------------
# D. Imputasi Modus (variabel kategorik)
#--------------------------------------------------

modus <- function(x){
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

for(i in names(data)){
  if(is.character(data[[i]]) | is.factor(data[[i]])){
    data[[i]][is.na(data[[i]])] <- modus(data[[i]])
  }
}

#==================================================
# 8. Verifikasi Setelah Penanganan Missing Value
#==================================================

colSums(is.na(data))