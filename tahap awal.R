library(readr)
library(readxl)
library(dplyr)
library(tidyr)
library(lmtest)
library(car)

# input data
data_ai <- read_excel("D:/sertifikasi data analys unib/2/Ai_student_impact_dataset 1.xlsx")
head(data_ai)

# MODUL 2 PROFLING DATA AWAL
sapply(data_ai, class)   # tipe data
glimpse(data_ai)         # struktur data
summary(data_ai)         # ringkasan statistik awal
colSums(is.na(data_ai))  # cek jumlah missing value 
sum(duplicated(data_ai)) # cek jumlah data duplikat

# MODUL 3 EDA
# a) statistik deskriptif var. numerik
library(skimr)
data_ai %>%
  select(where(is.numeric)) %>%
  select(-any_of("Student_ID")) %>%
  skim()

# b) analisis distribusi var. kategorik 
data_ai %>%
  select(Major_Category, Year_of_Study, Burnout_Risk_Level,
         Institutional_Policy, Primary_Use_Case) %>%
  pivot_longer(cols = everything(),
               names_to = "Variabel",
               values_to = "Kategori") %>%
  count(Variabel, Kategori) %>%
  group_by(Variabel) %>%
  mutate(persen = round(n / sum(n) * 100, 2)) %>%
  ungroup()

# c) Visualisasi EDA
library(ggplot2)
library(corrplot)

# HISTOGRAM
data_ai %>%
  select(Major_Category, Pre_Semester_GPA, Post_Semester_GPA) %>%
  pivot_longer(c(Pre_Semester_GPA, Post_Semester_GPA), names_to = "Periode", values_to = "GPA") %>%
  mutate(Periode = if_else(Periode == "Pre_Semester_GPA", "Pre Semester GPA", "Post Semester GPA")) %>%
  ggplot(aes(GPA, fill = Periode)) +
  geom_histogram(bins = 15, color = "white", alpha = 0.8) +
  facet_grid(Periode ~ Major_Category) +
  scale_fill_manual(values = c("Pre Semester GPA" = "#E76F51", "Post Semester GPA" = "#2A9D8F")) +
  labs(title = "Distribusi GPA Sebelum dan Sesudah Semester per Bidang Studi",
       x = "GPA", y = "Frekuensi") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"),
        strip.text = element_text(face = "bold"),
        legend.position = "none")

# SCATTER PLOT KORELASI 
data_ai %>%
  select(Weekly_GenAI_Hours, Post_Semester_GPA, Skill_Retention_Score) %>%
  pivot_longer(c(Post_Semester_GPA, Skill_Retention_Score), names_to = "Variabel_Y", values_to = "Nilai_Y") %>%
  mutate(Variabel_Y = if_else(Variabel_Y == "Post_Semester_GPA", "Post Semester GPA", "Skill Retention Score")) %>%
  ggplot(aes(x = Weekly_GenAI_Hours, y = Nilai_Y)) +
  geom_point(color = "#2A9D8F", alpha = 0.25) +
  geom_smooth(method = "lm", se = TRUE, color = "#E76F51", linewidth = 1) +
  facet_wrap(~Variabel_Y, scales = "free_y") +
  labs(title = "Korelasi Weekly_GenAI_Hours dengan GPA Akhir dan Skill Retention", x = "Weekly GenAI Hours", y = "Nilai") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"), strip.text = element_text(face = "bold"))

# TABEL KONTINGENSI
tab_burnout_policy_wide <- data_ai %>%
  mutate(Burnout_Risk_Level = factor(Burnout_Risk_Level, levels = c("Low", "Medium", "High"))) %>%
  count(Institutional_Policy, Burnout_Risk_Level, name = "Frekuensi") %>%
  group_by(Institutional_Policy) %>%
  mutate(Persentase = round(Frekuensi / sum(Frekuensi) * 100, 2), Hasil = paste0(Frekuensi, " (", Persentase, "%)")) %>%
  ungroup() %>%
  select(Institutional_Policy, Burnout_Risk_Level, Hasil) %>%
  pivot_wider(names_from = Burnout_Risk_Level, values_from = Hasil)

tab_burnout_policy_wide

# HEATMAP KORELASI
data_korelasi <- data_ai %>% select(Pre_Semester_GPA, Weekly_GenAI_Hours, Tool_Diversity, Traditional_Study_Hours, Perceived_AI_Dependency, Anxiety_Level_During_Exams, Post_Semester_GPA, Skill_Retention_Score)
colnames(data_korelasi) <- c("Pre_GPA", "AI_Hours", "Tool_Div", "Study_Hours", "AI_Dep", "Anxiety", "Post_GPA", "Retention")
matriks_korelasi <- cor(data_korelasi, use = "pairwise.complete.obs")

corrplot(matriks_korelasi, method = "color", type = "lower", diag = FALSE, addCoef.col = "black",
         tl.col = "black", tl.cex = 0.6, tl.srt = 30, number.cex = 0.5,
         col = colorRampPalette(c("#D73027", "white", "#4575B4"))(200),
         title = "Heatmap Korelasi Antar Variabel Numerik", mar = c(0, 0, 2, 0))

# LINE CHART
data_ai %>%
  group_by(Year_of_Study) %>%
  summarise(mean_ai = mean(Weekly_GenAI_Hours, na.rm = TRUE), .groups = "drop") %>%
  ggplot(aes(Year_of_Study, mean_ai, group = 1)) +
  geom_line(color = "#1D3557", linewidth = 1.2) +
  geom_point(color = "#E63946", size = 3) +
  labs(title = "Tren Penggunaan AI per Jenjang Studi", subtitle = "Berdasarkan rata-rata jam penggunaan AI per minggu", x = "Jenjang Studi", y = "Rata-rata Jam AI per Minggu") +
  theme_minimal(base_size = 12)

# BOXPLOT 
data_ai %>%
  mutate(Burnout_Risk_Level = factor(Burnout_Risk_Level, levels = c("Low", "Medium", "High"))) %>%
  ggplot(aes(Burnout_Risk_Level, Perceived_AI_Dependency, fill = Burnout_Risk_Level)) +
  geom_boxplot(alpha = 0.8, outlier.alpha = 0.2) +
  scale_fill_manual(values = c("Low" = "#2A9D8F", "Medium" = "#E9C46A", "High" = "#E76F51")) +
  labs(title = "Perceived AI Dependency berdasarkan Burnout Risk Level", x = "Burnout Risk Level", y = "Perceived AI Dependency") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"), legend.position = "none")

# MODUL 4: VALIDASI DATA
# cek missing value
missing_check <- data_ai %>%
  summarise(across(everything(), ~ sum(is.na(.)))) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Variabel",
    values_to = "Jumlah_Missing"
  ) %>%
  mutate(
    Persen_Missing = round(Jumlah_Missing / nrow(data_ai) * 100, 4))

missing_check

# IMPUTASI DATA
# fungsi modus
modus <- function(x) {
  x <- x[!is.na(x)]
  names(sort(table(x), decreasing = TRUE))[1]}

# hitung nilai imputasi
# primary use case (kategorik): menggunakan modus
modus_primary_use <- modus(data_ai$Primary_Use_Case)
modus_primary_use
# post gpa (numerik): menggunakan median  
median_post_gpa <- median(
  data_ai$Post_Semester_GPA[
    data_ai$Post_Semester_GPA >= 1 &
      data_ai$Post_Semester_GPA <= 4],
  na.rm = TRUE)
median_post_gpa

# imputasi data kosong
data_clean <- data_ai %>%
  mutate(
    Primary_Use_Case = if_else(
      is.na(Primary_Use_Case),
      modus_primary_use,
      Primary_Use_Case
    ),
    Post_Semester_GPA = if_else(
      is.na(Post_Semester_GPA),
      median_post_gpa,
      Post_Semester_GPA))

# cek ulang missing value dan stat desk
colSums(is.na(data_clean))
summary(data_clean)        

# DATA TIDAK VALID 
data_invalid <- data_clean %>%
  filter(
    Year_of_Study == "123" |
      Pre_Semester_GPA < 1.18 | Pre_Semester_GPA > 4 |
      Post_Semester_GPA < 1 | Post_Semester_GPA > 4 |
      Tool_Diversity < 1 | Tool_Diversity > 5)
nrow(data_invalid)
data_invalid %>%
  select(Student_ID, Year_of_Study, Pre_Semester_GPA, Post_Semester_GPA, Tool_Diversity)
# mixed tipe data
sapply(data_clean[, c("Student_ID", "Paid_Subscription")], class)

# penanganan data tidak valid
data_clean <- data_clean %>%
  # Menghapus data tidak valid
  filter(Year_of_Study != "123") %>%
  filter(Pre_Semester_GPA >= 1.18, Pre_Semester_GPA <= 4) %>%
  filter(Post_Semester_GPA >= 1, Post_Semester_GPA <= 4) %>%
  filter(Tool_Diversity >= 1, Tool_Diversity <= 5) %>%
  
  # Menangani mixed data types
  mutate(
    Student_ID = as.character(Student_ID),
    Paid_Subscription = as.factor(Paid_Subscription))

# EVALUASI SETELAH PENANGANAN DATA INVALID
# cek tidak ada data tidak valid 
data_invalid_after <- data_clean %>%
  filter(
    Year_of_Study == "123" |
      Pre_Semester_GPA < 1.18 | Pre_Semester_GPA > 4 |
      Post_Semester_GPA < 1 | Post_Semester_GPA > 4 |
      Tool_Diversity < 1 | Tool_Diversity > 5)
nrow(data_invalid_after)

sapply(data_clean[, c("Student_ID", "Paid_Subscription")], class)

glimpse(data_clean) # cek struktur data akhir
colSums(is.na(data_clean))# cek missing value akhir
dim(data_clean)  # cek jumlah baris akhir

# statistik deskriptif data clean numerik
data_clean %>%
  select(where(is.numeric)) %>%
  select(-any_of("Student_ID")) %>%
  skim()

library(writexl)
write_xlsx(data_clean, "D:/sertifikasi data analys unib/2/dataset_clean.xlsx")

# regresi linier
model_regresi <- lm(
  Post_Semester_GPA ~ . - Student_ID - Burnout_Risk_Level,
  data = data_clean
)
summary(model_regresi)

# pemeriksaan asumsi klasik OLS
vif_ols <- vif(model_regresi) ;vif_ols               # multikolinearitas antarvariabel X
bp_ols <- bptest(model_regresi) ;bp_ols              # heteroskedastisitas residual 
ks.test(scale(residuals(model_regresi)), "pnorm")    # normalitas residual
qqnorm(residuals(model_regresi))                               
qqline(residuals(model_regresi), col = "red")

# plot diagnostik dasar
par(mfrow = c(2, 2))
plot(model_regresi)
par(mfrow = c(1, 1))

# CEK DATA OUTLIER Y
library(dplyr)
library(nortest)
library(robustbase)

Q1 <- quantile(data_clean$Post_Semester_GPA, 0.25, na.rm = TRUE)
Q3 <- quantile(data_clean$Post_Semester_GPA, 0.75, na.rm = TRUE)
IQR_y <- IQR(data_clean$Post_Semester_GPA, na.rm = TRUE)

batas_bawah <- Q1 - 1.5 * IQR_y
batas_atas  <- Q3 + 1.5 * IQR_y

# hitung DFFITS dan tentukan cutoff
nilai_dffits <- dffits(model_regresi)
cutoff_dffits <- 2 * sqrt(length(coef(model_regresi)) / nrow(data_clean))

# gabungkan informasi outlier Y dan pengaruhnya ke model
cek_outlier_pengaruh <- data_clean %>%
  mutate(baris = row_number(),
         dffits = nilai_dffits,
         abs_dffits = abs(dffits),
         outlier_Y = Post_Semester_GPA < batas_bawah | Post_Semester_GPA > batas_atas,
         berpengaruh = abs_dffits > cutoff_dffits) %>%
  filter(outlier_Y) %>%
  dplyr::select(baris, Student_ID, Post_Semester_GPA, dffits, abs_dffits, berpengaruh)

cek_outlier_pengaruh
nrow(cek_outlier_pengaruh)                  # total outlier Y
cutoff_dffits                               
sum(cek_outlier_pengaruh$berpengaruh)       # outlier Y yang berpengaruh