
#   1) İspanya Ruh Sağlığı Arama Verileri (mental_health_spain_final.csv) "https://www.kaggle.com/datasets/wildina/mental-health-search-trends-in-spain-20042025"
#   2) Sosyal Medyanın Hayata Etkisi (Social_media_impact_on_life.csv) "https://www.kaggle.com/datasets/sumeakash/impact-of-social-media-on-health?resource=download"
#   not: adılandırmayı yapamadığım için internetten bir çözüm bulup "veri_rn$x_2" şeklinde yazdım kod çalıştığı için uygun bir çözüm olduğunu buldum. 


install.packages("readxl")

# Paketlerin yüklenmesi
library(zoo)     
library(corrplot) 
library(caTools)



# VERİ SETİ 1: İspanya Ruh Sağlığı Arama Verileri

# Veri yükleme

ruhsagligi <- read.csv("C:/Users/tatee/Desktop/veri_madenciliği/odev3/mental_health_spain_final.csv")

length(ruhsagligi)

class(ruhsagligi)

# İlk 6 satır
head(ruhsagligi)

# Özet istatistikler
summary(ruhsagligi)
View(ruhsagligi)
names(ruhsagligi)
new_names <- paste("x_", 1:8, sep="")
#verinin yedeklenmesi
veri_rn <- ruhsagligi
names(veri_rn)  <- new_names
names(veri_rn)


# Eksik veri tespiti
colSums(is.na(ruhsagligi))




# Aykırı değer tespiti

# Kutu grafiği oluşturma
boxplot(veri_rn$x_2)

sort(veri_rn$x_2)

# Z-puanı hesaplama
z_scores <- scale(veri_rn$x_2)

# Aykırı değerleri belirleme
outliers <- abs(z_scores) > 3

# IQR yöntemi
Q1 <- quantile(veri_rn$x_2, 0.25)
Q3 <- quantile(veri_rn$x_2, 0.75)
IQR <- Q3 - Q1
lower_bound <- Q1 - 1.5 * IQR
upper_bound <- Q3 + 1.5 * IQR

# Aykırı değerleri belirleme
outliers <- veri_rn$x_2 < lower_bound | veri_rn$x_2 > upper_bound




# Dağılımları keşif

# Histogram oluşturma
hist(veri_rn$x_2)

# Kutu grafiği oluşturma
boxplot(veri_rn$x_2)

# Q-Q plot oluşturma
qqnorm(veri_rn$x_2)
qqline(veri_rn$x_2)

# Özet istatistikler
summary(veri_rn$x_2)



# Korelasyon analizi

# Sayısal değişkenleri bir araya getirme
ruh_num <- data.frame(veri_rn$x_2, veri_rn$x_3, veri_rn$x_4, veri_rn$x_5, veri_rn$x_6)

# Korelasyon katsayısını hesaplama
correlation_matrix <- cor(ruh_num)
print(correlation_matrix)

# Korelasyon matrisini görselleştirme
corrplot(correlation_matrix, method = "color")



# Değişken türü dönüşümü

# Anksiyete değişkenini faktöre dönüştürme
anksiyete_factor <- as.factor(veri_rn$x_2)
str(anksiyete_factor)

# Tekrar sayısala dönüştürme
anksiyete_numeric <- as.numeric(veri_rn$x_2)
str(anksiyete_numeric)




# Veriyi standartlaştırma
anksiyete_standardized <- scale(veri_rn$x_2)
depresyon_standardized <- scale(veri_rn$x_3)
stres_standardized     <- scale(veri_rn$x_6)

# Standartlaştırılmış veriyi kontrol etme
summary(anksiyete_standardized)
summary(depresyon_standardized)
summary(stres_standardized)




# Veriyi eğitim ve test olarak bölme
set.seed(123)
split <- sample.split(veri_rn$x_2, SplitRatio = 0.7)
train_ruh <- subset(ruh_num, split == TRUE)
test_ruh  <- subset(ruh_num, split == FALSE)





# VERİ SETİ 2: Sosyal Medyanın Hayata Etkisi



# Veri yükleme

sosyal <- read.csv("C:/Users/tatee/Desktop/veri_madenciliği/odev3/Social_media_impact_on_life.csv")
# Veri setinin boyutu
dim(sosyal)

# Değişken türleri
str(sosyal)

# İlk 6 satır
head(sosyal)

# Özet istatistikler
summary(sosyal)




new_names= paste("x_", 1:11, sep="")
veri_rn <- sosyal
names(veri_rn)  <- new_names
names(veri_rn)


#---
# Eksik veri tespiti
colSums(is.na(sosyal))




# Aykırı değer tespiti

# Kutu grafiği oluşturma
boxplot(veri_rn$x_6)
sort(veri_rn$x_6)

# Z-puanı hesaplama
z_scores <- scale(veri_rn$x_6)

# Aykırı değerleri belirleme
outliers <- abs(z_scores) > 3

# IQR yöntemi
Q1 <- quantile(veri_rn$x_6, 0.25)
Q3 <- quantile(veri_rn$x_6, 0.75)
IQR <- Q3 - Q1
lower_bound <- Q1 - 1.5 * IQR
upper_bound <- Q3 + 1.5 * IQR

# Aykırı değerleri belirleme
outliers <- kullanim < lower_bound | kullanim > upper_bound




# Dağılımları keşif

# Histogram oluşturma
hist(veri_rn$x_6)

# Kutu grafiği oluşturma
boxplot(veri_rn$x_6)

# Q-Q plot oluşturma
qqnorm(veri_rn$x_6)
qqline(veri_rn$x_6)

# Özet istatistikler
summary(veri_rn$x_6)




# Korelasyon analizi


sosyal_num <- data.frame(veri_rn$x_2, veri_rn$x_6, veri_rn$x_9, veri_rn$x_10)

# Korelasyon katsayısını hesaplama
correlation_matrix <- cor(sosyal_num)
print(correlation_matrix)

# Korelasyon matrisini görselleştirme
corrplot(correlation_matrix, method = "color")



# Değişken türü dönüşümü

# Cinsiyet değişkenini faktöre dönüştürme
cinsiyet_factor <- as.factor(sosyal$Gender)
str(cinsiyet_factor)

# Kategorik keşif - frekans tabloları
table(sosyal$Gender)
table(sosyal$Most_Used_Platform)
table(sosyal$Overall_Impact)



# Veriyi standartlaştırma
kullanim_standardized <- scale(veri_rn$x_6)
uyku_standardized     <- scale(veri_rn$x_9)
saglik_standardized   <- scale(veri_rn$x_10)

# Standartlaştırılmış veriyi kontrol etme
summary(kullanim_standardized)
summary(uyku_standardized)
summary(saglik_standardized)

# Veriyi eğitim ve test olarak bölme
set.seed(123)
split <- sample.split(veri_rn$x_6, SplitRatio = 0.7) # %70 egitim, %30 test
train_sosyal <- subset(sosyal_num, split == TRUE)
test_sosyal  <- subset(sosyal_num, split == FALSE)

# Boyut kontrolü
dim(train_sosyal)
dim(test_sosyal)
