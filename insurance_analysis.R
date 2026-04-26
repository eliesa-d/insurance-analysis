# ============================================================
# Individuell inlämningsuppgift - R-programmering
# ============================================================

# 1. Läs in data
data <- read.csv("insurance_costs.csv")

# Kontroll
head(data)
# ============================================================
# 2. Dataförståelse
# ============================================================

# Struktur på datat
str(data)

# Dimensioner (rader, kolumner)
dim(data)

# Sammanfattning av variabler
summary(data)
# kolla saknade värden
colSums(is.na(data))
# fyll saknade värden med median

data$bmi[is.na(data$bmi)] <- median(data$bmi, na.rm = TRUE)

data$annual_checkups[is.na(data$annual_checkups)] <- median(data$annual_checkups, na.rm = TRUE)
data$bmi[is.na(data$bmi)] <- median(data$bmi, na.rm = TRUE)
data$bmi[is.na(data$bmi)] <- median(data$bmi, na.rm = TRUE)
data$annual_checkups[is.na(data$annual_checkups)] <- median(data$annual_checkups, na.rm = TRUE)
colSums(is.na(data))
# kolla datatyper
str(data)
# gör kategoriska variabler till factor
data$sex <- as.factor(data$sex)
data$smoker <- as.factor(data$smoker)
data$region <- as.factor(data$region)
data$plan_type <- as.factor(data$plan_type)
data$chronic_condition <- as.factor(data$chronic_condition)
data$exercise_level <- as.factor(data$exercise_level)
str(data)
# ta bort extra mellanslag
data$smoker <- trimws(data$smoker)
data$plan_type <- trimws(data$plan_type)
data$exercise_level <- trimws(data$exercise_level)
data$smoker <- as.factor(data$smoker)
data$plan_type <- as.factor(data$plan_type)
data$exercise_level <- as.factor(data$exercise_level)
str(data)
data$smoker <- tolower(data$smoker)
data$exercise_level <- tolower(data$exercise_level)

data$exercise_level[data$exercise_level == ""] <- "unknown"

data$smoker <- as.factor(data$smoker)
data$exercise_level <- as.factor(data$exercise_level)
str(data)
# histogram över kostnader
hist(data$charges,
     main = "Fördelning av försäkringskostnader",
     xlab = "Kostnad (charges)",
     col = "lightblue")
par(mar = c(5,4,2,2))
hist(data$charges,
     main = "Fördelning av kostnader",
     xlab = "Charges",
     col = "lightblue")
# Tolkning:
# Fördelningen är högerskev (right-skewed).
# De flesta kunder har relativt låga kostnader,
# medan ett mindre antal har väldigt höga kostnader.
# kostnad vs rökning
boxplot(charges ~ smoker,
        data = data,
        main = "Kostnad beroende på rökning",
        xlab = "Rökare",
        ylab = "Charges",
        col = c("lightgreen", "salmon"))
# Tolkning:
# Rökare har tydligt högre försäkringskostnader än icke-rökare.
# Medianen är mycket högre för rökare och variationen är också större.
# Detta tyder på att rökning är en stark faktor bakom kostnader.
# samband mellan BMI och kostnad
plot(data$bmi, data$charges,
     main = "Samband mellan BMI och kostnad",
     xlab = "BMI",
     ylab = "Charges",
     col = "blue",
     pch = 16)
# Tolkning:
# Det finns ett svagt positivt samband mellan BMI och kostnad.
# Högre BMI verkar ibland kopplas till högre kostnader,
# men spridningen är stor och sambandet är inte särskilt tydligt.
# samband mellan ålder och kostnad
plot(data$age, data$charges,
     main = "Samband mellan ålder och kostnad",
     xlab = "Ålder",
     ylab = "Charges",
     col = "darkgreen",
     pch = 16)
# Tolkning:
# Det finns ett tydligare positivt samband mellan ålder och kostnad än för BMI.
# Äldre kunder verkar generellt ha högre försäkringskostnader.
# Samtidigt finns det fortfarande variation, vilket tyder på att fler faktorer påverkar.
# första regressionsmodell
model1 <- lm(charges ~ age + bmi + smoker, data = data)
summary(model1)
# Tolkning:
# Alla variabler (age, bmi och smoker) är statistiskt signifikanta.
# Rökning har den klart största effekten på kostnader.
# Att vara rökare ökar kostnaden med cirka 8000 i genomsnitt.
# Ålder och BMI har också positiva samband med kostnader,
# men effekten är mindre jämfört med rökning.
# modell 2 - fler variabler
model2 <- lm(charges ~ age + bmi + smoker + exercise_level + chronic_condition + children,
             data = data)
summary(model2)
# Tolkning modell 2:
# Modell 2 har ett högre R-squared (~0.70) jämfört med modell 1 (~0.54),
# vilket innebär att den förklarar mer av variationen i kostnader.

# Rökning är fortfarande den viktigaste faktorn.
# Kronisk sjukdom har också en stark positiv effekt på kostnader.
# Lägre träningsnivå verkar kopplas till högre kostnader.

# Variabeln children är inte signifikant,
# vilket tyder på att antal barn inte har någon tydlig påverkan i denna modell.

# Slutsats:
# Modell 2 är bättre än modell 1 eftersom den inkluderar fler relevanta faktorer
# och har högre förklaringsgrad.

# Slutsatser:
# De faktorer som har starkast samband med försäkringskostnader är rökning,
# kronisk sjukdom och träningsnivå.

# Rökning har den tydligaste effekten och ökar kostnader kraftigt.
# Även kronisk sjukdom bidrar till högre kostnader.

# Ålder och BMI har positiva samband med kostnader,
# men deras effekt är mindre jämfört med livsstilsfaktorer.

# Modellen visar att flera faktorer tillsammans påverkar kostnader,
# och att en regressionsmodell kan användas som stöd vid prissättning.

# Begränsningar:
# Modellen fångar inte alla faktorer som kan påverka kostnader,
# till exempel genetiska faktorer eller mer detaljerad medicinsk historik.

# Det kan också finnas samband mellan variabler (t.ex. BMI och träningsnivå),
# vilket kan påverka modellens precision.

# Modellen antar linjära samband, vilket kanske inte alltid stämmer i verkligheten.

# Dessutom är datat observerat (inte experimentellt),
# vilket innebär att vi inte kan fastställa kausala samband.

# Självreflektion:
# Jag tycker att jag gjorde ett bra jobb med att strukturera analysen
# och genomföra både datastädning och regressionsanalys.

# Det svåraste var att förstå hur modellerna skulle byggas och tolkas.

# Jag anser att uppgiften motsvarar VG eftersom jag har jämfört modeller,
# tolkat resultaten och diskuterat begränsningar på ett utvecklat sätt.