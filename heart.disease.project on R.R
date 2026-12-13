data_0 = read.csv(file.choose(),header=T)
View(data_0)
summary(data_0)
str(data_0)
data_0$cp <- as.factor(data_0$cp)
data_0$sex <- as.factor(data_0$sex)
data_0$fbs <- as.factor(data_0$fbs)
data_0$restecg <- as.factor(data_0$restecg)
data_0$slope <- as.factor(data_0$slope)
data_0$ca<- as.factor(data_0$ca)
data_0$thal<-as.factor(data_0$thal)
data_0$target<- as.factor(data_0$target)
data_0$exang<- as.factor(data_0$exang)
str(data_0) #catagotical factor to factor
sum(is.na(data_0)) #missing value check
target_counts <- table(data_0$target)
barplot(target_counts,main = "Cardiac vs Non-cardiac cases",xlab="Target(Cardiac=0,Non-cardiac=1)",ylab="patient No.", col= c("lightblue","salmon")) #to determine the ratio of cardiac & noncardiac are equal or not
cp_target_table<- table(data_0$target,data_0$cp)
barplot(cp_target_table,main = "Presence of disease by chest pain type",xlab = "Chest pain type",ylab = "Patient no.",col=c("lightgreen","pink"),legend =c("cardiac(0)","Non-cardiac(1)"),beside=T)#check patients are cardiac or non-cardiac based on chestpain 
numeric_cols <- data_0[,c("age","trestbps","oldpeak")]
cor_matrix <- cor(numeric_cols)
print(round(cor_matrix,2)) #age&trestbps +ve correlation(0.28),age&oldpeak +ve correlation(0.21),oldpeak&trestbps +ve correlation(0.19)
set.seed(503)
sample_size <- floor(0.70* nrow(data_0)) #no of random sample draw from population
sample_indices <- sample(seq_len(nrow(data_0)),size = sample_size) #random sample draw from population
sample_data <- data_0[sample_indices,] #give the data to learn the cases to analyse other cases that cardiac or not
sample_test <- data_0[-sample_indices,] #the test data for analyse from the above code
log_model <- glm(target ~ ., data = sample_data, family = "binomial") #model building
summary(log_model)
log_prob <- predict(log_model, newdata = sample_test,type = "response")
log_pred <- factor(ifelse(log_prob > 0.5, "1" , "0"),levels = c("0","1"))
evaluation_table <- table(Actual = sample_test$target, predicted = log_pred)
print(evaluation_table)
accuracy <- sum(diag(evaluation_table))/ sum(evaluation_table)
cat("Accuracy :",round(accuracy * 100,2), "%\n") #Accuracy check
#In this project a predictive logistic model was succesfully built with basic R package & the accuracy is 83.52%.It highlights that sex,cp,ca play most staistically significant roles in predicting heart disease.As in medical data analytics the accuracy abpve 80% is considered highly relevent then this model is highly acceptable for decision-making.#Interpretation