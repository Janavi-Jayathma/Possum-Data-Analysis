#ST 3008 Group project
library(dplyr)
library(ggplot2)

attach(possum)

str(possum)
dim(possum)
colSums(is.na(possum))

#plotting the histogram to get the distribution of age
ggplot(possum, aes(x = age))+
  geom_histogram(fill="lightblue",color="black",bins=8)
##seems to be right skewed

#plotting the histogram to get the distribution of foot length
ggplot(possum, aes(x=footlgth))+
  geom_histogram(fill="lightgreen",color="black",bins=20)

#using median imputation

median_age <- median(possum$age,na.rm=TRUE)
median_age

median_footlgt <- median(possum$footlgth,na.rm=TRUE)
median_footlgt

possum$age <- ifelse(is.na(possum$age), median_age,possum$age)
possum$footlgth <- ifelse(is.na(possum$footlgth), median_footlgt,possum$footlgth)

colSums(is.na(possum))

#convert sex and pop to categorical variables
possum$sex <- factor(possum$sex)
possum$Pop <- factor(possum$Pop)

# Set female as the reference category for sex.
possum$sex <- relevel(possum$sex, ref = "f")


# Set Victoria as the reference category for population.
possum$Pop <- relevel(possum$Pop, ref = "Vic")


#sites 1 and 2 belong to vic and 3 to 7 belong to other 
table(possum$site, possum$Pop)

table(possum$sex)
table(possum$Pop)

#remove site
possum <- subset(possum, select = -site)

str(possum)

write.csv(possum, "possum_clean_final.csv", row.names = FALSE)

#fit the null model
null_model<- lm(totlngth~1,data=possum)
summary(null_model)

#fit the full model
full_model <- lm(totlngth~Pop+sex+age+hdlngth+skullw+taill+footlgth+earconch+eye+chest+belly,data=possum)
summary(full_model)

#variable selection using forward selection

summary(lm(totlngth~Pop))
summary(lm(totlngth~sex))
summary(lm(totlngth~age))
summary(lm(totlngth~hdlngth))
summary(lm(totlngth~skullw))
summary(lm(totlngth~taill))
summary(lm(totlngth~footlgth))
summary(lm(totlngth~earconch))
summary(lm(totlngth~eye))
summary(lm(totlngth~chest))
summary(lm(totlngth~belly))


#select hdlength as the 1st variable to enter
summary(lm(totlngth~hdlngth+Pop))
summary(lm(totlngth~hdlngth+sex))
summary(lm(totlngth~hdlngth+age))
summary(lm(totlngth~hdlngth+skullw))
summary(lm(totlngth~hdlngth+taill))
summary(lm(totlngth~hdlngth+footlgth))
summary(lm(totlngth~hdlngth+earconch))
summary(lm(totlngth~hdlngth+eye))
summary(lm(totlngth~hdlngth+chest))
summary(lm(totlngth~hdlngth+belly))

#select tail as the 2nd variable to enter
summary(lm(totlngth~hdlngth+taill+Pop))
summary(lm(totlngth~hdlngth+taill+sex))
summary(lm(totlngth~hdlngth+taill+age))
summary(lm(totlngth~hdlngth+taill+skullw))
summary(lm(totlngth~hdlngth+taill+footlgth))
summary(lm(totlngth~hdlngth+taill+earconch))
summary(lm(totlngth~hdlngth+taill+eye))
summary(lm(totlngth~hdlngth+taill+chest))
summary(lm(totlngth~hdlngth+taill+belly))

#select pop as the 3rd variable to enter
summary(lm(totlngth~hdlngth+taill+Pop+sex))
summary(lm(totlngth~hdlngth+taill+Pop+age))
summary(lm(totlngth~hdlngth+taill+Pop+skullw))
summary(lm(totlngth~hdlngth+taill+Pop+footlgth))
summary(lm(totlngth~hdlngth+taill+Pop+earconch))
summary(lm(totlngth~hdlngth+taill+Pop+eye))
summary(lm(totlngth~hdlngth+taill+Pop+chest))
summary(lm(totlngth~hdlngth+taill+Pop+belly))

#select sex as the 4th variable to enter
summary(lm(totlngth~hdlngth+taill+Pop+sex+age))
summary(lm(totlngth~hdlngth+taill+Pop+sex+skullw))
summary(lm(totlngth~hdlngth+taill+Pop+sex+footlgth))
summary(lm(totlngth~hdlngth+taill+Pop+sex+earconch))
summary(lm(totlngth~hdlngth+taill+Pop+sex+eye))
summary(lm(totlngth~hdlngth+taill+Pop+sex+chest))
summary(lm(totlngth~hdlngth+taill+Pop+sex+belly))

#no variable to enter
model1<- lm(totlngth~hdlngth+taill+Pop+sex)

summary(model1)

library(car)
vif(model1)

#there is no significant multicollinearity

anova(model1)
summary(model1)

#trying a log transformation

log_model<- lm(log(totlngth)~hdlngth+taill+Pop+sex)
summary(log_model)

#R square value decreased therefore we move forward with the model1

#move onto residual analysis 

plot(model1)


#cutoff hat values 
n<- nrow(possum)
p<- 5
hat_cutoff<- (2*p)/n
hat_cutoff  

#hat values
plot(hatvalues(model1),
     main = "Leverage Values")
abline(h=hat_cutoff, col = "red", lty = 2, lwd = 2)


#cooks distance cutoff
D <- 4/(n-p)

#cooks distance values
plot(cooks.distance(model1),
     main = "Cook's Distance")
abline(h=D, col = "red", lty = 2, lwd = 2)


#now test the interaction terms 

model_i1 <- lm(totlngth~hdlngth+taill+Pop+sex+hdlngth*taill)
summary(model_i1)

model_i2 <- lm(totlngth~hdlngth+taill+Pop+sex+hdlngth*Pop)
summary(model_i2)

model_i3<- lm(totlngth~hdlngth+taill+Pop+sex+hdlngth*sex)
summary(model_i3)

model_i4<- lm(totlngth~hdlngth+taill+Pop+sex+taill*Pop)
summary(model_i4)

model_i5<- lm(totlngth~hdlngth+taill+Pop+sex+taill*sex)
summary(model_i5)

model_i6<- lm(totlngth~hdlngth+taill+Pop+sex+Pop*sex)
summary(model_i6)

#choose the hdlngth and Pop interaction
#check whether another interaction term is needed

model_i7 <- lm(totlngth~hdlngth+taill+Pop+sex+hdlngth*Pop+hdlngth*taill)
summary(model_i7)

model_i8 <- lm(totlngth~hdlngth+taill+Pop+sex+hdlngth*Pop+hdlngth*sex)
summary(model_i8)

model_i9 <- lm(totlngth~hdlngth+taill+Pop+sex+hdlngth*Pop+taill*Pop)
summary(model_i9)

model_i10 <- lm(totlngth~hdlngth+taill+Pop+sex+hdlngth*Pop+taill*sex)
summary(model_i10)

#check for 3 way interaction
model_i11 <- lm(totlngth~hdlngth+taill+Pop+sex+hdlngth*Pop+hdlngth*Pop*taill)
summary(model_i11)

model_i12 <- lm(totlngth~hdlngth+taill+Pop+sex+hdlngth*Pop+hdlngth*Pop*sex)
summary(model_i12)

model_i13 <- lm(totlngth~hdlngth+taill+Pop+sex+hdlngth*Pop+hdlngth*taill*sex)
summary(model_i13)

model_i14 <- lm(totlngth~hdlngth+taill+Pop+sex+hdlngth*Pop+taill*Pop*sex)
summary(model_i14)

#### no new interaction terms are needed
### compare the first model with the new model with interaction

summary(model1)
anova(model1)

summary(model_i2)
anova(model_i2)

AIC(model1, model_i2)

#choose the model with the interaction term

final_model<- model_i2
summary(final_model)

#residual analysis for final model with interaction
plot(final_model)

p_new <- length(coef(final_model))
p_new

#average leverage calculation
cutoff_new <- (2*p_new)/n
#hat values
plot(hatvalues(final_model),
     main = "Leverage Values")
abline(h=cutoff_new, col = "red", lty = 2, lwd = 2)

#cooks distance calculation
D_new <- 4/(n-p_new)

#cooks distance values
plot(cooks.distance(final_model),
     main = "Cook's Distance")
abline(h=D_new, col = "red", lty = 2, lwd = 2)

#Now let's fit a multinomial regression model
q <- quantile(possum$totlngth, probs = c(1/3, 2/3))
q
#   33.3%   66.7%
#    85       89

possum$length_cat <- cut(
  possum$totlngth,
  breaks = c(-Inf, q[1], q[2], Inf),
  labels = c("Short", "Medium", "Long"),
  right = FALSE
)

table(possum$length_cat)
# Short Medium   Long
#    30     30     44

library(nnet)

possum$length_cat <- relevel(possum$length_cat, ref = "Short")


summary(multinom(length_cat ~ 1, data = possum))
# AIC: 231.9771

#--- Round 1 ---
summary(multinom(length_cat~Pop,data=possum))
summary(multinom(length_cat~sex,data=possum))
summary(multinom(length_cat~age,data=possum))
summary(multinom(length_cat~hdlngth,data=possum))
summary(multinom(length_cat~skullw,data=possum))
summary(multinom(length_cat~taill,data=possum))
summary(multinom(length_cat~footlgth,data=possum))
summary(multinom(length_cat~earconch,data=possum))
summary(multinom(length_cat~eye,data=possum))
summary(multinom(length_cat~chest,data=possum))
summary(multinom(length_cat~belly,data=possum))

#chest gives the lowest AIC (	195.19) -> select chest as 1st variable

#--- Round 2 ---
summary(multinom(length_cat~chest+Pop,data=possum))
summary(multinom(length_cat~chest+sex,data=possum))
summary(multinom(length_cat~chest+age,data=possum))
summary(multinom(length_cat~chest+hdlngth,data=possum))
summary(multinom(length_cat~chest+skullw,data=possum))
summary(multinom(length_cat~chest+taill,data=possum))
summary(multinom(length_cat~chest+footlgth,data=possum))
summary(multinom(length_cat~chest+earconch,data=possum))
summary(multinom(length_cat~chest+eye,data=possum))
summary(multinom(length_cat~chest+belly,data=possum))

#taill gives the lowest AIC (167.80) -> select taill as 2nd variable

#--- Round 3 ---
summary(multinom(length_cat~chest+taill+Pop,data=possum))
summary(multinom(length_cat~chest+taill+sex,data=possum))
summary(multinom(length_cat~chest+taill+age,data=possum))
summary(multinom(length_cat~chest+taill+hdlngth,data=possum))
summary(multinom(length_cat~chest+taill+skullw,data=possum))
summary(multinom(length_cat~chest+taill+footlgth,data=possum))
summary(multinom(length_cat~chest+taill+earconch,data=possum))
summary(multinom(length_cat~chest+taill+eye,data=possum))
summary(multinom(length_cat~chest+taill+belly,data=possum))

#Pop gives the lowest AIC (142.95) -> select Pop as 3rd variable

#--- Round 4 ---
summary(multinom(length_cat~chest+taill+Pop+hdlngth,data=possum))
summary(multinom(length_cat~chest+taill+Pop+sex,data=possum))
summary(multinom(length_cat~chest+taill+Pop+age,data=possum))
summary(multinom(length_cat~chest+taill+Pop+skullw,data=possum))
summary(multinom(length_cat~chest+taill+Pop+footlgth,data=possum))
summary(multinom(length_cat~chest+taill+Pop+earconch,data=possum))
summary(multinom(length_cat~chest+taill+Pop+eye,data=possum))
summary(multinom(length_cat~chest+taill+Pop+belly,data=possum))

#hdlngth gives the lowest AIC (133.90) -> select hdlngth as 4th variable

#--- Round 5 ---
summary(multinom(length_cat~chest+taill+Pop+hdlngth+belly,data=possum))
summary(multinom(length_cat~chest+taill+Pop+hdlngth+sex,data=possum))
summary(multinom(length_cat~chest+taill+Pop+hdlngth+age,data=possum))
summary(multinom(length_cat~chest+taill+Pop+hdlngth+skullw,data=possum))
summary(multinom(length_cat~chest+taill+Pop+hdlngth+earconch,data=possum))
summary(multinom(length_cat~chest+taill+Pop+hdlngth+eye,data=possum))
summary(multinom(length_cat~chest+taill+Pop+hdlngth+footlgth,data=possum))

#belly gives the lowest AIC (133.54), an improvement over 133.90 -> select belly as 5th variable

#--- Round 6 ---
summary(multinom(length_cat~chest+taill+Pop+hdlngth+belly+sex,data=possum))
summary(multinom(length_cat~chest+taill+Pop+hdlngth+belly+age,data=possum))
summary(multinom(length_cat~chest+taill+Pop+hdlngth+belly+earconch,data=possum))
summary(multinom(length_cat~chest+taill+Pop+hdlngth+belly+eye,data=possum))
summary(multinom(length_cat~chest+taill+Pop+hdlngth+belly+skullw,data=possum))
summary(multinom(length_cat~chest+taill+Pop+hdlngth+belly+footlgth,data=possum))

#best candidate (sex) gives AIC=135.02, HIGHER than the 5-variable model (133.54)
#-> no further variable improves AIC -> STOP

final_model_multi <- multinom(length_cat ~ chest + taill + Pop + hdlngth + belly, data = possum)
summary(final_model_multi)

aux_model <- lm(totlngth ~ chest + taill + Pop + hdlngth + belly, data = possum)

library(car)
vif(aux_model)
# Check multicollinearity using VIF from an auxiliary linear model

# Classification table

predicted <- predict(
  final_model_multi,
  newdata = possum,
  type = "class"
)

conf_matrix <- table(
  Predicted = predicted,
  Actual = possum$length_cat
)

conf_matrix

# Training classification accuracy

accuracy <- mean(
  predicted == possum$length_cat
)

accuracy

# Training classification accuracy in percentage

accuracy_percentage <- accuracy * 100

accuracy_percentage

# Generalized Hosmer-Lemeshow test for multinomial models (Fagerland-Hosmer extension)
library(generalhoslem)

gof_result <- logitgof(
  possum$length_cat,
  fitted(final_model_multi),
  g = 10,
  ord = FALSE
)

gof_result
# Multinomial Hosmer-Lemeshow goodness-of-fit test

# Since p-value = 0.03466 is less than 0.05,
# reject the null hypothesis of adequate model fit.
# This indicates evidence of lack of fit.

library(pROC)

# fitted() on a multinom object returns predicted probabilities for each class
predicted_probs <- fitted(final_model_multi)
head(predicted_probs)   # columns: Short, Medium, Long

# multiclass.roc computes one-vs-rest AUC and averages them
multi_roc <- multiclass.roc(possum$length_cat, predicted_probs)
multi_roc
auc(multi_roc)

