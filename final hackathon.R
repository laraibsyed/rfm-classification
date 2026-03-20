summary(zing)
dim(zing)
str(zing)

zing$rfm_category = ifelse(zing$RFM.Score > 3, "Good", "Bad")
zing$rfm_category = as.factor(zing$rfm_category)

zing = zing[!is.na(zing$RFM.Score), ]


cap_value = quantile(zing$Average.Transactions.per.Month, 0.99, na.rm = TRUE)
zing$Average.Transactions.per.Month = ifelse(
  zing$Average.Transactions.per.Month > cap_value, 
  cap_value, 
  zing$Average.Transactions.per.Month
)

factor_cols = c(
  "Gender", 
  "Active.on.Social.Media", 
  "Profile.Picture.on.Social.Media"
)

for (col in factor_cols){
  zing[[col]] = as.factor(zing[[col]])
}

zing$Default_Flag = ifelse(zing$Payback.Status == "Default", 1, 0)

zing$Default_Flag = as.factor(zing$Default_Flag)

zing = subset(zing, Age >= 18)

set.seed(42)
train_size = floor(0.7 *nrow(zing))
train_rows = sample(1:nrow(zing), size = train_size)

train = zing[train_rows, ]
test = zing[-train_rows, ]

baseline_glm = glm(rfm_category ~ Age + Years.with.Firm + Gender + Average.Transactions.per.Month, data = train, 
                   family = binomial(link = logit ))
summary(baseline_glm)

predictions_prob = predict(baseline_glm, test, type = "response")

predictions_class = factor(
  ifelse(predictions_prob > 0.4, "Good", "Bad"), 
  levels = levels(test$rfm_category) 
)

print(table(predictions_class, test$rfm_category))

accuracy = sum(predictions_class == test$rfm_category) / length(test$rfm_category)
print(paste("Corrected Accuracy:", accuracy))

library(tree)
baseline_tree = tree(rfm_category ~ Age + Years.with.Firm + Gender + Average.Transactions.per.Month, data = train)

plot(baseline_tree)
text(baseline_tree)

tree_preds = predict(baseline_tree, newdata = test, type = "class")
tree_conf_matrix = table(tree_preds, test$rfm_category)

accuracy_dt = sum(diag(tree_conf_matrix)) / sum(tree_conf_matrix)
print(paste("Accuracy Score:", accuracy_dt))

zing$Bio_Length = nchar(as.character(zing$Customer.Bio), allowNA = TRUE)
zing$Bio_Length[is.na(zing$Bio_Length)] = 0

zing$Credit_Efficiency_Ratio = zing$Credit.Balance..AED. / (zing$Years.with.Firm + 1)

improved_tree = tree(rfm_category ~ Age + Average.Transactions.per.Month  + Number.of.Referrals +
                       Active.on.Social.Media +
                       Default_Flag + Credit_Efficiency_Ratio,
                     data = train)

plot(improved_tree)
text(improved_tree)

tree_preds_imp = predict(improved_tree, newdata = test, type = "class")
tree_conf_matrix_imp = table(tree_preds_imp, test$rfm_category)

print("--- Improved Decision Tree Confusion Matrix ---")
print(tree_conf_matrix_imp)

accuracy_dt_imp = sum(diag(tree_conf_matrix_imp)) / sum(tree_conf_matrix_imp)
print(paste("Accuracy Score:", accuracy_dt_imp))

