####################################randomForest 
install.packages("randomForest")
library(randomForest)
model_rf <- randomForest(serumSe ~ soilSe+food.cost+food.cost.perst+cereal+vegetables+
                           meat+poultry+aquatic+eggs+milk+melons+sugar+meat.produc+PM10+PM2.5, 
                         data = data, ntree = 500, importance = TRUE)
print(model_rf)
importance(model_rf)
varImpPlot(model_rf)

