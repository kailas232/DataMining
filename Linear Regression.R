ed = read.csv("C:/Users/nathk/OneDrive/Desktop/DataMining/Induvidual Assignment/test_energy_data_1000_rows.csv")
head(ed)

reg =  lm(ed$Energy.Consumption~.,data = ed)
summary(reg)

#R squared = 1 variance in x size can explain 100% variance of y size

#Population regressin equation
#Energy Consumption  = 2.050e+03+(5.000e+02* Ind) +(-5.000e+02*Res)+(5.000e-02 * SF) + (1.000e+01 * occupants)
#                       + (2.000e+01 * Appliance used)+(-5.000e+00 * temperature) + (-5.001e+01 * weekend)

#test and train data
set.seed(24)
s = sample(1000,700)
train = ed[s,]
test = ed[-s,]
dim(train)
dim(test)

#regression on traindata
reg =  lm(train$Energy.Consumption~.,data = train)
p = predict(reg,test)
p

MAE_REG = function(actual,predicted)(mean(abs(actual-predicted)))
MAE_REG(test$Energy.Consumption,p)

mean = mean(test$Energy.Consumption)
mean

MAE_BASE = function(actual,mean)(mean(abs(actual-mean)))
MAE_BASE(test$Energy.Consumption,mean)
