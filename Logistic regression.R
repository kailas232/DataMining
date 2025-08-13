ed = read.csv("C:/Users/nathk/OneDrive/Desktop/DataMining/Induvidual Assignment/test_energy_data_1000_rows.csv")
dim(ed)
str(ed)


min(ed$Energy.Consumption)
max(ed$Energy.Consumption) 
mean(ed$Energy.Consumption)
cut_energy = cut(ed$Energy.Consumption, breaks = c(2351,4156,6043),labels = c('l','h'))
ed1 = data.frame(ed,cut_energy)
ed1 = ed1[,-c(7)]
head(ed1)
View(ed1)

ed1$cut_energy = as.factor(ed1$cut_energy)
str(ed1)
head(ed1)

set.seed(24)
s = sample(1000,700)
train = ed1[s,]
test = ed1[-s,]

logreg = glm(train$cut_energy~.,data = train,family = binomial())
p = predict(logreg,test, type = "response")
p

p1 = ifelse(p>0.50,1,0)
p1

t = table(test$cut_energy,p1)
t

sum(diag(t))/sum(t)