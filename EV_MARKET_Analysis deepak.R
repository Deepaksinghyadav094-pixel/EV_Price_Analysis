## import dataset and summary 
ev_market <- read.csv("~/R-STUDIO FILES/IIM sirmaur EDGE_files/ev_market_2026.csv", stringsAsFactors=TRUE)
summary(ev_market)

## for impurity(missing values)
na.omit(ev_market)
summary(ev_market)

## categorical columns into factors
ev_market$brand             <- as.factor(ev_market$brand)
ev_market$model             <- as.factor(ev_market$model)
ev_market$variant           <- as.factor(ev_market$variant)
ev_market$drive_type        <- as.factor(ev_market$drive_type)
ev_market$body_type         <- as.factor(ev_market$body_type)
ev_market$country_of_origin <- as.factor(ev_market$country_of_origin)
ev_market$seating_capacity  <- as.factor(ev_market$seating_capacity)
ev_market$variant          <- as.factor(ev_market$variant)
summary(ev_market)

## for encoding

library(fastDummies)

ev_market <- dummy_cols(ev_market,select_columns = c("brand","model","variant","drive_type","body_type",
"country_of_origin","seating_capacity"),
remove_first_dummy = TRUE,
remove_selected_columns = FALSE)
## we will use label encoding for market segment because it have four different group.

ev_market$market_segment_encoded <- ifelse(ev_market$market_segment == "Budget",1,
                                     ifelse(ev_market$market_segment == "Mid-range",2,
                                           ifelse(ev_market$market_segment == "Premium",3,
                                                  ifelse(ev_market$market_segment == "Luxury",4, NA))))
                                      
summary(ev_market)   

## correlation plot

library(corrplot)
 ##  correlation <- cor(ev_market[c("price_usd","battery_capacity_kwh","horsepower","torque_nm","range_miles",
### "charging_speed_kw","acceleration_0_60_mph","top_speed_mph","customer_rating","warranty_years")])

library(corrplot)

correlation <- cor(
  ev_market[, c(
    "price_usd",
    "battery_capacity_kwh",
    "horsepower",
    "torque_nm",
    "range_miles",
    "charging_speed_kw",
    "acceleration_0_60_mph",
    "top_speed_mph",
    "customer_rating",
    "warranty_years",
    "annual_sales_units",
    "safety_rating",
    "year")])



corrplot(correlation, method = "color", type = "upper")
corrplot.mixed(correlation)

## For training and testing
library(caTools)

        ## set.seed(123) Run the same code again and again , you will get exactly the same result.
set.seed(123)

split <- sample.split(ev_market$price_usd, SplitRatio = 0.70)

train_data <- subset(ev_market , split == "TRUE")

test_data <- subset(ev_market , split == "FALSE")

## For linear regression 

library(psych)
pairs.panels(train_data[c("price_usd","horsepower","battery_capacity_kwh","charging_speed_kw","torque_nm","customer_rating")])

## heteroscedasticity --Residual variance changes as the predicted values change.



library(car)   # for vif()

## Build Model on training data
library(car)

## model 1: IDV = horsepower
model1 <- lm(price_usd ~ horsepower, data = train_data)
summary(model1)


plot(model1$fitted.values, model1$residuals)

##model 2: IDV = battery_capacity_kwh
model2 <- lm(price_usd ~ horsepower + battery_capacity_kwh , data = train_data)
summary(model2)
vif(model2)
plot(model2$fitted.values , model2$residuals)

## Model 3 ; IDV =  charging_speed_kw
model3 <- lm(price_usd ~ horsepower + battery_capacity_kwh +  charging_speed_kw , data = train_data)
summary(model3)
vif(model3)
plot(model3$fitted.values , model3$residuals)

## Model 4 ; IDV =  torque_nm
model4 <- lm(price_usd ~ horsepower + battery_capacity_kwh +  charging_speed_kw + torque_nm , data = train_data)
summary(model4)
vif(model4)
plot(model4$fitted.values , model4$residuals)


## Model 5 ; IDV = customer_rating 
model5 <- lm(price_usd ~ horsepower + battery_capacity_kwh +  charging_speed_kw + torque_nm + customer_rating, data = train_data)
summary(model5)
vif(model5)
plot(model5$fitted.values , model5$residuals)

## Model 6 ; IDV = top_speed_mph
model6 <- lm(price_usd ~ horsepower + battery_capacity_kwh +  charging_speed_kw + torque_nm + customer_rating + top_speed_mph , data = train_data)
summary(model6)
vif(model6)
plot(model6$fitted.values , model6$residuals)


## Model 7 ; IDV = acceleration_0_60_mph
model7 <- lm(price_usd ~ horsepower + battery_capacity_kwh +  charging_speed_kw + torque_nm + customer_rating + top_speed_mph + acceleration_0_60_mph 
             , data = train_data)
summary(model7)
vif(model7)
plot(model7$fitted.values , model7$residuals)

## Model 8 ; IDV = market_segment
model8 <- lm(price_usd ~ horsepower + battery_capacity_kwh +  charging_speed_kw + torque_nm + customer_rating + top_speed_mph + acceleration_0_60_mph 
            + market_segment , data = train_data)
summary(model8)
vif(model8)
plot(model8$fitted.values , model8$residuals)


## Model 9 ; IDV = warranty_years
model9 <- lm(price_usd ~ horsepower + battery_capacity_kwh +  charging_speed_kw + torque_nm + customer_rating + top_speed_mph + acceleration_0_60_mph 
             + market_segment + warranty_years , data = train_data)
summary(model9)
vif(model9)
plot(model9$fitted.values , model9$residuals)


## Model 10 ; IDV = annual_sales_units
model10 <- lm(price_usd ~ horsepower + battery_capacity_kwh +  charging_speed_kw + torque_nm + customer_rating + top_speed_mph + acceleration_0_60_mph 
             + market_segment + warranty_years + annual_sales_units , data = train_data)
summary(model10)
vif(model10)
plot(model10$fitted.values , model10$residuals)

## Model 11 ; IDV = safety_rating
model11 <- lm(price_usd ~ horsepower + battery_capacity_kwh +  charging_speed_kw + torque_nm + customer_rating + top_speed_mph + acceleration_0_60_mph 
              + market_segment + warranty_years + annual_sales_units + safety_rating , data = train_data)
summary(model11)
vif(model11)
plot(model11$fitted.values , model11$residuals)

## Model 12 ; IDV = range_miles
model12 <- lm(price_usd ~ horsepower + battery_capacity_kwh +  charging_speed_kw + torque_nm + customer_rating + top_speed_mph + acceleration_0_60_mph 
              + market_segment + warranty_years + annual_sales_units + safety_rating + range_miles , data = train_data)
summary(model12)
vif(model12)
plot(model12$fitted.values , model12$residuals)


## Model 13 ; every remaining IDV 
model13 <- lm(update(formula(model12), . ~ .+ top_speed_mph + autopilot_level + year +
                       weight_kg + cargo_volume_cubic_ft +
                       drive_type_FWD + drive_type_RWD
                        + body_type_Hatchback + body_type_SUV + body_type_Sedan +
                       body_type_Truck + body_type_Van), data = training)
summary(model13)
vif(model13)
plot(model13$fitted.values , model13$residuals)


# Model 14 - FINAL MODEL: keep only what is significant and stable
formula_final <- as.formula(paste("price_usd ~ horsepower + market_segment_encoded"))
model_final <- lm(formula_final, data = training)
summary(model_final)  
vif(model_final)  
plot(model_final$fitted.values, model_final$residuals)








prediction <- predict(model_final, testing)
prediction = exp(prediction)       # back from log to real dollars

head(prediction)
head(testing$price_usd)

rmse <- sqrt(mean((testing$price_usd - prediction)^2))
mape <- mean(abs((testing$price_usd - prediction) / testing$price_usd)) * 100
cat("Test RMSE:", round(rmse), "USD\n")     
cat("Test MAPE:", round(mape, 2), "%\n")

# plot actual vs predicted (sorted by price so the tracking is visible)
ord <- order(testing$price_usd)
plot(testing$price_usd[ord], type = "l", col = "green", lwd = 2,
     main = "Final model: actual (green) vs predicted (blue)",
     ylab = "price_usd", xlab = "test vehicles (sorted by price)")
lines(prediction[ord], type = "l", col = "blue")

plot(testing$price_usd, prediction, pch = 16, col = rgb(0, 0, 1, 0.35),
     xlab = "Actual price", ylab = "Predicted price",
     main = "Predicted vs Actual (test set)")
abline(0, 1, col = "red", lwd = 2)             # perfect prediction = red line


# STEP 12 - USE THE MODEL: PRICE A NEW EV BEFORE LAUNCH (Stage 4 solution)
# management supplies brand + segment + horsepower for a planned model and
# gets a recommended launch price with a realistic price band

# example: a new PREMIUM-segment HYUNDAI with 450 hp
new_ev <- training[1, c("horsepower", "market_segment_encoded", brand_cols)]
new_ev[1, ] <- 0                               # blank row: all brand dummies 0
new_ev$horsepower             <- 450
new_ev$market_segment_encoded <- 3             # 3 = Premium
new_ev$brand_Hyundai          <- 1             # (baseline brand Audi = all zeros)

launch_price <- exp(predict(model_final, new_ev, interval = "prediction"))
round(launch_price)