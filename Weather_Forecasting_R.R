# ============================================================
#  PROBABILITY & STATISTICS PROJECT
#  Weather Forecasting using Australian Weather Dataset
#  Dependent Variable   : Rain Tomorrow (Binary: 0/1)
#  Independent Variables: Temperature, Humidity, Wind Speed,
#                         Pressure, Cloud Cover, Dew Point Proxy
#  Data Source          : Kaggle — Rain in Australia Dataset
# ============================================================

# ---- 0. Install & Load Packages ----------------------------
required_packages <- c("ggplot2", "dplyr", "readxl", "GGally",
                        "caret", "randomForest", "gridExtra",
                        "corrplot", "Metrics", "tidyr")

for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org")
    library(pkg, character.only = TRUE)
  }
}

cat("All packages loaded successfully.\n\n")

# ---- 1. Load Data ------------------------------------------
# Reads from the Excel file (Sheet: "Project Data")
# Make sure "Weather_Forecasting_Data.xlsx" is in the same folder as this script.
# In RStudio: Session -> Set Working Directory -> To Source File Location

df_raw <- read_excel("Weather_Forecasting_Data.xlsx",
                     sheet = "Project Data",
                     skip  = 2)

# Rename columns for convenience
colnames(df_raw) <- c("Obs","Date","Location","Temperature","Humidity",
                       "WindSpeed","Pressure","CloudCover","DewPoint",
                       "RainTomorrow","RainBinary")

# Keep only numeric + binary outcome
df <- df_raw %>%
  select(Temperature, Humidity, WindSpeed, Pressure, CloudCover,
         DewPoint, RainBinary) %>%
  mutate(RainBinary = as.numeric(RainBinary))

cat("Dataset dimensions:", nrow(df), "rows x", ncol(df), "columns\n\n")

# ============================================================
# TASK 2 — SUMMARY STATISTICS
# ============================================================
cat("================================================================\n")
cat(" TASK 2: SUMMARY STATISTICS\n")
cat("================================================================\n\n")

# Custom summary function
my_summary <- function(x, varname) {
  q <- quantile(x, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)
  tbl <- data.frame(
    Variable = varname,
    N        = length(x),
    Mean     = round(mean(x, na.rm=TRUE), 4),
    Median   = round(median(x, na.rm=TRUE), 4),
    Mode     = round(as.numeric(names(sort(table(round(x,0)), decreasing=TRUE)[1])), 4),
    SD       = round(sd(x, na.rm=TRUE), 4),
    Min      = round(min(x, na.rm=TRUE), 4),
    Max      = round(max(x, na.rm=TRUE), 4),
    Q1       = round(q[1], 4),
    Q3       = round(q[3], 4),
    IQR      = round(IQR(x, na.rm=TRUE), 4)
  )
  tbl
}

var_labels <- c("Temperature (°C)", "Humidity (%)", "Wind Speed (km/h)",
                "Pressure (hPa)", "Cloud Cover (oktas)", "Dew Point Proxy (°C)",
                "Rain Tomorrow (0/1)")

summary_table <- do.call(rbind, mapply(my_summary,
  list(df$Temperature, df$Humidity, df$WindSpeed, df$Pressure,
       df$CloudCover, df$DewPoint, df$RainBinary),
  var_labels, SIMPLIFY = FALSE))

print(summary_table, row.names = FALSE)

cat("\n")
cat("R Built-in Summary:\n")
print(summary(df))

# ============================================================
# TASK 3 — BOX AND WHISKER PLOTS (all variables, one diagram)
# ============================================================
cat("\n================================================================\n")
cat(" TASK 3: BOX AND WHISKER PLOTS\n")
cat("================================================================\n\n")

# Normalize variables to z-scores for side-by-side plotting
df_long <- df %>%
  mutate(across(everything(), scale)) %>%
  pivot_longer(cols = everything(), names_to = "Variable", values_to = "Z_Score")

# Readable labels
label_map <- c(Temperature = "Temperature (°C)",
               Humidity    = "Humidity (%)",
               WindSpeed   = "Wind Speed (km/h)",
               Pressure    = "Pressure (hPa)",
               CloudCover  = "Cloud Cover (oktas)",
               DewPoint    = "Dew Point Proxy (°C)",
               RainBinary  = "Rain Tomorrow (0/1)")
df_long$Variable <- factor(df_long$Variable,
                            levels = names(label_map),
                            labels = label_map)

box_colors <- c("#E63946","#457B9D","#2A9D8F","#E9C46A","#F4A261","#6A4C93","#3A3A3A")

p_box <- ggplot(df_long, aes(x = Variable, y = Z_Score, fill = Variable)) +
  geom_boxplot(outlier.shape = 21, outlier.size = 1.5,
               outlier.color = "black", outlier.fill = "red",
               alpha = 0.85, width = 0.6) +
  scale_fill_manual(values = box_colors) +
  labs(title    = "Box and Whisker Plots — All Variables (Standardized)",
       subtitle = "Red dots indicate outliers | Variables scaled to z-scores for comparability",
       x = NULL, y = "Standardized Value (Z-Score)",
       caption  = "Source: Rain in Australia Dataset (Kaggle)") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face="bold", size=14, hjust=0.5),
    plot.subtitle    = element_text(size=10, hjust=0.5, color="grey40"),
    axis.text.x      = element_text(angle=30, hjust=1, size=9),
    legend.position  = "none",
    panel.grid.major = element_line(color="grey88"),
    panel.background = element_rect(fill="white"),
    plot.background  = element_rect(fill="white")
  )

ggsave("boxplot_all_variables.png", p_box, width=12, height=7, dpi=150)
cat("Box plot saved as: boxplot_all_variables.png\n")
print(p_box)

# ============================================================
# TASK 4 — SCATTER PLOT GRID (all variables)
# ============================================================
cat("\n================================================================\n")
cat(" TASK 4: SCATTER PLOT MATRIX\n")
cat("================================================================\n\n")

df_scatter <- df
df_scatter$RainBinary <- factor(df_scatter$RainBinary,
                                 labels = c("No Rain", "Rain"))
colnames(df_scatter) <- c("Temperature","Humidity","WindSpeed","Pressure",
                           "CloudCover","DewPoint","RainTomorrow")

scatter_colors <- c("No Rain"="#457B9D","Rain"="#E63946")

p_scatter <- ggpairs(df_scatter,
  columns = 1:6,
  aes(color = RainTomorrow, alpha = 0.4),
  upper = list(continuous = wrap("cor", size = 3, color="black")),
  lower = list(continuous = wrap("points", size = 0.5)),
  diag  = list(continuous = wrap("densityDiag", alpha=0.6)),
  columnLabels = c("Temp","Humidity","WindSpeed","Pressure","Cloud","DewPoint"),
  title = "Scatter Plot Matrix — Weather Forecasting Variables") +
  scale_color_manual(values = scatter_colors) +
  scale_fill_manual(values = scatter_colors) +
  theme_minimal(base_size=10) +
  theme(
    plot.title = element_text(face="bold",size=13,hjust=0.5),
    strip.text = element_text(size=9, face="bold"),
    axis.text  = element_text(size=7),
    legend.position = "bottom"
  )

ggsave("scatterplot_matrix.png", p_scatter, width=14, height=12, dpi=150)
cat("Scatter matrix saved as: scatterplot_matrix.png\n")
print(p_scatter)

# ============================================================
# TASK 5 — MODEL ESTIMATION
# ============================================================
cat("\n================================================================\n")
cat(" TASK 5: MODEL ESTIMATION\n")
cat("================================================================\n\n")

# ---- 5a. Train/Test Split (80/20) --------------------------
set.seed(123)
df_model <- df
df_model$RainBinary <- as.factor(df_model$RainBinary)
levels(df_model$RainBinary) <- c("No", "Yes")

train_idx <- createDataPartition(df_model$RainBinary, p = 0.8, list = FALSE)
train_df  <- df_model[train_idx, ]
test_df   <- df_model[-train_idx, ]

cat(sprintf("Training set: %d rows | Test set: %d rows\n\n", nrow(train_df), nrow(test_df)))

# ---- MODEL 1: MULTIPLE LINEAR REGRESSION -------------------
cat("------------------------------------------------------------\n")
cat(" MODEL 1: MULTIPLE LINEAR REGRESSION\n")
cat("------------------------------------------------------------\n\n")

# Use numeric outcome for linear regression
train_lm <- train_df %>% mutate(RainBinary = as.numeric(RainBinary) - 1)
test_lm  <- test_df  %>% mutate(RainBinary = as.numeric(RainBinary) - 1)

lm_model <- lm(RainBinary ~ Temperature + Humidity + WindSpeed +
                  Pressure + CloudCover + DewPoint, data = train_lm)

cat("Regression Summary:\n")
print(summary(lm_model))

# Regression Equation
coefs <- coef(lm_model)
cat("\nRegression Equation:\n")
cat(sprintf("RainBinary = %.4f + %.4f*Temperature + %.4f*Humidity +\n", 
            coefs[1], coefs[2], coefs[3]))
cat(sprintf("            %.4f*WindSpeed + %.4f*Pressure +\n", coefs[4], coefs[5]))
cat(sprintf("            %.4f*CloudCover + %.4f*DewPoint\n\n", coefs[6], coefs[7]))

# Predictions
lm_pred_cont  <- predict(lm_model, newdata = test_lm)
lm_pred_class <- ifelse(lm_pred_cont >= 0.5, 1, 0)
lm_actual     <- test_lm$RainBinary

lm_mse <- mean((lm_pred_cont - lm_actual)^2)
lm_rmse <- sqrt(lm_mse)
lm_acc  <- mean(lm_pred_class == lm_actual)
lm_r2   <- summary(lm_model)$r.squared
lm_adj_r2 <- summary(lm_model)$adj.r.squared

cat(sprintf("MLR Performance:\n  MSE       = %.6f\n  RMSE      = %.6f\n  Accuracy  = %.4f%%\n  R²        = %.4f\n  Adj. R²   = %.4f\n\n",
            lm_mse, lm_rmse, lm_acc*100, lm_r2, lm_adj_r2))

# ---- MODEL 2: RANDOM FOREST (Machine Learning) -------------
cat("------------------------------------------------------------\n")
cat(" MODEL 2: RANDOM FOREST (Machine Learning)\n")
cat("------------------------------------------------------------\n\n")

ctrl <- trainControl(method="cv", number=5, verboseIter=FALSE)

rf_model <- train(RainBinary ~ Temperature + Humidity + WindSpeed +
                    Pressure + CloudCover + DewPoint,
                  data      = train_df,
                  method    = "rf",
                  trControl = ctrl,
                  ntree     = 100,
                  tuneGrid  = data.frame(mtry = c(2, 3, 4)))

cat("Random Forest Model Summary:\n")
print(rf_model)

cat("\nVariable Importance:\n")
print(varImp(rf_model))

# Predictions
rf_pred_prob  <- predict(rf_model, newdata = test_df, type="prob")[,"Yes"]
rf_pred_class <- predict(rf_model, newdata = test_df)
rf_actual_num <- as.numeric(test_df$RainBinary) - 1

rf_mse  <- mean((rf_pred_prob - rf_actual_num)^2)
rf_rmse <- sqrt(rf_mse)
rf_acc  <- mean(rf_pred_class == test_df$RainBinary)

cat(sprintf("\nRandom Forest Performance:\n  MSE       = %.6f\n  RMSE      = %.6f\n  Accuracy  = %.4f%%\n\n",
            rf_mse, rf_rmse, rf_acc*100))

# ---- COMPARISON PLOT: Predicted vs Actual ------------------
cat("------------------------------------------------------------\n")
cat(" COMPARISON: PREDICTED vs ACTUAL VALUES\n")
cat("------------------------------------------------------------\n\n")

n_show <- min(100, length(lm_actual))
idx    <- 1:n_show

comp_df <- data.frame(
  Obs         = idx,
  Actual      = lm_actual[idx],
  MLR_Pred    = round(pmin(pmax(lm_pred_cont[idx], 0), 1), 4),
  RF_Pred     = round(rf_pred_prob[idx], 4)
)

comp_long <- comp_df %>%
  pivot_longer(cols = c("Actual","MLR_Pred","RF_Pred"),
               names_to = "Series", values_to = "Value")

line_colors <- c("Actual"="#2C3E50","MLR_Pred"="#E74C3C","RF_Pred"="#27AE60")

p_compare <- ggplot(comp_long, aes(x=Obs, y=Value, color=Series, linetype=Series)) +
  geom_line(size=0.8, alpha=0.9) +
  geom_point(data=subset(comp_long, Series=="Actual"), size=1.2, alpha=0.5) +
  scale_color_manual(values=line_colors,
                     labels=c("Actual Values","MLR Predicted","Random Forest Predicted")) +
  scale_linetype_manual(values=c("solid","dashed","dotdash"),
                        labels=c("Actual Values","MLR Predicted","Random Forest Predicted")) +
  labs(title    = "Model Comparison: Predicted vs Actual Values",
       subtitle = sprintf("MLR MSE = %.4f  |  Random Forest MSE = %.4f  |  First 100 test observations",
                          lm_mse, rf_mse),
       x = "Observation #", y = "Predicted Probability / Actual Value",
       color = "Series", linetype = "Series",
       caption = "Source: Rain in Australia Dataset (Kaggle)") +
  theme_minimal(base_size=12) +
  theme(plot.title    = element_text(face="bold",size=13,hjust=0.5),
        plot.subtitle = element_text(size=10,hjust=0.5,color="grey40"),
        legend.position = "bottom",
        panel.grid.minor = element_blank())

ggsave("model_comparison_predicted_vs_actual.png", p_compare, width=13, height=6, dpi=150)
cat("Comparison plot saved as: model_comparison_predicted_vs_actual.png\n")
print(p_compare)

# ---- Variable Importance Bar Plot --------------------------
vi  <- varImp(rf_model)$importance
vi_df <- data.frame(Variable = rownames(vi), Importance = vi$Overall) %>%
  arrange(desc(Importance))

p_vi <- ggplot(vi_df, aes(x=reorder(Variable, Importance), y=Importance, fill=Importance)) +
  geom_bar(stat="identity", width=0.7) +
  coord_flip() +
  scale_fill_gradient(low="#AED6F1", high="#1A5276") +
  labs(title="Variable Importance — Random Forest Model",
       x=NULL, y="Importance Score") +
  theme_minimal(base_size=12) +
  theme(plot.title=element_text(face="bold",hjust=0.5),
        legend.position="none")

ggsave("variable_importance_rf.png", p_vi, width=9, height=5, dpi=150)
cat("Variable importance plot saved as: variable_importance_rf.png\n\n")

# ---- Final Comparison Table --------------------------------
cat("================================================================\n")
cat(" FINAL MODEL COMPARISON TABLE\n")
cat("================================================================\n\n")

comparison_tbl <- data.frame(
  Metric   = c("MSE","RMSE","Accuracy (%)","Model Type","No. of Trees / Variables"),
  MLR      = c(round(lm_mse,6), round(lm_rmse,6),
               paste0(round(lm_acc*100,2),"%"), "Multiple Linear Regression", "6 Predictors"),
  RandomForest = c(round(rf_mse,6), round(rf_rmse,6),
                   paste0(round(rf_acc*100,2),"%"), "Random Forest (ML)", "100 Trees")
)
print(comparison_tbl, row.names=FALSE)

cat("\n\n")
cat("================================================================\n")
cat(" ANALYSIS COMPLETE — All plots saved to working directory\n")
cat("================================================================\n")
