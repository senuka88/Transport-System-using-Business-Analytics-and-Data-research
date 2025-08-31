

#task-3#

needed_pkgs <- c("ggplot2", "dplyr", "readr", "tidyr", "scales")
for (p in needed_pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
library(ggplot2); library(dplyr); library(readr); library(tidyr); library(scales)


auto_path <- "auto_Info.csv"
out_dir <- "outputs"; if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)


df <- read_csv(auto_path, show_col_types = FALSE)


get_mode <- function(x){
  x <- x[!is.na(x)]; ux <- unique(x); ux[which.max(tabulate(match(x, ux)))]
}

num_cols <- c("engine_size","horsepower","curb_weight","price")
summary_long <- tibble(
  variable = num_cols,
  mean   = sapply(df[num_cols], function(x) mean(x[[1]], na.rm=TRUE)),
  median = sapply(df[num_cols], function(x) median(x[[1]], na.rm=TRUE)),
  mode   = sapply(df[num_cols], function(x) get_mode(x[[1]])),
  sd     = sapply(df[num_cols], function(x) sd(x[[1]], na.rm=TRUE))
)
write_csv(summary_long, file.path(out_dir, "task3_central_tendency.csv"))
print(summary_long)

# ---- Plot function (white background) ----
plot_bell <- function(data, var_name, xlab=NULL, bins=20){
  v <- data[[var_name]]; v <- v[!is.na(v)]
  mu <- mean(v); sigma <- sd(v)
  
  p <- ggplot(data, aes(x=.data[[var_name]])) +
    geom_histogram(aes(y=after_stat(density), fill=..count..),
                   bins=bins, color="#0b132b", linewidth=0.3) +
    scale_fill_gradient(low="#a8dadc", high="#457b9d") +
    stat_function(fun=dnorm, args=list(mean=mu, sd=sigma),
                  color="#e63946", linewidth=1.3) +
    geom_vline(xintercept=mu, color="#1d3557", linetype="dashed", linewidth=1) +
    labs(title=paste0("Bell Curve — ", var_name),
         x=ifelse(is.null(xlab), var_name, xlab),
         y="Density",
         caption=sprintf("Mean = %.3f | SD = %.3f", mu, sigma)) +
    theme_minimal(base_size=12) +
    theme(
      legend.position = "none",
      plot.title = element_text(face="bold", size=14),
      panel.grid.minor = element_blank(),
      # Force pure white backgrounds
      panel.background = element_rect(fill="white", colour="white"),
      plot.background  = element_rect(fill="white", colour="white")
    )
  
  ggsave(file.path(out_dir, paste0("bell_", var_name, ".png")), p, width=8, height=5, dpi=300)
  p
}


p1 <- plot_bell(df, "engine_size", xlab="Engine size (L)")
p2 <- plot_bell(df, "horsepower",  xlab="Horsepower (hp)")
p3 <- plot_bell(df, "curb_weight", xlab="Curb weight (lbs)")
p4 <- plot_bell(df, "price",       xlab="Price (USD)")

pdf(file.path(out_dir, "task3_bell_curves.pdf"), width=10, height=7, paper="special")
print(p1); print(p2); print(p3); print(p4)
dev.off() 

#end of task-3#

#Start of task-4#

library(tidyverse)   
library(car)          
library(rstatix)     


auto_data <- read.csv("auto_info.csv")



# 4. Check Normality (Shapiro-Wilk test for each vehicle type)
normality_results <- auto_data %>%
  group_by(vehicle_type) %>%
  summarise(shapiro_p = shapiro.test(price)$p.value)
print(normality_results)

# 5. Check Homogeneity of Variances
levene_test_result <- leveneTest(price ~ vehicle_type, data = auto_data)
print(levene_test_result)

# 6. One-Way ANOVA Test
anova_result <- aov(price ~ vehicle_type, data = auto_data)
summary(anova_result)

# 7. Post-hoc Tukey Test (if ANOVA is significant)
tukey_result <- TukeyHSD(anova_result)
print(tukey_result)

# 8. Graphical Representation – Boxplot (Light Blue + White Background)
ggplot(auto_data, aes(x = vehicle_type, y = price, fill = vehicle_type)) +
  geom_boxplot(color = "black", fill = "lightblue") +
  labs(title = "Vehicle Price by Type",
       x = "Vehicle Type",
       y = "Price (USD)") +
  theme_minimal(base_size = 12) +
  theme(
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA),
    legend.position = "none",
    plot.title = element_text(face = "bold", hjust = 0.5)
  )


ggsave("task4_price_vs_vehicle_type_boxplot.png", width = 7, height = 5)


# End of Task 4

# Start ofTask-5#

req <- c("readr","dplyr","ggplot2","broom","psych","corrplot","ggpubr","car")
to_install <- req[!(req %in% installed.packages()[,"Package"])]
if (length(to_install)) install.packages(to_install, repos = "https://cloud.r-project.org")
invisible(lapply(req, library, character.only = TRUE))

# Global ggplot theme: white background everywhere
ggplot2::theme_set(
  ggplot2::theme_bw(base_size = 12) +
    ggplot2::theme(
      plot.background  = ggplot2::element_rect(fill = "white", colour = NA),
      panel.background = ggplot2::element_rect(fill = "white", colour = NA)
    )
)


df <- readr::read_csv("auto_Info.csv", show_col_types = FALSE)


features <- c("engine_size","horsepower","curb_weight","age")
target   <- "price"
dat <- df |>
  dplyr::select(dplyr::all_of(c(features, target))) |>
  na.omit()


cat("\nHYPOTHESES (per feature vs price):\n")
for (f in features) {
  cat(sprintf("- %s: H0 = no significant relationship with price; H1 = significant relationship with price.\n", f))
}

# ---- 3) Shapiro–Wilk normality tests ----
norm_tests <- lapply(c(features, target), function(v) {
  sw <- shapiro.test(dat[[v]])
  dplyr::tibble(variable = v, W = unname(sw$statistic), p_value = sw$p.value,
                normal = ifelse(sw$p.value > 0.05, "Approx. normal", "Non-normal"))
}) |> dplyr::bind_rows()

# Save & print
dir.create("outputs", showWarnings = FALSE)
write.csv(norm_tests, "outputs/normality_results.csv", row.names = FALSE)
print(norm_tests)

# ---- 4) Correlation tests (choose Pearson if both vars normal, else Spearman) ----
corr_rows <- list()
for (f in features) {
  both_normal <- (norm_tests$normal[norm_tests$variable==f] == "Approx. normal") &&
    (norm_tests$normal[norm_tests$variable==target] == "Approx. normal")
  method <- if (both_normal) "pearson" else "spearman"
  ct <- suppressWarnings(cor.test(dat[[f]], dat[[target]], method = method))
  corr_rows[[f]] <- dplyr::tibble(
    feature = f,
    method  = tools::toTitleCase(method),
    estimate = unname(ct$estimate),
    p_value  = ct$p.value
  )
}
corr_table <- dplyr::bind_rows(corr_rows)
write.csv(corr_table, "outputs/correlation_results.csv", row.names = FALSE)
print(corr_table)

# ---- 5) Scatter plots with red points + red trend lines (lm), white background ----
plot_list <- list()
for (f in features) {
  p <- ggplot2::ggplot(dat, ggplot2::aes(x = .data[[f]], y = .data[[target]])) +
    ggplot2::geom_point(alpha = 0.75, colour = "red") +
    ggplot2::geom_smooth(method = "lm", se = TRUE, colour = "red", fill = "white") +
    ggplot2::labs(
      title = paste0(toupper(substr(f,1,1)), gsub("_"," ",substr(f,2,nchar(f))), " vs Price"),
      x = gsub("_"," ", tools::toTitleCase(f)), y = "Price (USD)"
    )
  ggplot2::ggsave(filename = paste0("outputs/scatter_", f, "_price.png"),
                  plot = p, width = 6.5, height = 4.5, dpi = 200, bg = "white")
  plot_list[[f]] <- p
}

# Arrange all four in one image
combo <- ggpubr::ggarrange(plotlist = plot_list, ncol = 2, nrow = 2)
ggplot2::ggsave("outputs/scatter_all_features_vs_price.png", combo, width = 10, height = 8, dpi = 200, bg = "white")

# ---- 6) Correlation heatmap (white->red palette on white background) ----
cmat <- psych::corr.test(dat[, c(features, target)], method = "pearson")$r
png("outputs/correlation_heatmap.png", width = 900, height = 700, bg = "white")
corrplot::corrplot(
  cmat,
  method = "color",
  type = "upper",
  col = colorRampPalette(c("white","red"))(200),  # white to red
  addCoef.col = "black",
  tl.col = "black",
  tl.srt = 45,
  number.cex = 0.7,
  mar = c(0,0,2,0),
  title = "Correlation Heatmap (Pearson)"
)
dev.off()

# ---- 7) Multiple linear regression ----
fit <- lm(price ~ engine_size + horsepower + curb_weight + age, data = dat)
sum_fit <- summary(fit)
cat("\n\nREGRESSION SUMMARY:\n")
print(sum_fit)

# Save tidy coefficients table (force dplyr::recode to avoid masking issues)
coef_tbl <- broom::tidy(fit) |>
  dplyr::mutate(term = dplyr::recode(term,
                                     "(Intercept)" = "Intercept",
                                     "engine_size" = "Engine Size",
                                     "horsepower"  = "Horsepower",
                                     "curb_weight" = "Curb Weight",
                                     "age"         = "Age"
  ))
write.csv(coef_tbl, "outputs/regression_coefficients.csv", row.names = FALSE)

# VIF to check multicollinearity
v <- car::vif(fit)
vif_tbl <- dplyr::tibble(term = names(v), VIF = as.numeric(v))
write.csv(vif_tbl, "outputs/vif_results.csv", row.names = FALSE)
print(vif_tbl)

# Basic interpretation notes
interpret <- c(
  "INTERPRETATION NOTES:",
  sprintf("R-squared: %.3f — the model explains ~%.1f%% of variation in price.",
          sum_fit$r.squared, 100*sum_fit$r.squared),
  "Sign of coefficients indicates direction: + (price increases), - (price decreases).",
  "Check p-values (< 0.05 typically indicates statistical significance).",
  "Review VIF (> 5–10 suggests multicollinearity risk)."
)
writeLines(interpret, "outputs/regression_interpretation.txt")

# Diagnostics plots (white bg + red points/lines where applicable)
png("outputs/regression_diagnostics.png", width=1200, height=900, bg = "white")
par(mfrow=c(2,2), bg = "white", col.axis = "black", col.lab = "black", col.main = "black")
plot(fit, col = "red", pch = 16)  # base plots with red points/lines
dev.off()

cat("\nAll outputs saved in the 'outputs' folder:\n",
    "- normality_results.csv\n",
    "- correlation_results.csv\n",
    "- scatter_*.png (each feature vs price) & scatter_all_features_vs_price.png\n",
    "- correlation_heatmap.png\n",
    "- regression_coefficients.csv, vif_results.csv, regression_interpretation.txt\n",
    "- regression_diagnostics.png\n")


#End of task-5