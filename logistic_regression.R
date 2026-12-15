# Logistic regression on the SYNTHETIC sample data in this folder.
# Run from this folder:  Rscript logistic_regression.R
d <- read.csv("mock_data.csv", stringsAsFactors = TRUE)
d$gym_type <- relevel(d$gym_type, ref = "BJJ")
d$plan <- relevel(d$plan, ref = "Basic")
d$autopay <- relevel(d$autopay, ref = "No")
fit <- glm(cancelled_90d ~ gym_type + plan + autopay + scale(features) + scale(members) + scale(overdue), data = d, family = binomial)
print(summary(fit))
print(round(exp(cbind(OR = coef(fit), confint.default(fit))), 3))
# Discrimination (AUC) without extra packages:
p <- predict(fit, type = "response")
r <- rank(p); n1 <- sum(d$cancelled_90d == 1); n0 <- sum(d$cancelled_90d == 0)
cat("AUC:", round((sum(r[d$cancelled_90d == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0), 3), "\n")
