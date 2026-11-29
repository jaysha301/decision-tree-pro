# Generates data/edge_cases.csv (synthetic) and the 200-row scoring files in tests/fixtures/.
set.seed(20261129)
n <- 600
cat120 <- sprintf("L%03d", sample(1:120, n, replace = TRUE))
x1 <- round(rnorm(n, 50, 10), 1)
x2 <- runif(n); x2[sample(n, 0.3 * n)] <- NA
spend <- round(rgamma(n, 2, 0.002), 2)
p <- plogis(-1 + 0.06 * (x1 - 50) + 1.5 * (cat120 < "L040") + ifelse(is.na(x2), 0.8, 0))
churned <- rbinom(n, 1, p)
churned[sample(n, 15)] <- NA
edge <- data.frame(customer_id = sprintf("C%05d", 1:n), region_code = cat120, tenure = x1, usage_share = x2,
                   spend = paste0("$", formatC(spend, format = "f", digits = 2, big.mark = ",")), plan_constant = "standard", churned = churned)
write.csv(edge, "data/edge_cases.csv", row.names = FALSE, na = "")
ibm <- read.csv("data/WA_Fn-UseC_-HR-Employee-Attrition.csv", check.names = FALSE)
s <- ibm[sample(nrow(ibm), 200), ]; s$Attrition <- NULL; write.csv(s, "tests/fixtures/ibm_score_200.csv", row.names = FALSE)
pg <- read.csv("data/penguins.csv"); s <- pg[sample(nrow(pg), 200), ]; s$species <- NULL; write.csv(s, "tests/fixtures/penguins_score_200.csv", row.names = FALSE, na = "")
cc <- read.csv("data/concrete.csv"); s <- cc[sample(nrow(cc), 200), ]; s$strength <- NULL; write.csv(s, "tests/fixtures/concrete_score_200.csv", row.names = FALSE)
# messy: unseen level, missing X, renamed column
s <- ibm[sample(nrow(ibm), 200), ]; s$Attrition <- NULL
s$OverTime[1:5] <- "Sometimes"; s$JobLevel[6:10] <- NA; s$StockOptionLevel[11:15] <- NA
names(s)[names(s) == "OverTime"] <- "Over_Time"
write.csv(s, "tests/fixtures/ibm_score_messy.csv", row.names = FALSE, na = "")
