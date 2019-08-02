Type one error and Power of Binomial
R Code
tests

toe_n_1 <- c()
mc = 50000
for (n in c(20,50,80)) {
p_vect=c()
for (i in 1:mc) {
x <- rbinom(n, 1,.5)
sum_x <- sum(x)
pval_x <- (1-pbinom((sum_x-1),n,prob=0.5))
p_vect <- c(p_vect, pval_x)
}
toe_n <- sum(p_vect <= 0.05)/mc
toe_n_1 <- c(toe_n_1,toe_n)
}
toe_n_2 <- c()
for (n in c(20,50,80)) {
p_vect=c()
for (i in 1:mc) {
x <- rbinom(n, 1,.5)
p_hat <- sum(x)/n
t_x <- ((p_hat-0.5)/((sqrt(p_hat*(1-p_hat)))/sqrt(n)))
pval_x <- 1-pnorm(t_x,0,1)
p_vect <- c(p_vect, pval_x) # updates
}
toe_n <- sum(p_vect <= 0.05)/mc
toe_n_2 <- c(toe_n_2,toe_n) # updates
}
# Table 1
table_1 <- data.frame(matrix(ncol = 3, nrow = 2))
x <- c("n = 20", "50", "80")
colnames(table_1) <- x
rownames(table_1) <- c("Test 1","Test 2")
table_1[1,1:3] <- toe_n_1
table_1[2,1:3] <- toe_n_2
table_1
## n = 20 50 80
## Test 1 0.02080 0.03196 0.04702
## Test 2 0.05566 0.05850 0.04794

1

Part 2: Power
power_n_1 <- c()
for (n in c(20,50,80)) {
p_vect=c()
for (i in 1:mc) {
x <- rbinom(n, 1,.6)
sum_x <- sum(x)
pval_x <- (1-pbinom((sum_x-1),n,prob=0.5))
p_vect <- c(p_vect, pval_x)
}
power_n <- sum(p_vect <= 0.05)/mc
power_n_1 <- c(power_n_1,power_n)
}
power_n_2 <- c()
for (n in c(20,50,80)) {
p_vect=c()
for (i in 1:mc) {
x <- rbinom(n, 1,.6)
p_hat <- sum(x)/n
t_x <- ((p_hat-0.5)/((sqrt(p_hat*(1-p_hat)))/sqrt(n)))
pval_x <- 1-pnorm(t_x,0,1)
p_vect <- c(p_vect, pval_x) # updates
}
power_n <- sum(p_vect <= 0.05)/mc
power_n_2 <- c(power_n_2,power_n) # updates
}
# Table 1
table_1 <- data.frame(matrix(ncol = 3, nrow = 2))
x <- c("n = 20", "50", "80")
colnames(table_1) <- x
rownames(table_1) <- c("Test 1","Test 2")
table_1[1,1:3] <- power_n_1
table_1[2,1:3] <- power_n_2
table_1
## n = 20 50 80
## Test 1 0.12826 0.33858 0.54660
## Test 2 0.25166 0.44502 0.54608