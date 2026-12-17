### R Studio Practice Assignment -- Yashmit Shah ###
## Part A] Working with vectors ##
# Create Vectors #
OD600= c(0.12,0.18,0.25,0.31,0.42,0.55,0.63,0.71,0.84,0.96)
OD600
bacteria= c("E.coli","B.subtilis","P.aeruginosa","S.aureus")
bacteria
growth= c(TRUE,TRUE,FALSE,TRUE,FALSE,FALSE,TRUE,TRUE)
growth
fifth= OD600[5]
fifth
species= bacteria[1:3]
species
last3= tail(OD600, 3)
last3
first5= head(OD600, 5)
first5
# Vector Arithmetic #
time0= c(0.10,0.15,0.20,0.12,0.18)
time0
time24= c(0.42,0.51,0.63,0.38,0.57) 
time24
increase= time24-time0
increase
ratio= time24/time0
ratio
percent_inc= (increase/time0)*100
percent_inc
# OD Math #
sum= sum(OD600)
Mean= mean(OD600)
Median= median(OD600)
mininmum= min(OD600)
maximum= max(OD600)
std_dev= sd(OD600)
variance= var(OD600)
sum
Mean
Median
mininmum
maximum
std_dev
variance
# Manipulate Vectors #
new_OD= append(OD600,1.05)
new_OD
time_rem= time0[-3]
time_rem
time_rev= rev(time24)
time_rev
ascending_OD= sort(OD600,decreasing = TRUE)
ascending_OD
# Seq Repetition and Logical Index #
DNA_conc= seq(100,1000,by= 100)
DNA_conc
DNA_conc[DNA_conc >= 500]
days= rep(1:7, times= 2)
days
index= OD600[OD600>0.5]
index

#---------Part-B] Matrices in R-----------#
bact_colony= matrix(c(120,135,150,
                    110,128,142,
                    98,115,130),
                    nrow = 3, byrow = TRUE)
bact_colony
rownames(bact_colony)= c("Strain A","Strain B","Strain C")
colnames(bact_colony)= c("Rep 1","Rep 2","Rep 3")
bact_colony
bact_colony[2,3]
bact_colony[1, ]
bact_colony[ ,2]
dimension= dim(bact_colony)
dimension

treat_count= matrix(c(80,92,105,
                      75,88,96,
                      65,79,90),
                    nrow = 3, byrow = TRUE)
treat_count
rownames(treat_count)= c("Strain A","Strain B","Strain C")
colnames(treat_count)= c("Rep 1","Rep 2","Rep 3")
treat_count
## 3a] Addition ##
sum= bact_colony + treat_count
sum
## 3b] Subtraction ##
diff= bact_colony - treat_count
diff
## 3c] Multiplication ##
prod= bact_colony * treat_count
prod

mat_prod= bact_colony %*% treat_count
mat_prod
d= dim(mat_prod)
d

## 5] Transpose, Determinant, and Inverse ##
trns= t(bact_colony)
trns
det(bact_colony)
solve(bact_colony)

# The determinant is non-zero (approximately 1260), so the square matrix
# is invertible and solve() returns its inverse.
# A square matrix with determinant zero is singular and has no inverse.

gene_exp= matrix(c(2.1,2.4,2.8,
                   5.2,5.0,5.8,
                   1.5,1.8,1.6,
                   7.1,6.8,7.5),
                 nrow = 4, byrow = TRUE)
gene_exp
rownames(gene_exp)= c("Gene_1","Gene_2","Gene_3","Gene_4")
colnames(gene_exp)= c("Control","Treatment_1","Treatment_2")
gene_exp
mean_row= rowMeans(gene_exp)
mean_col= colMeans(gene_exp)
mean_row
mean_col
high_exp= which.max(mean_row)
high_exp

###-----------Part C] Sample Statistical Analysis-----------------###
control_OD= c(0.82, 0.79, 0.88, 0.85, 0.81, 0.90,
              0.84, 0.86, 0.80, 0.87, 0.83, 0.89)
treated_OD= c(0.54, 0.58, 0.49, 0.61, 0.52, 0.56,
              0.50, 0.59, 0.55, 0.53, 0.60, 0.51)

cont_mean= mean(control_OD)
treat_mean= mean(treated_OD)
cont_mean
treat_mean

# H₀(Null): The OD600 Mean are similar for both sets
# H₁(Alternate): The OD600 Mean differs between sets

shapiro.test(control_OD)
shapiro.test(treated_OD)
# both p values above 0.05, normality not rejected
var.test(control_OD, treated_OD)
# no evidence for unequal variance #

t.test(control_OD,treated_OD, var.equal = TRUE)
# Expected means: control=0.8450; treated=0.5483.
# Expected t is approximately 19.03, df=22, p<0.001.
# Reject H0. Treated cultures have significantly lower OD600.
# Interpretation: The compound is associated with reduced bacterial growth
# in this experiment.

## Paired t-test ##
exp_before= c(4.2, 3.8, 5.1, 4.7, 3.9,
              4.5, 5.0, 4.1, 4.8, 4.4)
exp_after= c(5.1, 4.5, 5.8, 5.2, 4.6,
             5.0, 5.9, 4.9, 5.5, 5.1)
# H₀(Null): The treatment does not change gene expression in cell sample
# H₁(Alternate): The treatment does change the expression of the gene 
exp_after - exp_before
shapiro.test(exp_after - exp_before)
t.test(exp_after,exp_before, paired = TRUE)

## The paired t-test reveals a p value p>0.05, t= 16.385, df= 9
# Thus, we will reject H₀
# So, the treatment results in an increased gene expression

## Chi-Square Test ##
vaccination_data= data.frame(
  Vaccination= c("Vaccinated","Vaccinated","Unvaccinated","Vaccinated",
                 "Unvaccinated","Unvaccinated","Vaccinated","Vaccinated",
                 "Unvaccinated","Vaccinated","Unvaccinated","Unvaccinated",
                 "Vaccinated","Unvaccinated","Vaccinated","Unvaccinated",
                 "Vaccinated","Unvaccinated","Vaccinated","Unvaccinated",
                 "Vaccinated","Unvaccinated","Vaccinated","Unvaccinated"),
  Infection= c("No","No","Yes","No","Yes","No","No","Yes",
               "Yes","No","Yes","Yes","No","Yes","No","Yes",
               "No","Yes","No","No","No","Yes","No","Yes")
)
vaccination_data
vacc_table= table(vaccination_data$Vaccination,
                  vaccination_data$Infection)
vacc_table
# H₀(Null): Vaccination and infections status are independent
# H₁(Alternate): Vaccination and Infection status are associated
chi_result= chisq.test(vacc_table)
chi_result
chi_result$expected
# Expected Chi-Square value is ~13.5, df=1, p<0.001
# Reject H₀: Vaccination and infection status are associated

#--------------- D] Pearson's Correlation -----------------------#

growh_data= data.frame(
  Incubation_hrs= c(2,4,6,8,10,12,14,16,18,20,
                    22,24,26,28,30),
  OD600= c(0.08, 0.10, 0.13, 0.18, 0.22, 0.29, 0.34, 0.42,
           0.48, 0.56, 0.61, 0.69, 0.73, 0.79, 0.85)
)
head(growh_data)
summary(growh_data)
library(ggplot2)
ggplot(growh_data, aes(x= Incubation_hrs, y= OD600))+
  geom_point(colour = "blue", size = 3)+
  geom_smooth(method = "lm", se= FALSE, colour = "black")+
  labs(
    title = "Incubation Time vs Culture Density",
    x = "Incubation Time (hrs)",
    y = "OD600"
    ) +
  theme_minimal()

# H₀(Null): Population Pearson correlation is zero
# H₁(Alternate): Population Pearson Correlation is not zero
corr_test= cor.test(growh_data$Incubation_hrs,
                    growh_data$OD600,
                    method = "pearson")
corr_test
# Expected correlation r=0.996, t=38.935, p<0.001
# We reject H₀
# colony density is associated with incubation time and 
# increases with increase in incubation time.

# ------------------- E] Linear Regression -------------------#
viability_data= data.frame(
  Drug_concentration_uM= c(0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 12),
  Cell_viability_percent= c(98, 94, 89, 82, 76, 68, 61, 54, 45, 
                            39, 31, 20)
)
summary(viability_data)
viab_model= lm(Cell_viability_percent ~ Drug_concentration_uM,
               data = viability_data)
summary(viab_model)
coefficients= coef(viab_model)
coefficients
intercept= coefficients[1]
slope= coefficients[2]
cat("Regression equation: Viability =",
    round(intercept, 2), "+", round(slope, 2),
    "* Drug concentration\n")
new_data= data.frame(Drug_concentration_uM = 6.5)
predict(viab_model, newdata = new_data)
# Predicted viability at 6.5 uM is approximately 56.8%.
# This is a simplified linear exercise. Real dose-response curves are
# often nonlinear and may require specialised dose-response models.
library(ggplot2)
ggplot(viability_data,
       aes(x= Drug_concentration_uM,y= Cell_viability_percent))+
  geom_point(colour = "purple")+
  geom_smooth(method = "lm", se= FALSE, colour = "magenta")+
  labs(title = "Drug Conc. vs Cell Viablity",
       x= "Drug concentration [uM]",
       y= "Viability percentage [%]"
       ) +
  theme_minimal()
# ----------------- GGPLOT Visualization --------------------------#

# Task 1 and 2: Scatter plot and regression line with confidence interval
ggplot(growh_data, aes(x= Incubation_hrs, y= OD600))+
  geom_point(colour = "cyan")+
  geom_smooth(method = "lm", se= TRUE, colour = "black")+
  labs(title = "Incubation time vs OD600",
       x= "Incubation time [hrs]",
       y= "OD600"
       )
# Task 3: Box plot with individual observations
OD_comp= data.frame(
  Group= factor(rep(c("Control","Treated"), each= length(control_OD))),
  OD600= c(control_OD, treated_OD)
)
ggplot(OD_comp, aes(x= Group, y= OD600, fill = Group))+
  geom_boxplot(alpha = 0.6)+
  geom_jitter(width = 0.12, size= 2)+
  labs(title = "Control vs Treated Bacterial Growth",
       x= "Group",
       y= "OD600"
       )+
  theme_minimal()+
  guides(fill= 'none')
# Task 4: Grouped bar plot for gene expression
gene_expression_df= as.data.frame(as.table(gene_exp))
colnames(gene_expression_df)= c("Gene", "Condition", "Expression")

ggplot(gene_expression_df,
       aes(x = Gene, y = Expression, fill = Condition)) +
  geom_col(position = "dodge") +
  labs(title = "Gene Expression Across Conditions",
       x = "Gene", y = "Expression (arbitrary units)") +
  theme_minimal()

# Task 5: Histogram of cell viability
ggplot(viability_data, aes(x = Cell_viability_percent)) +
  geom_histogram(binwidth = 10, color = "black", fill = "skyblue") +
  labs(title = "Distribution of Cell Viability",
       x = "Cell viability (%)", y = "Frequency") +
  theme_minimal()
# ---------------------Result Summary----------------------------#
# The independent-samples t-test indicates significantly lower mean OD600
# in treated cultures than controls (p<0.05), consistent with reduced
# bacterial growth under the tested conditions.
#
# The paired t-test indicates significantly increased gene expression
# after treatment in the same samples (p<0.05).
#
# The chi-square test indicates an association between vaccination and
# infection status (p<0.05). This observational association does not
# establish that vaccination caused the observed difference.
#
# Pearson correlation indicates a very strong positive relationship
# between incubation time and OD600 (r approximately 0.996, p<0.05).
#
# Linear regression indicates a negative relationship between drug
# concentration and cell viability: predicted viability falls as
# concentration increases. Consider effect size and model assumptions,
# not only the p-value, when interpreting biological significance.

#________________________End of Assignment_______________________________#
