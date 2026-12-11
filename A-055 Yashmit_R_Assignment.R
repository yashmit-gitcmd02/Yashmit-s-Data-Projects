##YASHMIT SHAH A-055 R##
###Assignment-1; 
##Part A] Working with Vectors###
##Task 1: Creating Vectors##
vec_numeric= c(1,2,3,4,5,6,7,8,9,10) #Numeric Vector
vec_numeric
vec_char= c("Monday","Tuesday","Wednesday","Thursday","Friday") #Character Vector
vec_char
vec_logical= c(TRUE,FALSE,TRUE,TRUE,FALSE) #logical vector
vec_logical

##Task 2: Access Vector Elements##
#Accessing the third number in vec_numeric
third_element= vec_numeric[3] 
third_element

#Accessing characters 1, 2, and 3 from vec_char
first_three_days= vec_char[1:3] 
first_three_days
#Accessing the index number of a logical vector; 
true_indices= which(vec_logical, TRUE) 
# outputs the position of TRUE in vec_logical
true_indices

##Task 3: Vector Arithmetic##
vec_a= c(2,4,6,8,10)
vec_b= c(1,3,5,7,9)

# Perform Element-wise addition of both vectors
sum_vec= vec_a+vec_b 
sum_vec

# Perform Element-wise multiplication of both vectors
product_vec= vec_a*vec_b 
product_vec

##Task 4: Vector Functions##
#Adds all the elements of vector vec_numeric
element_sum= sum(vec_numeric) 
element_sum

#Mean of the vector vec_a
mean_vec= mean(vec_a) 
#(Sum of all elements/number of elements)
mean_vec

#The Minimum value present in vector vec_b
vec_min= min(vec_b) 
vec_min

#The Maximum value present in vector vec_b
vec_max= max(vec_b) 
vec_max

##Task 5: Manipulating Vectors##
#Add 11 to the list of numbers stored in vector vec_numeric
updated_vec_numeric= append(vec_numeric,11)
updated_vec_numeric
#Removing the second element form the list in vector vec_a
vec_a_modified= vec_a[-2]
vec_a_modified

#Reversing the order of all elements stored in vec_b
vec_b_reversed= rev(vec_b)
vec_b_reversed

##Task 6: Advanced Vector Functions##
#Generating a sequence of number 10 to 50; with an increment of 5
seq_vector= seq(10,50, by= 5)
seq_vector

#Logical Indexing to extract all even numbers from seq_vector
is_even= seq_vector %% 2==1
even_numbers= which(is_even)
even_numbers

#Repeating the elements of vec_char twice using Vector Operations
repeated_vector= rep(vec_char,times= 2)
repeated_vector


###Part B] Working with Matrix in R###
##Task 1: Creating a Matrix##
#Creating a 3*3 matrix with numbers
matrix_A= matrix(1:9, nrow = 3, byrow = TRUE)
matrix_A

#Checking dimensions of a matrix
dimensions_A= dim(matrix_A) #Outputs the rows to columns ratio of a Matrix
dimensions_A

##Task 2: Access Matrix Elements##
#Extracting the element in the second row and third column
element_A= matrix_A[2,3]
element_A

#Extract element in the second row
row_A= matrix_A[2,]
row_A

#Extract elements in first column
column_A= matrix_A[,1]
column_A

##Task 3: Matrix Arithmetic##
#Creating Matrix B
matrix_B= matrix(9:1, ncol = 3, byrow = FALSE)
matrix_B

#Addition of elements of mat A and mat B
sum_matrix= matrix_A+matrix_B
sum_matrix

#Multiplication of all elements of mat A and mat B
product_matrix= matrix_A*matrix_B
product_matrix

##Task 4: Matrix Multiplication##
#Matrix multiplication using modulus function#
matrix_product= matrix_A %*% matrix_B
matrix_product
dim_mat= dim(matrix_product) #Verifying the dimensions of the matrix
dim_mat # The matrix is a 3*3 matrix; Hence, VERIFIED #

##Task 5: Transpose and Inverse
#Transposing matrix A
transpose_A= t(matrix_A) #Will reverse the order of rows and columns of mat A
transpose_A

# Calculating the determinant of matrix A #
det_A= det(matrix_A)
det_A

## The Inverse of the given Matrix A cannot be calculated as:
# 1. The determinant of the matrix comes to 0, and it is not possible to calculate
#    the inverse of such a matrix
# 2. The inverse of a matrix can only be calculate in case of a square matrix, whose
#   dimensions are 2*2; whereas the matrix_A has dimensions 3*3 ##;
## Thus, the INVERSE of Matrix_A is N/A ##

##Task 6: Matrix Operations on Real Data##
#Creating a 2*3 matrix for student scores
student_scores= matrix(
  c(85,78,92,
    90,85,88),
  nrow = 2,
  ncol = 3,
  byrow = TRUE)
rownames(student_scores)= c("Student 1","Student 2") #Naming the rows
colnames(student_scores)= c("Mathematics","Science","English") #Naming the columns
print(student_scores)

#Average score by subject
avg_score_subject= colMeans(student_scores)
avg_score_subject

#Total Score for each student
total_score_student= rowSums(student_scores)
total_score_student

#---------------------------End of Assignment-1------------------------------------------------------#

##Assignment 2: Statistical Analysis of Biomedical Data
## Part A] t-Test ##
# Comparing the mean BP between Control and Drug treated groups using t-Test
BP_Before= c(150,142,160,155,148,162,145,158,152,149,157,153,160,155,148)
BP_After= c(138,135,148,140,142,150,136,146,140,138,143,141,150,144,139)
#Stating the Hypothesis:
#H₀(Null): There is no significant in mean blood pressure between Control and Drug 
#          treated groups.
#H₁(Alternate): There is a significant difference in mean blood pressure between Control and
#               Drug treated groups.

#Checking normality using Shapiro-Wilk test
shapiro.test(BP_Before)
shapiro.test(BP_After)
# Since, p(0.8672) > 0.05; BP_Before is a normal distribution data
#Since, p(0.4333) > 0.05; BP_After is also a normal distribution data

#Checking for equal Variances
var.test(BP_Before,BP_After)
#Since, p value= 0.4376; p>0.05; The Variances are equal for both sets of data

#Performing independent two-sample t-test
t_test= t.test(BP_Before,BP_After,var.equal = TRUE)
t_test
#i) t-value= 5.5706
#ii) p-value= 5.846e-06
# Since, p-value is not a defined value, we reject the null hypothesis
# Thus, There is a significant difference in the mean Blood Pressure values between Control and 
# Drug treated groups; 
# Biological Interpretation: The drug reduces the BP after treatment.

## Part B] Chi-Square Test ##
# Testing for  association between Gender and Disease Status using Chi-Square test
#Creating contingency table
chi_data= data.frame(
  Smoking_Status= c("Smoker","Smoker","Smoker","Non-Smoker","Non-Smoker","Smoker",
                    "Smoker","Non-Smoker","Smoker","Non-Smoker","Smoker","Smoker",
                    "Non-Smoker","Smoker","Non-Smoker","Smoker","Smoker","Non-Smoker",
                    "Non-Smoker","Smoker"),
  Disease_Status= c("Yes","Yes","No","No","No","Yes","No","No","Yes","No","Yes",
                    "No","No","Yes","No","Yes","Yes","No","No","Yes")
)
chi_data
#Creating a contingency table; Provides a common frequency for two data groups
tab_data <- table(chi_data$Smoking_Status, chi_data$Disease_Status)
tab_data # Will create a table with cumulative smokers and non-Smokers and their
         # disease status (Yes or No).

#Stating the Hypothesis:
# H₀(Null): Smoking and Disease_Status are two dependent variables.
# H₁(Alternate): Smoking and Disease_Status are associated with each other.
#Performing Chi-Square Test of Independence
chi_result= chisq.test(tab_data)
chi_result
#i) Chi-Value (X-squared): 8.0892;
#ii) Degree of Freedom (df): 1;
#iii) p-value: 0.004453;
# Since, p<0.05; we will reject the H₀(Null) hypothesis,thus,smoking and disease_status
# are two associated variables;
# Biological Interpretation: Smoking status is directly associated with higher
# disease occurrence.

##Part C] Correlation
#Examining the relationship between Cholesterol and BP levels using Pearson's Correlation
corr_data= data.frame(
  Age= c(22,25,28,30,33,36,40,43,45,48,50,53,55,58,60,62,65,67,70,72),
  Cholesterol= c(158,162,168,172,180,185,190,198,202,210,215,220,225,
                 233,240,245,252,258,265,270)
)
#Scatter Plot with fitted lines
library(ggplot2)
ggplot(corr_data, aes(x=Age, y=Cholesterol))+
  geom_point(color="blue") +
  geom_smooth(method="lm", se=FALSE, color="red") +
  labs(title="Correlation between Age and Cholesterol", x="Age (years)",
       y="Cholesterol (mg/dL)")
#Pearson's Correlation test
cor.test(corr_data$Age,corr_data$Cholesterol,method = "pearson")
# 1) t-value= 57.128
# 2) df= 18
# 3) r-value= 0.9972, p-value= 2.20
# Since, the r-value > 0.5; we conclude that it is Positive Correlation
# Biological Interpretation: Cholesterol increases with age

##Part D] Regression Analysis
# --- Data ---
reg_data <- data.frame(
  Age = c(25,32,41,29,36,48,52,44,39,58),
  BMI = c(22.1,24.5,27.8,23.0,30.2,28.4,31.0,26.7,25.3,33.5),
  Exercise = c(5,3,2,6,1,2,1,3,4,0),
  BP = c(118,126,135,120,142,138,150,132,128,160)
)

# --- Linear Regression Model ---
model <- lm(BP ~ Age, data = reg_data)
summary(model)

# --- Equation ---
# Y = a + bX
a <- coef(model)[1]
b <- coef(model)[2]
cat("Regression Equation: BP =", round(a,2), "+", round(b,2), "* Age")
#Reg. Eq.: BP= 88.74 + 1.14*Age
# --- Plot regression line ---
ggplot(reg_data, aes(x=Age, y=BP)) +
  geom_point(color="darkgreen") +
  geom_smooth(method="lm", se=FALSE, color="red") +
  labs(title="Regression of Blood Pressure on Age", x="Age (years)", y="Blood Pressure (mmHg)")
# Results: 1. Multiple R-squared= 0.8151
# 2. Adjusted R-squared= 0.7919
# 3. Intercept= 88.7369
# 4. p-value= 0.00034
# Since, p<0.05, we conclude a strong positive correlation;
#Biological Interpretation: Blood Pressure tends to rise with increasing age

#--------------------------------End of Assignment-2----------------------------------------------------#

