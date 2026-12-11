#Descriptive Statistics
male=c(172,178,165,180,169)
female=c(160,165,155,156,159)
t_test=t.test(male,female,var.equal=TRUE) #Indepedent two-sample t-test
print(t_test)

male2=c(172,178,165,180,169,172,182,194,200,165,174)
female2=c(160,165,155,156,159,160,154,169,155,140,159)
t_test=t.test(male2,female2,var.equal=TRUE) #Indepedent two-sample t-test
print(t_test)


methadone= c(29.8,73.0,98.6,58.8,60.6,57.2,57.2,89.2,97.0,49.8,37.0)
placebo= c(57.2,69.8,98.2,62.4,67.2,70.6,67.8,95.6,98.4,63.2,63.6)
t_test= t.test(methadone,placebo,var.equal=TRUE)
print(t_test)

#Chi-Square Test
data= matrix(c(10,5,5,10),
             nrow = 2)
rownames(data)= c("Male","Female")
colnames(data)= c("Science", "Arts")
print(data)
chi_result= chisq.test(data)
print(chi_result)

data_paper= matrix(c(556,193,184,175,124,61),
                   nrow=3,
                   byrow = TRUE)
chi_result=chisq.test(data_paper)
print(chi_result)

#One-Sample T-test
Protein= c(48,52,48,55,60,49,53,47,51,58)
t_test2= t.test(Protein,var.equal= TRUE)
print(t_test2)

#Paired Sample T-test
before=c(15,16,14,17,15,18,16,17)
after=c(14,15,13,15,14,16,14,16)
result= t.test(before,after,var.equal=TRUE)
print(result)

#Tutorial 07-10-2025
#One-Sample t-test (Single Population Mean)
hb<- c(12.8,13.2,14.0,12.5,13.1,14.2,13.4,12.9,13.7,14.1,13.0,
       13.3,12.7,13.6,14.0,13.2,12.8,13.5,13.9,13.1)
t_result= t.test(hb,var.equal= TRUE)
print(t_result)

#Two-Sample T-test
males<- c(98,105,110,102,108,99,100,107,103,109)
female<- c(95,97,101,92,100,99,96,98,94,97)
result2= t.test(males,female,var.equal= TRUE)
print(result2)
boxplot(males,female)

#Paired t-test
before<- c(220,200,240,210,230,225,215,235,245,205)
after<- c(200,190,220,195,210,215,205,220,230,200)
result3= t.test(before,after,var.equal = TRUE)
print(result3)
plot(before,after)

#Chi-Square test
observed<- c(60,50,20,70)
expected<- c(0.3,0.25,0.15,0.3)*200
chisq.test(x=observed,p= c(0.3,0.25,0.15,0.3))