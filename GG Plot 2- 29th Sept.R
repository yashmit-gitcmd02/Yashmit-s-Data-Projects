#Scatter Plot
gene_data = data.frame(
  Sample = paste0("S", 1:20),
  GeneA = c(5.2,4.8,6.1,7.3,5.9,4.5,6.7,5.4,7.0,6.2,
            4.9,5.6,6.8,7.1,5.1,6.4,5.8,6.9,7.2,5.5),
  GeneB = c(8.1,7.5,9.0,10.2,8.7,7.2,9.3,8.0,10.0,9.1,
            7.7,8.3,9.5,10.1,7.8,9.2,8.5,9.6,10.3,8.4)
)

library(ggplot2)

ggplot(gene_data, aes(x = GeneA, y = GeneB))+
  geom_point(color = "darkblue", size = 3) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(
    title = "Scatter Plot of GeneA vs GeneB Expression",
    x = "GeneA Expression (FPKM)",
    y = "Geneb Expression (FPKM)"
  ) +
  theme_minimal()

#Example of Dataset
md_rmsd <- data.frame(
  Time_ns = seq(0,100, by = 5),
  RMSD = c(0.2,0.25,0.28,0.32,0.30,0.35,0.38,0.40,0.42,0.44,
           0.46,0.47,0.49,0.50,0.51,0.52,0.53,0.54,0.54,
           0.55,0.55)
)
library(ggplot2)
ggplot(md_rmsd, aes(x = Time_ns, y = RMSD)) +
  geom_point(color = "blue", size = 3) +
  geom_line(color = "darkblue") +
  labs(
    title = "RMSD vs Time (MD Simulation)",
    x = "Time (ns)",
    y = "RMSD (nm)"
  ) +
  theme_classic()
