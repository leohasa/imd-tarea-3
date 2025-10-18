library(readxl)
library(arules)

install.packages("C:\\Users\\leoni\\Downloads\\fim4r_1.8.tar.gz", repos = NULL, type = "source")

data <- read_excel("C:\\Users\\leoni\\Downloads\\base-de-datos-violencia-intrafamiliar-ano-2024_v3.xlsx")


data_fp <- data[, c("HEC_MES", "HEC_DEPTO", "VIC_SEXO", "VIC_EDAD", 
                    "VIC_ESCOLARIDAD", "VIC_EST_CIV", "VIC_GRUPET", 
                    "VIC_TRABAJA", "VIC_DEDICA", "VIC_REL_AGR")]


data_fp <- subset(data_fp, VIC_TRABAJA != 9 & VIC_EST_CIV != 9 & HEC_DEPTO != 99)
reglas_fp <- fim4r(data_fp, method="fpgrowth", target="rules", supp=0.2, conf=0.5)
rf <- as(reglas_fp, "data.frame")

print("Reglas de asociación encontradas:")
print(head(rf, 10))

# Análisis para el departamento de Guatemala (código 1)
data_fp_gt <- subset(data_fp, HEC_DEPTO == 1)
data_fp_gt <- data_fp_gt[, -2]  # Eliminar columna HEC_DEPTO

reglas_fp_gt <- fim4r(data_fp_gt, method="fpgrowth", target="rules", 
                      supp=0.2, conf=0.5)
rf_gt <- as(reglas_fp_gt, "data.frame")

print("\nReglas para departamento de Guatemala:")
print(head(rf_gt, 5))

# Análisis para otros departamentos (excluyendo Guatemala)
data_fp_otros <- subset(data_fp, HEC_DEPTO != 1)

reglas_fp_otros <- fim4r(data_fp_otros, method="fpgrowth", target="rules", 
                         supp=0.2, conf=0.5)
rf_otros <- as(reglas_fp_otros, "data.frame")

print("\nReglas para otros departamentos:")
print(head(rf_otros, 5))

# Seleccionar variables del agresor
data_fp_agr <- data[, c("HEC_MES", "HEC_DEPTO", "AGR_SEXO", "AGR_EDAD", 
                        "AGR_ESCOLARIDAD", "AGR_EST_CIV", "AGR_TRABAJA", 
                        "AGR_DEDICA")]

# Aplicar FP-Growth a datos del agresor
reglas_fp_agr <- fim4r(data_fp_agr, method="fpgrowth", target="rules", 
                       supp=0.2, conf=0.5)
rf_agr <- as(reglas_fp_agr, "data.frame")

print("\nReglas de asociación para agresores:")
print(head(rf_agr, 5))

# PATRÓN 1: Víctimas mujeres que no trabajan
# {VIC_SEXO=2, VIC_TRABAJA=2} => {VIC_DEDICA=1}
# Interpretación: Mujeres que no trabajan se dedican a quehaceres del hogar

# PATRÓN 2: Relación víctima-agresor
# {VIC_REL_AGR=[1,2]} => {VIC_EST_CIV=[2,3]}
# Interpretación: Cuando el agresor es esposo/conviviente, 
# la víctima está casada o unida

# PATRÓN 3: Víctimas jóvenes con baja escolaridad
# {VIC_EDAD=[18,29], VIC_ESCOLARIDAD=[21,39]} => {VIC_TRABAJA=2}
# Interpretación: Víctimas jóvenes con educación primaria/básica 
# no trabajan por un salario