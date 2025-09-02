
peso_consumidores <- c(68.5, 70.1, 69.8, 54.2, 67.9, 70.5)

t.test(peso_consumidores, mu = 66.8)

puntuaciones_estudiantes <- c(18 ,15 ,11 ,13 , 17)
z.test(puntuaciones_estudiantes, mu = 14.8, sigma.x = 100)

edad <- c(21, 26, 23, 27, 22, 25)
wilcox.test(edad, mu = 24)

tallas <- c(1.5 ,1.72 ,1.60 ,1.63 ,1.80 ,1.48)
binom.test(sum(tallas > 1.65), length(tallas), p = 0.5)

altura_grupo_A <- c(25.3, 27.1, 26.8, 28.2, 25.9)
altura_grupo_B <- c(23.1, 24.5, 22.8, 25.1, 23.7)
t.test(altura_grupo_A, altura_grupo_B, var.equal = TRUE)

ingresos_ventas <- c(3200, 3500, 2800, 4100, 3300)
pagos <- c(2900, 3100, 2700, 3400, 2850)
t.test(ingresos_ventas, pagos, var.equal = FALSE)

satisfaccion_presencial <- c(8, 9, 7, 10, 8, 9, 7, 8)
satisfaccion_virtual <- c(6, 7, 8, 5, 7, 6, 8, 7)
wilcox.test(satisfaccion_presencial, satisfaccion_virtual, paired = TRUE)

presion_antes <- c(140, 135, 145, 150, 138, 142, ...)
presion_despues <- c(135, 130, 140, 145, 133, 138, ...)
t.test(presion_antes, presion_despues, paired = TRUE)

dolor_antes <- c(8, 7, 9, 6, 8, 7, 9, 8, ...)
dolor_despues <- c(4, 5, 6, 3, 5, 4, 6, 5, ...)
wilcox.test(dolor_antes, dolor_despues, paired = TRUE)

calificaciones <- c(16, 15, 17, 14, 16, 18, 12, 13, 15, 19, 18, 17, ...)
metodo <- c(rep("Tradicional", 10), rep("Virtual", 10), rep("Híbrido", 10))
resultado_anova <- aov(calificaciones ~ metodo)
summary(resultado_anova)


TukeyHSD(resultado_anova)

preferencia <- c(4, 5, 3, 4, 2, 3, 4, 1, 2, 3, 5, 4, 3, 2, 1, ...)
marca <- c(rep("Samsung", 8), rep("iPhone", 8), rep("Xiaomi", 8), rep("Huawei", 8))
kruskal.test(preferencia ~ marca)

# Post-hoc con Dunn's test
library(dunn.test)
dunn.test(preferencia, marca)
glucosa <- c(95, 88, 92, 110, 105, 98, 120, 115, 108)
dieta <- c(rep("Mediterránea", 15), rep("Vegana", 15), rep("Keto", 15))
paciente <- rep(1:15, 3)
resultado_rm <- aov(glucosa ~ dieta + Error(paciente/dieta))
summary(resultado_rm)


tratamiento_1 <- c(7, 8, 6, 9, 7, 8)
tratamiento_2 <- c(5, 6, 4, 7, 5, 6)
tratamiento_3 <- c(6, 7, 5, 8, 6, 7)
datos_friedman <- matrix(c(tratamiento_1, tratamiento_2, tratamiento_3), ncol = 3)
friedman.test(datos_friedman)

mediciones_instrumento_A <- c(10.1, 10.3, 9.9, 10.2, 10.0)
mediciones_instrumento_B <- c(10.5, 9.8, 10.7, 9.9, 10.1)
var.test(mediciones_instrumento_A, mediciones_instrumento_B)

library(car)
tiempo_produccion <- c(45, 48, 42, 50, 47, 52, 49, 46, 51, 48, 44, 49)
turno <- c(rep("Mañana", 12), rep("Tarde", 12), rep("Noche", 12))
leveneTest(tiempo_produccion ~ turno)

peso_productos <- c(250.1, 249.8, 250.3, 249.9, 250.2)
linea_produccion <- c(rep("Línea_1", 20), rep("Línea_2", 20), 
                      rep("Línea_3", 20), rep("Línea_4", 20))
bartlett.test(peso_productos ~ linea_produccion)

# 1. Verificar normalidad
shapiro.test(mejoria_grupo_control)
shapiro.test(mejoria_grupo_tratamiento)

# 2. Verificar homogeneidad de varianzas
var.test(mejoria_grupo_control, mejoria_grupo_tratamiento)

# 3. Elegir test apropiado
if (normal & homovar) {
  t.test(mejoria_grupo_control, mejoria_grupo_tratamiento)
} else {
  wilcox.test(mejoria_grupo_control, mejoria_grupo_tratamiento)
}

# 1. ANOVA para comparar múltiples departamentos
satisfaccion <- c(7.2, 8.1, 6.8, 7.5, 8.0, 6.9, 7.8)
departamento <- c(rep("RRHH", 25), rep("IT", 25), rep("Ventas", 25), rep("Marketing", 25))

# 2. Verificar supuestos
library(car)
leveneTest(satisfaccion ~ departamento)  # Homogeneidad de varianzas
shapiro.test(residuals(aov(satisfaccion ~ departamento)))  # Normalidad de residuos

# 3. ANOVA o alternativa no paramétrica
resultado_anova <- aov(satisfaccion ~ departamento)
summary(resultado_anova)

# Si es significativo, hacer post-hoc
TukeyHSD(resultado_anova)

# Si no cumple supuestos, usar Kruskal-Wallis
kruskal.test(satisfaccion ~ departamento)
