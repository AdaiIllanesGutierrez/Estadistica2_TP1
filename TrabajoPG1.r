# =============================================================================
# 1. CARGAR Y PREPARAR LOS DATOS
# =============================================================================

# Datos originales
materias <- c(3,4,2,5,6,3,6,5,6,7,5,5,6,6,4,7,5,5,6,6,8,5,5,7,5,6,6,5,5)
horas_estudio <- c(8,5,7,10,2,6,6,11,5,2.5,22,24,20,3.5,12,4,10,12,1.5,15,12,4,3,4,0,4,0,5,8)
semestre <- c(10,10,9,9,9,10,2,6,4,4,9,8,6,6,6,8,3,3,4,4,6,4,3,5,5,5,3,1,4)
carrera <- c("Ingeniería de sistemas","Ingeniería de sistemas","Ingeniería de sistemas","Ingeniería de sistemas",
             "Ingeniería de sistemas","Ingeniería de sistemas","Psicología","Ingeniería de sistemas",
             "Ingeniería Comercial","Ingeniería Comercial","Ingeniería de sistemas","Ingeniería de sistemas",
             "Ingeniería de sistemas","Ingeniería de sistemas","Ingeniería de sistemas","Ingeniería de sistemas",
             "Ingeniería de sistemas","Ingeniería de sistemas","Ingeniería Empresarial","Ingeniería Empresarial",
             "Medicina","Ingeniería de sistemas","Ingeniería de sistemas","Administración","Administración",
             "Ingeniería de sistemas","Ingeniería de sistemas","Comercio internacional","Ingeniería de sistemas")

# CREAR NUEVA VARIABLE CUANTITATIVA: Carga Académica Total
# (Representa la intensidad académica: materias × horas de estudio)
carga_academica <- materias * horas_estudio

# Crear data frame completo
datos <- data.frame(
  estudiante = 1:length(materias),
  materias = materias,                    # Variable cuantitativa 1
  horas_estudio = horas_estudio,         # Variable cuantitativa 2
  carga_academica = carga_academica,     # Variable cuantitativa 3 
  semestre = semestre,                   # Variable de agrupación 1
  carrera = carrera                      # Variable de agrupación 2
)

head(datos)

# =============================================================================
# 2. ESTADÍSTICA DESCRIPTIVA
# =============================================================================

estadisticas_completas <- function(variable, nombre) {
  cat("\n--- ", nombre, " ---\n")
  cat("Media:", round(mean(variable), 3), "\n")
  cat("Mediana:", round(median(variable), 3), "\n")
  cat("Desviación Estándar:", round(sd(variable), 3), "\n")
  cat("Varianza:", round(var(variable), 3), "\n")
  cat("Mínimo:", round(min(variable), 3), "\n")
  cat("Máximo:", round(max(variable), 3), "\n")
  cat("Tamaño de muestra:", length(variable), "\n")
}

# Aplicar a: 
estadisticas_completas(datos$materias, "MATERIAS POR SEMESTRE")
estadisticas_completas(datos$horas_estudio, "HORAS DE ESTUDIO")
estadisticas_completas(datos$carga_academica, "CARGA ACADÉMICA")
#estadisticas_completas(datos$semestre, "SEMESTRE")

# =============================================================================
# 3. GRÁFICOS
# =============================================================================

# Histogramas
par(mfrow=c(2,2))
hist(datos$materias, main="Distribución Materias", xlab="Materias", 
     col="lightblue", breaks=10)
# 2. Histograma de Horas de Estudio
hist(datos$horas_estudio, 
     main = "Distribución de Horas de Estudio Semanal",
     xlab = "Horas de Estudio", 
     ylab = "Frecuencia",
     col = "#74C476", 
     border = "white",
     breaks = seq(min(datos$horas_estudio), max(datos$horas_estudio), length.out = 11),
     las = 1,
     cex.main = 1.2,
     cex.lab = 1.1,
     font.main = 2)
grid(nx = NA, ny = NULL, col = "gray", lty = "dotted")
box()
# 3. Histograma de Carga Académica
hist(datos$carga_academica, 
     main = "Distribución de Carga Académica Percibida",
     xlab = "Nivel de Carga Académica", 
     ylab = "Frecuencia",
     col = "#FC8D59", 
     border = "white",
     breaks = 12,
     las = 1,
     cex.main = 1.2,
     cex.lab = 1.1,
     font.main = 2)
grid(nx = NA, ny = NULL, col = "gray", lty = "dotted")
box()

# Gráfico de dispersión múltiple
plot(datos$materias, datos$horas_estudio, 
     main="Materias vs Horas (tamaño = Carga)",
     xlab="Materias", ylab="Horas de Estudio",
     cex = datos$carga_academica/50,  # Tamaño proporcional a carga
     pch=19, col="red")
abline(lm(datos$horas_estudio ~ datos$materias), col="blue", lwd=2)

par(mfrow=c(1,1))

# Boxplots comparativos de las 3 variables
par(mfrow=c(1,3))
boxplot(datos$materias, main="Materias", col="lightblue", ylab="Cantidad")
boxplot(datos$horas_estudio, main="Horas Estudio", col="lightgreen", ylab="Horas")
boxplot(datos$carga_academica, main="Carga Académica", col="lightcoral", ylab="Carga")

# NUEVOS GRÁFICOS: Análisis por grupos
# Boxplot de horas por carrera
boxplot(datos$horas_estudio ~ datos$carrera, 
        main="Horas de Estudio por Carrera",
        xlab="Carrera", ylab="Horas", 
        col=c("lightblue", "lightgreen", "orange", "pink", "yellow", "cyan"),
        las=3)  # Rotar etiquetas

# Boxplot de carga académica por semestre
# Agrupar semestres para mejor visualización
semestre_grupo <- ifelse(datos$semestre <= 3, "Inicial (1-3)",
                  ifelse(datos$semestre <= 6, "Medio (4-6)", "Avanzado (7+)"))

boxplot(datos$carga_academica ~ semestre_grupo,
        main="Carga Académica por Nivel",
        xlab="Nivel Académico", ylab="Carga",
        col=c("lightcoral", "lightyellow", "lightgreen"))

boxplot(datos$semestre ~ semestre_grupo,
        main="Carga Académica por Nivel",
        xlab="Nivel Académico", ylab="Carga",
        col=c("lightcoral", "lightyellow", "lightgreen"))

tabla_frecuencia <- function(variable, nombre) {
  cat("\n--- Tabla de Frecuencias:", nombre, "---\n")
  
  # Definir intervalos (clases)
  cortes <- pretty(range(variable), n = 6)  
  freq_abs <- table(cut(variable, breaks = cortes, include.lowest = TRUE))
  
  # Calcular frecuencias relativas y acumuladas
  frec_rel <- round(prop.table(freq_abs), 3)
  frec_acum <- cumsum(frec_rel)
  
  # Crear tabla con márgenes
  tabla <- data.frame(
    Intervalo = names(freq_abs),
    Frecuencia = as.vector(freq_abs),
    Frec_Relativa = frec_rel,
    Frec_Acumulada = frec_acum
  )
  
  # Mostrar tabla con bordes
  print(tabla, row.names = TRUE)
}

# Aplicar a cada variable
tabla_frecuencia(datos$materias, "Materias")
tabla_frecuencia(datos$horas_estudio, "Horas de Estudio")
tabla_frecuencia(datos$carga_academica, "Carga Académica")

# =============================================================================
# 4. FUNCIONES DE DENSIDAD
# =============================================================================

# Parámetros para las 3 variables cuantitativas
mu_materias <- mean(datos$materias)
sigma_materias <- sd(datos$materias)

mu_horas <- mean(datos$horas_estudio)
sigma_horas <- sd(datos$horas_estudio)

mu_carga <- mean(datos$carga_academica)
sigma_carga <- sd(datos$carga_academica)

print(paste("MATERIAS: μ =", round(mu_materias,3), ", σ =", round(sigma_materias,3)))
print(paste("HORAS: μ =", round(mu_horas,3), ", σ =", round(sigma_horas,3)))
print(paste("CARGA ACADÉMICA: μ =", round(mu_carga,3), ", σ =", round(sigma_carga,3)))

# Gráficos de densidad normal vs observada
par(mfrow=c(2,2))

# Materias
hist(datos$materias, prob=TRUE, main="Materias vs Normal", col="lightblue", breaks=8)
curve(dnorm(x, mu_materias, sigma_materias), add=TRUE, col="red", lwd=3)
legend("topright", c("Observado", "Normal Teórica"), fill=c("lightblue", "red"))

# Horas
hist(datos$horas_estudio, prob=TRUE, main="Horas vs Normal", col="lightgreen", breaks=10)
curve(dnorm(x, mu_horas, sigma_horas), add=TRUE, col="red", lwd=3)
legend("topright", c("Observado", "Normal Teórica"), fill=c("lightgreen", "red"))

# Carga Académica
hist(datos$carga_academica, prob=TRUE, main="Carga vs Normal", col="lightcoral", breaks=12)
curve(dnorm(x, mu_carga, sigma_carga), add=TRUE, col="red", lwd=3)
legend("topright", c("Observado", "Normal Teórica"), fill=c("lightcoral", "red"))

par(mfrow=c(1,1))

# =============================================================================
# 5. EJERCICIOS REALISTAS Y APLICADOS CON pnorm, dnorm, qnorm
# =============================================================================

# EJERCICIO 1: ¿Qué tan probable es aprobar todas las materias?
print("\n--- EJERCICIO 1: Planificación Académica ---")
cat("PREGUNTA: Si un estudiante dedica al menos 2 horas por materia a la semana,\n")
cat("¿qué probabilidad tiene de estudiar lo suficiente?\n\n")

cat("Queremos saber P(Horas ≥ 2×Materias)\n")
cat("Para un estudiante promedio con", round(mu_materias,1), "materias, necesita ≥", round(2*mu_materias,1), "horas\n\n")

prob_suficientes_horas <- pnorm(2*mu_materias, mu_horas, sigma_horas, lower.tail = FALSE)
cat("RESPUESTA: P(Horas ≥", round(2*mu_materias,1), ") =", round(prob_suficientes_horas, 4), "\n")
cat("INTERPRETACIÓN:", ifelse(prob_suficientes_horas > 0.5, "La mayoría estudia suficiente", "Pocos estudiantes dedican tiempo suficiente"), "\n")

# EJERCICIO 2: Identificar estudiantes en riesgo académico
print("\n--- EJERCICIO 2: Detección de Estudiantes en Riesgo ---")
cat("PREGUNTA: ¿Cuál es la probabilidad de que un estudiante tenga\n")
cat("   una carga académica peligrosamente baja (menos de 30)?\n\n")

cat("EXPLICACIÓN: Carga muy baja puede indicar falta de compromiso o sobrecarga laboral\n")
cat("Usamos pnorm() para calcular P(Carga < 30)\n\n")

prob_riesgo <- pnorm(30, mu_carga, sigma_carga)
cat("RESPUESTA: P(Carga < 30) =", round(prob_riesgo, 4), "\n")
cat("En una clase de 100 estudiantes, esperaríamos", round(prob_riesgo*100), "en riesgo\n")
cat("RECOMENDACIÓN:", ifelse(prob_riesgo > 0.15, "Implementar programa de apoyo", "Riesgo controlado"), "\n")

# EJERCICIO 3: Determinar becas por mérito académico
print("\n--- EJERCICIO 3: Criterios para Becas de Excelencia ---")
cat("PREGUNTA: Si queremos dar becas al 10% de estudiantes más dedicados,\n")
cat("¿cuántas horas de estudio deben tener mínimo?\n\n")

cat("EXPLICACIÓN: Necesitamos el percentil 90 de horas de estudio\n")
cat("Usamos qnorm(0.90) para encontrar el corte\n\n")

horas_beca <- qnorm(0.90, mu_horas, sigma_horas)
cat("RESPUESTA: Mínimo", round(horas_beca, 1), "horas semanales para beca\n")
cat("VERIFICACIÓN: P(Horas >", round(horas_beca,1), ") =", round(pnorm(horas_beca, mu_horas, sigma_horas, lower.tail=FALSE), 3), "\n")

# EJERCICIO 4: Optimización de carga de materias
print("\n--- EJERCICIO 4: ¿Cuántas materias es recomendable tomar? ---")
cat("PREGUNTA: ¿Cuál es la probabilidad de que tomar 7+ materias\n")
cat("   sea demasiado para un estudiante promedio?\n\n")

cat("EXPLICACIÓN: Con 7+ materias, el estudiante promedio necesitaría >14 horas\n")
cat("Pero muchos no tienen tanto tiempo disponible\n\n")

prob_7_materias <- pnorm(6.5, mu_materias, sigma_materias, lower.tail = FALSE)
prob_sobrecarga <- pnorm(14, mu_horas, sigma_horas, lower.tail = FALSE)

cat("P(Tomar ≥7 materias) =", round(prob_7_materias, 4), "\n")
cat("P(Estudiar ≥14 horas) =", round(prob_sobrecarga, 4), "\n")
cat("CONCLUSIÓN: Tomar 7+ materias es", ifelse(prob_7_materias < prob_sobrecarga, "factible", "arriesgado"), "\n")

# EJERCICIO 5: Análisis de densidad para planificación
print("\n--- EJERCICIO 5: ¿Cuándo es más probable encontrar estudiantes estudiando? ---")
cat("PREGUNTA: ¿Cuáles son los rangos de horas de estudio más comunes?\n\n")

cat("EXPLICACIÓN: Usamos dnorm() para ver dónde se concentra la mayoría\n")
cat("El pico de la curva nos dice el comportamiento más típico\n\n")

# Calculamos densidades en puntos clave
dens_5h <- dnorm(5, mu_horas, sigma_horas)
dens_10h <- dnorm(10, mu_horas, sigma_horas)
dens_15h <- dnorm(15, mu_horas, sigma_horas)

cat("Densidad en 5 horas:", round(dens_5h, 4), "\n")
cat("Densidad en 10 horas:", round(dens_10h, 4), "\n")
cat("Densidad en 15 horas:", round(dens_15h, 4), "\n")
cat("MÁXIMA densidad en μ =", round(mu_horas, 1), "horas (comportamiento más típico)\n")

# EJERCICIO 6: Capacidad de aulas y recursos
print("\n--- EJERCICIO 6: Planificación de Infraestructura UCB ---")
cat("PREGUNTA: Si el 25% de estudiantes más cargados necesitan espacios especiales,\n")
cat("   ¿qué nivel de carga académica define este grupo?\n\n")

cat("EXPLICACIÓN: Buscamos el percentil 75 de carga académica\n")
cat("Estos estudiantes necesitan más recursos: computadoras, libros, espacios\n\n")

carga_top25 <- qnorm(0.75, mu_carga, sigma_carga)
cat("RESPUESTA: Carga ≥", round(carga_top25, 1), "define el grupo de alta demanda\n")

# Verificar cuántos estudiantes reales están en este grupo
estudiantes_alta_carga <- sum(datos$carga_academica >= carga_top25)
cat("En nuestra muestra:", estudiantes_alta_carga, "estudiantes necesitan recursos especiales\n")

# EJERCICIO 7: Política de límite de materias
print("\n--- EJERCICIO 7: ¿Debería UCB limitar las materias por semestre? ---")
cat("PREGUNTA: Si limitamos a 6 materias máximo, ¿qué % de estudiantes se vería afectado?\n\n")

cat("EXPLICACIÓN: Calculamos P(Materias > 6) para ver el impacto\n")
cat("También evaluamos si es una medida necesaria para el bienestar estudiantil\n\n")

prob_mas_6_materias <- pnorm(6.5, mu_materias, sigma_materias, lower.tail = FALSE)
estudiantes_afectados <- round(prob_mas_6_materias * 1000)  # En población de 1000

cat("P(Materias > 6) =", round(prob_mas_6_materias, 4), "\n")
cat("En 1000 estudiantes,", estudiantes_afectados, "se verían afectados\n")
cat("RECOMENDACIÓN:", ifelse(prob_mas_6_materias < 0.1, "Límite innecesario", "Límite justificado"), "\n")

# EJERCICIO 8: Comparación entre carreras (usando agrupación)
print("\n--- EJERCICIO 8: ¿Ingeniería de Sistemas es más demandante? ---")
cat("PREGUNTA: ¿Los estudiantes de Ing. Sistemas estudian significativamente más?\n\n")

# Analizar solo Ingeniería de Sistemas
ing_sistemas <- datos[datos$carrera == "Ingeniería de sistemas", ]
mu_ing <- mean(ing_sistemas$horas_estudio)
sigma_ing <- sd(ing_sistemas$horas_estudio)

cat("EXPLICACIÓN: Comparamos la distribución de Ing. Sistemas vs población general\n")
cat("Ing. Sistemas: μ =", round(mu_ing,2), ", σ =", round(sigma_ing,2), "\n")
cat("Población general: μ =", round(mu_horas,2), ", σ =", round(sigma_horas,2), "\n\n")

# Probabilidad de que un estudiante de Ing. Sistemas estudie >12 horas
prob_ing_12h <- pnorm(12, mu_ing, sigma_ing, lower.tail = FALSE)
prob_general_12h <- pnorm(12, mu_horas, sigma_horas, lower.tail = FALSE)

cat("P(Ing.Sistemas >12h) =", round(prob_ing_12h, 4), "\n")
cat("P(General >12h) =", round(prob_general_12h, 4), "\n")
cat("CONCLUSIÓN: Ing. Sistemas es", ifelse(prob_ing_12h > prob_general_12h, "más", "igual de"), "demandante\n")

# EJERCICIO 9: Intervalo de confianza para presupuestos
print("\n--- EJERCICIO 9: Presupuesto para Materiales de Estudio ---")
cat("PREGUNTA: ¿Cuál es el rango esperado de horas de estudio para planificar costos?\n\n")

cat("EXPLICACIÓN: Un IC del 95% nos da el rango donde estará la mayoría\n")
cat("Esto ayuda a estimar costos de bibliotecas, laboratorios, etc.\n\n")

n <- length(datos$horas_estudio)
error_est <- sigma_horas / sqrt(n)
ic95_inf <- mu_horas - qnorm(0.975) * error_est
ic95_sup <- mu_horas + qnorm(0.975) * error_est

cat("IC 95% para horas promedio: [", round(ic95_inf,2), ",", round(ic95_sup,2), "]\n")
cat("INTERPRETACIÓN: El 95% de las medias muestrales estarán en este rango\n")
cat("APLICACIÓN: Presupuestar recursos para", round(ic95_sup,1), "horas máximo por estudiante\n")
