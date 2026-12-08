# TAREA 2 - ANALISIS EXPLORATORIO Y COMUNICACION EN CIENCIA DE DATOS
# Tema: Redes sociales y relaciones personales en estudiantes universitarios
#
# CONTENIDO DEL SCRIPT:
#   1. Lectura y preparacion de la base de datos
#   2. Limpieza: encuestas no validas, datos faltantes y valores atipicos
#   3. Analisis estadistico descriptivo UNIVARIANTE (medidas y graficos)
#   4. Analisis estadistico descriptivo BIVARIANTE (medidas y graficos)

####################################################################################################################################
# 0. LIBRERIAS
####################################################################################################################################
library(readxl)        # lee ficheros Excel
library(dplyr)         # manipula datos
library(ggplot2)       # graficos 
library(naniar)        # estudia los datos faltantes 
library(summarytools)  # tablas de frecuencias con freq() 
library(psych)         # describe(), skew(), kurtosi() 
library(DescTools)     # GoodmanKruskalGamma() y Lambda() 

####################################################################################################################################
# 1. LECTURA Y PREPARACION DE LA BASE DE DATOS
####################################################################################################################################

# 1.1 Lee la hoja "Base de datos"
datos <- read_excel("Base_de_datos_Tarea1_AEYC.xlsx", sheet = "Base de datos")

dim(datos)        # mide las dimensiones del documento Excel: 61 x 24

# 1.2 Renombra las columnas con nombres cortos (mismo orden que el cuestionario y que la hoja "Diccionario" del Excel)
colnames(datos) <- c("marca_temporal", "sexo", "edad", "anios_universidad",
                     "grado", "horas_rrss_dia", "red_mas_usada",
                     "dias_quedada_semana", "confianza_imagen",
                     "conversacion_interrumpida", "personalidad_real",
                     "calidad_relaciones", "rrss_conocer_personas",
                     "iniciar_conversacion", "minutos_respuesta",
                     "frecuencia_publicar", "rrss_cambio_amistad",
                     "importancia_rrss", "impacto_rrss",
                     "amigos_cercanos_rrss", "interacciones_dia",
                     "anios_usando_rrss", "red_mas_cambio",
                     "preocupacion_futuro")

# 1.3 Variables cualitativas ORDINALES: las convertimos en factores ORDENADOS indicando el orden de las categorías
niveles_4 <- c("Nada", "Poco", "Bastante", "Mucho")

datos$confianza_imagen <- factor(datos$confianza_imagen, levels = niveles_4, ordered = TRUE)    #ordered = TRUE, quiere decir que si esta ordenado
datos$personalidad_real <- factor(datos$personalidad_real, levels = niveles_4, ordered = TRUE)
datos$rrss_conocer_personas <- factor(datos$rrss_conocer_personas, levels = niveles_4, ordered = TRUE)
datos$rrss_cambio_amistad <- factor(datos$rrss_cambio_amistad, levels = niveles_4, ordered = TRUE)

datos$conversacion_interrumpida <- factor(datos$conversacion_interrumpida, levels = c("Nunca", "Casi nunca", "A veces", "A menudo", "Muy a menudo"), ordered = TRUE)

datos$iniciar_conversacion <- factor(datos$iniciar_conversacion, levels = c("Más fácil cara a cara", "Igual de fácil", "Algo más fácil por mensaje", "Mucho más fácil por mensaje"), ordered = TRUE)

datos$frecuencia_publicar <- factor(datos$frecuencia_publicar, levels = c("Nunca", "Menos de una vez por semana", "Varias veces por semana", "A diario"), ordered = TRUE)

datos$importancia_rrss <- factor(datos$importancia_rrss, levels = c("Nada importantes", "Poco importantes", "Moderadamente importantes", "Importantes", "Muy importantes"), ordered = TRUE)

datos$impacto_rrss <- factor(datos$impacto_rrss, levels = c("Muy negativo", "Negativo", "Neutral", "Positivo", "Muy positivo"), ordered = TRUE)

datos$preocupacion_futuro <- factor(datos$preocupacion_futuro, levels = c("Nada", "Muy poco", "Poco", "Bastante", "Mucho"), ordered = TRUE)

# COMPROBACION: si alguna etiqueta no coincide con los niveles indicados, R la convierte en NA. Todos estos recuentos deben dar 0.
sum(is.na(datos$confianza_imagen))
sum(is.na(datos$personalidad_real))
sum(is.na(datos$rrss_conocer_personas))
sum(is.na(datos$rrss_cambio_amistad))
sum(is.na(datos$conversacion_interrumpida))
sum(is.na(datos$iniciar_conversacion))
sum(is.na(datos$frecuencia_publicar))
sum(is.na(datos$importancia_rrss))
sum(is.na(datos$impacto_rrss))
sum(is.na(datos$preocupacion_futuro))

#calidad_relaciones es ordinal, pero no la convertimos para dejar como número y poder calcular correlaciones por rangos y tablas ordenadas.

# Al leer el Excel, calidad_relaciones llega como texto ("4", "3"...): la convertimos en número
datos$calidad_relaciones <- as.numeric(datos$calidad_relaciones)
sum(is.na(datos$calidad_relaciones))    # debe dar 0

# 1.4 Variables cualitativas NOMINALES: las convertimos en factores
datos$sexo <- factor(datos$sexo)
datos$grado <- factor(datos$grado)
datos$red_mas_usada <- factor(datos$red_mas_usada)
datos$red_mas_cambio <- factor(datos$red_mas_cambio)

# 1.5 Estructura final de los datos
str(datos)         #Muestra la estructura de la base de datos, indicando el tipo de cada variable (factor, numérica, texto, etc.).
glimpse(datos)     #Muestra un resumen de la base de datos con el tipo de cada variable y algunos valores de ejemplo para comprobar que todo se ha cargado bien.

# Nombres de las variables numéricas: guarda los nombres en una única variable
vars_num <- c("edad", "anios_universidad", "horas_rrss_dia",
              "dias_quedada_semana", "minutos_respuesta",
              "amigos_cercanos_rrss", "interacciones_dia",
              "anios_usando_rrss")


######################################################################################################################################################################
# 2. LIMPIEZA DE LA BASE DE DATOS
######################################################################################################################################################################

# 2.1 DATOS FALTANTES (NA)
n_miss(datos)                  # cuenta el nº total de valores perdidos (NA)
prop_miss(datos)               # calcula la proporción de datos faltantes sobre el total
n_complete(datos)              # cuenta el nº de datos completos (no son NA)
prop_miss_case(datos)          # calcula la proporción de encuestas con algún dato faltante
prop_complete_case(datos)      # calcula la proporción de encuestas completas

miss_var_summary(datos)        # nº y % de NA de cada variable
miss_case_summary(datos)       # nº y % de NA de cada encuesta (de más a menos)

gg_miss_var(datos)             # gráfico de datos faltantes por variable

# Decisión sobre los NA: no se aplica na.omit() a toda la base porque se
# perderían todas las encuestas con algún NA. En cada análisis se usan los
# datos disponibles de las variables implicadas (na.rm = TRUE).
# Solo para comparar resultados (robustez), creamos la base de casos completos:
datos_cc <- datos %>% na.omit
dim(datos_cc)


# 2.2 ENCUESTAS DUPLICADAS
# Marcas temporales distintas (si salen 61, no hay ninguna repetida)
datos %>% distinct(marca_temporal) %>% count()

# Encuestas distintas ignorando la marca temporal (si salen 61, no hay ninguna encuesta con las 23 respuestas idénticas a otra)
datos %>% select(-marca_temporal) %>% distinct() %>% count()

# Encuestas duplicadas (columnas 2 a 24)
datos %>% filter(duplicated(datos[ , 2:24]))


# 2.3 VALORES FUERA DE RANGO E INCOHERENCIAS
# Cada recuento debe dar 0, si no hay problemas.
datos %>% filter(edad < 16 | edad > 100) %>% count()
datos %>% filter(horas_rrss_dia < 0 | horas_rrss_dia > 24) %>% count()
datos %>% filter(dias_quedada_semana < 0 | dias_quedada_semana > 7) %>% count()
datos %>% filter(minutos_respuesta < 0) %>% count()
datos %>% filter(calidad_relaciones < 1 | calidad_relaciones > 5) %>% count()

# Incoherencias entre variables (no se puede llevar mas años usando redes que años de vida ni más años en la universidad que años de vida)
datos %>% filter(anios_usando_rrss > edad) %>% count()
datos %>% filter(anios_universidad >= edad) %>% count()


# 2.4 ENCUESTAS NO VÁLIDAS
# Criterios de exclusión: encuesta duplicada, valores imposibles o respuestas incoherentes.
nrow(datos)     # 61 encuestas válidas

# 2.5 VALORES ATÍPICOS (OUTLIERS)
# Para cada variable numérica listamos las encuestas atípicas y su número.
datos %>%
  filter(edad < quantile(edad, 0.25, na.rm = TRUE) - 1.5 * IQR(edad, na.rm = TRUE) | edad > quantile(edad, 0.75, na.rm = TRUE) + 1.5 * IQR(edad, na.rm = TRUE)) %>%
  select(sexo, edad, anios_universidad, grado)

datos %>%
  filter(anios_universidad < quantile(anios_universidad, 0.25, na.rm = TRUE) - 1.5 * IQR(anios_universidad, na.rm = TRUE) |        #busca los casos atipicos en la edad
           anios_universidad > quantile(anios_universidad, 0.75, na.rm = TRUE) + 1.5 * IQR(anios_universidad, na.rm = TRUE)) %>%
  select(sexo, edad, anios_universidad, grado)    #muestra esos casos atipicos

datos %>%
  filter(horas_rrss_dia < quantile(horas_rrss_dia, 0.25, na.rm = TRUE) - 1.5 * IQR(horas_rrss_dia, na.rm = TRUE) |
           horas_rrss_dia > quantile(horas_rrss_dia, 0.75, na.rm = TRUE) + 1.5 * IQR(horas_rrss_dia, na.rm = TRUE)) %>%
  select(sexo, edad, horas_rrss_dia)

datos %>%
  filter(dias_quedada_semana < quantile(dias_quedada_semana, 0.25, na.rm = TRUE) - 1.5 * IQR(dias_quedada_semana, na.rm = TRUE) |
           dias_quedada_semana > quantile(dias_quedada_semana, 0.75, na.rm = TRUE) + 1.5 * IQR(dias_quedada_semana, na.rm = TRUE)) %>%
  select(sexo, edad, dias_quedada_semana)

datos %>%
  filter(minutos_respuesta < quantile(minutos_respuesta, 0.25, na.rm = TRUE) - 1.5 * IQR(minutos_respuesta, na.rm = TRUE) |
           minutos_respuesta > quantile(minutos_respuesta, 0.75, na.rm = TRUE) + 1.5 * IQR(minutos_respuesta, na.rm = TRUE)) %>%
  select(sexo, edad, minutos_respuesta)

datos %>%
  filter(amigos_cercanos_rrss < quantile(amigos_cercanos_rrss, 0.25, na.rm = TRUE) - 1.5 * IQR(amigos_cercanos_rrss, na.rm = TRUE) |
           amigos_cercanos_rrss > quantile(amigos_cercanos_rrss, 0.75, na.rm = TRUE) + 1.5 * IQR(amigos_cercanos_rrss, na.rm = TRUE)) %>%
  select(sexo, edad, amigos_cercanos_rrss)

datos %>%
  filter(interacciones_dia < quantile(interacciones_dia, 0.25, na.rm = TRUE) - 1.5 * IQR(interacciones_dia, na.rm = TRUE) |
           interacciones_dia > quantile(interacciones_dia, 0.75, na.rm = TRUE) + 1.5 * IQR(interacciones_dia, na.rm = TRUE)) %>%
  select(sexo, edad, interacciones_dia)

datos %>%
  filter(anios_usando_rrss < quantile(anios_usando_rrss, 0.25, na.rm = TRUE) - 1.5 * IQR(anios_usando_rrss, na.rm = TRUE) |
           anios_usando_rrss > quantile(anios_usando_rrss, 0.75, na.rm = TRUE) + 1.5 * IQR(anios_usando_rrss, na.rm = TRUE)) %>%
  select(sexo, edad, anios_usando_rrss)

# NOTA: en anios_universidad casi todos los valores son 1, así que el RIQ es casi 0 y la regla marca como "atípico" cualquier valor distinto de 1,
#      solo 4, 5 y 10 años son realmente llamativos: hay que interpretarlo con criterio.

# DECISIÓN: no se eliminan los atípicos. Son valores posibles, no errores de codificación. Por eso, en el análisis se resume con la mediana y el rango
#          intercuartílico, que son robustos. 
#Comprobamos cuanto cambian la media y la mediana sin los casos más extremos:
mean(datos$edad)
median(datos$edad)
datos %>% filter(edad < 30) %>% summarise(Media = mean(edad), Mediana = median(edad))

mean(datos$minutos_respuesta, na.rm = TRUE)
median(datos$minutos_respuesta, na.rm = TRUE)
datos %>% filter(minutos_respuesta < 100) %>%
  summarise(Media = mean(minutos_respuesta), Mediana = median(minutos_respuesta))


##################################################################################################################
# 3. ANALISIS UNIVARIANTE
##################################################################################################################

# 3.1 MEDIDAS NUMERICAS DE LAS VARIABLES CUANTITATIVAS

# describe(): n, media, desviación tipica, mediana, minimo, maximo, rango, asimetria (skew) y curtosis
descripcion <- describe(datos[vars_num])
descripcion[ , c("n", "mean", "sd", "median", "min", "max", "range",
                 "skew", "kurtosis")]

# Coeficiente de variación de Pearson (en %) = desviación típica / media * 100
data.frame(variable = vars_num, CV_porcentaje = round(descripcion$sd / descripcion$mean * 100, 1))

# resumen de todas las variables numericas
summary(datos[vars_num])

# Rango intercuartílico (RIQ = Q3 - Q1) de cada variable
IQR(datos$edad, na.rm = TRUE)
IQR(datos$anios_universidad, na.rm = TRUE)
IQR(datos$horas_rrss_dia, na.rm = TRUE)
IQR(datos$dias_quedada_semana, na.rm = TRUE)
IQR(datos$minutos_respuesta, na.rm = TRUE)
IQR(datos$amigos_cercanos_rrss, na.rm = TRUE)
IQR(datos$interacciones_dia, na.rm = TRUE)
IQR(datos$anios_usando_rrss, na.rm = TRUE)

# La MODA es el valor que más se repite: se lee en las tablas de frecuencias de los apartados siguientes.
table(datos$dias_quedada_semana)
table(datos$amigos_cercanos_rrss)


# 3.2 PERFIL DE LA MUESTRA   (objetivo 1)
# Variables: sexo, edad, grado o máster, años en la universidad

# Tablas de frecuencias
freq(datos$sexo, report.nas = TRUE)
freq(datos$grado, report.nas = TRUE)
freq(datos$edad, report.nas = TRUE)
freq(datos$anios_universidad, report.nas = TRUE)

# Gráfico de barras en porcentaje: sexo
ggplot(datos, aes(x = sexo)) + geom_bar(aes(y = after_stat(prop), group = 1),
  color = "darkblue", fill = "steelblue") + scale_y_continuous("Porcentaje",
  labels = scales::percent) + xlab("Sexo") + theme_light()

# Gráfico de barras horizontales: grado o máster
ggplot(datos, aes(x = grado)) + geom_bar(color = "darkblue", fill = "steelblue") +
  coord_flip() + xlab("Grado / máster") + ylab("Número de estudiantes") + theme_light()

# Histograma y gráfico de cajas de la edad
ggplot(datos, aes(x = edad)) + geom_histogram(binwidth = 1, color = "darkorange", fill = "orange") +
  xlab("Edad (años)") + ylab("Frecuencia") + theme_light()

ggplot(datos, aes(x = "", y = edad)) + geom_boxplot(fill = "orange", outlier.colour = "red") +
  xlab("") + ylab("Edad (años)") + theme_bw()

# Grafico de barras: años en la universidad
ggplot(datos, aes(x = anios_universidad)) + geom_bar(color = "darkblue", fill = "steelblue") +
  xlab("Años en la universidad") + ylab("Frecuencia") + theme_light()


# 3.3 USO DE LAS REDES SOCIALES   (objetivo 2)
# Variables: horas al dia, red mas utilizada, años de uso, frecuencia de publicacion e interacciones diarias con amigos

# Horas al dia (continua): tabla con intervalos [a, b)
intervalos_horas <- cut(datos$horas_rrss_dia, breaks = seq(0, 6, by = 1), include.lowest = TRUE, right = FALSE)
freq(intervalos_horas, report.nas = TRUE)

freq(datos$red_mas_usada, report.nas = TRUE)
freq(datos$frecuencia_publicar, report.nas = TRUE)
freq(datos$anios_usando_rrss, report.nas = TRUE)
freq(datos$interacciones_dia, report.nas = TRUE)

# Horas al dia: histograma y grafico de cajas
ggplot(datos, aes(x = horas_rrss_dia)) + geom_histogram(breaks = seq(0, 6, by = 1), closed = "left",
  color = "darkorange", fill = "orange") + xlab("Horas al día en redes sociales") + ylab("Frecuencia") + theme_light()

ggplot(datos, aes(x = "", y = horas_rrss_dia)) + geom_boxplot(fill = "orange", outlier.colour = "red") +
  xlab("") + ylab("Horas al día en redes sociales") + theme_bw()

# Red social mas utilizada
ggplot(datos, aes(x = red_mas_usada)) + geom_bar(aes(y = after_stat(prop), group = 1),
  color = "darkblue", fill = "steelblue") + scale_y_continuous("Porcentaje", labels = scales::percent) +
  xlab("Red social más utilizada") + theme_light()

# Frecuencia de publicacion
ggplot(datos, aes(x = frecuencia_publicar)) + geom_bar(aes(y = after_stat(prop), group = 1),
  color = "darkblue", fill = "steelblue") + scale_y_continuous("Porcentaje", labels = scales::percent) +
  xlab("Frecuencia con la que publica contenido") + theme_light() + theme(axis.text.x = element_text(angle = 30, hjust = 1))

# Interacciones diarias con amigos
ggplot(datos, aes(x = interacciones_dia)) + geom_histogram(binwidth = 2.5, color = "darkorange", fill = "orange") +
  xlab("Interacciones diarias con amigos por redes") + ylab("Frecuencia") + theme_light()


# 3.4 COMUNICACIÓN PRESENCIAL VS. POR MENSAJE   (objetivo 3)
# Variables: dias que queda, facilidad para iniciar conversacion, tiempo de respuesta e interrupciones de conversaciones por mirar las redes

freq(datos$dias_quedada_semana, report.nas = TRUE)
freq(datos$iniciar_conversacion, report.nas = TRUE)
freq(datos$conversacion_interrumpida, report.nas = TRUE)

# Minutos de respuesta (continua, muy asimetrica): intervalos de 30 min
intervalos_min <- cut(datos$minutos_respuesta, breaks = seq(0, 270, by = 30),
                      include.lowest = TRUE, right = FALSE)
freq(intervalos_min, report.nas = TRUE)

# Dias que queda con amigos
ggplot(datos, aes(x = dias_quedada_semana)) + geom_bar(color = "darkblue", fill = "steelblue") +
  xlab("Días por semana que queda con amigos") + ylab("Frecuencia") + theme_light()

# Facilidad para iniciar una conversacion
ggplot(datos, aes(x = iniciar_conversacion)) + geom_bar(aes(y = after_stat(prop), group = 1),
           color = "darkblue", fill = "steelblue") + scale_y_continuous("Porcentaje", labels = scales::percent) +
  xlab("Facilidad para iniciar una conversación") + theme_light() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

# Conversaciones presenciales interrumpidas por mirar las redes
ggplot(datos, aes(x = conversacion_interrumpida)) + geom_bar(aes(y = after_stat(prop), group = 1),
           color = "darkblue", fill = "steelblue") + scale_y_continuous("Porcentaje", labels = scales::percent) +
  xlab("Conversación interrumpida por mirar las redes") + theme_light()

# Minutos de respuesta: histograma y grafico de cajas
ggplot(datos, aes(x = minutos_respuesta)) + geom_histogram(breaks = seq(0, 270, by = 30), closed = "left",
                 color = "darkorange", fill = "orange") + xlab("Minutos para responder a un mensaje") + ylab("Frecuencia") + theme_light()

ggplot(datos, aes(x = "", y = minutos_respuesta)) + geom_boxplot(fill = "orange", outlier.colour = "red") +
  xlab("") + ylab("Minutos para responder a un mensaje") + theme_bw()


# 3.5 AUTENTICIDAD DE LO QUE SE MUESTRA EN REDES   (objetivo 4)
# Variables: confianza en la imagen de los demás y personalidad real

freq(datos$confianza_imagen, report.nas = TRUE)
freq(datos$personalidad_real, report.nas = TRUE)

ggplot(datos, aes(x = confianza_imagen)) + geom_bar(aes(y = after_stat(prop), group = 1),
           color = "darkblue", fill = "steelblue") + scale_y_continuous("Porcentaje", labels = scales::percent) +
  xlab("Confianza en la imagen que muestran los demás") + theme_light()

ggplot(datos, aes(x = personalidad_real)) + geom_bar(aes(y = after_stat(prop), group = 1),
           color = "darkblue", fill = "steelblue") + scale_y_continuous("Porcentaje", labels = scales::percent) +
  xlab("Muestra su personalidad real en redes") + theme_light()


# 3.6 PERCEPCIÓN DEL IMPACTO DE LAS REDES EN LAS RELACIONES   (objetivo 5)
# Variables: importancia, impacto, cambio en la forma de hacer amigos, amigos cercanos surgidos en redes y preocupación por el futuro

freq(datos$importancia_rrss, report.nas = TRUE)
freq(datos$impacto_rrss, report.nas = TRUE)
freq(datos$rrss_cambio_amistad, report.nas = TRUE)
freq(datos$rrss_conocer_personas, report.nas = TRUE)
freq(datos$amigos_cercanos_rrss, report.nas = TRUE)
freq(datos$preocupacion_futuro, report.nas = TRUE)
freq(datos$red_mas_cambio, report.nas = TRUE)
freq(datos$calidad_relaciones, report.nas = TRUE)

ggplot(datos, aes(x = importancia_rrss)) + geom_bar(aes(y = after_stat(prop), group = 1),
  color = "darkblue", fill = "steelblue") + scale_y_continuous("Porcentaje", labels = scales::percent) +
  xlab("Importancia de las redes para mantener relaciones") + theme_light() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

ggplot(datos, aes(x = impacto_rrss)) + geom_bar(aes(y = after_stat(prop), group = 1),
  color = "darkblue", fill = "steelblue") + scale_y_continuous("Porcentaje", labels = scales::percent) +
  xlab("Impacto de las redes en las relaciones personales") + theme_light()

ggplot(datos, aes(x = rrss_cambio_amistad)) + geom_bar(aes(y = after_stat(prop), group = 1),
  color = "darkblue", fill = "steelblue") + scale_y_continuous("Porcentaje", labels = scales::percent) +
  xlab("Cambio en la forma de hacer amigos") + theme_light()

ggplot(datos, aes(x = amigos_cercanos_rrss)) + geom_bar(color = "darkblue", fill = "steelblue") +
  xlab("Amigos cercanos conocidos gracias a las redes") + ylab("Frecuencia") + theme_light()

ggplot(datos, aes(x = preocupacion_futuro)) + geom_bar(aes(y = after_stat(prop), group = 1),
  color = "darkblue", fill = "steelblue") + scale_y_continuous("Porcentaje", labels = scales::percent) +
  xlab("Preocupación por relaciones iniciadas por internet") + theme_light()

ggplot(datos, aes(x = red_mas_cambio)) + geom_bar(aes(y = after_stat(prop), group = 1),
  color = "darkblue", fill = "steelblue") + scale_y_continuous("Porcentaje", labels = scales::percent) +
  xlab("Red que más ha cambiado la forma de relacionarse") + theme_light()

ggplot(datos, aes(x = factor(calidad_relaciones))) + geom_bar(aes(y = after_stat(prop), group = 1), color = "darkblue", fill = "steelblue") +
  scale_y_continuous("Porcentaje", labels = scales::percent) +
  xlab("Calidad de las relaciones personales (1 = muy mala, 5 = muy buena)") + theme_light()


#######################################################################################################################################################################
# 4. ANALISIS BIVARIANTE: estudia la relacion entre 2 variables   (objetivo 6)
#  ¿El tiempo en redes se asocia con la calidad de las relaciones y con la frecuencia con la que se queda presencialmente? ¿Hay diferencias entre hombres y mujeres?
#######################################################################################################################################################################


# 4.1 DOS VARIABLES CUANTITATIVAS: horas en redes (variable independiente) y
#     días que se queda con amigos (variable dependiente)

# Diagrama de dispersión
ggplot(datos, aes(x = horas_rrss_dia, y = dias_quedada_semana)) +
  geom_point(color = "blue", size = 3, alpha = 0.5) + xlab("Horas al día en redes sociales") +
  ylab("Días por semana que queda con amigos") + theme_light()

# Covarianza y correlacion ("complete.obs" es para las filas que le falta alguna variable)
cov(datos$horas_rrss_dia, datos$dias_quedada_semana, use = "complete.obs")
cor(datos$horas_rrss_dia, datos$dias_quedada_semana, use = "complete.obs")

# Recta de regresion lineal: días = a + b * horas
fit1 <- lm(dias_quedada_semana ~ horas_rrss_dia, data = datos)
fit1$coefficients
summary(fit1)
summary(fit1)$r.squared      # coeficiente de determinación R2

# Diagrama de dispersion con la recta ajustada a los datos
ggplot(datos, aes(x = horas_rrss_dia, y = dias_quedada_semana)) +
  geom_point(color = "blue", size = 3, alpha = 0.5) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, col = "red") +
  xlab("Horas al día en redes sociales") +
  ylab("Días por semana que queda con amigos") + theme_light()


# 4.2 CORRELACIONES ENTRE VARIABLES NUMERICAS Y ORDINALES (por rangos)

vars_cor <- c("horas_rrss_dia", "dias_quedada_semana", "calidad_relaciones",
              "minutos_respuesta", "amigos_cercanos_rrss", "interacciones_dia")

# Pearson (para comparar)
round(cor(datos[vars_cor], use = "pairwise.complete.obs", method = "pearson"), 2)

# Gráfico: horas en redes e interacciones diarias con amigos

ggplot(datos, aes(x = horas_rrss_dia, y = interacciones_dia)) +
  geom_point(color = "blue", alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  xlab("Horas al día en redes sociales") +
  ylab("Interacciones diarias con amigos") +
  theme_light()

# 4.3 HORAS EN REDES vs CALIDAD DE LAS RELACIONES

# Horas segun el nivel de calidad (descriptivos por grupo)
datos %>%
  group_by(calidad_relaciones) %>%
  summarise(n = n(),
            media = mean(horas_rrss_dia, na.rm = TRUE),
            mediana = median(horas_rrss_dia, na.rm = TRUE),
            sd = sd(horas_rrss_dia, na.rm = TRUE))

# Grafico de cajas de las horas para cada nivel de calidad
ggplot(datos, aes(x = factor(calidad_relaciones), y = horas_rrss_dia)) +
  geom_boxplot(fill = "orange", outlier.colour = "red") +
  xlab("Calidad de las relaciones (1 = muy mala, 5 = muy buena)") +
  ylab("Horas al día en redes sociales") + theme_bw()

# Para construir tablas de contingencia agrupamos las horas en 3 categorías
datos$horas_cat <- cut(datos$horas_rrss_dia, breaks = c(0, 2, 4, 6),
                       right = FALSE, ordered_result = TRUE,
                       labels = c("Menos de 2 h", "De 2 a menos de 4 h", "4 h o más"))
freq(datos$horas_cat, report.nas = TRUE)

# Tabla de contingencia: frecuencias absolutas con marginales
tabla_hc <- table(datos$horas_cat, datos$calidad_relaciones)
tabla_hc 
addmargins(tabla_hc)   #añadir los totales a la tabla

# Frecuencias relativas conjuntas y distribución de la calidad condicionada a las horas (% por filas)
prop.table(tabla_hc)
round(prop.table(tabla_hc, margin = 1) * 100, 1)

# Grafico de barras apiladas en porcentaje
tabla_hc_graf <- data.frame(tabla_hc)

ggplot(tabla_hc_graf, aes(x = Var1, y = Freq, fill = Var2)) +
  geom_bar(stat = "identity", position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  xlab("Horas al día en redes sociales") + ylab("Porcentaje") +
  ggtitle("Calidad de las relaciones según el tiempo en redes") +
  labs(fill = "Calidad (1-5)") + theme_minimal()

# MEDIDAS DE ASOCIACION
# Coeficiente Gamma de Goodman y Kruskal (dos variables ordinales; -1 a 1)
GoodmanKruskalGamma(tabla_hc)

# Reducción proporcional del error (Lambda): ¿mejora la prediccion de la calidad si conocemos las horas?
Lambda(tabla_hc, direction = "column")

# V de Cramer: sqrt(chi2 / (n * min(filas-1, columnas-1))); 0 = independencia (solo se usa como medida descriptiva)
chi_hc <- chisq.test(tabla_hc)
n_hc <- sum(tabla_hc)
k_hc <- min(nrow(tabla_hc) - 1, ncol(tabla_hc) - 1)
v_cramer_hc <- sqrt(chi_hc$statistic / (n_hc * k_hc))
v_cramer_hc


# 4.4 DIFERENCIAS ENTRE HOMBRES Y MUJERES
# Resumen numerico por sexo
datos %>%
  group_by(sexo) %>%
  summarise(n = n(),
            horas_media = mean(horas_rrss_dia, na.rm = TRUE),
            horas_mediana = median(horas_rrss_dia, na.rm = TRUE),
            dias_media = mean(dias_quedada_semana, na.rm = TRUE),
            dias_mediana = median(dias_quedada_semana, na.rm = TRUE),
            calidad_media = mean(calidad_relaciones, na.rm = TRUE),
            calidad_mediana = median(calidad_relaciones, na.rm = TRUE),
            respuesta_mediana = median(minutos_respuesta, na.rm = TRUE),
            amigos_rrss_mediana = median(amigos_cercanos_rrss, na.rm = TRUE))

# Graficos de cajas por sexo
ggplot(datos, aes(x = sexo, y = horas_rrss_dia)) +
  geom_boxplot(fill = "orange", outlier.colour = "red") +
  xlab("Sexo") + ylab("Horas al día en redes sociales") + theme_bw()

ggplot(datos, aes(x = sexo, y = dias_quedada_semana)) +
  geom_boxplot(fill = "orange", outlier.colour = "red") +
  xlab("Sexo") + ylab("Días por semana que queda con amigos") + theme_bw()

# Sexo (nominal) vs calidad de las relaciones (ordinal)
tabla_sc <- table(datos$sexo, datos$calidad_relaciones)
addmargins(tabla_sc)
round(prop.table(tabla_sc, margin = 1) * 100, 1)

tabla_sc_graf <- data.frame(tabla_sc)

ggplot(tabla_sc_graf, aes(x = Var1, y = Freq, fill = Var2)) +
  geom_bar(stat = "identity", position = "fill") + scale_y_continuous(labels = scales::percent) +
  xlab("Sexo") + ylab("Porcentaje") + ggtitle("Calidad de las relaciones según el sexo") +
  labs(fill = "Calidad (1-5)") + theme_minimal()

Lambda(tabla_sc, direction = "column")

chi_sc <- chisq.test(tabla_sc)
n_sc <- sum(tabla_sc)
k_sc <- min(nrow(tabla_sc) - 1, ncol(tabla_sc) - 1)
v_cramer_sc <- sqrt(chi_sc$statistic / (n_sc * k_sc))
v_cramer_sc

# Sexo vs horas en redes (categorizadas)
tabla_sh <- table(datos$sexo, datos$horas_cat)
addmargins(tabla_sh)
round(prop.table(tabla_sh, margin = 1) * 100, 1)

chi_sh <- chisq.test(tabla_sh)
n_sh <- sum(tabla_sh)
k_sh <- min(nrow(tabla_sh) - 1, ncol(tabla_sh) - 1)
v_cramer_sh <- sqrt(chi_sh$statistic / (n_sh * k_sh))
v_cramer_sh


# 4.5 DOS VARIABLES ORDINALES: importancia vs impacto de las redes   (objetivo 5)
tabla_ii <- table(datos$importancia_rrss, datos$impacto_rrss)
addmargins(tabla_ii)
round(prop.table(tabla_ii, margin = 1) * 100, 1)

GoodmanKruskalGamma(tabla_ii)

chi_ii <- chisq.test(tabla_ii)
n_ii <- sum(tabla_ii)
k_ii <- min(nrow(tabla_ii) - 1, ncol(tabla_ii) - 1)
v_cramer_ii <- sqrt(chi_ii$statistic / (n_ii * k_ii))
v_cramer_ii