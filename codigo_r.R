
options(scipen = 999)
#install.packages("dplyr")
#install.packages("stringr")
#install.packages("ggplot2")
library('dplyr')
library("stringr")
library("ggplot2")

archivo_2016 = read.csv(file.path("~/Documents/Apuntes/Mineria/Prueba2/2016"),sep=",")
archivo_2017 = read.csv(file.path("~/Documents/Apuntes/Mineria/Prueba2/2017"),sep=",")
archivo_2018 = read.csv(file.path("~/Documents/Apuntes/Mineria/Prueba2/2018"),sep=",") 
archivo_2019 = read.csv(file.path("~/Documents/Apuntes/Mineria/Prueba2/2019"),sep=",") 
archivo_2020 = read.csv(file.path("~/Documents/Apuntes/Mineria/Prueba2/2020"),sep=",") 
archivo_2021 = read.csv(file.path("~/Documents/Apuntes/Mineria/Prueba2/2021"),sep=",") 
archivo_2022 = read.csv(file.path("~/Documents/Apuntes/Mineria/Prueba2/2022"),sep=",") 
archivo_2023 = read.csv(file.path("~/Documents/Apuntes/Mineria/Prueba2/2023"),sep=",") 
archivo_2024 = read.csv(file.path("~/Documents/Apuntes/Mineria/Prueba2/2024"),sep=",")
archivo_2025 = read.csv(file.path("~/Documents/Apuntes/Mineria/Prueba2/precio_mayorista_fruta-hortaliza_2025(1).csv"),sep=",")

columnas_viejas_2016 = names(archivo_2016)
columnas_viejas_2017 = names(archivo_2017)
columnas_viejas_2018 = names(archivo_2018)
columnas_viejas_2019 = names(archivo_2019)
columnas_viejas_2020 = names(archivo_2020)
columnas_viejas_2021 = names(archivo_2021)
columnas_viejas_2022 = names(archivo_2022)
columnas_viejas_2023 = names(archivo_2023)
columnas_viejas_2024 = names(archivo_2024)
columnas_viejas_2025 = names(archivo_2025)
# 
normalizar_nombres_columnas <- function(datos) {
  
  # 1. Convertir a minúsculas
  nuevos <- tolower(names(datos))
  
  # 2. Reemplazar puntos y espacios por _
  nuevos <- str_replace_all(nuevos, "\\.+", "_")
  nuevos <- str_replace_all(nuevos, " ", "_")
  
  # 3. Eliminar acentos
  nuevos <- iconv(nuevos, from = "UTF-8", to = "ASCII//TRANSLIT")
  
  # 4. Asignar nombres normalizados
  names(datos) <- nuevos
  
  # 5. Unificar columna de precio promedio
  if ("precio_promedio_ponderado" %in% names(datos)) {
    datos <- datos %>% rename(precio_promedio = precio_promedio_ponderado)
  }
  
  return(datos)
}

convertir_a_entero <- function(x) {
  
  x <- as.character(x)        # convierte factores o lo que sea a texto
  x <- trimws(x)              # elimina espacios invisibles
  x <- str_replace_all(x, ",", ".")
  x <- suppressWarnings(as.numeric(x))
  x <- as.integer(x)          # elimina decimales sin redondear
  
  return(x)
}

#Limpieza de columnas
archivo_2016_columna <- normalizar_nombres_columnas(archivo_2016)
archivo_2017_columna <- normalizar_nombres_columnas(archivo_2017)
archivo_2018_columna <- normalizar_nombres_columnas(archivo_2018)
archivo_2019_columna <- normalizar_nombres_columnas(archivo_2019)
archivo_2020_columna <- normalizar_nombres_columnas(archivo_2020)
archivo_2021_columna <- normalizar_nombres_columnas(archivo_2021)
archivo_2022_columna <- normalizar_nombres_columnas(archivo_2022)
archivo_2023_columna <- normalizar_nombres_columnas(archivo_2023)
archivo_2024_columna <- normalizar_nombres_columnas(archivo_2024)
archivo_2025_columna <- normalizar_nombres_columnas(archivo_2025)


columnas_nuevas_2016 = names(archivo_2016_columna)
print(columnas_nuevas_2016)
head(archivo_2016$precio_promedio)
View(archivo_2016_columna)
names(archivo_2016_columna)
head(archivo_2016_columna$precio_promedio)
str(archivo_2016_columna$precio_promedio)
archivo_2016_columna$precio_minimo   <- convertir_a_entero(archivo_2016_columna$precio_minimo)
archivo_2016_columna$precio_maximo   <- convertir_a_entero(archivo_2016_columna$precio_maximo)
archivo_2016_columna$precio_promedio <- convertir_a_entero(archivo_2016_columna$precio_promedio)

archivo_2017_columna$precio_minimo   <- convertir_a_entero(archivo_2017_columna$precio_minimo)
archivo_2017_columna$precio_maximo   <- convertir_a_entero(archivo_2017_columna$precio_maximo)
archivo_2017_columna$precio_promedio <- convertir_a_entero(archivo_2017_columna$precio_promedio)

archivo_2018_columna$precio_minimo   <- convertir_a_entero(archivo_2018_columna$precio_minimo)
archivo_2018_columna$precio_maximo   <- convertir_a_entero(archivo_2018_columna$precio_maximo)
archivo_2018_columna$precio_promedio <- convertir_a_entero(archivo_2018_columna$precio_promedio)

archivo_2019_columna$precio_minimo   <- convertir_a_entero(archivo_2019_columna$precio_minimo)
archivo_2019_columna$precio_maximo   <- convertir_a_entero(archivo_2019_columna$precio_maximo)
archivo_2019_columna$precio_promedio <- convertir_a_entero(archivo_2019_columna$precio_promedio)

archivo_2020_columna$precio_minimo   <- convertir_a_entero(archivo_2020_columna$precio_minimo)
archivo_2020_columna$precio_maximo   <- convertir_a_entero(archivo_2020_columna$precio_maximo)
archivo_2020_columna$precio_promedio <- convertir_a_entero(archivo_2020_columna$precio_promedio)

archivo_2021_columna$precio_minimo   <- convertir_a_entero(archivo_2021_columna$precio_minimo)
archivo_2021_columna$precio_maximo   <- convertir_a_entero(archivo_2021_columna$precio_maximo)
archivo_2021_columna$precio_promedio <- convertir_a_entero(archivo_2021_columna$precio_promedio)

archivo_2022_columna$precio_minimo   <- convertir_a_entero(archivo_2022_columna$precio_minimo)
archivo_2022_columna$precio_maximo   <- convertir_a_entero(archivo_2022_columna$precio_maximo)
archivo_2022_columna$precio_promedio <- convertir_a_entero(archivo_2022_columna$precio_promedio)

archivo_2023_columna$precio_minimo   <- convertir_a_entero(archivo_2023_columna$precio_minimo)
archivo_2023_columna$precio_maximo   <- convertir_a_entero(archivo_2023_columna$precio_maximo)
archivo_2023_columna$precio_promedio <- convertir_a_entero(archivo_2023_columna$precio_promedio)

archivo_2024_columna$precio_minimo   <- convertir_a_entero(archivo_2024_columna$precio_minimo)
archivo_2024_columna$precio_maximo   <- convertir_a_entero(archivo_2024_columna$precio_maximo)
archivo_2024_columna$precio_promedio <- convertir_a_entero(archivo_2024_columna$precio_promedio)

archivo_2025_columna$precio_minimo   <- convertir_a_entero(archivo_2025_columna$precio_minimo)
archivo_2025_columna$precio_maximo   <- convertir_a_entero(archivo_2025_columna$precio_maximo)
archivo_2025_columna$precio_promedio <- convertir_a_entero(archivo_2025_columna$precio_promedio)

archivo_2016_columna$fecha <- as.Date(archivo_2016_columna$fecha, "%Y-%m-%d")
archivo_2017_columna$fecha <- as.Date(archivo_2017_columna$fecha, "%Y-%m-%d")
archivo_2018_columna$fecha <- as.Date(archivo_2018_columna$fecha, "%Y-%m-%d")
archivo_2019_columna$fecha <- as.Date(archivo_2019_columna$fecha, "%Y-%m-%d")
archivo_2020_columna$fecha <- as.Date(archivo_2020_columna$fecha, "%Y-%m-%d")
archivo_2021_columna$fecha <- as.Date(archivo_2021_columna$fecha, "%Y-%m-%d")
archivo_2022_columna$fecha <- as.Date(archivo_2022_columna$fecha, "%Y-%m-%d")
archivo_2023_columna$fecha <- as.Date(archivo_2023_columna$fecha, "%Y-%m-%d")
archivo_2024_columna$fecha <- as.Date(archivo_2024_columna$fecha, "%Y-%m-%d")
archivo_2025_columna$fecha <- as.Date(archivo_2025_columna$fecha, "%Y-%m-%d")

archivo_2016_columna$año <- format(archivo_2016_columna$fecha, "%Y")
archivo_2016_columna$mes  <- format(archivo_2016_columna$fecha, "%m")
archivo_2016_columna$dia  <- format(archivo_2016_columna$fecha, "%d")

archivo_2017_columna$año <- format(archivo_2017_columna$fecha, "%Y")
archivo_2017_columna$mes  <- format(archivo_2017_columna$fecha, "%m")
archivo_2017_columna$dia  <- format(archivo_2017_columna$fecha, "%d")

archivo_2018_columna$año <- format(archivo_2018_columna$fecha, "%Y")
archivo_2018_columna$mes  <- format(archivo_2018_columna$fecha, "%m")
archivo_2018_columna$dia  <- format(archivo_2018_columna$fecha, "%d")

archivo_2019_columna$año <- format(archivo_2019_columna$fecha, "%Y")
archivo_2019_columna$mes  <- format(archivo_2019_columna$fecha, "%m")
archivo_2019_columna$dia  <- format(archivo_2019_columna$fecha, "%d")

archivo_2020_columna$año <- format(archivo_2020_columna$fecha, "%Y")
archivo_2020_columna$mes  <- format(archivo_2020_columna$fecha, "%m")
archivo_2020_columna$dia  <- format(archivo_2020_columna$fecha, "%d")

archivo_2021_columna$año <- format(archivo_2021_columna$fecha, "%Y")
archivo_2021_columna$mes  <- format(archivo_2021_columna$fecha, "%m")
archivo_2021_columna$dia  <- format(archivo_2021_columna$fecha, "%d")

archivo_2022_columna$año <- format(archivo_2022_columna$fecha, "%Y")
archivo_2022_columna$mes  <- format(archivo_2022_columna$fecha, "%m")
archivo_2022_columna$dia  <- format(archivo_2022_columna$fecha, "%d")

archivo_2023_columna$año <- format(archivo_2023_columna$fecha, "%Y")
archivo_2023_columna$mes  <- format(archivo_2023_columna$fecha, "%m")
archivo_2023_columna$dia  <- format(archivo_2023_columna$fecha, "%d")

archivo_2024_columna$año <- format(archivo_2024_columna$fecha, "%Y")
archivo_2024_columna$mes  <- format(archivo_2024_columna$fecha, "%m")
archivo_2024_columna$dia  <- format(archivo_2024_columna$fecha, "%d")

archivo_2025_columna$año <- format(archivo_2025_columna$fecha, "%Y")
archivo_2025_columna$mes  <- format(archivo_2025_columna$fecha, "%m")
archivo_2025_columna$dia  <- format(archivo_2025_columna$fecha, "%d")

unique(archivo_2016_columna$origen)
unique(archivo_2017_columna$origen)
unique(archivo_2018_columna$origen)
unique(archivo_2019_columna$origen)
unique(archivo_2020_columna$origen)
unique(archivo_2021_columna$origen)
unique(archivo_2022_columna$origen)
unique(archivo_2023_columna$origen)
unique(archivo_2024_columna$origen)
unique(archivo_2025_columna$origen)

lista_archivos <- list(
  archivo_2016_columna,
  archivo_2017_columna,
  archivo_2018_columna,
  archivo_2019_columna,
  archivo_2020_columna,
  archivo_2021_columna,
  archivo_2022_columna,
  archivo_2023_columna,
  archivo_2024_columna,
  archivo_2025_columna
)

datos_completos <- bind_rows(lista_archivos) # AL juntarse todos los archivos en uno
#permite ahorrar espacio. Para esto se realizo las normalizaciones previas.

claves_nacional <- c(
  "Región", "Provincia", "Comuna", "Valle", "Llanquihue", "Illapel",
  "Longotoma", "La Ligua", "Cabildo", "Coquimbo", "Chillán", "Paine",
  "Pan de Azúcar", "Calera", "Temuco", "Osorno", "Angol", "Limache" , "Llay Llay",
  "Hijuelas", "Centro-Norte" , "Carahue" , "Ovalle-Copiapó", "La Cruz", "Chimbarongo",
  "Quillón", "Chile Chico" , "Centro-norte"
)#Todos los nombres que deberian de ser nacionales.

# Detección automática de países a partir de valores únicos
valores_unicos <- unique(datos_completos$origen)

# Un origen es país si NO contiene ninguna palabra clave local
posibles_paises <- valores_unicos[!str_detect(valores_unicos, paste(claves_nacional, collapse = "|"))]

# Pero descartamos strings que claramente no son países
posibles_paises <- posibles_paises[!str_detect(posibles_paises, "Importad|Unidades|kilos|caja|saco|malla")]



# Creamos clasificación final
datos_completos <- datos_completos %>%
  mutate(
    tipo_de_origen = case_when(
      str_detect(origen, "Importad") ~ "extranjero",
      origen %in% posibles_paises ~ "extranjero",
      TRUE ~ "nacional"
    )
  )

#No se como hacer para que se aplique como columna en datos_completos. La teoria correcta
#creo del ejercicio es que la variacion anual es la misma y se repite en todos los productos. Entonces por ejemplo
#todas las instancias de manzana del año 2017 (hay como miles) tienen el mismo valor de variacion anual.

tabla_variacion_anual <- datos_completos %>%
  group_by(producto, año) %>%
  summarise(precio_promedio_anual = mean(precio_promedio, na.rm = TRUE)) %>%
  arrange(producto, año) %>%
  mutate(variacion_anual = (precio_promedio_anual - lag(precio_promedio_anual)) / 
           lag(precio_promedio_anual) * 100) %>%
  ungroup()
unique(datos_completos$producto)


frutas <- c(
  "Arándano (blue)", "Breva", "Cereza", "Chirimoya", "Ciruela",
  "Coco", "Damasco", "Durazno", "Frambuesa", "Frutilla",
  "Granada", "Guayaba", "Higo", "Kiwi", "Limón", "Mandarina",
  "Mango", "Manzana", "Maracuyá", "Melón", "Membrillo",
  "Mora", "Naranja", "Nectarín", "Níspero", "Palta",
  "Papaya", "Pera", "Pera asiática", "Piña", "Plátano",
  "Pomelo", "Sandia", "Tumbo", "Tuna", "Uva"
)

tuberculos <- c(
  "Papa", "Camote"
)

hortalizas <- c(
  "Acelga", "Achicoria", "Ajo", "Ají", "Albahaca", "Alcachofa",
  "Apio", "Arveja Verde", "Berenjena", "Betarraga", "Bruselas (repollito)",
  "Brócoli", "Caigua", "Cebolla", "Cebollín", "Cebollín baby",
  "Choclo", "Ciboulette", "Cilantro", "Espinaca", "Espárragos",
  "Haba", "Jengibre", "Lechuga", "Locoto", "Orégano",
  "Pepino dulce", "Pepino ensalada", "Perejil", "Pimiento",
  "Poroto granado", "Poroto verde", "Puerro", "Rabanito",
  "Ramas de apio", "Repollo", "Rábano", "Tomate",
  "Zanahoria", "Zapallo", "Zapallo italiano", "Corazón de apio"
)
#Nunca supe que la Papa era algo distinto a las frutas vs hortalizas.

datos_completos <- datos_completos %>%
  mutate(
    categoria_producto = case_when(
      producto %in% frutas ~ "Fruta",
      producto %in% tuberculos ~ "Tubérculo",
      producto %in% hortalizas ~ "Hortaliza",
      TRUE ~ "Otro"
    )
  )

datos_completos <- datos_completos %>%
  mutate(
    rango_precio = case_when(
      precio_promedio < 1000 ~ "1. Muy Bajo, menos de 1000 pesos",
      precio_promedio >= 1000 & precio_promedio < 3000 ~ "2. Bajo entre 1000 y 2999 pesos",
      precio_promedio >= 3000 & precio_promedio < 6000 ~ "3. Medio entre 3000-5999 pesos",
      precio_promedio >= 6000 & precio_promedio < 10000 ~ "4. Alto entre 6000-9999 pesos",
      precio_promedio >= 10000 ~ "5. Muy alto 10.000 pesos",
    )
  ) # Espero haber interpretad 'asignar rango' de forma correcta si no esto va a estar malo

table(datos_completos$categoria_producto)

colSums(is.na(datos_completos))

datos_completos <- datos_completos %>%
  mutate(across(
    .cols = where(is.numeric),
    .fns  = ~ ifelse(is.na(.), 0, .)
  ))

unique(datos_completos$unidad_de_comercializacion) 
#AQui es donde me doy cuenta que dejar esto a ultima hora fue una pesima idea.

# Función para extraer kilos sin dejar trazas ------------------------------
extraer_kilos <- function(unidad) {
  
  u <- tolower(unidad)
  
  # Caso 1: kilos directos ("10 kilos", "2,5 kilos")
  if (str_detect(u, "kilo")) {
    num <- str_extract(u, "\\d+[\\.,]?\\d*")
    num <- str_replace(num, ",", ".")       
    return(as.numeric(num))
  }
  
  # Caso 2: rangos ("1 a 1,5 kilos")
  if (str_detect(u, " a ")) {
    nums <- str_extract_all(u, "\\d+[\\.,]?\\d*")[[1]]
    nums <- str_replace(nums, ",", ".")    
    if (length(nums) >= 2) return(mean(nums))
  }
  
  # Caso 3: canastillos + gramos ("12 canastillos 125 gramos")
  if (str_detect(u, "gramos")) {
    cantidad <- str_extract(u, "\\d+")
    gramos   <- str_extract(u, "\\d+(?= gramos)")
    return((as.numeric(cantidad) * as.numeric(gramos)) / 1000)
  }
  
  # Caso 4: unidades sin peso
  if (str_detect(u, "unidad|paquete|docena|cien|matas")) {
    return(NA_real_)
  }
  
  return(NA_real_)
} #Esto sirve para poder asignar un estandar necesario si es que se desea evaluar
#un precio estandar de mercancia independiente de que forma haya sido entrado a la base de datos
#Lamentablmente esta belleza no funciona si no especifica en alguna parte algun numero con el que trabajar 


datos_completos <- datos_completos %>%
  mutate(
    precio_unitario_kg = {
      kilos_temp <- sapply(unidad_de_comercializacion, extraer_kilos)
      ifelse(!is.na(kilos_temp) & kilos_temp > 0,
             precio_minimo / kilos_temp,
             NA)
    }
  ) # Aplicar la funcion a los datos completos y determinar que pasa si no se cumple ninguno de los criterios. (NA)

datos_completos <- datos_completos %>%
  mutate(across(
    .cols = where(is.numeric),
    .fns  = ~ ifelse(is.na(.), 0, .)
  ))

datos_completos <- datos_completos %>%
  mutate(
    unidad_de_comercializacion = unidad_de_comercializacion %>% 
      str_replace("^\\$/", "") %>%      # elimina el simbolo $/ al inicio
      str_replace("^\\$", "")  %>%      # elimina un $ inicial (si existiera)
      str_trim() %>%                    # elimina espacios en los extremos
      str_squish()                      # elimina espacios dobles
  ) #Limpiar la categoria de unidad de comercializacion

araucania <- datos_completos %>%
  filter(
    region == "Región de La Araucanía",
    !is.na(tipo_de_origen),
    !is.na(precio_promedio),
    !is.na(precio_minimo),
    !is.na(precio_maximo)
  ) %>%
  select(
    año,
    producto,
    region,
    tipo_de_origen,
    precio_promedio,
    precio_minimo,
    precio_maximo
  ) #Decidi utilizar la region de la Araucania para el analisis profundo
productos_nacionales_extranjeros <- araucania %>%
  group_by(producto) %>%
  summarise(origenes = n_distinct(tipo_de_origen)) %>%
  filter(origenes == 2) %>%     
  pull(producto)

araucania_pareado <- araucania %>%
  filter(producto %in% productos_nacionales_extranjeros)


araucania_pareado %>%
  count(tipo_de_origen)

cantidad_anual <- araucania_pareado %>%
  group_by(año, tipo_de_origen) %>%
  summarise(cantidad = n(), .groups = "drop")

cantidad_producto <- araucania_pareado %>%
  group_by(producto, tipo_de_origen) %>%
  summarise(cantidad = n(), .groups = "drop")

table(araucania_pareado$tipo_de_origen)


ggplot(cantidad_anual, aes(x = año, y = cantidad, fill = tipo_de_origen)) +
  geom_col(position = "dodge") +
  labs(title = "Cantidad de registros por origen - Región de La Araucanía",
       x = "Año",
       y = "Cantidad de observaciones",
       fill = "Origen") +
  theme_minimal()

ggplot(cantidad_producto, aes(x = reorder(producto, cantidad), 
                              y = cantidad, 
                              fill = tipo_de_origen)) +
  geom_col(position = "dodge") +
  coord_flip() +  # Para que sea legible
  labs(title = "Cantidad de registros por producto y origen\nRegión de La Araucanía",
       x = "Producto",
       y = "Cantidad de observaciones",
       fill = "Origen") +
  theme_minimal()





# Tabla de frecuencia cruzada: Categoría vs Origen
tabla_categoria_origen <- datos_completos %>%
  group_by(categoria_producto, tipo_de_origen) %>%
  summarise(
    n = n(),
    porcentaje = round(n / nrow(datos_completos) * 100, 2),
    .groups = "drop"
  )

print(tabla_categoria_origen)

# Gráfico de barras apiladas
ggplot(tabla_categoria_origen, aes(x = categoria_producto, y = n, fill = tipo_de_origen)) +
  geom_bar(stat = "identity", position = "fill") +
  labs(title = "Proporción de Origen por Categoría de Producto",
       x = "Categoría",
       y = "Proporción",
       fill = "Origen") +
  scale_y_continuous(labels = scales::percent) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

variabilidad_region <- datos_completos %>%
  group_by(region, tipo_de_origen) %>%
  summarise(
    cv = sd(precio_promedio, na.rm = TRUE) / mean(precio_promedio, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(!is.na(cv))

# Gráfico de coeficiente de variación
ggplot(variabilidad_region, aes(x = region, y = cv, color = tipo_de_origen, group = tipo_de_origen)) +
  geom_point(size = 3) +
  geom_line(size = 0.8, alpha = 0.6) +  # Línea que conecta puntos del mismo origen
  labs(title = "Variabilidad Relativa de Precios por Región y Origen",
       x = "Región",
       y = "Coeficiente de Variación",
       color = "Origen") +
  scale_y_continuous(labels = scales::comma_format(big.mark = ".", decimal.mark = ",")) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5),
    legend.position = "bottom",
    plot.title = element_text(hjust = 0.5, face = "bold")
  )

araucania_conteos <- datos_completos %>%
  filter(region == "Región de La Araucanía") %>%
  group_by(año, tipo_de_origen) %>%
  summarise(
    cantidad_registros = n(),
    .groups = "drop"
  ) %>%
  arrange(año, tipo_de_origen)

araucania_conteos$año_numeric <- as.numeric(araucania_conteos$año)

ggplot(araucania_conteos, aes(x = año_numeric, y = cantidad_registros, 
                              color = tipo_de_origen, fill = tipo_de_origen)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = TRUE, alpha = 0.2) +
  labs(
    title = "Regresión Lineal: Productos en La Araucanía por Origen",
    x = "Año",
    y = "Cantidad de Registros",
    color = "Origen",
    fill = "Origen"
  ) +
  scale_x_continuous(breaks = 2016:2025) +
  scale_color_manual(values = c("nacional" = "red", "extranjero" = "pink")) +
  scale_fill_manual(values = c("nacional" = "red", "extranjero" = "pink")) +
  theme_minimal()
# 10 graficos 
#Proporcion de presencia del mercado de los productos de nacionalidad extranjeros vs nacionales Grafico 1
ggplot(araucania_conteos, aes(x = año, y = cantidad_registros, color = tipo_de_origen)) +
  geom_line(size = 1.5) +
  geom_point(size = 3) +
  labs(title = "Evolución Anual de Productos en La Araucanía",
       subtitle = "Serie temporal 2016-2025: Nacional vs Extranjero",
       x = "Año", y = "Cantidad de Producto") +
  theme_minimal()

ggplot(araucania_conteos, aes(x = año, y = cantidad_registros, fill = tipo_de_origen)) +
  geom_bar(stat = "identity", position = "fill") +
  labs(title = "Proporción Nacional/Extranjero por Año",
       subtitle = "Porcentaje del total anual en La Araucanía",
       x = "Año", y = "Proporción") +
  scale_y_continuous(labels = scales::percent)

#Grafico de torta de los productos nacionales y extranjeros totales. Grafico 3
total_periodo <- araucania_conteos %>%
  group_by(tipo_de_origen) %>%
  summarise(total = sum(cantidad_registros))

ggplot(total_periodo, aes(x = "", y = total, fill = tipo_de_origen)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y") +
  labs(title = "Distribución Total 2016-2025",
       subtitle = "La Araucanía: Nacional vs Extranjero")

#Los top 10 productos nacionales de la Araucania. Grafico 3
top_nacionales <- datos_completos %>%
  filter(region == "Región de La Araucanía", tipo_de_origen == "nacional") %>%
  count(producto, sort = TRUE) %>%
  head(10)

ggplot(top_nacionales, aes(x = reorder(producto, n), y = n)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "Top 10 Productos Nacionales en La Araucanía",
       x = "Producto", y = "Cantidad de Productos")

#Los top 5 productos extranjeros. Grafico 4
top_extranjeros <- datos_completos %>%
  filter(region == "Región de La Araucanía", tipo_de_origen == "extranjero") %>%
  count(producto, sort = TRUE) %>%
  head(5)

ggplot(top_extranjeros, aes(x = reorder(producto, n), y = n)) +
  geom_bar(stat = "identity", fill = "tomato") +
  coord_flip() +
  labs(title = "Top 5 Productos Extranjeros en La Araucanía",
       x = "Producto", y = "Cantidad de Productos")


#Tomar la media de los precios promedios de cada producto y ponerlos en un mapa. 
#Grafico 5
resumen_productos <- datos_completos %>%
  filter(region == "Región de La Araucanía") %>%
  group_by(producto, tipo_de_origen) %>%
  summarise(precio_medio = mean(precio_promedio),
            cantidad = n(),
            .groups = "drop")

ggplot(resumen_productos, aes(x = cantidad, y = precio_medio, color = tipo_de_origen)) +
  geom_point(size = 3, alpha = 0.7) +
  labs(title = "Relación Cantidad-Precio en La Araucanía",
       subtitle = "¿Los productos más caros son nacionales o extranjeros?",
       x = "Cantidad de Productos", y = "Precio Promedio")


#De que categoria eran los productos. Grafico 5
categoria_araucania <- datos_completos %>%
  filter(region == "Región de La Araucanía") %>%
  group_by(categoria_producto, tipo_de_origen) %>%
  summarise(n = n(), .groups = "drop")

ggplot(categoria_araucania, aes(x = categoria_producto, y = n, fill = tipo_de_origen)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Productos por Categoría en La Araucanía",
       x = "Categoría", y = "Cantidad")

#Crecimiento de los productos extranjeros y nacionales en la araucania Grafico 6
crecimiento_acumulado <- araucania_conteos %>%
  arrange(tipo_de_origen, año) %>%
  group_by(tipo_de_origen) %>%
  mutate(acumulado = cumsum(cantidad_registros))

ggplot(crecimiento_acumulado, aes(x = año, y = acumulado, color = tipo_de_origen)) +
  geom_line(size = 1.5) +
  geom_point(size = 2) +
  labs(title = "Crecimiento Acumulado 2016-2025",
       subtitle = "Total histórico de registros en La Araucanía",
       x = "Año", y = "Productos Acumulados")

#Grafico 7 Total de productos extranjeros vs nacionales.
total_origen <- araucania_conteos %>%
  group_by(tipo_de_origen) %>%
  summarise(total = sum(cantidad_registros))

ggplot(total_origen, aes(x = tipo_de_origen, y = total, fill = tipo_de_origen)) +
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = format(total, big.mark = ".")), 
            vjust = -0.5, size = 5, fontface = "bold") +
  scale_fill_manual(values = c("extranjero" = "#E74C3C", "nacional" = "#3498DB")) +
  labs(title = "Total de Productos: Nacional vs Extranjero (2016-2025)",
       subtitle = "La Araucanía - Diferencia absoluta",
       x = "Origen del Producto",
       y = "Total de Productos")
  theme_minimal()

  # 1.Literalment el grafico de la araucania pero para todo chile. Excepto mas 
  #bonito
  #Grafico 8
chile_conteos <- datos_completos %>%
  group_by(año, tipo_de_origen) %>%
  summarise(
    cantidad_registros = n(),
    .groups = "drop"
  ) %>%
  arrange(año, tipo_de_origen)



ggplot(chile_conteos, aes(x = año, y = cantidad_registros, fill = tipo_de_origen)) +
 geom_bar(stat = "identity", position = "fill") +
 geom_text(aes(label = paste0(round((cantidad_registros/sum(cantidad_registros))*1000, 1), "%")),
           position = position_fill(vjust = 0.5),
           size = 3.2, color = "white", fontface = "bold", check_overlap = TRUE) +
 scale_y_continuous(
   labels = scales::percent_format(accuracy = 1),
   breaks = seq(0, 1, by = 0.2),
   expand = expansion(mult = c(0, 0.05))
 ) +
 scale_fill_manual(
   values = c("nacional" = "#2E86C1", "extranjero" = "#E74C3C"),
   labels = c("nacional" = "Productos Nacionales", "extranjero" = "Productos Extranjeros")
 ) +
 labs(
   title = "Composición del Mercado Nacional Chileno (2016-2025)",
   subtitle = "Porcentaje de productos nacionales vs importados en todo el país",
   x = "Año", 
   y = "Porcentaje del Total de Registros",
   fill = "Origen del Producto",
 ) +
 theme_minimal()
 
# Grafico 9, Ajs exportados vs producidos en chile
datos_ajo <- datos_completos %>%
  filter(producto == "Ajo") %>%
  group_by(año, tipo_de_origen) %>%
  summarise(
    cantidad_registros = n(),
    precio_promedio = mean(precio_promedio, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(año, tipo_de_origen)


ggplot(datos_ajo, aes(x = año, y = cantidad_registros, fill = tipo_de_origen)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.7) +
  geom_text(aes(label = cantidad_registros),
            position = position_dodge(width = 0.8),
            vjust = -0.5, size = 3.5, fontface = "bold") +
  labs(
    title = "Producción y Importación de Ajo en Chile (2016-2025)",
    subtitle = "Cantidad de registros por año y origen",
    x = "Año",
    y = "Cantidad de Ajo",
    fill = "Origen del Ajo",
  ) +
  scale_fill_manual(
    values = c("nacional" = "#27ae60", "extranjero" = "#8e44ad"),
    labels = c("nacional" = "Ajo Chileno", "extranjero" = "Ajo Importado")
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.1)),
    labels = scales::comma_format(big.mark = ".", decimal.mark = ",")
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    plot.subtitle = element_text(hjust = 0.5, size = 12, color = "gray40"),
    legend.position = "top",
    legend.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    panel.grid.minor.y = element_blank()
  )

