Weed plant taxonomy in France and UK
================
Juan Carlos Roldan Cabello, Antonio José Luna Rael, Salvador Isnard
Galán y Mario Gutierréz Ruiz
2026-12-16

``` r
library(dplyr)
library(ggplot2)
library(knitr)
library(readxl)

datos <- read.csv("tax.discoweed_18Dec2017_zenodo.csv")
```

# Influencia del origen biogeográfico en la presencia de malezas en el Reino Unido y Francia

La distribución de las malezas están fuertemente condicionadas con el
clima y la historia evolutiva de cada especie. Las especies de origen
euroasiático poseen una amplia tolerancia térmica e hídrica que les
permite prosperar en climas templados, frescos y húmedos como el clima
oceánico en el Reino Unido. Por el contrario, las especies estrictamente
mediterráneas están adaptadas a veranos cálidos e inviernos suaves, por
lo que las bajas temperaturas y la elevada humedad de las islas
británicas actúan como un filtro climático que limita su establecimiento
en los campos de cultivo.

Las hipótesis que se formulan para este caso son:  

- **Hipótesis alternatva (H1)**. El origen biogeográfico determina
  significativamente la distribución de las malezas en ambos países: las
  especies euroasiáticas tienen mayor presencia en Reino Unido mientras
  que las mediterráneas tienen mayor presencia en Francia.  

- **Hipótesis nula (H0)**. La proporción de especies presentes tanto en
  el Reino Unido como en Francia es igual entre las malezas de origen
  euroasiático y las de origen mediterráneo.

## Datos de Reino Unido

### Análisis descriptivo

``` r
datos_resum <- datos_ft %>% 
  group_by(biogeo) %>% 
  summarise(total_especies = n(),
            en_UK = sum(fse == 1),
            porcentaje_UK = round(en_UK/total_especies *100, 1))
```

``` r
knitr::kable(head(datos_ft,10), align = 'c', caption = "Tabla 1. Comparación de especies de malezas en Reino Unido")
```

| taxref10.CD_REF | binome.discoweed | family | taxo | binome.discoweed.noinfra | taxref10.CD_REF.infra | jauzein | za | biovigilance | fse | farmbio | cambecedes | lifeform | biogeo | red.FR | red.UK | module | c | z |
|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|
| 79684 | ABUTILON THEOPHRASTI | Malvaceae | binome | ABUTILON THEOPHRASTI | 79684 | 1 | 0 | 1 | 0 | 0 | 0 | therophyte | Eurasian | NA | NA | NA | NA | NA |
| 79908 | ACHILLEA MILLEFOLIUM | Asteraceae | binome | ACHILLEA MILLEFOLIUM | 79908 | 1 | 1 | 1 | 1 | 0 | 0 | hemicryptophyte | Eurasian | NA | LC | 3 | 0.66284 | 22.87600 |
| 80211 | ADONIS AESTIVALIS | Ranunculaceae | binome | ADONIS AESTIVALIS | 80211 | 1 | 0 | 1 | 0 | 0 | 1 | therophyte | Eurasian | NA | NA | 1 | 0.59375 | -0.17226 |
| 80212 | ADONIS ANNUA | Ranunculaceae | binome | ADONIS ANNUA | 80212 | 1 | 1 | 0 | 0 | 0 | 1 | therophyte | Eurasian | NA | EN | 5 | 0.00000 | -0.25147 |
| 80232 | ADONIS MICROCARPA | Ranunculaceae | binome | ADONIS MICROCARPA | 80232 | 1 | 0 | 0 | 0 | 0 | 1 | therophyte | Mediterranean | NA | NA | NA | NA | NA |
| 80302 | AEGILOPS TRIUNCIALIS | Poaceae | binome | AEGILOPS TRIUNCIALIS | 80302 | 1 | 0 | 0 | 0 | 0 | 0 | therophyte | Mediterranean | NA | NA | 5 | 0.21120 | 0.28079 |
| 80410 | AGRIMONIA EUPATORIA | Rosaceae | binome | AGRIMONIA EUPATORIA | 80410 | 0 | 1 | 0 | 0 | 0 | 0 | hemicryptophyte | Eurasian | NA | LC | 1 | 0.58038 | 5.69790 |
| 80593 | AGROSTIS CASTELLANA | Poaceae | binome | AGROSTIS CASTELLANA | 80593 | 1 | 0 | 0 | 0 | 0 | 0 | hemicryptophyte | Mediterranean | NA | NA | 5 | NA | NA |
| 80990 | AJUGA REPTANS | Lamiaceae | binome | AJUGA REPTANS | 80990 | 1 | 1 | 1 | 0 | 0 | 0 | hemicryptophyte | Eurasian | NA | LC | 3 | 0.46349 | 10.86800 |
| 81295 | ALLIARIA PETIOLATA | Brassicaceae | binome | ALLIARIA PETIOLATA | 81295 | 1 | 1 | 0 | 1 | 1 | 0 | therophyte | Eurasian | NA | LC | 9 | 0.52592 | 4.85140 |

Tabla 1. Comparación de especies de malezas en Reino Unido

#### Representación gráfica

``` r
ggplot(datos_resum) + 
  geom_col(aes(x = biogeo, y = porcentaje_UK, fill = biogeo)) +
  labs(x = "Origen biogeográfico", y = "Porcentaje de especies en Reino Unido")
```

<figure>
<img src="index_files/figure-gfm/gráfica%20columnas-1.png"
alt="Figura 1. Presencia de malezas en cultivos del Reino Unido según el orgien biogeográfico" />
<figcaption aria-hidden="true">Figura 1. Presencia de malezas en
cultivos del Reino Unido según el orgien biogeográfico</figcaption>
</figure>

### Análisis estadístico

    ## 
    ##  Welch Two Sample t-test
    ## 
    ## data:  en_UK by origen
    ## t = 9.3277, df = 171.57, p-value < 2.2e-16
    ## alternative hypothesis: true difference in means between group Eurasian and group Mediterranean is not equal to 0
    ## 95 percent confidence interval:
    ##  0.2777471 0.4268518
    ## sample estimates:
    ##      mean in group Eurasian mean in group Mediterranean 
    ##                 0.361445783                 0.009146341

## Datos de Francia

### Análisis descriptivo

| taxref10.CD_REF | binome.discoweed | family | taxo | binome.discoweed.noinfra | taxref10.CD_REF.infra | jauzein | za | biovigilance | fse | farmbio | cambecedes | lifeform | biogeo | red.FR | red.UK | module | c | z |
|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|:--:|
| 79684 | ABUTILON THEOPHRASTI | Malvaceae | binome | ABUTILON THEOPHRASTI | 79684 | 1 | 0 | 1 | 0 | 0 | 0 | therophyte | Eurasian | NA | NA | NA | NA | NA |
| 79908 | ACHILLEA MILLEFOLIUM | Asteraceae | binome | ACHILLEA MILLEFOLIUM | 79908 | 1 | 1 | 1 | 1 | 0 | 0 | hemicryptophyte | Eurasian | NA | LC | 3 | 0.66284 | 22.87600 |
| 80211 | ADONIS AESTIVALIS | Ranunculaceae | binome | ADONIS AESTIVALIS | 80211 | 1 | 0 | 1 | 0 | 0 | 1 | therophyte | Eurasian | NA | NA | 1 | 0.59375 | -0.17226 |
| 80212 | ADONIS ANNUA | Ranunculaceae | binome | ADONIS ANNUA | 80212 | 1 | 1 | 0 | 0 | 0 | 1 | therophyte | Eurasian | NA | EN | 5 | 0.00000 | -0.25147 |
| 80232 | ADONIS MICROCARPA | Ranunculaceae | binome | ADONIS MICROCARPA | 80232 | 1 | 0 | 0 | 0 | 0 | 1 | therophyte | Mediterranean | NA | NA | NA | NA | NA |
| 80302 | AEGILOPS TRIUNCIALIS | Poaceae | binome | AEGILOPS TRIUNCIALIS | 80302 | 1 | 0 | 0 | 0 | 0 | 0 | therophyte | Mediterranean | NA | NA | 5 | 0.21120 | 0.28079 |
| 80410 | AGRIMONIA EUPATORIA | Rosaceae | binome | AGRIMONIA EUPATORIA | 80410 | 0 | 1 | 0 | 0 | 0 | 0 | hemicryptophyte | Eurasian | NA | LC | 1 | 0.58038 | 5.69790 |
| 80593 | AGROSTIS CASTELLANA | Poaceae | binome | AGROSTIS CASTELLANA | 80593 | 1 | 0 | 0 | 0 | 0 | 0 | hemicryptophyte | Mediterranean | NA | NA | 5 | NA | NA |
| 80990 | AJUGA REPTANS | Lamiaceae | binome | AJUGA REPTANS | 80990 | 1 | 1 | 1 | 0 | 0 | 0 | hemicryptophyte | Eurasian | NA | LC | 3 | 0.46349 | 10.86800 |
| 81295 | ALLIARIA PETIOLATA | Brassicaceae | binome | ALLIARIA PETIOLATA | 81295 | 1 | 1 | 0 | 1 | 1 | 0 | therophyte | Eurasian | NA | LC | 9 | 0.52592 | 4.85140 |

Tabla 2. Comparación de especies de malezas en Francia

#### Representación gráfica

<figure>
<img src="index_files/figure-gfm/gráfica%20columnas%20francesas-1.png"
alt="Figura 2. Presencia de malezas en cultivos del Francia según el orgien biogeográfico" />
<figcaption aria-hidden="true">Figura 2. Presencia de malezas en
cultivos del Francia según el orgien biogeográfico</figcaption>
</figure>

### Análisis estadístico

    ## 
    ##  Welch Two Sample t-test
    ## 
    ## data:  en_FR by origen
    ## t = -6.0246, df = 168.34, p-value = 1.037e-08
    ## alternative hypothesis: true difference in means between group Eurasian and group Mediterranean is not equal to 0
    ## 95 percent confidence interval:
    ##  -0.2438933 -0.1235031
    ## sample estimates:
    ##      mean in group Eurasian mean in group Mediterranean 
    ##                   0.8132530                   0.9969512

Después de haber realizado ambos análisis observamos que hemos obtenido
un pvalor \< 0.05 por lo que aceptamos la hipótesis alternativa.

# Forma biológica según país

Además del origen biogeográfico, la forma biológica y el ciclo de vida
de las plantas reflejan su adaptación al clima de cada país. Los
**terófitos** predominan en regiones con veranos cálidos y secos, como
ocurre en gran parte de **Francia**, ya que la latencia de la semilla
les permite evadir el estrés hídrico estival. En cambio, el clima
oceánico del **Reino Unido**, con precipitaciones repartidas durante
todo el año y veranos frescos y húmedos, reduce la sequía del verano y
favorece la proliferación de especies perennes o frente a las anuales.

- **Hipótesis nula (H0):** La proporción de especies anuales o terófitos
  es igual entre las malas hierbas presentes en los cultivos del Reino
  Unido y las de Francia.
- **Hipótesis alternativa (H1):** El porcentaje de plantas anuales o
  terófitos es menor entre las malas hierbas presentes en los cultivos
  del Reino Unido que en los de Francia.

## Filtrado y variables

``` r
datos <- read.csv("tax.discoweed_18Dec2017_zenodo.csv")
```

``` r
datos_h2 <- datos %>%
  filter(taxo == "binome", !is.na(lifeform)) %>%
  mutate(
    pais = as.factor(ifelse(fse == 1, "Reino Unido", "Francia")),
    es_anual = ifelse(lifeform == "therophyte", 1, 0)
  )
```

## Cálculo de porcentajes

``` r
tabla_h2 <- datos_h2 %>%
  group_by(pais) %>%
  summarise(
    total = n(),
    anuales = sum(lifeform == "therophyte"),
    porcentaje_anuales = round(anuales / total * 100, 1)
  )
```

## Tabla de resultados

``` r
knitr::kable(tabla_h2, align = "c", caption = "Porcentaje de especies anuales (therophyte) en Francia y el Reino Unido")
```

|    pais     | total | anuales | porcentaje_anuales |
|:-----------:|:-----:|:-------:|:------------------:|
|   Francia   | 1193  |   747   |        62.6        |
| Reino Unido |  314  |   127   |        40.4        |

Porcentaje de especies anuales (therophyte) en Francia y el Reino Unido

## Gráfico de barras

``` r
ggplot(tabla_h2) +
  geom_col(aes(x = pais, y = porcentaje_anuales, fill = pais)) +
  xlab("País (según variable fse)") +
  ylab("Porcentaje de especies anuales (%)")
```

<img src="index_files/figure-gfm/grafico_barras-1.png" alt="" style="display: block; margin: auto;" />

## Modelo estadístico

``` r
modelo_h2 <- glm(data = datos_h2, es_anual ~ pais, family = "binomial")
summary(modelo_h2)
```

    ## 
    ## Call:
    ## glm(formula = es_anual ~ pais, family = "binomial", data = datos_h2)
    ## 
    ## Coefficients:
    ##                 Estimate Std. Error z value Pr(>|z|)    
    ## (Intercept)      0.51575    0.05984   8.619  < 2e-16 ***
    ## paisReino Unido -0.90267    0.12962  -6.964 3.31e-12 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## (Dispersion parameter for binomial family taken to be 1)
    ## 
    ##     Null deviance: 2050.4  on 1506  degrees of freedom
    ## Residual deviance: 2000.8  on 1505  degrees of freedom
    ## AIC: 2004.8
    ## 
    ## Number of Fisher Scoring iterations: 4

``` r
(exp(coef(modelo_h2)[2]) - 1) * 100
```

    ## paisReino Unido 
    ##       -59.45135

## Interpretación

En los cultivos del
<span style="color:blue; font-family:verdana; font-size:20px;">Reino
Unido</span>, las plantas anuales (terófitos) representan el
<span style="color:blue; font-family:verdana; font-size:20px;">40.4%</span>
del total, frente al
<span style="color:red; font-family:verdana; font-size:20px;">62.6%</span>
en
<span style="color:red; font-family:verdana; font-size:20px;">Francia</span>.
Esta diferencia es estadísticamente significativa (p \< 0,001), con una
posibilidad del **59.5%** menor de ser anual en el
<span style="color:blue; font-family:verdana">Reino Unido</span>
respecto a <span style="color:red; font-family:verdana">Francia</span>.
En consecuencia, se rechaza la hipótesis nula ($H_0$) y, por ende, se
confirma la hipótesis alternativa ($H_1$).

Si comparamos las dos primera hipótesis, se aprecia un patrón impulsado
por el **gradiente climático entre
<span style="color:red; font-family:verdana">Francia</span> y el
<span style="color:blue; font-family:verdana">Reino Unido</span>**. En
la primera hipótesis comprobamos que las condiciones más cálidas de
<span style="color:red; font-family:verdana">Francia</span> favorecen
una mayor proporción de malezas de origen **mediterráneo**, mientras que
el clima oceánico, fresco y húmedo del
<span style="color:blue; font-family:verdana">Reino Unido</span>
restringe estas especies y selecciona mayoritariamente flora
**euroasiática**. Este mismo contraste explica los resultados de la
segunda hipótesis: la menor presencia de **terófitos** en los cultivos
británicos frente a los franceses responde a que el ciclo de vida anual
es una adaptación característica de los ambientes más secos y
mediterráneos para sobrevivir al verano en forma de semilla, mientras
que la disponibilidad hídrica más estable del
<span style="color:blue; font-family:verdana">Reino Unido</span> permite
prosperar a especies perennes.

Ambos análisis demuestran que las diferencias climáticas entre
<span style="color:red; font-family:verdana">Francia</span> y el
<span style="color:blue; font-family:verdana">Reino Unido</span>
condicionan tanto el origen **biogeográfico** de las malezas como las
**estrategias biológicas** que determinan su éxito.

<figure>
<img
src="/home/m32gurum/Desktop/ultimate%20weed/e7weed.github.io/mario%20y%20antonio.jpg"
alt="Esquema que incluye terófito y hemicriptófito" />
<figcaption aria-hidden="true">Esquema que incluye terófito y
hemicriptófito</figcaption>
</figure>

# Conectividad segúna la forma biológica

La Hipótesis 3 comprueba si la estrategia de supervivencia de las malas
hierbas influye en la capacidad que poseen para colonizar distintos
tipos de cultivos y espacios agrícolas. Para ello se va a comparar dos
variables de la tabla: la forma biológica y el índice de conectividad
entre módulos Para comprobar esto vamos a presentar dos hipótesis:  

- **Hipótesis nula (H0)**: El índice medio de conectividad entre
  módulos (c) es igual en especies terófitas y en las hemicriptófitas
  (terófitos).  
- **Hipótesis alternativa (H1)**: El índice medio de conectividad entre
  módulos (c) es diferente entre ambos grupos
  (hemicriptófitosterófitos), presentando los hemicriptófitos una mayor
  conectividad porque son perennes y generalistas.  

El parámetro c (coeficiente de participación) mide entre 0 y 1 hasta qué
punto una especie está repartida entre distintos grupos de cultivos
(módulos): valores cercanos a 0 indican especies especialistas de un
solo tipo de cultivo, mientras que valores altos indican especies
generalistas conectadas a múltiples sistemas agrícolas.

## Bloque A: Creación de tablas

Vamos a filtar los datos para que queden solo los que son de interés
para la hipótesis y generar una tabla con las medias y las dispersiones
de cada grupo.

``` r
datos_h3 <- datos %>%
  filter(
    taxo == "binome",
    lifeform %in% c("therophyte", "hemicryptophyte"),
    !is.na(c)
  )

resumen_h3 <- datos_h3 %>%
  group_by(lifeform) %>%
  summarise(
    n = n(),
    media_c = round(mean(c), 3),
    sd_c = round(sd(c), 3),
    mediana_c = round(median(c), 3)
  )

knitr::kable(
  resumen_h3,
  align = "c",
  col.names = c("Forma biológica", "N.º especies (n)", "Media (c)", "Desv. típica", "Mediana (c)"),
  caption = "Estadísticos descriptivos del índice de conectividad (c) según la forma biológica."
)
```

| Forma biológica | N.º especies (n) | Media (c) | Desv. típica | Mediana (c) |
|:---------------:|:----------------:|:---------:|:------------:|:-----------:|
| hemicryptophyte |       360        |   0.473   |    0.227     |    0.538    |
|   therophyte    |       625        |   0.287   |    0.249     |    0.278    |

Estadísticos descriptivos del índice de conectividad (c) según la forma
biológica.

## Bloque B: Contraste de hipótesis (*t*-test de Welch)

Vamos a comprobar mediante el t-test si la diferencia entre la
conectividad media de los hemicriptófitos (0,473) y la de los terófitos
(0,287) se puede deber al azar o no.

    ## 
    ##  Welch Two Sample t-test
    ## 
    ## data:  conectividad by grupo
    ## t = 11.937, df = 807.9, p-value < 2.2e-16
    ## alternative hypothesis: true difference in means between group hemicryptophyte and group therophyte is not equal to 0
    ## 95 percent confidence interval:
    ##  0.1551092 0.2161587
    ## sample estimates:
    ## mean in group hemicryptophyte      mean in group therophyte 
    ##                     0.4725215                     0.2868875

Después de haber realizado el análisis observamos que hemos obtenido un
pvalor \< 0.05 (2.2\*10^⁻16) por lo que aceptamos la hipótesis
alternativa.

## Bloque C: Diagrama de cajas con dispersión de puntos

Vamos a presentar cómo se reparten todas las especies de cada grupo,
permitiendo ver el valor central y la dispersión de los datos.

``` r
datos_h3 %>%
  ggplot(aes(x = lifeform, y = c, color = lifeform)) +
  geom_boxplot(show.legend = FALSE, outlier.shape = NA) +
  geom_jitter(width = 0.25, alpha = 0.35) +
  labs(
    x = "Forma biológica (lifeform)",
    y = "Índice de conectividad entre módulos (c)"
  ) +
  theme(legend.position = "none")
```

<div class="figure" style="text-align: center">

<img src="index_files/figure-gfm/h3_grafico-1.png" alt="Comparación del índice de conectividad entre módulos (c) entre especies hemicriptófitas y terófitas." width="65%" />
<p class="caption">

Comparación del índice de conectividad entre módulos (c) entre especies
hemicriptófitas y terófitas.
</p>

</div>

# Comparación entre módulos

El objetivo si existen diferencias en los valores de la *variable “c”*
entre los módulos 1 y 3 del conjunto de datos de malezas. Para ello, se
compararán las medias de ambos grupos mediante un **t test** para dos
muestras independientes. Por lo que sacamos dos hipótesis:  

- **Hipótesis nula (H0)**. Las medias de la *variable “c”* son iguales
  en los módulos 1 y 3 por tanto no existen diferencias significativas
  entre ambos grupos.  

- **Hipótesis alternativa (H1)**. Las medias de la *variable “c”* son
  diferentes entre los módulos 1 y 3 por lo que existen diferencias
  significativas.  

Se establece un nivel de significación de 0.05. Si el pvalor es inferior
a 0.05 se rechazará la hipótesis nula; si es superior a 0.05 no se
rechazará.

## Planteamiento de hipótesis

- H0: Las medias de la variable c son iguales en los módulos 1 y 3.
- H1: Las medias de la variable c son diferentes en los módulos 1 y 3.

## Visualización de los datos

Representamos la distribución de valores “c” correspondientes al módulo
1

``` r
module1 %>%
  ggplot(aes(x = factor(module), y = c)) +
  geom_boxplot() +
  labs(x = "Module 1", y = "c")
```

![](index_files/figure-gfm/unnamed-chunk-10-1.png)<!-- -->

Representamos la distribución de valores “c” correspondientes al módulo
3

``` r
module3 %>%
  ggplot(aes(x = factor(module), y = c)) +
  geom_boxplot() +
  labs(x = "Module 3", y = "c")
```

![](index_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->

## Test estadístico

Extraemos los valores de “c” de cada módulo y realizamos un t-test para
comparar las medias de ambos grupos independientes

    ## 
    ##  Welch Two Sample t-test
    ## 
    ## data:  c_module1 and c_module3
    ## t = -1.8999, df = 314.69, p-value = 0.05836
    ## alternative hypothesis: true difference in means is not equal to 0
    ## 95 percent confidence interval:
    ##  -0.080244456  0.001402588
    ## sample estimates:
    ## mean of x mean of y 
    ## 0.4149839 0.4544048

## Interpretación de los resultados

El test t de Welch obtiene un p-valor aproximado de 0.05836.

Como el p-valor es mayor que 0.05, no rechazamos la hipótesis nula

Por tanto, no existen diferencias estadísticamente significativas entre
las medias de la variable c de los módulos 1 y 3.

------------------------------------------------------------------------

# Conclusiones generales

- **Hipótesis 1 (Origen):** El clima húmedo que presenta el Reino Unido
  favorece la supervivencia de especies euroasiáticas, mientras que un
  clima más cálido de Francia facilita la vida de plantas mediterráneas
  (p \< 0,05).
- **Hipótesis 2 (Ciclo de vida):** La presencia de terófitos anuales son
  menos frecuentes en Reino Unido que en Francia (p \< 0,001).
- **Hipótesis 3 (Conectividad):** Los hemicriptófitos perennes tienen un
  mayor reparto a nivel de conquistar distintas areas agrícolas que los
  terófitos (p \< 0,001).
- **Hipótesis 4 (Módulos):** No existen diferencias significativas entre
  la conectividad de los módulos 1 y 3 (p = 0,058).

En conjunto, el clima va a controlar el origen y el ciclo de vida de las
malezas, mientras que a partir de su forma biológica se puede determinar
su expansión entre cultivos.

# Bibliografía

Para elaborar este informe se ha utilizado el software R ([R Core Team
2026](#ref-R-base)) y los paquetes *dplyr* ([Wickham, François, et al.
2026](#ref-R-dplyr)), *ggplot2* ([Wickham, Chang, et al.
2026](#ref-R-ggplot2)) y *knitr* ([Xie 2025](#ref-R-knitr)).

# Información de la sesión

    ## Warning: Your system is mis-configured: '/etc/localtime' is not a symlink

    ## Warning: '/etc/localtime' is not identical to any known timezone file

    ## R version 4.5.3 (2026-03-11)
    ## Platform: x86_64-pc-linux-gnu
    ## 
    ## Matrix products: default
    ## BLAS:   /usr/local/lib64/R-4.5.3/lib/libRblas.so 
    ## LAPACK: /usr/local/lib64/liblapack.so.3.10.1  LAPACK version 3.10.1
    ## 
    ## locale:
    ##  [1] LC_CTYPE=es_ES.UTF-8       LC_NUMERIC=C              
    ##  [3] LC_TIME=es_ES.UTF-8        LC_COLLATE=es_ES.UTF-8    
    ##  [5] LC_MONETARY=es_ES.UTF-8    LC_MESSAGES=es_ES.UTF-8   
    ##  [7] LC_PAPER=es_ES.UTF-8       LC_NAME=C                 
    ##  [9] LC_ADDRESS=C               LC_TELEPHONE=C            
    ## [11] LC_MEASUREMENT=es_ES.UTF-8 LC_IDENTIFICATION=C       
    ## 
    ## time zone: NA
    ## tzcode source: system (glibc)
    ## 
    ## attached base packages:
    ## [1] datasets  utils     grDevices graphics  stats     methods   base     
    ## 
    ## other attached packages:
    ## [1] readxl_1.4.5  knitr_1.51    ggplot2_4.0.2 dplyr_1.2.1  
    ## 
    ## loaded via a namespace (and not attached):
    ##  [1] vctrs_0.7.2        cli_3.6.5          rlang_1.2.0        xfun_0.57         
    ##  [5] otel_0.2.0         generics_0.1.4     S7_0.2.1           labeling_0.4.3    
    ##  [9] glue_1.8.0         htmltools_0.5.9    scales_1.4.0       rmarkdown_2.31    
    ## [13] cellranger_1.1.0   grid_4.5.3         evaluate_1.0.5     tibble_3.3.1      
    ## [17] fastmap_1.2.0      yaml_2.3.12        lifecycle_1.0.5    compiler_4.5.3    
    ## [21] RColorBrewer_1.1-3 pkgconfig_2.0.3    rstudioapi_0.18.0  farver_2.1.2      
    ## [25] digest_0.6.39      R6_2.6.1           tidyselect_1.2.1   pillar_1.11.1     
    ## [29] magrittr_2.0.5     withr_3.0.2        tools_4.5.3        gtable_0.3.6

<div id="refs" class="references csl-bib-body hanging-indent"
entry-spacing="0">

<div id="ref-R-base" class="csl-entry">

R Core Team. 2026. *R: A Language and Environment for Statistical
Computing*. Vienna, Austria: R Foundation for Statistical Computing.
<https://www.R-project.org/>.

</div>

<div id="ref-R-ggplot2" class="csl-entry">

Wickham, Hadley, Winston Chang, Lionel Henry, Thomas Lin Pedersen,
Kohske Takahashi, Claus Wilke, Kara Woo, Hiroaki Yutani, Dewey
Dunnington, and Teun van den Brand. 2026. *Ggplot2: Create Elegant Data
Visualisations Using the Grammar of Graphics*.
<https://ggplot2.tidyverse.org>.

</div>

<div id="ref-R-dplyr" class="csl-entry">

Wickham, Hadley, Romain François, Lionel Henry, Kirill Müller, and Davis
Vaughan. 2026. *Dplyr: A Grammar of Data Manipulation*.
<https://dplyr.tidyverse.org>.

</div>

<div id="ref-R-knitr" class="csl-entry">

Xie, Yihui. 2025. *Knitr: A General-Purpose Package for Dynamic Report
Generation in r*. <https://yihui.org/knitr/>.

</div>

</div>
