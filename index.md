markdown nuevoo
================
Juan Carlos Roldan Cabello
2026-12-09

``` r
library(dplyr)
```

    ## 
    ## Adjuntando el paquete: 'dplyr'

    ## The following objects are masked from 'package:stats':
    ## 
    ##     filter, lag

    ## The following objects are masked from 'package:base':
    ## 
    ##     intersect, setdiff, setequal, union

``` r
library(ggplot2)

datos <- read.csv("tax.discoweed_18Dec2017_zenodo.csv")
```

# Introducción Hipótesis 1

La distribución de las malezas están fuertemente condicionadas con el
clima y la historia evolutiva de cada especie. Las especies de origen
euroasiático poseen una amplia tolerancia térmica e hídrica que les
permite prosperar en climas templados, frescos y húmedos como el clima
oceánico en el Reino Unido. Por el contrario, las especies estrictamente
mediterráneas están adaptadas a veranos cálidos e inviernos suaves, por
lo que las bajas temperaturas y la elevada humedad de las islas
británicas actúan como un filtro climático que limita su establecimiento
en los campos de cultivo.

Las hipótesis que se formulan para este caso son: - *Hipótesis
alternatva (H1)*. El porcentaje de especies de malezas registradas en
los cultivos de el Reino Unido es significativamente mayor entre las
especies de origen euroasiático que entre las de origen mediterráneo.

- *Hipótesis nula (H0)*. El porcentaje de especies de malezas preswentes
  en los cultivos de el Reino Unido es igual entre las especies de
  origen euroasiático y las de origen mediterráneo.

``` r
datos_ft <- datos %>% 
  filter(taxo == "binome", biogeo %in% c("Mediterranean", "Eurasian"))
```

## Análisis descriptivo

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

``` r
ggplot(datos_resum) + 
  geom_col(aes(x = biogeo, y = porcentaje_UK, fill = biogeo)) +
  labs(x = "Origen biogeográfico", y = "Porcentaje de especies en Reino Unido")
```

![](index_files/figure-gfm/gráfica%20columnas-1.png)<!-- -->

## Análisis estadístico

``` r
origen <- datos_ft %>% 
  pull(biogeo)

en_UK <- datos_ft %>% 
  pull(fse)

t.test(en_UK ~ origen)
```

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
