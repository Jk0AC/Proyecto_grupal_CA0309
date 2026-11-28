# Código y resultados

Esta carpeta contiene los scripts de R utilizados para la resolución
de los incisos del proyecto final, así como los archivos CSV con
las tablas de resultados obtenidas en cada apartado.

## Estructura de la carpeta

```text
cod/
├── Inciso_A.R
├── Inciso_A_resultados/
├── Inciso_B.R
├── Inciso_B_resultados/
├── Inciso_C.R
├── Inciso_C_resultados/
├── Inciso_D.R
├── Inciso_D_resultados/
├── Inciso_E.R
├── Inciso_E_resultados/
├── Calculo_adicional.R
├── Adicional_resultados/
├── Funciones.R
├── librerias.R
├── limpieza_data.R
├── Parametros.R
```

## Descripción de los scripts

| Archivo | Descripción |
|---|---|
| `Inciso_A.R` | Resolución del inciso A. |
| `Inciso_B.R` | Resolución del inciso B. |
| `Inciso_C.R` | Resolución del inciso C. |
| `Inciso_D.R` | Resolución del inciso D. |
| `Inciso_E.R` | Resolución del inciso E. |
| `Calculo_adicional.R` | Análisis del incremento de la prima anual y su impacto en los resultados de la cartera. |
| `Funciones.R` | Funciones auxiliares utilizadas en los cálculos del proyecto. |
| `librerias.R` | Carga de los paquetes de R necesarios. |
| `limpieza_data.R` | Limpieza y preparación de los datos. |
| `Parametros.R` | Definición de los parámetros establecidos para el proyecto. |

## Carpetas de resultados

Las carpetas con el sufijo `_resultados` contienen archivos en formato
CSV correspondientes a las tablas generadas durante la ejecución de
cada inciso y del cálculo adicional.

Estos archivos facilitan la consulta, revisión y verificación de los
resultados obtenidos.

## Ejecución

Los scripts se integran en el documento
[Reporte.qmd](../Reporte.qmd) mediante la función `source()`.

La renderización de dicho documento permite ejecutar los procedimientos
en el orden establecido, incorporar los resultados y generar el
[Reporte.pdf](../Reporte.pdf).

Por tanto, no es necesario ejecutar manualmente cada script para
reproducir el reporte completo.