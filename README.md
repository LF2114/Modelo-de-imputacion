# Modelo de Imputación por Componentes

*Aplicación al Índice de Remuneraciones (IR) y al Índice de Costos Laborales (ICL)*

## 1. Introducción y alcance

La imputación de remuneraciones ordinarias (RO) y costos laborales (CL) permite recuperar montos agregados. El modelo reconstruye los componentes faltantes utilizando información observada en registros efectivos, denominados donantes.

Su aplicación permite analizar la contribución de los componentes a las variaciones del IR y del ICL.

## 2. Objetivo del modelo

Estimar los componentes individuales de RO y de CL, preservando la estructura de los donantes y la consistencia con los montos previamente imputados.

## 3. Metodología

### Selección de donantes

La búsqueda de donantes prioriza los antecedentes históricos de la misma empresa y, en su ausencia, recurre a empresas con características similares. Solo los receptores sin donante avanzan al siguiente nivel.

| Nivel | Método | Criterio |
|:---:|---|---|
| 1 | Arrastre ajustado | Misma empresa, sexo, grupo ocupacional y patrón de componentes. |
| 2 | Arrastre simple | Misma empresa, sexo y grupo ocupacional. |
| 3 | Hot-deck ajustado | Misma actividad económica, tamaño, sexo, grupo ocupacional y patrón de componentes. |
| 4 | Hot-deck simple | Misma actividad económica, tamaño, sexo y grupo ocupacional. |

En la selección de donantes, se prioriza el período más cercano. En caso de existir donantes con igual distancia temporal, se prioriza el periodo inmediatamente anterior. En los niveles hot-deck, la implementación revisada utiliza la estructura agregada de los donantes elegibles.

### Imputación y consistencia

Para cada componente $j$, se calcula su participación en el total observado del donante o conjunto de donantes y se aplica al total previamente imputado del receptor:

$$
w_j=\frac{c_{jd}}{T_d},\qquad \widetilde{c}_{jr}=w_j\,T_r^{\ast}
$$

Donde $c_{jd}$ y $T_d$ corresponden al componente y al total del donante (o a sus sumas para un conjunto de donantes), y $T_r^{\ast}$ al total imputado del receptor.

Tras el redondeo se ajusta el residuo para asegurar la cuadratura:

$$
\sum_j c_{jr}^{\ast}=T_r^{\ast}
$$

| Variable | Componentes imputados |
|---|---|
| RO | c1, c2, c3, c4, c5, c7, c10 y c11 |
| OG | c8, c12, c13, c14 y c16 |

El componente de remuneraciones extraordinarias (c6) se obtiene de manera independiente; no se imputa mediante este modelo.

## 4. Arquitectura del proceso

El proceso comprende ocho scripts operacionales y un script auxiliar de funciones.

```mermaid
flowchart TD
    A["Base consolidada"] --> B["0 · Preparación de bases v2"]
    B --> C["1 · Selección de donantes RO y CL"]
    C --> D["2.1 · Imputación RO"]
    C --> E["2.2 · Imputación OG"]
    B -->|Base general v2| F["4 · Integración de componentes"]
    D --> F
    E --> F
    F -->|Base v3 actual| G["5 · Actualización histórica"]
    H["Base v5 aprobada<br/>Coyuntura anterior"] -.-> G
    G -->|Base v4| I["6 · Validación con microdatos"]
    J["Microdatos oficiales<br/>Coyuntura actual"] -.-> I
    I --> K{"¿Validación aprobada?"}
    K -->|No| L["Revisar diferencias<br/>No continuar"]
    K -->|Sí| M["Base v5 aprobada"]
    M --> N["7 · Cálculo de incidencias"]
    P["Ponderadores y<br/>bases de ajuste"] -.-> N
    M -.-> Q["Histórico para la<br/>próxima coyuntura"]
    N --> R["Incidencias IR"]
    N --> S["Incidencias ICL"]

    classDef process fill:#EAF1FB,stroke:#527BBD,color:#15263D;
    classDef critical fill:#FCF1E1,stroke:#C47A16,color:#382511,stroke-width:2px;
    classDef approved fill:#E7F4EB,stroke:#42815C,color:#193E2B;
    classDef review fill:#FCEBEB,stroke:#B64B4B,color:#762626;
    class B,C,D,E,F,N process;
    class G,I,K critical;
    class M,Q,R,S approved;
    class L review;
```

**Controles críticos**

- **Continuidad histórica:** reemplazar el último período de la base anterior e incorporar el nuevo, evitando duplicidades o períodos faltantes.
- **Validación estadística:** comprobar unicidad y cobertura de registros, y exigir que `comparacion1` y `comparacion2` indiquen igualdad y cero diferencias con los microdatos oficiales.
- **Aprobación:** solo una base v5 validada por el analista puede utilizarse para calcular incidencias y actualizar la próxima coyuntura.

## 5. Resultados

| Producto | Contenido |
|---|---|
| Base consolidada v5 | Componentes imputados y validados. |
| Incidencias IR | 8 componentes esperados. |
| Incidencias ICL | 14 componentes esperados. |

Las incidencias se expresan en puntos porcentuales de las variaciones mensual y a doce meses, para el índice general y por actividad económica, tamaño de empresa, sexo y grupo ocupacional.

Se calculan mediante la diferencia entre la variación del índice completo y la del índice recalculado excluyendo cada componente. La incidencia de c1 se obtiene residualmente para cuadrar con la variación total.

## 6. Reproducibilidad

Ejemplo sintético en R: distribuir una RO imputada de 1.200.000 según la estructura de un donante ficticio.

```r
donante <- c(c1 = 750000, c2 = 150000, c4 = 100000)
ro_imp <- 1200000

w <- donante / sum(donante)
componentes <- ro_imp * w
stopifnot(sum(componentes) == ro_imp)
componentes
# c1 = 900000; c2 = 180000; c4 = 120000
```

Este ejemplo ilustra la distribución proporcional; no reproduce la selección de donantes ni los ajustes de redondeo del proceso completo.

## 7. Consideraciones finales

- **Tecnologías:** R, tidyverse, Arrow/Parquet, matrixStats y openxlsx.
- **Documentación:** metodología técnica de imputación y manual de ejecución mensual.
- **Confidencialidad:** la ejecución integral requiere insumos autorizados. No se incluyen microdatos de producción ni rutas de infraestructura interna.
