# Nota metodológica sobre el script `01_denue_exploracion_religion`

## ¿Qué hace el script en general?

Conecta con la API pública del INEGI para descargar todos los establecimientos registrados como “asociaciones y organizaciones religiosas” en México, los limpia, les asigna información geográfica detallada y hace un intento de clasificarlos por tipo de religión. Al final exporta los resultados en CSV y/o en formato RData.

## Parámetros interactivos y valores por default

El script se ejecuta de forma interactiva en consola. La usuaria no necesita editar el código: únicamente debe responder una serie de preguntas. Cuando una pregunta tiene valor por default, basta con presionar `Enter` para aceptar ese valor.

### 1. `TOKEN_INEGI`

Antes de comenzar la descarga, el script verifica si existe la variable de entorno `TOKEN_INEGI` en `~/.Renviron`. Si no existe, pregunta si se quiere abrir la página para solicitar el token y el archivo `~/.Renviron`.

- Valor por default: Sí.
- Importante: el token no se captura dentro de la consola; debe guardarse en `~/.Renviron` con el formato `TOKEN_INEGI=tu_token`, sin comillas y sin usar `<-`.

### 2. Entidades a descargar

El script pregunta qué entidades se quieren descargar. Este campo es obligatorio y no tiene valor por default. Se pueden escribir de varias formas:

- `TODAS`
- una entidad, por ejemplo `Guerrero`
- varias entidades separadas por coma, por ejemplo `Guerrero, Chiapas`
- claves numéricas, por ejemplo `12, 07`

Después de capturarlas, el script muestra las entidades reconocidas y pregunta si son correctas.

- Valor por default de la confirmación: Sí.

### 3. ¿Quieres exportar los resultados a CSV?

Esta pregunta define si el resultado se guardará como archivo CSV.

- Valor por default: Sí.

### 4. Directorio de salida para CSV

Esta pregunta solo aparece si se eligió “Sí” a exportar CSV.

- Valor por default: `salidas_denue`.

El script limpia comillas, expande la ruta local y crea el directorio si no existe. Aquí puede pegarse como texto la ruta de la carpeta que necesiten.

### 5. ¿Quieres un solo CSV consolidado?

Esta pregunta solo aparece si se eligió exportar CSV.

- Valor por default: Sí.

- Si se responde Sí, el script genera un solo CSV con todas las entidades seleccionadas.
- Si se responde No, genera un CSV por entidad.

### 6. Prefijo para el nombre del archivo

Esta pregunta solo aparece si se eligió exportar CSV.

- Valor por default: `denue_religion`.

Si se deja vacío y solo se presiona `Enter`, el prefijo será `denue_religion`. Si se escribe otro nombre, ese texto sustituye al prefijo default.

La regla de nombrado funciona así:

#### CSV consolidado

`[prefijo]_[estado_o_estados].csv`

Ejemplos:

- `denue_religion_guerrero.csv`
- `denue_religion_guerrero_chiapas.csv`
- `denue_religion_toda_la_republica.csv`

#### CSV por entidad

`[prefijo]_[clave_estado]_[estado].csv`

Ejemplo:

- `denue_religion_12_guerrero.csv`

#### Si se captura un prefijo personalizado

Por ejemplo, si el prefijo es `iglesias`, el archivo consolidado para Guerrero y Chiapas sería:

- `iglesias_guerrero_chiapas.csv`

### 7. ¿Quieres guardar también el objeto final en RData?

Además del CSV, el script puede guardar el objeto final de R en formato `.RData`.

- Valor por default: Sí.

### 8. Directorio de salida para RData

Esta pregunta solo aparece si se eligió guardar en RData.

- Valor por default:
  - el mismo directorio del CSV, si también se exporta CSV;
  - `salidas_denue`, si no se exporta CSV.

El nombre del archivo `.RData` usa la misma lógica base del consolidado:

`[prefijo]_[estado_o_estados].RData`

Ejemplos:

- `denue_religion_guerrero.RData`
- `denue_religion_guerrero_chiapas.RData`
- `denue_religion_toda_la_republica.RData`

### 9. ¿Generar identificadores analíticos para colonia?

Esta opción controla si el script construye identificadores analíticos como `id_colonia` e `id_microzona`.

- Valor por default: Sí.

Estos identificadores son analíticos y no equivalen a claves oficiales del INEGI.

### 10. ¿Deseas continuar con esta configuración?

Antes de ejecutar la descarga, el script imprime un resumen con los parámetros elegidos y pregunta si se desea continuar.

- Valor por default: Sí.

### 11. ¿Quieres volver a capturar los parámetros?

Esta pregunta solo aparece si en la pregunta anterior se respondió que no se desea continuar.

- Valor por default: Sí.

Si aquí se responde No, el proceso se cancela.

### Nota importante sobre valores internos cuando no se exporta CSV

Aunque la persona usuaria responda que no quiere exportar CSV, el script mantiene internamente estos valores:

- directorio CSV = `salidas_denue`
- archivo único = `TRUE`
- prefijo = `denue_religion`

Esto importa porque ese mismo prefijo se reutiliza para nombrar el archivo `.RData` si se decide guardarlo.

## Outputs del Script

La salida principal del flujo interactivo es un objeto tipo tibble llamado `denue_resultado`, resultado de la descarga, limpieza y enriquecimiento analítico de los registros del DENUE para las entidades seleccionadas. Esta base incluye la información original del DENUE y agrega, entre otras, las variables `religion_inferida`, `fuente_clasificacion` y `religion_inferida_confianza`; adicionalmente, si la persona usuaria lo solicita, incorpora identificadores analíticos como `id_colonia` e `id_microzona`. El script puede exportar esta base como un único CSV consolidado o como un CSV por entidad, y también puede guardar el objeto final en formato `.RData`. Una vez terminada la clasificación religiosa, el flujo interactivo genera un objeto de diagnóstico con cuatro componentes —`distribucion_denominacion`, `distribucion_confianza`, `distribucion_fuente` y `muestra_revision`— y lo adjunta como atributo de `denue_resultado`; además, calcula un resumen de calidad con indicadores globales y por entidad sobre religión inferida, clasificaciones de baja o muy baja confianza y colonias bien identificadas.

### Salidas de diagnóstico visual de la clasificación religiosa

Cuando el script se ejecuta en modo interactivo, al terminar la clasificación religiosa abre por default cuatro ventanas de visualización rápida. Estas ventanas no son archivos adicionales ni modifican la base final; su propósito es facilitar una revisión exploratoria inmediata de la calidad de la clasificación.

La primera ventana, **“Distribución por denominación inferida”**, muestra cuántos registros quedaron asignados a cada religión inferida y qué porcentaje representa cada categoría sobre el total.

La segunda, **“Distribución por nivel de confianza”**, resume cuántos casos quedaron clasificados con confianza alta, media-alta, media, baja o muy baja.

La tercera, **“Distribución por fuente de clasificación”**, indica si la religión inferida provino principalmente del nombre del establecimiento, de la razón social o si el registro quedó sin clasificar.

La cuarta, **“Muestra para revisión manual”**, abre una muestra aleatoria de hasta 30 registros para inspección rápida; esta muestra incluye las columnas `nombre`, `razon_social`, `religion_inferida`, `fuente_clasificacion` y `religion_inferida_confianza`.

En conjunto, estas cuatro ventanas sirven como un chequeo exploratorio para detectar patrones plausibles, revisar casos dudosos y orientar una validación manual más detallada.

## ¿Qué hace parte por parte el script?

### 1. Instalación de herramientas

Lo primero que hace es revisar si los paquetes de R que necesita están instalados y, si no, los descarga automáticamente. Esto evita errores antes de empezar.

### 2. Configuración general

Se definen algunos parámetros de operación: el código SCIAN (`813210`) que identifica a las organizaciones religiosas en el directorio del INEGI, una pausa breve entre llamadas a la API para no saturarla, y si se quieren ver mensajes de avance mientras corre.

### 3. Catálogo de estados

Se carga una lista con los 32 estados y sus claves oficiales para reconocer entradas como “Guerrero” o “12” y homologarlas a la clave correspondiente. Además, si la persona usuaria captura un valor equivalente a cobertura nacional —por ejemplo, “TODAS”, “NACIONAL”, “REPUBLICA” o “MEXICO”— el script interpreta que deben descargarse las 32 entidades. Sirve para estandarizar la entrada por entidad cuando se requiere.

### 4. Funciones de apoyo

Se preparan herramientas internas para limpiar textos (quitar acentos, mayúsculas, espacios extra), construir nombres de archivo automáticamente, y manejar las preguntas interactivas que se le hacen a quien corre el script (sí/no, texto libre, listas de estados).

### 5. Token del INEGI

La API requiere un token personal de acceso gratuito. El script verifica si ya está guardado en la computadora y, si no lo encuentra, explica cómo solicitarlo en el sitio del INEGI y pregunta si se quiere abrir tanto la página oficial como el archivo `~/.Renviron` para registrarlo. El token se guarda en `~/.Renviron` para no dejarlo escrito en el script principal. Aunque se trata de un token gratuito, sigue siendo una buena práctica mantener tokens y llaves de acceso fuera de los scripts que pueden circular.

### 6. Descarga de datos

Lo más importante del script. Primero consulta cuántos registros hay en cada estado, luego los descarga en bloques de hasta 1,000 registros por llamada (límite de la API). Si una llamada falla, lo intenta hasta 4 veces antes de reportar el error. Esto permite descargar estados completos sin perder datos. El intento de 4 veces puede extenderse, sin embargo, en las pruebas hechas fue suficiente ese número de intentos.

### 7. Preparación geográfica y clasificación

Una vez descargados los datos, el script hace dos cosas importantes:

#### Geografía

De manera opcional, el script puede construir identificadores analíticos únicos por colonia y por micro-zona (AGEB + manzana) que no existen en el DENUE original. Esto facilita cruzar estos datos con otras fuentes a nivel muy local. Es importante aclarar que estos identificadores son de uso analítico propio, no son claves oficiales del INEGI.

#### Clasificación religiosa

Aquí viene una limitación importante que conviene transparentar: el DENUE no tiene un campo de denominación religiosa. El único dato disponible es el nombre del establecimiento y, en algunos casos, su razón social. El script analiza esos textos buscando palabras clave (por ejemplo, “Parroquia”, “Salón del Reino”, “Adventista” o “Mezquita”) para inferir tentativamente una religión. A cada registro le asigna un nivel de confianza (alta, media-alta, media, baja o muy baja). Los casos donde no se puede inferir nada quedan marcados como “No identificable”. La clasificación prioriza los patrones encontrados en el nombre del establecimiento y después usa la razón social como respaldo. Además, el script genera un diagnóstico descriptivo y una muestra para revisión manual, pero no calcula por sí mismo una métrica formal de precisión.

| Religión inferida | Campo fuente | Palabras clave detectadas | Confianza |
|---|---|---|---|
| Testigos de Jehová | nombre | `TESTIGOS DE JEHOVA, SALON DEL REINO` | Alta |
| Testigos de Jehová | razón social | `TESTIGOS DE JEHOVA` | Baja |
| Santos de los Últimos Días | nombre | `SANTOS DE LOS ULTIMOS DIAS, JESUCRISTO DE LOS SANTOS, MORMON` | Alta |
| Santos de los Últimos Días | razón social | `SANTOS DE LOS ULTIMOS DIAS, MORMON` | Baja |
| Católica | nombre | `PARROQUIA, CAPILLA CATOLIC, DIOCESIS, CATEDRAL, BASILICA, SANTUARIO, SEMINARIO CATOLIC, TEMPLO CATOLIC, IGLESIA CATOLIC, RECTORIA, PRELATURA, VICARIA, NUESTRA SENORA, NTRA SRA, VIRGEN DE, INMACULADA CONCEPCION, MARIA AUXILIADORA, SAN JUAN BAUTISTA, TEMPLO CATOLIC, TEMPLO EXPIATORIO` | Alta |
| Católica (probable) | nombre | `CAPILLA` | Media |
| Católica | razón social | `CATOLIC, PARROQUIA, DIOCESIS, CATEDRAL` | Baja |
| Adventista | nombre | `ADVENTISTA` | Alta |
| Adventista | razón social | `ADVENTISTA` | Baja |
| Luz del Mundo | nombre | `LUZ DEL MUNDO, IGLESIA DE DIOS VIVO, HERMOSA PROVINCIA` | Alta |
| Luz del Mundo | razón social | `LUZ DEL MUNDO, IGLESIA DE DIOS VIVO, HERMOSA PROVINCIA` | Baja |
| Protestante/Evangélica | nombre | `PRESBITER, METODIST, BAUTIST, PENTECOST, ASAMBLEA DE DIOS, ASAMBLEAS DE DIOS, EVANGELICA, EVANGELICO, CRISTIANA, CRISTIANO, JESUCRITSO, CARISMAT, TEMPLO CRISTIANO, TEMPLO EVANGELICO, TEMPLO PENTECOST, CENTRO CRISTIANO, CASA DE ORACION, MINSTERIO` | Media-alta |
| Protestante/Evangélica | razón social | `PRESBITER, METODIST, BAUTIST, PENTECOST, ASAMBLEA DE DIOS, EVANGELICA, EVANGELICO, CRISTIANA, CRISTIANO, JESUCRITSO, CARISMAT` | Baja |
| Judía | nombre | `SINAGOGA, JUDIA, JUDIO, HEBRE` | Alta |
| Judía | razón social | `SINAGOGA, JUDIA, JUDIO` | Baja |
| Islámica | nombre | `MEZQUITA, ISLAMICA, ISLAMICO, MUSLIM` | Alta |
| Islámica | razón social | `ISLAMICA, ISLAMICO, MUSLIM` | Baja |
| Templo (sin denominación) | nombre | `TEMPLO` | Baja |
| Iglesia (sin denominación) | nombre | `IGLESIA` | Baja |
| No identificable | — | `(ningún patrón coincide)` | Muy baja |

### 8. Exportación

El script guarda los resultados como CSV (uno por estado o uno consolidado, según se elija) y/o en formato `.RData`. Los nombres de archivo se construyen automáticamente a partir de un prefijo y de la entidad o conjunto de entidades seleccionadas. Si se exporta un solo CSV consolidado, el nombre sigue la forma `[prefijo]_[estado_o_estados].csv`; si se exporta un CSV por entidad, la forma es `[prefijo]_[clave_estado]_[estado].csv`. Cuando se descargan las 32 entidades, el sufijo usado es `toda_la_republica`. El archivo `.RData` utiliza la misma base de nombre.

### 9. Interfaz interactiva

Todo lo anterior se activa mediante un menú de preguntas en consola. Quien corre el script solo necesita indicar qué entidades quiere descargar, si desea exportar los resultados a CSV, en qué directorio guardarlos, si quiere un solo CSV consolidado o un archivo por entidad, qué prefijo usar para el nombre de los archivos, si desea guardar también el objeto final en RData y si quiere generar identificadores analíticos para colonia. Antes de ejecutar la descarga, el script imprime un resumen con la configuración elegida y solicita confirmación. No es necesario editar el código.

### 10. Ejecución y resumen final

Al terminar, el script imprime un resumen con cuántos establecimientos recibieron una religión inferida, cuántos casos quedaron con confianza baja o muy baja y cuántas colonias quedaron bien identificadas. Si se descargó más de una entidad, también imprime un resumen por entidad.

### Autor: Adrián Mauricio Aguilar Orta
