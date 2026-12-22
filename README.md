# Investigación UPC Aguachica

Sitio de los grupos de investigación de la Universidad Popular del Cesar, Seccional Aguachica. Hecho con Quarto y R, publicado con GitHub Pages. Los datos salen de las páginas públicas GrupLAC (ScienTI, Minciencias).

## Actualización

- **Automática:** cada domingo en la madrugada, con `.github/workflows/publicar.yml`.
- **A mano en GitHub:** Actions > Actualizar y publicar > Run workflow.
- **Desde el PC, si ScienTI no le responde a GitHub:** `Rscript R/actualizar.R`, luego Commit y Push.

Si ScienTI falla, el sitio sigue publicado con los últimos datos buenos y la corrida sale en rojo.

## Qué se edita a mano

| Archivo | Contenido |
|---|---|
| `grupos.csv` | Lista de grupos. `activo = si` descarga sus datos y lo muestra en la portada; `activo = datos` solo los descarga, mientras se arma su página |
| `contenido/econfi/mision.md` | Texto de "Qué hacemos" |
| `contenido/econfi/semilleros.csv` | Semilleros del grupo |
| `contenido/econfi/repetidos.csv` | Productos registrados dos veces con títulos distintos. Solo se unen las filas con `unir = si` |
| `contenido/eventos.csv` | Eventos registrados con varios nombres, comunes a todos los grupos. Cada fila trae el nombre que se muestra, el año y el patrón que reconoce sus variantes. Solo se unen las filas con `unir = si` |
| `contenido/econfi/fichas.csv` | Excepciones de las fichas. Cada integrante actual con CvLAC público tiene ficha; aquí se escribe bien un nombre o se quita una con `publicar = no` |
| `imagenes/logos/<id>.png` | Logo del grupo, con el mismo `id` de `grupos.csv`. Sale en la portada y en la página del grupo |
| `imagenes/fotos/<id>/<nombre>.jpg` | Foto de un integrante, cuadrada. El nombre del archivo es el final de la dirección de su ficha, por ejemplo `juan-andres-guerrero-duran.jpg` |

Lo que está en `datos/` lo escribe el script; no se edita a mano. Para corregir un dato, se corrige en el CvLAC o el GrupLAC.

## Agregar un grupo

1. En `grupos.csv`, poner su número de GrupLAC en `nro` y `activo` en `si`.
2. Copiar la carpeta `econfi/` con el `id` del grupo y cambiar `G <- "econfi"` y los títulos en sus cuatro páginas.
3. Crear `contenido/<id>/` con `mision.md` y `semilleros.csv`.
4. En `_quarto.yml`, agregar `"<id>/*.qmd"` y `"<id>/integrante/*.qmd"` en `render` y cambiar su `href` en el menú por `<id>/index.qmd`.
5. Correr `Rscript R/actualizar.R`.

## Reglas de los datos

- Solo información pública. No se publican nombres de estudiantes de trabajos dirigidos ni actividades de jurado. En las fichas tampoco se publican nacionalidad, sexo ni experiencia laboral.
- Un producto registrado por varios integrantes, con el mismo tipo, título y año, cuenta una vez.
- "Artículos científicos" son los de la sección "Artículos publicados" del GrupLAC, incluidos los resúmenes cortos. Los de divulgación, prensa, reseñas y columnas van en "Otros artículos".
