# RERO Coltefinanciera

Repositorio primario del sistema RERO (Riesgo Operativo) construido por Pronus Control para Coltefinanciera. Contiene todo lo necesario para ejecutar la aplicacion Shiny, integrarla con SQL Server, automatizar cargas en Azure Blob Storage y reproducir la solucion en nuevas entidades financieras.

> Ultima actualizacion: 4 de febrero de 2026.

## Panorama general

- **Proposito:** Gestion integral del riesgo operativo (SARO) con modulos para riesgos, controles, eventos, estadisticas descriptivas, mensajeria y reporteria.
- **Stack:** R 4.3+, Shiny, AzureStor, DBI/odbc, Azure Blob Storage, SQL Server, APIs SAC E y correos automaticos via `emayili`.
- **Arquitectura:** Scripts UI (`ui_scripts`), logica servidor (`server_scripts`), funciones reutilizables (`Funciones`), assets (`www`) y scripts de soporte (`Bases`, `Otros`, `Almacenamiento`).
- **Documentacion extendida:** `Documentacion/Documentacion.mkd` describe cada modulo, flujos y referencias visuales.

## Modulos funcionales

| Modulo | Que cubre | Scripts clave |
| --- | --- | --- |
| Administracion | Delegar/remover directores, credenciales, organigrama | `ui_scripts/AdminUI.R`, `server_scripts/AdminServer.R` |
| Estadisticas descriptivas | Mapas de calor, eros, riesgos, conciliacion automatica | `ui_scripts/Estadisticas_DescriptivasUI.R`, `server_scripts/EstadisticasServer.R` |
| Riesgos | Creacion, asociacion y aprobacion del flujo creador-lider-director | `ui_scripts/RiesgosUI.R`, `server_scripts/RiesgosServer.R` |
| Controles | Creacion, asociacion y calculo de mitigaciones/impactos | `ui_scripts/ControlesUI.R`, `server_scripts/ControlesServer.R`, `Funciones/funciones_controles.R` |
| Eventos de riesgo (EROS) | Captura y seguimiento de eventos | `ui_scripts/CasosUI.R`, `server_scripts/ErosServer.R` |
| Gestor RO | Casos por aprobar, contabilidad, mensajeria, plan de accion, reporterias | `ui_scripts/GestorUI.R`, `server_scripts/GestorServer.R` y subtabs asociados |

## Estructura del repositorio

```
.
├── Bases/                # Scripts para actualizar VERRO y tablas auxiliares
├── Funciones/            # Funciones reutilizables (riesgos, controles, gestor, etc.)
├── server_scripts/       # Logica server Shiny por modulo
├── ui_scripts/           # Componentes UI (pantallas, modales, helpers)
├── www/                  # Recursos estaticos (css, imagenes, JS auth)
├── Otros/                # Migraciones, notebooks y SQL auxiliares
├── Almacenamiento/       # Scripts para interactuar con blob y triggers
├── API/                  # Documentacion y coleccion Postman de SAC E
├── Documentacion/        # Manual funcional y capturas
├── Dockerfile            # Imagen base rocker con ODBC y librerias
└── main.R                # Punto de entrada Shiny (carga librerias, fuentes y auth)
```

> Para la descripcion completa de carpetas consultar la seccion **Estructura del repositorio** dentro de `Documentacion/Documentacion.mkd`.

## Integraciones y datos

### Bases de datos SQL Server

Ambientes disponibles:

| DB | Uso | Notas |
| --- | --- | --- |
| `ColtefinancieraDB` | Desarrollo | Cambiar el nombre en `main.R` y `ui_scripts/0. tablas requeridas.R` para apuntar a otro ambiente. |
| `ColtefinancieraDBpruebas` | QA | Replica para pruebas funcionales. |
| `ColtefinancieraDB_PRD` | Produccion | Utilizada en despliegues productivos. |
| `ColtefinancieraDB_DEMO` | Demo | Datos anonimizados para presentaciones. |

Tablas principales: `Riesgos1`, `Controles1`, `EROS`, `Casos1`, `Gestor`, `PlanAccionEROS`, `Organigrama`, `OrganigramaCOLTE`, `OrganigramaSARO`, `credenciales_rero`, `MensajesEROS`, `SeguimientoEROS`, entre otras documentadas en `Documentacion/Documentacion.mkd`.

### Azure Blob Storage

- Cuenta: `pronuscontrolprdstgeacct`.
- Contenedor: `rcp`.
- Carpetas relevantes: `Coltefinanciera/SARO/Data_RCP`, `.../Archivos_EROS`, `.../Mayores`, `.../People_soft`, `.../Migraciones`.
- `main.R` descarga `bases.rds` y `bases_IPI.rds` mediante SAS almacenado en la tabla `AzureKey` de `PronusControlDB`.

### APIs SAC E

- Desarrollo / QA / Produccion desplegados en Azure App Service (`apicoltepruebas-*.azurewebsites.net`, `apicolte-*.azurewebsites.net`).
- Coleccion Postman en `API/Registro API Colte.postman_collection.json`.

### Automatizaciones, correos y notificaciones

- Correos automaticos para cada accion relevante del flujo SARO (`emayili` + credenciales SMTP en `.Renviron`).
- Github Actions (`.github/workflows/correr_bases.yaml`) reservado para automatizar cargas de bases (en construccion).

## Requisitos previos

1. **R 4.3+** y Rtools 4.3 (Windows) o build-essential (Linux).
2. **ODBC Driver 17 para SQL Server** (`msodbcsql17` en Debian/Ubuntu, instalacion descrita en `Dockerfile`).
3. **Acceso a Azure**: SAS/clave del contenedor y credenciales de las DBs (almacenarlas como variables de entorno, nunca en el codigo).
4. **Permisos sobre Blob Storage y SQL Server** para lectura/escritura.
5. (Opcional) Docker si se desea desplegar via contenedor.

## Configuracion rapida

1. **Clonar el repositorio**
   ```bash
   git clone git@github.com:Pronus-Control/RERO-Coltefinanciera.git
   cd RERO-Coltefinanciera
   ```
2. **Configurar variables de entorno**
   - Copiar `.Renviron` (o crear uno nuevo) con valores reales:
     ```ini
     # .Renviron (ejemplo)
     COLTE_SQL_SERVER="coltefinanciera-rcp-server.database.windows.net"
     COLTE_SQL_DB="ColtefinancieraDB"
     COLTE_SQL_UID="admin_colte"
     COLTE_SQL_PWD="********"
     PRONUS_CONTROL_SERVER="pronus-control-rcp-server.database.windows.net"
     PRONUS_CONTROL_DB="PronusControlDB"
     AZURE_STORAGE_SAS="sv=...&sig=..."
     AZURE_STORAGE_CONTAINER="rcp"
     SMTP_USER="alerts@dominio.com"
     SMTP_PWD="********"
     ```
   - Nunca versionar archivos con secretos.
3. **Instalar librerias de R**
   ```bash
   Rscript -e "install.packages('pacman'); pacman::p_load(shiny, AzureStor, odbc, DBI, dplyr, tidyr, stringr, purrr, shinyWidgets, shinydashboard, shinycustomloader, reactable, lubridate, crayon, shinymanager, shinyjs, DT, glue, openxlsx, shinyalert, plotly, htmlwidgets, ggplot2, bslib, digest, scales, bizdays, timeDate, shinyBS, httr, jsonlite, emayili)"
   ```
4. **Sincronizar bases del cliente**
   - Descargar `Coltefinanciera/SARO/Data_RCP/bases.rds` y `bases_IPI.rds` al blob correspondiente o ejecutar `Bases/bases.R` para recalcular (actualizando `NOMBRE_ARCHIVO_VERRO`).
5. **Ejecutar la aplicacion**
   ```bash
   R -e "shiny::runApp('main.R', port = 3838, host = '0.0.0.0')"
   ```
   - Para entornos sin `SHINY_PORT`, `main.R` usara la configuracion local y descargara las bases automaticamente.

## Operacion y mantenimiento

- **Actualizacion mensual del VERRO:** editar `NOMBRE_ARCHIVO_VERRO` en `Bases/bases.R`, subir el archivo mas reciente a `Coltefinanciera/SARO/Mayores/` y ejecutar el script (append/replace segun tabla).
- **Migraciones y soporte:** carpeta `Otros/` contiene scripts `subir.R`, `Matriz_SeguimientoEROS.py`, `MigrarRiesgosInactivos.R`, etc. Revisar cada notebook antes de ejecutarla porque el layout puede variar segun el archivo fuente.
- **Mensajeria y adjuntos:** `www/auth.js` maneja el login con Microsoft; los mensajes y adjuntos se guardan en blob (`Archivos_EROS`). Verificar rutas antes de copiar a otra entidad.
- **Triggers y stored procedures:** `Almacenamiento/SQL scripts` y `Otros/TipodeDato*.sql` definen la estructura requerida para las tablas de SQL Server.

## Despliegue

### Docker (recomendado para QA/produccion)

```bash
docker build -t rero-colte .
docker run --env-file .Renviron -p 3838:3838 rero-colte
```

- La imagen base `rocker/r-ver` instala `msodbcsql17` y todas las librerias; solo se requiere proveer las variables de entorno.
- Integrar con Azure Web App for Containers o con Posit Connect segun el flujo del cliente.

### RStudio / Posit Connect

- Abrir `RERO-Coltefinanciera.Rproj`.
- Configurar el archivo `.Renviron` dentro del servidor.
- Publicar `main.R` asegurando el acceso a drivers ODBC y Azure.

## Reproducibilidad para nuevas entidades

1. Copiar el repositorio y clonar la carpeta del blob `Coltefinanciera/SARO` a la nueva entidad (ajustar rutas y permisos).
2. Crear las tres bases (DEV, QA, PRD) en SQL Server con las tablas, triggers, llaves y restricciones indicadas en `Documentacion/Documentacion.mkd`.
3. Migrar datos historicos (riesgos, controles, eventos, mensajes, organigramas) usando los scripts en `Otros/`.
4. Ajustar correos electronicos, mensajes automatizados y rutas de almacenamiento para evitar cruces entre entidades.
5. Generar credenciales y roles iniciales (`OrganigramaSARO`, `OrganigramaCOLTE`, `credenciales_rero`).
6. Configurar backup diario de las tablas criticas y monitorear ejecuciones (especialmente el calculo del VERRO).

## Recursos utiles

- `Documentacion/Documentacion.mkd`: manual funcional completo, metodologias, capturas y flujos.
- `API/`: coleccion Postman y campos estandar del servicio SAC E.
- `Bases/VerRo/`: scripts de calculo e insumos auxiliares.
- `Landing_page/`: plantillas HTML para paginas de inicio (marketing/usuarios).
