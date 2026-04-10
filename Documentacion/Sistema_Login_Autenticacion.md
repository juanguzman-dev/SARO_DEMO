# Sistema de Login y Autenticacion

## 1. Flujo de Login

### Framework

Se utiliza el paquete `shinymanager` (importado en `app.R:20`).

La aplicacion esta envuelta en `secure_app()` (`app.R:149`), que muestra un formulario de login con etiquetas personalizadas en espanol antes de permitir el acceso al contenido protegido.

**Etiquetas del formulario** (`app.R:94-101`):

- "Username:" -> "Nombre de Usuario:"
- "Password:" -> "Contrasena:"
- "Login" -> "Iniciar sesion"
- Mensaje de error: "El usuario o contrasena son incorrectos"

### Validacion de credenciales

La funcion `my_custom_check_creds()` en `app.R:103-143` es una **closure** (funcion que retorna otra funcion). Cada vez que un usuario intenta loguearse:

1. Abre una **conexion nueva** a Azure SQL Server.
2. Ejecuta la consulta:
   ```sql
   SELECT * FROM credenciales_rero WHERE "Usera" = (user) AND "Passwor" = (password)
   ```
3. Si hay resultados (`nrow(res) > 0`), retorna `result = TRUE` con los datos del usuario.
4. Si no hay resultados, retorna `result = FALSE`.
5. La conexion se cierra automaticamente con `on.exit(dbDisconnect(...))`.

**Datos retornados en login exitoso** (`app.R:138`):

| Campo     | Valor                        |
|-----------|------------------------------|
| `user`    | Nombre de usuario            |
| `persona` | Nombre completo (`Nombre`)   |
| `enter`   | Timestamp del login          |
| `perfil`  | Perfil del usuario           |
| `correo`  | Correo electronico           |

### Flujo completo

1. El usuario ingresa usuario y contrasena en el formulario de `shinymanager`.
2. `secure_server()` invoca `my_custom_check_creds()` (`app.R:227`).
3. Se abre conexion a BD, se ejecuta el query contra `credenciales_rero`.
4. Si el login es exitoso, se renderiza la UI protegida (`secure_navbar`) (`app.R:205`).
5. Si falla, se muestra el mensaje de error.

---

## 2. Almacenamiento de Usuarios

### Base de datos

- **Servidor**: Azure SQL Server (`coltefinanciera-rcp-server.database.windows.net`)
- **Base de datos**: `ColtefinancieraDB`
- **Usuario admin**: `admin_colte`

### Tabla principal: `credenciales_rero`

| Campo    | Descripcion                              |
|----------|------------------------------------------|
| `Nombre` | Nombre completo del usuario              |
| `Correo` | Correo electronico corporativo           |
| `Usera`  | Nombre de usuario (parte antes del @ del correo) |
| `Passwor`| Contrasena (almacenada en texto plano)   |
| `perfil` | Perfil/rol asignado                      |

### Carga en memoria

Al iniciar la aplicacion, en `ui_scripts/0. tablas requeridas.R:31-34`, se carga la tabla completa en un dataframe estatico:

```r
credenciales <- dbReadTable(con_pronus_dg, "credenciales_rero") %>%
  mutate(Correo = if_else(str_detect(Correo, "coltefinanciera.com.co"),
                          str_replace(Correo, "(coltefinanciera\\.com\\.co).*", "\\1"),
                          Correo))
```

Este dataframe **no se actualiza** durante la ejecucion de la app. Solo se refresca al reiniciar.

---

## 3. Tablas Organizacionales (Roles y Permisos)

Se cargan al inicio en `ui_scripts/0. tablas requeridas.R:53-57`:

### OrganigramaSARO (Linea 55)

Estructura del equipo SARO (Seguridad y Administracion de Riesgo Operacional).

| Campo      | Tipo    | Descripcion                                        |
|------------|---------|----------------------------------------------------|
| `CARGO`    | Texto   | Cargo del empleado                                 |
| `NOMBRE`   | Texto   | Nombre completo                                    |
| `CORREO`   | Texto   | Correo electronico                                 |
| `DIRECTOR` | Entero  | 0 = No director, 1 = Director original, 2 = Delegado |
| `ANALISTA` | Entero  | 1 = Miembro analista del equipo SARO               |

### OrganigramaCOLTE (Linea 57)

Estructura general de empleados de Coltefinanciera.

| Campo      | Tipo   | Descripcion                                   |
|------------|--------|-----------------------------------------------|
| `TIPO DOC` | Texto  | Tipo de documento de identidad                |
| `DOCUMENTO`| Texto  | Numero de documento                           |
| `NOMBRE`   | Texto  | Nombre completo                               |
| `CORREO`   | Texto  | Correo electronico                            |
| `CARGO`    | Texto  | Cargo en la organizacion                      |
| `APROBADOR`| Entero | 0 = Usuario regular, 1 = Lider/Aprobador      |

### Organigrama (Linea 53)

Mapeo general de subprocesos a responsables.

---

## 4. Perfiles y Roles

### Jerarquia de roles

#### 1. Director / Coordinador de Riesgo Operacional

- **Condicion**: `DIRECTOR != 0` en `OrganigramaSARO`
- **Permisos**:
  - Acceso total a todas las pestanas de la aplicacion
  - Ve **todos** los casos (incluidos no asignados y pendientes de aprobacion)
  - Puede delegar y remover perfiles de administrador
  - Gestion de credenciales (crear/eliminar usuarios)
  - Configuracion del organigrama
  - Acceso a logs del sistema
- **Subtabs admin** (5 tabs): Delegar Admin, Remover Admin, Credenciales, Organigrama, Logs

#### 2. Analista SARO

- **Condicion**: Nombre presente en `OrganigramaSARO$NOMBRE` (con `DIRECTOR == 0`)
- **Permisos**:
  - Acceso completo a todas las pestanas
  - No puede delegar/remover perfiles de admin
  - No puede gestionar credenciales
- **Subtabs admin** (2 tabs): Organigrama, Logs

#### 3. Lider / Aprobador

- **Condicion**: `APROBADOR == 1` en `OrganigramaCOLTE`
- **Permisos**:
  - Puede aprobar casos asignados a su equipo
  - Ve casos con `Aprobacion == 0` asignados a el
  - Acceso intermedio a la aplicacion

#### 4. Usuario Regular

- **Condicion**: No esta en organigramaSARO ni es aprobador
- **Permisos**:
  - Solo ve casos asignados directamente a el
  - Acceso limitado a: Home, Administrador (solo lectura), Casos, Gestor

### Determinacion del rol en sesion

En `app.R:254-267`, al loguearse se determina el valor de `director_val()`:

```r
director_val <- reactiveVal(0)

observe({
  req(persona())
  if (persona() %in% organigramaSARO$NOMBRE) {
    director_val(
      organigramaSARO %>%
        filter(NOMBRE == persona()) %>%
        pull(DIRECTOR)
    )
  } else {
    director_val(0)
  }
})
```

---

## 5. Control de Acceso

### Navegacion dinamica (Pestanas)

Definida en `app.R:270-334`. La logica es:

```
Si director_val() != 0 (es Director)
  -> Todas las pestanas: Home, Administrador, Estadisticas Descriptivas,
     Riesgos, Controles, Eventos de Riesgo Operativo, Gestion de Riesgo Operativo

Si persona() esta en organigramaSARO$NOMBRE (es miembro SARO)
  -> Todas las pestanas (mismo acceso que Director en navegacion)

Si no (usuario regular)
  -> Solo: Home, Administrador (vista limitada), Casos, Gestor
```

### Panel de Administracion

Definido en `server_scripts/Admin_subtabs.R:5-31`:

| Subtab                          | Director | SARO no-director | Otros |
|---------------------------------|----------|-------------------|-------|
| Delegar Perfiles Administrador  | Si       | No                | No    |
| Remover Perfiles Administrador  | Si       | No                | No    |
| Credenciales                    | Si       | No                | No    |
| Organigrama                     | Si       | Si                | No    |
| Logs                            | Si       | Si                | No    |

### Cadena de Aprobacion

Definida en `Funciones/funciones_controles.R:18-62`. Dependiendo de quien crea un caso:

| Creador                   | Aprobacion Creador | Aprobacion Lider | Aprobacion Director |
|---------------------------|--------------------|------------------|---------------------|
| Director + Lider          | 1 (auto)           | 1 (auto)         | 1 (auto)            |
| Solo Lider                | 1 (auto)           | 1 (auto)         | 0 (pendiente)       |
| Solo Director             | 1 (auto)           | 0 (pendiente)    | 1 (auto)            |
| Usuario Regular           | 1 (auto)           | 0 (pendiente)    | 0 (pendiente)       |

### Filtrado de Casos por Rol

Definido en `Funciones/funciones_gestor.R:3-147`, funcion `casos_por_persona_seleccionar()`:

- **Director**: Ve todos los casos + casos no asignados + casos aprobados completos + pendientes de aprobacion del director. Excluye prefijos MR y MC.
- **Lider**: Ve casos con `Aprobacion == 0` asignados a el. Excluye MR, MC y aprobaciones all-zero.
- **Regular**: Ve casos con `Aprobacion == 0` asignados a el. Mismas exclusiones que Lider.

---

## 6. Gestion de Sesion

### Inicializacion

En `app.R:225-229`:

```r
server = function(input, output, session) {
  res_auth <- secure_server(
    check_credentials = my_custom_check_creds()
  )
```

### Variables reactivas de sesion

| Variable           | Tipo           | Descripcion                               | Archivo/Linea        |
|--------------------|----------------|-------------------------------------------|----------------------|
| `auth_output()`    | reactive       | Estado completo de autenticacion          | `app.R:231-233`     |
| `persona()`        | reactive       | Nombre del usuario logueado               | `app.R:236-238`     |
| `cargo()`          | reactive       | Cargo del usuario en el organigrama       | `app.R:240-245`     |
| `director_val()`   | reactiveVal    | Nivel de director (0, 1 o 2)             | `app.R:254-267`     |
| `correo_persona()` | reactive       | Correo del usuario (limpio)               | `app.R:347-351`     |
| `es_personal_saro` | reactive output| Boolean: es miembro del equipo SARO       | `app.R:354-358`     |

### Polling de datos en tiempo real

Definido en `app.R:368-426`. Datos que se refrescan periodicamente durante la sesion:

| Variable                   | Intervalo | Descripcion                          |
|----------------------------|-----------|--------------------------------------|
| `casos_activos`            | 5 seg     | Casos activos del sistema            |
| `mensajes_ero`             | 4 seg     | Mensajes de eventos de riesgo        |
| `casos_pendientes`         | 4 seg     | Casos pendientes de aprobacion       |
| `eros`                     | 15 seg    | Eventos de riesgo operativo          |
| `eros_pendientes`          | 10 seg    | EROs pendientes                      |
| `plan_accion_pendiente`    | 10 seg    | Planes de accion pendientes          |
| `controles_colte_poll`     | 10 seg    | Controles actualizados               |
| `riesgos_colte_poll`       | 10 seg    | Riesgos actualizados                 |

### Cierre de sesion

Manejado por el mecanismo built-in de `shinymanager`. Al cerrar sesion, el estado se descarta y se redirige al formulario de login.

---

## 7. Gestion de Usuarios (CRUD)

### Crear usuario

Definido en `server_scripts/AdminServer.R:125-214`.

Al crear un usuario se insertan registros en **tres tablas**:

1. **`credenciales_rero`**: Nombre, Correo, Usera (parte antes del @), Passwor (numero de cedula).
2. **`OrganigramaCOLTE`**: Tipo doc, Documento, Nombre, Correo, Cargo, Aprobador.
3. **`OrganigramaSARO`** (solo si se marca "equipo SARO"): Cargo, Nombre, Correo, Director=0, Analista=1.

**Nota**: La contrasena por defecto es el numero de cedula del usuario (`input$cedula_credencial`).

### Eliminar usuario

Definido en `server_scripts/AdminServer.R:217+`.

Se ejecuta un `DELETE FROM credenciales_rero WHERE Nombre = ?`.

### Delegar perfil de Director

Definido en `server_scripts/AdminServer.R:5-105`.

- **Delegar**: `UPDATE OrganigramaSARO SET DIRECTOR = 2 WHERE NOMBRE = (seleccionado)`
- **Remover**: `UPDATE OrganigramaSARO SET DIRECTOR = 0 WHERE NOMBRE = (seleccionado)`

---

## 8. Impacto de Cambios: Reinicio vs. Tiempo Real

### Explicacion tecnica: por que existe esta limitacion

Shiny ejecuta el codigo de dos formas distintas segun donde este ubicado:

1. **Codigo fuera de `server` y `ui`** (nivel superior del archivo `app.R` y archivos cargados con `source()`): se ejecuta **una sola vez** cuando la aplicacion arranca. Este codigo vive en el **entorno global** y es compartido por todas las sesiones de todos los usuarios.

2. **Codigo dentro de `server = function(input, output, session) { ... }`**: se ejecuta **una vez por cada sesion** (cada vez que un usuario abre o refresca la app en su navegador).

El archivo `ui_scripts/0. tablas requeridas.R` se carga via `source()` al nivel superior, por lo que las variables que define (`credenciales`, `organigramaSARO`, `organigramaCOLTE`, `organigrama`) son **snapshots estaticos** tomados al momento del arranque. Permanecen en memoria sin cambios hasta que la aplicacion se reinicia.

En contraste, la funcion `my_custom_check_creds()` se ejecuta **dentro del contexto de `secure_server()`** en cada intento de login, creando una conexion fresca a la BD cada vez.

### Resumen rapido

| Accion                                               | Requiere reinicio? | Razon                                                    |
|------------------------------------------------------|--------------------|----------------------------------------------------------|
| Nuevo usuario quiere **loguearse**                   | **No**             | `my_custom_check_creds()` consulta la BD en tiempo real  |
| Nuevo usuario aparezca en **dropdown de eliminar**   | **Si**             | `credenciales$Nombre` se cargo al inicio                 |
| Nuevo usuario tenga **permisos correctos**           | **Si**             | `organigramaSARO` y `organigramaCOLTE` son estaticos     |
| Cambiar rol de un usuario existente                  | **Si**             | Organigramas en memoria no se refrescan                  |
| Usuario vea las **pestanas correctas**               | **Si**             | La logica de navegacion usa organigramas estaticos        |
| Delegar perfil de Director                           | **Si**             | `organigramaSARO` en memoria no refleja el UPDATE        |
| Remover perfil de Director                           | **Si**             | Misma razon                                              |

### Analisis detallado de cada caso

#### Caso 1: Crear un usuario nuevo

**Que pasa en la BD**: Se insertan registros en `credenciales_rero`, `OrganigramaCOLTE` y opcionalmente `OrganigramaSARO` (`AdminServer.R:125-214`).

**Que pasa en memoria**: Nada. Las variables `credenciales`, `organigramaCOLTE` y `organigramaSARO` siguen con los datos del arranque.

**Consecuencias sin reiniciar**:

- El usuario nuevo **puede loguearse** (la autenticacion va directo a BD).
- Al loguearse, `persona()` tendra su nombre correctamente (viene del query de login).
- **Pero** `director_val()` siempre sera `0` porque `organigramaSARO` en memoria no lo contiene:
  ```r
  # app.R:254-267
  if (persona() %in% organigramaSARO$NOMBRE) {
    director_val(organigramaSARO %>% filter(NOMBRE == persona()) %>% pull(DIRECTOR))
  } else {
    director_val(0)  # <-- siempre cae aqui para usuarios nuevos
  }
  ```
- La navegacion le mostrara **solo pestanas de usuario regular** (Home, Administrador limitado, Casos, Gestor), incluso si fue registrado como miembro SARO o lider.
- No aparecera en el dropdown de "Eliminar Usuario" (`Admin_subtabs.R:186`), porque `credenciales$Nombre` es estatico.

#### Caso 2: Eliminar un usuario

**Que pasa en la BD**: Se ejecuta `DELETE FROM credenciales_rero WHERE Nombre = ?` (`AdminServer.R:217+`).

**Que pasa en memoria**: Nada. El nombre sigue en `credenciales$Nombre`.

**Consecuencias sin reiniciar**:

- El usuario eliminado **ya no podra loguearse** (la autenticacion consulta la BD en tiempo real).
- **Pero** su nombre seguira apareciendo en el dropdown de "Eliminar Usuario" hasta el reinicio.
- Si alguien intenta eliminarlo de nuevo, el DELETE no encontrara el registro (no causa error, pero es confuso para el admin).

#### Caso 3: Delegar perfil de Director

**Que pasa en la BD**: `UPDATE OrganigramaSARO SET DIRECTOR = 2 WHERE NOMBRE = (nombre)` (`AdminServer.R:60-89`).

**Que pasa en memoria**: `organigramaSARO` sigue mostrando `DIRECTOR = 0` para esa persona.

**Consecuencias sin reiniciar**:

- Si el usuario delegado ya tiene sesion abierta, su `director_val()` sigue siendo `0`.
- No vera las pestanas de director (Estadisticas, Riesgos, Controles, ERO, Gestion completa).
- No tendra acceso a subtabs de admin exclusivos de director (Delegar, Remover, Credenciales).
- La cadena de aprobacion en `funciones_controles.R:18-62` no lo reconocera como director.
- **Necesita reiniciar la app Y volver a loguearse** para que el cambio surta efecto.

#### Caso 4: Remover perfil de Director

**Que pasa en la BD**: `UPDATE OrganigramaSARO SET DIRECTOR = 0 WHERE NOMBRE = (nombre)` (`AdminServer.R:96-125`).

**Que pasa en memoria**: `organigramaSARO` sigue mostrando el valor anterior de `DIRECTOR`.

**Consecuencias sin reiniciar**:

- El usuario removido **seguira teniendo acceso de director** en su sesion activa.
- Podra seguir delegando/removiendo perfiles, gestionando credenciales, y viendo todos los casos.
- **Riesgo de seguridad**: un usuario al que se le revoco acceso mantiene privilegios elevados hasta el reinicio.

#### Caso 5: Cambiar el cargo o rol de aprobador de un usuario

**Que pasa en la BD**: Se modifica `OrganigramaCOLTE` (campo `APROBADOR` o `CARGO`).

**Que pasa en memoria**: `organigramaCOLTE` no refleja el cambio.

**Consecuencias sin reiniciar**:

- La funcion `cargo()` en `app.R:240-245` consulta `organigramaCOLTE` en memoria:
  ```r
  cargo = reactive({
    req(persona())
    organigramaCOLTE %>% filter(NOMBRE == persona()) %>% pull(CARGO)
  })
  ```
- El filtrado de casos en `funciones_gestor.R` usara el cargo y rol de aprobador anteriores.
- Un usuario promovido a lider no vera los casos de su equipo. Un lider degradado seguira viendo casos que ya no le corresponden.

### Que sucede al reiniciar la aplicacion en produccion

Al reiniciar `app.R`, el archivo `ui_scripts/0. tablas requeridas.R` se ejecuta nuevamente. Esto:

1. Abre una conexion nueva a la BD.
2. Ejecuta `dbReadTable()` para cada tabla, descargando los datos **actualizados**.
3. Las variables `credenciales`, `organigramaSARO`, `organigramaCOLTE` y `organigrama` se reescriben con los datos frescos.
4. **Todas las sesiones activas se cierran** (los usuarios deben volver a loguearse).
5. Al loguearse de nuevo, cada usuario obtiene sus permisos actualizados.

---

## 9. Observaciones de Seguridad

1. **Contrasenas en texto plano**: Las contrasenas se almacenan sin hashing en la tabla `credenciales_rero` y se comparan directamente en la consulta SQL. Se recomienda implementar hashing (ej. `bcrypt`).

2. **Credenciales de BD hardcodeadas**: El servidor, usuario y contrasena de la base de datos estan escritos directamente en el codigo fuente (`app.R:110-125`). Se recomienda usar variables de entorno.

3. **Contrasena por defecto = Cedula**: Al crear un usuario, la contrasena por defecto es su numero de cedula (`AdminServer.R:151`). No se fuerza un cambio de contrasena en el primer login.

4. **Sin timeout de sesion**: No hay configuracion explicita de timeout. La sesion depende del comportamiento por defecto de Shiny.

5. **Sin proteccion contra fuerza bruta**: No hay limite de intentos de login ni bloqueo de cuenta.

---

## 10. Archivos Clave

| Proposito                        | Archivo                                    | Lineas Clave   |
|----------------------------------|--------------------------------------------|----------------|
| Logica de login                  | `app.R`                                   | 103-143        |
| UI del login                     | `app.R`                                   | 149-219        |
| Carga de tablas al inicio        | `ui_scripts/0. tablas requeridas.R`        | 31-57          |
| Navegacion por rol               | `app.R`                                   | 270-334        |
| Variables de sesion              | `app.R`                                   | 231-267        |
| Polling de datos                 | `app.R`                                   | 368-426        |
| Subtabs de admin                 | `server_scripts/Admin_subtabs.R`           | 5-51           |
| CRUD de usuarios y delegacion    | `server_scripts/AdminServer.R`             | 5-214          |
| Filtrado de casos por rol        | `Funciones/funciones_gestor.R`             | 3-147          |
| Cadena de aprobacion             | `Funciones/funciones_controles.R`          | 18-62          |
