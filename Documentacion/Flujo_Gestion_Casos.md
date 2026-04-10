# Flujo de Gestión de Casos - Sistema RERO

Este documento describe el flujo de estados de los casos en el módulo de Gestión de Riesgo Operativo, las tablas de base de datos involucradas y la lógica de negocio implementada.

---

## 1. Tablas de Base de Datos

### 1.1 Tabla `Gestor`

Controla el flujo de aprobaciones y determina quién puede ver cada caso.

| Campo | Tipo | Descripción |
|-------|------|-------------|
| `ID_Caso` | VARCHAR | Identificador único del caso (ej: CE-2689-Incidentes de riesgo operativo) |
| `Nombre` | VARCHAR | Nombre del usuario asignado. Si es 'NA', el caso está pendiente de asignación |
| `Responsable` | VARCHAR | Tipo de responsable: 'Delegado', 'Lider', 'Editor' |
| `Aprobacion` | INT | Estado de aprobación: 0 = Pendiente, 1 = Aprobado |
| `Iteracion` | INT | Número de iteración del caso |
| `Modificado` | INT | Indica si es un caso recuperado para modificación: 0 = No, 1 = Sí |

### 1.2 Tabla `CasosEros`

Almacena los casos en proceso de gestión con todo su historial de iteraciones.

| Campo | Tipo | Descripción |
|-------|------|-------------|
| `ID_Caso` | VARCHAR | Identificador único del caso |
| `Estado` | VARCHAR | Estado actual: 'Reportado', 'En estudio', 'Asignado', 'Finalizado', 'Reasignado', 'En edición', 'Cerrado' |
| `GestorCaso` | VARCHAR | Nombre del gestor asignado |
| `Iteracion` | INT | Número de iteración (0 = inicial, incrementa con cada cambio) |
| `Usuario` | VARCHAR | Usuario que realizó la última acción |
| `FechaReportado` | DATETIME | Fecha y hora del registro |
| ... | ... | Campos adicionales de información del evento |

### 1.3 Tabla `EROS`

Matriz final de eventos de riesgo operativo. Contiene los casos **cerrados** definitivamente.

| Campo | Tipo | Descripción |
|-------|------|-------------|
| `ID_Ero` | BIGINT | Identificador numérico único del evento |
| `Estado` | VARCHAR | Siempre 'Cerrado' (es la matriz final) |
| `Nombre` | VARCHAR | Nombre del gestor que cerró el caso |
| ... | ... | Campos consolidados del evento |

### 1.4 Tabla `SeguimientoEROS`

Registra el historial de cambios de estado y acciones sobre cada caso.

| Campo | Tipo | Descripción |
|-------|------|-------------|
| `ID_Caso` | VARCHAR | Identificador del caso |
| `Estado` | VARCHAR | Estado en ese momento |
| `Seguimiento` | VARCHAR | Descripción de la acción realizada |
| `Usuario` | VARCHAR | Usuario que realizó la acción |
| `Tipo_info` | VARCHAR | Tipo de información: 'Asignación de Gestor', 'Finalización', 'Cierre', etc. |
| `Motivo_cierre` | VARCHAR | Motivo del cierre: 'Resuelto', 'Duplicado', 'No aplica' |

### 1.5 Tabla `OrganigramaSARO`

Define los roles del equipo SARO (Sistema de Administración de Riesgo Operativo).

| Campo | Tipo | Descripción |
|-------|------|-------------|
| `NOMBRE` | VARCHAR | Nombre completo del usuario |
| `CORREO` | VARCHAR | Correo electrónico |
| `DIRECTOR` | INT | 1 = Es director, 0 = No es director |
| `ANALISTA` | INT | 1 = Es analista, 0 = No es analista |

### 1.6 Tabla `OrganigramaCOLTE`

Define los roles de los usuarios de Coltefinanciera.

| Campo | Tipo | Descripción |
|-------|------|-------------|
| `NOMBRE` | VARCHAR | Nombre completo del usuario |
| `CARGO` | VARCHAR | Cargo del usuario |
| `APROBADOR` | INT | 1 = Es aprobador/líder, 0 = No es aprobador |

---

## 2. Flujo de Estados

### 2.1 Diagrama de Estados

```
┌─────────────┐
│  Reportado  │  ← Usuario crea el evento
└──────┬──────┘
       │
       ▼
┌─────────────┐
│ En estudio  │  ← Estado inicial en el sistema
└──────┬──────┘
       │ Director asigna delegado
       ▼
┌─────────────┐     No aprueba    ┌─────────────┐
│  Asignado   │ ─────────────────►│ Reasignado  │
└──────┬──────┘                   └──────┬──────┘
       │ Gestor aprueba                  │
       ▼                                 │
┌─────────────┐                          │
│ Finalizado  │◄─────────────────────────┘
└──────┬──────┘
       │ Director cierra
       ▼
┌─────────────┐
│   Cerrado   │  → Se guarda en tabla EROS (matriz final)
└─────────────┘
       │
       │ Recuperar para modificar
       ▼
┌─────────────┐
│ En edición  │  → Vuelve al flujo desde Asignado
└─────────────┘
```

### 2.2 Transiciones de Estado

| Transición | Quién la ejecuta | Acción en la UI | Código fuente |
|------------|------------------|-----------------|---------------|
| En estudio → Asignado | Director | "Guardar" con delegado asignado | `GestorSubirGestServer.R:303-367` |
| Asignado → Finalizado | Gestor (no director) | "Guardar" con Aprobar = "Sí" | `GestorSubirGestServer.R:369-435` |
| Asignado → Reasignado | Gestor | "Guardar" con Aprobar = "No" | `GestorSubirGestServer.R:436-512` |
| Finalizado → Cerrado | Director | "Cerrar Caso" | `GestorSubirGestServer.R:1165-1384` |
| Cerrado → En edición | Director/SARO | "Modificar" en Gestionar Modificación | `GestorModificar.R:371-512` |

---

## 3. Lógica de Visibilidad de Casos

### 3.1 Función Principal

La función `casos_por_persona_seleccionar()` en `Funciones/funciones_gestor.R` determina qué casos puede ver cada usuario.

### 3.2 Reglas de Visibilidad

#### Director (`DIRECTOR = 1` en OrganigramaSARO)

Puede ver:
- Casos sin delegado asignado: `Responsable = 'Delegado'` AND `Nombre = 'NA'`
- Casos CE completamente aprobados: todas las filas tienen `Aprobacion = 1`
- Casos de riesgos/controles pendientes de su aprobación

```r
# Casos sin delegado
casos_activos %>%
  filter(Responsable == 'Delegado' & Nombre == 'NA')

# Casos CE aprobados
casos_activos %>%
  filter(startsWith(ID_Caso, "CE")) %>%
  group_by(ID_Caso) %>%
  filter(all(Aprobacion == 1))
```

#### Líder/Aprobador (`APROBADOR = 1` en OrganigramaCOLTE)

Puede ver:
- Casos donde está asignado y pendiente de aprobar: `Nombre = su_nombre` AND `Aprobacion = 0`
- Excluye casos donde TODAS las aprobaciones son 0

```r
casos_activos %>%
  filter(Aprobacion == 0) %>%
  filter(Nombre == userenter)
```

#### Usuario Normal

Puede ver:
- Solo casos donde está asignado: `Nombre = su_nombre` AND `Aprobacion = 0`

### 3.3 Prefijos de ID_Caso

| Prefijo | Tipo de Caso |
|---------|--------------|
| `CR-` | Creación de Riesgo |
| `AC-` | Asociación de Control |
| `CC-` | Creación de Control |
| `CE-` | Creación de Evento (ERO) |
| `MR-` | Modificación de Riesgo |
| `MC-` | Modificación de Control |
| `MRS-` | Modificación de Riesgo por Subproceso |

---

## 4. Proceso de Cierre de Caso

Cuando un Director cierra un caso (botón "Cerrar Caso"):

1. **Se crea registro en tabla `EROS`** con `Estado = 'Cerrado'`
2. **Se registra en `SeguimientoEROS`** con `Tipo_info = 'Cierre'`
3. **Se elimina de tabla `Gestor`** (ya no aparece en el flujo de gestión)
4. **Se mantiene historial en `CasosEros`** para auditoría

```r
# Código en GestorSubirGestServer.R:1349-1360
dbWriteTable(con_pronus_dg, 'CasosEros', tabla_casos, append = TRUE)
dbWriteTable(con_pronus_dg, 'EROS', nuevo_ero, append = TRUE)
dbWriteTable(con_pronus_dg, 'SeguimientoEROS', seguimiento_ero, append = TRUE)

# Eliminar de Gestor
query <- "DELETE FROM Gestor WHERE ID_Caso = '[ID_CASO]'"
dbExecute(con_pronus_dg, query)
```

---

## 5. Recuperación de Casos Cerrados

Para modificar un caso ya cerrado:

1. **Ubicación**: Gestión de Riesgo Operativo → Gestionar Casos → Gestionar Modificación Caso
2. **Selector**: Tipo = "Evento", seleccionar el ID del evento
3. **Proceso**:
   - Se hace backup en `EROS_Backup`
   - Se elimina de `EROS`
   - Se crea en `CasosEros` con `Estado = 'En edición'`
   - Se añade a `Gestor` con `Modificado = 1`

```r
# Código en GestorModificar.R:477-491
# Backup
INSERT INTO EROS_Backup SELECT *, ID_Caso_Recuperado, Usuario_Recupero, Fecha_Backup FROM EROS WHERE ID_Ero = [ID]

# Eliminar de EROS
DELETE FROM EROS WHERE ID_Ero = [ID]

# Crear en CasosEros con Estado = 'En edición'
# Crear en Gestor con Modificado = 1
```

---

## 6. Troubleshooting

### 6.1 Caso no aparece en la lista de gestión

**Diagnóstico:**
```sql
-- Verificar en tabla Gestor
SELECT * FROM Gestor WHERE ID_Caso LIKE '%[NUMERO]%';
```

**Causas posibles:**
- `Nombre = 'NA'`: Solo directores pueden verlo
- `Aprobacion = 1`: Ya fue aprobado por ese usuario
- No existe registro: El caso fue cerrado o eliminado

### 6.2 Estado incorrecto en la UI

**Diagnóstico:**
```sql
-- Verificar en CasosEros (última iteración)
SELECT ID_Caso, Estado, Iteracion
FROM CasosEros
WHERE ID_Caso LIKE '%[NUMERO]%'
ORDER BY Iteracion DESC;

-- Verificar en EROS (matriz final)
SELECT ID_Ero, Estado FROM EROS WHERE ID_Ero = [NUMERO];
```

**Causa común:**
Si el caso existe en ambas tablas (`CasosEros` y `EROS`), la UI puede mostrar el estado de `EROS` ("Cerrado") en lugar del estado de `CasosEros`.

**Solución:**
```sql
-- Actualizar estado en EROS
UPDATE EROS SET Estado = '[ESTADO_DESEADO]' WHERE ID_Ero = [NUMERO];

-- O eliminar de EROS para que vuelva al flujo
DELETE FROM EROS WHERE ID_Ero = [NUMERO];
```

### 6.3 Verificar quién puede ver un caso

```sql
-- Obtener asignaciones del caso
SELECT ID_Caso, Nombre, Responsable, Aprobacion
FROM Gestor
WHERE ID_Caso = '[ID_CASO]';

-- Obtener directores
SELECT NOMBRE, CORREO FROM OrganigramaSARO WHERE DIRECTOR = 1;

-- Obtener líderes/aprobadores
SELECT NOMBRE, CARGO FROM OrganigramaCOLTE WHERE APROBADOR = 1;
```

---

## 7. Archivos de Código Relacionados

| Archivo | Descripción |
|---------|-------------|
| `Funciones/funciones_gestor.R` | Funciones de filtrado de casos por usuario |
| `server_scripts/GestorServer.R` | Lógica principal del módulo de gestión |
| `server_scripts/GestorSubirGestServer.R` | Lógica de guardado y transiciones de estado |
| `server_scripts/GestorModificar.R` | Lógica de recuperación de casos cerrados |
| `server_scripts/GestorInfoActualModal.R` | Información mostrada en modales |
| `ui_scripts/Gestor_modulos_individuales.R` | Interfaz de usuario del módulo |

---

## 8. Historial de Cambios

| Fecha | Autor | Descripción |
|-------|-------|-------------|
| 2026-02-05 | - | Documentación inicial del flujo de gestión de casos |

