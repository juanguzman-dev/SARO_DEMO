-- =============================================
-- Tabla: LogsSARO
-- Descripción: Auditoría de acciones realizadas en Riesgos, Controles y Eventos de Riesgo Operativo
-- Visible únicamente para Líderes SARO (OrganigramaSARO.DIRECTOR IN (1, 2))
-- Fecha de creación: 2025-01-10
-- =============================================

-- Crear tabla LogsSARO
CREATE TABLE LogsSARO (
    ID_Log BIGINT IDENTITY(1,1) PRIMARY KEY,
    Fecha_Hora DATETIME2 NOT NULL DEFAULT DATEADD(HOUR, -5, GETUTCDATE()), -- Hora de Colombia (UTC-5)
    Caso VARCHAR(50) NOT NULL, -- 'Riesgo', 'Control', 'Evento'
    ID_Referencia VARCHAR(100) NOT NULL, -- ID del riesgo/control/evento (ej: 'R5', 'C12', 'CE-1234')
    Accion VARCHAR(100) NOT NULL, -- 'creación', 'modificación', 'inactivación', 'eliminación', 'asociación', 'desasociación', 'activación', 'aprobación', 'asignación de contabilidad', 'asignación de plan de acción'
    Detalle_Accion VARCHAR(MAX) NULL, -- Detalle macro de los cambios realizados
    Usuario VARCHAR(200) NOT NULL, -- Username del usuario que ejecutó la acción
    Usuario_Nombre VARCHAR(500) NULL, -- Nombre completo del usuario
    Metadata VARCHAR(MAX) NULL -- Campo adicional para información en formato JSON si es necesario
);

-- =============================================
-- Índices para optimización de consultas
-- =============================================

-- Índice por fecha (consultas más frecuentes: filtrar por rango de fechas)
CREATE NONCLUSTERED INDEX IDX_LogsSARO_FechaHora
ON LogsSARO(Fecha_Hora DESC);

-- Índice compuesto por Caso e ID_Referencia (para buscar logs de un riesgo/control específico)
CREATE NONCLUSTERED INDEX IDX_LogsSARO_Caso_IDReferencia
ON LogsSARO(Caso, ID_Referencia);

-- Índice por Usuario (para filtrar por quien realizó la acción)
CREATE NONCLUSTERED INDEX IDX_LogsSARO_Usuario
ON LogsSARO(Usuario);

-- Índice por Acción (para filtrar por tipo de acción)
CREATE NONCLUSTERED INDEX IDX_LogsSARO_Accion
ON LogsSARO(Accion);

-- Índice compuesto para queries complejas (fecha + caso)
CREATE NONCLUSTERED INDEX IDX_LogsSARO_Fecha_Caso
ON LogsSARO(Fecha_Hora DESC, Caso);

-- =============================================
-- Comentarios de la tabla
-- =============================================

EXEC sp_addextendedproperty
    @name = N'MS_Description',
    @value = N'Registro de auditoría de todas las acciones realizadas en módulos de Riesgos, Controles y Eventos de Riesgo Operativo. Visible únicamente para Líderes SARO.',
    @level0type = N'SCHEMA', @level0name = N'dbo',
    @level1type = N'TABLE',  @level1name = N'LogsSARO';

-- =============================================
-- Diccionario de valores permitidos
-- =============================================

-- Caso: 'Riesgo', 'Control', 'Evento'
-- ID_Referencia: Debe corresponder al ID en las tablas Riesgos1.ID_Riesgo, Controles1.ID_Control o CasosEROS.ID_Caso
-- Accion:
--   - 'creación': Nuevo registro creado
--   - 'modificación': Registro actualizado
--   - 'inactivación': Registro marcado como inactivo
--   - 'eliminación': Registro eliminado
--   - 'asociación': Control asociado a riesgo
--   - 'desasociación': Control desasociado de riesgo
--   - 'activación': Registro reactivado
--   - 'aprobación': Caso aprobado en workflow
--   - 'asignación de contabilidad': Valores contables asignados a evento (QBruta, QSeguros, etc.)
--   - 'asignación de plan de acción': Plan de acción asignado a evento

-- =============================================
-- Ejemplo de inserción
-- =============================================
/*
INSERT INTO LogsSARO (Caso, ID_Referencia, Accion, Detalle_Accion, Usuario, Usuario_Nombre)
VALUES (
    'Riesgo',
    'R5-001-0001',
    'modificación',
    'Se modificaron los siguientes campos: Prob_Ocurrencia de "3" a "4", Impacto de "2" a "3", Severidad recalculada de "Medio" a "Alto"',
    'jperez',
    'Juan Pérez'
);
*/

-- =============================================
-- Query de verificación
-- =============================================
/*
SELECT
    ID_Log,
    Fecha_Hora,
    Caso,
    ID_Referencia,
    Accion,
    Detalle_Accion,
    Usuario,
    Usuario_Nombre
FROM LogsSARO
ORDER BY Fecha_Hora DESC;
*/

-- =============================================
-- Script de actualización: Cambiar DEFAULT de Fecha_Hora a hora de Colombia
-- Ejecutar solo si la tabla ya existe con el DEFAULT anterior (GETDATE())
-- =============================================

/*
-- 1. Eliminar constraint DEFAULT anterior si existe
DECLARE @ConstraintName NVARCHAR(200);
SELECT @ConstraintName = name
FROM sys.default_constraints
WHERE parent_object_id = OBJECT_ID('LogsSARO')
AND parent_column_id = (SELECT column_id FROM sys.columns WHERE object_id = OBJECT_ID('LogsSARO') AND name = 'Fecha_Hora');

IF @ConstraintName IS NOT NULL
    EXEC('ALTER TABLE LogsSARO DROP CONSTRAINT ' + @ConstraintName);

-- 2. Agregar nuevo DEFAULT con hora de Colombia (UTC-5)
ALTER TABLE LogsSARO
ADD CONSTRAINT DF_LogsSARO_FechaHora
DEFAULT DATEADD(HOUR, -5, GETUTCDATE()) FOR Fecha_Hora;

-- Verificar el cambio
SELECT
    c.name AS Columna,
    dc.name AS Constraint_Name,
    dc.definition AS Default_Value
FROM sys.columns c
LEFT JOIN sys.default_constraints dc
    ON dc.parent_object_id = c.object_id
    AND dc.parent_column_id = c.column_id
WHERE c.object_id = OBJECT_ID('LogsSARO')
    AND c.name = 'Fecha_Hora';
*/
