-- =============================================
-- Queries de Mantenimiento y Análisis - LogsSARO
-- Descripción: Consultas útiles para gestión, análisis y limpieza de logs
-- =============================================

-- =============================================
-- 1. CONSULTAS DE ANÁLISIS
-- =============================================

-- Ver todos los logs ordenados por fecha (más recientes primero)
SELECT TOP 100
    ID_Log,
    Fecha_Hora,
    Caso,
    ID_Referencia,
    Accion,
    LEFT(Detalle_Accion, 100) AS Detalle_Resumido,
    Usuario,
    Usuario_Nombre
FROM LogsSARO
ORDER BY Fecha_Hora DESC;

-- Contar logs por tipo de caso
SELECT
    Caso,
    COUNT(*) AS Total_Logs
FROM LogsSARO
GROUP BY Caso
ORDER BY Total_Logs DESC;

-- Contar logs por tipo de acción
SELECT
    Accion,
    COUNT(*) AS Total_Acciones
FROM LogsSARO
GROUP BY Accion
ORDER BY Total_Acciones DESC;

-- Contar logs por usuario
SELECT
    Usuario,
    Usuario_Nombre,
    COUNT(*) AS Total_Acciones
FROM LogsSARO
GROUP BY Usuario, Usuario_Nombre
ORDER BY Total_Acciones DESC;

-- Actividad por día
SELECT
    CAST(Fecha_Hora AS DATE) AS Fecha,
    COUNT(*) AS Total_Acciones,
    COUNT(DISTINCT Usuario) AS Usuarios_Activos
FROM LogsSARO
GROUP BY CAST(Fecha_Hora AS DATE)
ORDER BY Fecha DESC;

-- =============================================
-- 2. CONSULTAS POR CASO ESPECÍFICO
-- =============================================

-- Ver historial completo de un riesgo específico
SELECT
    ID_Log,
    Fecha_Hora,
    Accion,
    Detalle_Accion,
    Usuario,
    Usuario_Nombre
FROM LogsSARO
WHERE Caso = 'Riesgo'
  AND ID_Referencia = 'R5' -- Reemplazar con ID específico
ORDER BY Fecha_Hora DESC;

-- Ver historial completo de un control específico
SELECT
    ID_Log,
    Fecha_Hora,
    Accion,
    Detalle_Accion,
    Usuario,
    Usuario_Nombre
FROM LogsSARO
WHERE Caso = 'Control'
  AND ID_Referencia = 'C12' -- Reemplazar con ID específico
ORDER BY Fecha_Hora DESC;

-- =============================================
-- 3. CONSULTAS POR RANGO DE FECHAS
-- =============================================

-- Logs de los últimos 7 días
SELECT
    ID_Log,
    Fecha_Hora,
    Caso,
    ID_Referencia,
    Accion,
    LEFT(Detalle_Accion, 100) AS Detalle_Resumido,
    Usuario,
    Usuario_Nombre
FROM LogsSARO
WHERE Fecha_Hora >= DATEADD(DAY, -7, GETDATE())
ORDER BY Fecha_Hora DESC;

-- Logs del mes actual
SELECT
    ID_Log,
    Fecha_Hora,
    Caso,
    ID_Referencia,
    Accion,
    LEFT(Detalle_Accion, 100) AS Detalle_Resumido,
    Usuario,
    Usuario_Nombre
FROM LogsSARO
WHERE YEAR(Fecha_Hora) = YEAR(GETDATE())
  AND MONTH(Fecha_Hora) = MONTH(GETDATE())
ORDER BY Fecha_Hora DESC;

-- =============================================
-- 4. CONSULTAS DE AUDITORÍA ESPECÍFICAS
-- =============================================

-- Todas las modificaciones (cambios en datos existentes)
SELECT
    ID_Log,
    Fecha_Hora,
    Caso,
    ID_Referencia,
    Detalle_Accion,
    Usuario,
    Usuario_Nombre
FROM LogsSARO
WHERE Accion = 'modificación'
ORDER BY Fecha_Hora DESC;

-- Todas las eliminaciones e inactivaciones
SELECT
    ID_Log,
    Fecha_Hora,
    Caso,
    ID_Referencia,
    Accion,
    Usuario,
    Usuario_Nombre
FROM LogsSARO
WHERE Accion IN ('eliminación', 'inactivación')
ORDER BY Fecha_Hora DESC;

-- =============================================
-- 5. ESTADÍSTICAS Y REPORTES
-- =============================================

-- Resumen de actividad por caso y acción
SELECT
    Caso,
    Accion,
    COUNT(*) AS Total,
    COUNT(DISTINCT Usuario) AS Usuarios_Distintos,
    MIN(Fecha_Hora) AS Primera_Accion,
    MAX(Fecha_Hora) AS Ultima_Accion
FROM LogsSARO
GROUP BY Caso, Accion
ORDER BY Caso, Total DESC;

-- Top 10 usuarios más activos
SELECT TOP 10
    Usuario,
    Usuario_Nombre,
    COUNT(*) AS Total_Acciones,
    COUNT(DISTINCT Caso) AS Casos_Trabajados,
    MAX(Fecha_Hora) AS Ultima_Actividad
FROM LogsSARO
GROUP BY Usuario, Usuario_Nombre
ORDER BY Total_Acciones DESC;

-- =============================================
-- 6. MANTENIMIENTO Y LIMPIEZA
-- =============================================

-- Contar total de registros
SELECT COUNT(*) AS Total_Logs FROM LogsSARO;

-- Ver tamaño de la tabla
EXEC sp_spaceused 'LogsSARO';

-- Contar logs por mes (para planificar archivado)
SELECT
    YEAR(Fecha_Hora) AS Anio,
    MONTH(Fecha_Hora) AS Mes,
    COUNT(*) AS Total_Logs
FROM LogsSARO
GROUP BY YEAR(Fecha_Hora), MONTH(Fecha_Hora)
ORDER BY Anio DESC, Mes DESC;
