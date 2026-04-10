-- Ajustar tipos de datos en la tabla dbo.Controles1

-- BIGINT
ALTER TABLE dbo.Controles1 ALTER COLUMN ID_Control BIGINT NULL;

-- FLOAT
ALTER TABLE dbo.Controles1 ALTER COLUMN Mitigacion_Impacto FLOAT NULL;
ALTER TABLE dbo.Controles1 ALTER COLUMN Mitigacion_Ocurrencia FLOAT NULL;

-- DATETIME
ALTER TABLE dbo.Controles1 ALTER COLUMN fecha_creacion DATETIME NULL;
ALTER TABLE dbo.Controles1 ALTER COLUMN fecha_modificacion DATETIME NULL;

-- VARCHAR(MAX)
ALTER TABLE dbo.Controles1 ALTER COLUMN Controln VARCHAR(MAX) NULL;
ALTER TABLE dbo.Controles1 ALTER COLUMN Detalle_Control VARCHAR(MAX) NULL;
ALTER TABLE dbo.Controles1 ALTER COLUMN Clase_Control VARCHAR(MAX) NULL;
ALTER TABLE dbo.Controles1 ALTER COLUMN Tipo_Control VARCHAR(MAX) NULL;
ALTER TABLE dbo.Controles1 ALTER COLUMN Doc_Control VARCHAR(MAX) NULL;
ALTER TABLE dbo.Controles1 ALTER COLUMN Resp_Control VARCHAR(MAX) NULL;
ALTER TABLE dbo.Controles1 ALTER COLUMN Complejidad_Control VARCHAR(MAX) NULL;
ALTER TABLE dbo.Controles1 ALTER COLUMN Autoev_Control VARCHAR(MAX) NULL;
ALTER TABLE dbo.Controles1 ALTER COLUMN Evidencia_Aplicacion VARCHAR(MAX) NULL;
ALTER TABLE dbo.Controles1 ALTER COLUMN ID_Riesgo_Subproceso VARCHAR(MAX) NULL;
ALTER TABLE dbo.Controles1 ALTER COLUMN Responsable_control VARCHAR(MAX) NULL;