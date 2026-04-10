BEGIN TRANSACTION;

-- 1. M3-P1
UPDATE Organigrama
SET Detalle_Proceso = 'ESTRUCTURACIÓN DE PRODUCTOS O SERVICIOS'
WHERE ID_Proceso = 'M3-P1';

UPDATE Riesgos1
SET Detalle_Proceso = 'ESTRUCTURACIÓN DE PRODUCTOS O SERVICIOS'
WHERE ID_Proceso = 'M3-P1';

-- 2. M4-P2
UPDATE Organigrama
SET Detalle_Proceso = 'ATENCIÓN AL CONSUMIDOR FINANCIERO'
WHERE ID_Proceso = 'M4-P2';

UPDATE Riesgos1
SET Detalle_Proceso = 'ATENCIÓN AL CONSUMIDOR FINANCIERO'
WHERE ID_Proceso = 'M4-P2';

-- 3. M6-P1
UPDATE Organigrama
SET Detalle_Proceso = 'ADMINISTRACIÓN DEL PRODUCTO DE CAPTACIONES'
WHERE ID_Proceso = 'M6-P1';

UPDATE Riesgos1
SET Detalle_Proceso = 'ADMINISTRACIÓN DEL PRODUCTO DE CAPTACIONES'
WHERE ID_Proceso = 'M6-P1';

-- 4. M6-P2
UPDATE Organigrama
SET Detalle_Proceso = 'MANTENIMIENTO DE OPERACIONES - PRODUCTO DE COLOCACIÓN'
WHERE ID_Proceso = 'M6-P2';

UPDATE Riesgos1
SET Detalle_Proceso = 'MANTENIMIENTO DE OPERACIONES - PRODUCTO DE COLOCACIÓN'
WHERE ID_Proceso = 'M6-P2';

-- 5. M6-P3
UPDATE Organigrama
SET Detalle_Proceso = 'MANTENIMIENTO DE COMERCIO EXTERIOR'
WHERE ID_Proceso = 'M6-P3';

UPDATE Riesgos1
SET Detalle_Proceso = 'MANTENIMIENTO DE COMERCIO EXTERIOR'
WHERE ID_Proceso = 'M6-P3';

-- 6. M7-P1
UPDATE Organigrama
SET Detalle_Proceso = 'SEGUIMIENTO Y CONTROL'
WHERE ID_Proceso = 'M7-P1';

UPDATE Riesgos1
SET Detalle_Proceso = 'SEGUIMIENTO Y CONTROL'
WHERE ID_Proceso = 'M7-P1';

-- 7. M10-P2
UPDATE Organigrama
SET Detalle_Proceso = 'DESARROLLO E IMPLEMENTACIÓN TI'
WHERE ID_Proceso = 'M10-P2';

UPDATE Riesgos1
SET Detalle_Proceso = 'DESARROLLO E IMPLEMENTACIÓN TI'
WHERE ID_Proceso = 'M10-P2';

-- 8. M10-P3
UPDATE Organigrama
SET Detalle_Proceso = 'ASEGURAMIENTO Y ADMINISTRACIÓN DE LA CALIDAD TI'
WHERE ID_Proceso = 'M10-P3';

UPDATE Riesgos1
SET Detalle_Proceso = 'ASEGURAMIENTO Y ADMINISTRACIÓN DE LA CALIDAD TI'
WHERE ID_Proceso = 'M10-P3';

-- 9. M13-P3
UPDATE Organigrama
SET Detalle_Proceso = 'GESTIÓN DE LA SEGURIDAD DE LA INFORMACIÓN'
WHERE ID_Proceso = 'M13-P3';

UPDATE Riesgos1
SET Detalle_Proceso = 'GESTIÓN DE LA SEGURIDAD DE LA INFORMACIÓN'
WHERE ID_Proceso = 'M13-P3';

-- 10. M13-P4
UPDATE Organigrama
SET Detalle_Proceso = 'GESTIÓN CONTINUIDAD DE NEGOCIO'
WHERE ID_Proceso = 'M13-P4';

UPDATE Riesgos1
SET Detalle_Proceso = 'GESTIÓN CONTINUIDAD DE NEGOCIO'
WHERE ID_Proceso = 'M13-P4';

-- 11. Crear nuevo proceso
IF NOT EXISTS (
    SELECT 1 FROM Organigrama WHERE ID_Proceso = 'M9-P5'
)
BEGIN
    INSERT INTO Organigrama (
        ID_Macroproceso,
        Macroproceso,
        ID_Proceso,
        Detalle_Proceso,
        ID_Subproceso,
        Subproceso
    )
    VALUES (
        'M9',
        'GESTIÓN ADMINISTRATIVA',
        'M9-P5',
        'PAGOS ADMINISTRATIVOS',
        'PR-M9-P5-01',
        'ANTICIPOS Y LEGALIZACIÓN, PAGOS Y REEMBOLSOS ADMINISTRATIVOS'
    );
END

UPDATE Riesgos1
SET Detalle_Proceso = 'PAGOS ADMINISTRATIVOS'
WHERE ID_Proceso = 'M9-P5';

-- 12. Subproceso PR-M6-P2-06
UPDATE Organigrama
SET Subproceso = 'GESTIONAR MANTENIMIENTO LEASING'
WHERE ID_Subproceso = 'PR-M6-P2-06';

UPDATE Riesgos1
SET Subproceso = 'GESTIONAR MANTENIMIENTO LEASING'
WHERE ID_Subproceso = 'PR-M6-P2-06';

-- 13. Corrección de CESIÓN DE ACTIVOS Y PASIVOS
UPDATE Riesgos1
SET 
    ID_Macroproceso = 'M6',
    Macroproceso = 'GESTIÓN DE MANTENIMIENTO DE PRODUCTOS Y SERVICIOS',
    ID_Proceso = 'M6-P2',
    Detalle_Proceso = 'MANTENIMIENTO DE OPERACIONES - PRODUCTO DE COLOCACIÓN',
    ID_Subproceso = 'PR-M6-P2-07'
WHERE Subproceso = 'CESIÓN DE ACTIVOS Y PASIVOS';

UPDATE Riesgos1
SET ID_Riesgo_Subproceso = 
    'R' + CAST(ID_Riesgo AS VARCHAR) + '-PR-M6-P2-07'
WHERE Subproceso = 'CESIÓN DE ACTIVOS Y PASIVOS';

UPDATE Controles1
SET ID_Riesgo_Subproceso = 
    'R' + CAST(SUBSTRING(ID_Riesgo_Subproceso, 2, CHARINDEX('-', ID_Riesgo_Subproceso) - 2) AS VARCHAR) 
    + '-PR-M6-P2-07'
WHERE ID_Riesgo_Subproceso LIKE '%M6-P2-07' AND ID_Riesgo_Subproceso NOT LIKE '%PR-M6-P2-07';



-------------- Matriz Riesgos y Controles


-- RIESGOS
-- Riesgo 11
UPDATE Riesgos1
SET Impacto = 3
WHERE ID_Riesgo_Subproceso = 'R0011-PR-M6-P3-02'

-- Riesgo 129
UPDATE Riesgos1
SET Prob_Ocurrencia = 3
WHERE ID_Riesgo_Subproceso = 'R0129-PR-M4-P1-04'

-- Riesgo 180
UPDATE Riesgos1
SET Impacto = 3
WHERE ID_Riesgo_Subproceso = 'R0180-PR-M5-P3-01'

-- Riesgo 494
UPDATE Riesgos1
SET Riesgo_Inherente = '8'
WHERE ID_Riesgo_Subproceso = 'R494-PR-M7-P2-01'

-- CONTROLES
-- 1385
UPDATE Controles1
SET Detalle_Control = 
'El auxiliar de seguridad de la información cada vez que se presenten ' +
'novedades de retiro o cambio de cargo de un empleado valida a través del DLP la actividad ' +
'realizada por el usuario desde el momento en que se notifica el retiro hasta la eliminación ' +
'de acceso del usuario, con el fin de identificar si dentro de este lapso de tiempo se presentó ' +
'alguna actividad anómala por parte del usuario. En caso de identificar alguna actividad no ' +
'autorizada, el oficial y/o auxiliar de seguridad de la información solicitan al jefe directo ' +
'la confirmación de permisos para la realización de esas actividades identificadas junto con la ' +
'evidencia del permiso; si no se cuenta con permisos, se escala el caso a Gestión Humana para ' +
'que se tomen las medidas a que haya lugar. Como evidencia queda el registro de la revisión de ' +
'las actividades realizadas por el usuario que se conservan en la carpeta: ' +
'SEGURIDAD DE LA INFORMACIÓN\14. Monitoreos\13. Validacion Usuarios\2025\Retiro Definitivo'
WHERE ID_Control = 1385 AND ID_Riesgo_Subproceso = 'R469-PR-M13-P3-01'


-- 1328
UPDATE Controles1
SET Detalle_Control = 
'El Gerente de Planeación y Control Financiero mensualmente realiza seguimiento ' +
'al cumplimiento del cronograma de actividades que se indica en el anexo AN-M8-P1-02, verificando ' +
'la ejecución oportuna de los diferentes actividades establecidas y el acatamiento de los acuerdos ' +
'de servicio. En caso de detectar que la actividad asignada este pronta a su vencimiento, solicita a ' +
'los responsables la ejecución del mismo, dentro del tiempo definido. Este control se encuentra ' +
'documentado en los anexos: AN-M8-P1-02 CRONOGRAMA DE ACTIVIDADES ACTUALIZACIÓN DEL VALOR RAZONABLE ' +
'DE INVERSIONES EN EMPRESAS NO LISTADAS EN BOLSA, AN-M8-P1-01 ACUERDO DE NIVELES DE SERVICIO PARA ' +
'LA VALORACIÓN DE VALORES PARTICIPATIVOS NO INSCRITOS EN BOLSAS DE VALORES PRECIA, AN-M8-P1-04 ' +
'ACUERDO DE NIVELES DE SERVICIO PARA LA VALORACION DE VALORES PARTICIPATIVOS NO INSCRITOS EN BOLSAS DE ' +
'VALORES COLFIMAX, AN-M8-P1-05 ACUERDOS DE NIVELES DE SERVICIO PARA LA VALORACIÓN DE VALORES PARTICIPATIVOS ' +
'NO INSCRITOS EN BOLSAS DE VALORES E DIGITAL, AN-M8-P1-06 ACUERDOS DE NIVELES DE SERVICIO PARA LA ' +
'VALORACIÓN DE VALORES PARTICIPATIVOS NO INSCRITOS EN BOLSAS DE VALORES NEGOZIA, AN-M8-P1-07 ACUERDOS DE ' +
'NIVELES DE SERVICIO PARA LA VALORACIÓN DE VALORES PARTICIPATIVOS NO INSCRITOS EN BOLSA DE VALORES QUANTUM.'
WHERE ID_Control = 1328 AND ID_Riesgo_Subproceso = 'R629-PR-M8-P1-01'


-- 1394
UPDATE Controles1
SET Mitigacion_Impacto = 0
WHERE ID_Control = 1394 AND ID_Riesgo_Subproceso = 'R494-PR-M7-P2-01'


COMMIT;

-- Revierte todos los cambios realizados desde BEGIN TRANSACTION
-- ROLLBACK;
