BEGIN TRANSACTION;

BEGIN TRY
    -- 1. SeguimientoEROS
    UPDATE SeguimientoEROS
    SET FechaReportado = DATEADD(HOUR, 5, FechaReportado);

    -- 2. EROS
    UPDATE EROS
    SET FechaI = DATEADD(HOUR, 5, FechaI),
        FechaF = DATEADD(HOUR, 5, FechaF),
        FechaD = DATEADD(HOUR, 5, FechaD),
        FechaReportado = DATEADD(HOUR, 5, FechaReportado);

    -- 3. HistoriaColteEROS
    UPDATE HistoriaColteEROS
    SET FechaI = DATEADD(HOUR, 5, FechaI),
        FechaF = DATEADD(HOUR, 5, FechaF),
        FechaD = DATEADD(HOUR, 5, FechaD),
        FechaReportado = DATEADD(HOUR, 5, FechaReportado);

    -- 4. riesgos1
    UPDATE riesgos1
    SET fecha_creacion = DATEADD(HOUR, 5, fecha_creacion),
        fecha_modificacion = DATEADD(HOUR, 5, fecha_modificacion);

    -- 5. Controles1
    UPDATE Controles1
    SET fecha_creacion = DATEADD(HOUR, 5, fecha_creacion),
        fecha_modificacion = DATEADD(HOUR, 5, fecha_modificacion);

    -- 6. MensajesEROS
    UPDATE MensajesEROS
    SET Timestamp = DATEADD(HOUR, 5, Timestamp);

    -- Si todo se ejecuta bien, confirmar cambios
    COMMIT TRANSACTION;
    PRINT 'Todas las actualizaciones se realizaron correctamente.';

END TRY
BEGIN CATCH
    -- Si ocurre un error, revertir todo
    ROLLBACK TRANSACTION;

    PRINT 'Error detectado, se revirtieron todos los cambios.';
    PRINT ERROR_MESSAGE();
END CATCH;
