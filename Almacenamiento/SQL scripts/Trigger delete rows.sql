

CREATE TABLE prueba_gestor (caso varchar(10),usuario varchar(10),gestor int)

DROP TABLE prueba_gestor

INSERT INTO prueba_gestor (caso, usuario,gestor) VALUES 
('CC-3','NORMAN',1),
('CC-3','DAVID',1),
('CC-3','JULIAN',0)




UPDATE prueba_gestor SET gestor = 1 WHERE caso = 'CC-3' AND usuario = 'JULIAN'
SELECT * FROM prueba_gestor


SELECT IF(SUM(gestor) = 1, 'YES', 'NO') AS result
FROM prueba_gestor



CREATE TRIGGER borrar_registros
ON prueba_gestor AFTER INSERT,UPDATE AS 
DELETE FROM prueba_gestor 
 WHERE caso IN(
 SELECT caso 
 FROM (SELECT caso,IIF(SUM(gestor) = 3,'YES','NO') AS SUMA
 FROM prueba_gestor GROUP BY caso 
)AS SUB WHERE SUMA = 'YES')

SELECT * FROM Gestor

UPDATE Gestor SET Aprobacion = 1 WHERE ID_Caso = 'CE-3752-Materializado'

CREATE TRIGGER borrar_registros
ON Gestor AFTER INSERT,UPDATE AS 
DELETE FROM Gestor 
 WHERE ID_Caso IN(
 SELECT ID_Caso 
 FROM (SELECT ID_Caso ,IIF(SUM(Aprobacion) = 3,'YES','NO') AS SUMA
 FROM Gestor GROUP BY ID_Caso 
)AS SUB WHERE SUMA = 'YES')

DROP TRIGGER borrar_registros
