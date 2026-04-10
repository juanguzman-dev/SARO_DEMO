# Script para recuperar los casos SARO que estan en produccion

# Importar librerias
import pyodbc
import pandas as pd
import numpy as np
from sqlalchemy import create_engine, event
from azure.storage.blob import BlobServiceClient
import urllib

# Cargamos bases

connection_string = "DefaultEndpointsProtocol=https;AccountName=pronuscontrolprdstgeacct;AccountKey=Nrzu/ZzrHutwj+GbzU4GGXuF6uXgdixUE28ZLzw5xeJ6L2GqUtwFtGSewEr5i34OOGacAT7hSHOo+AStt7TU3g==;EndpointSuffix=core.windows.net"
blob_service_client = BlobServiceClient.from_connection_string(connection_string)
container_client = blob_service_client.get_container_client("rcp")
blob_client = container_client.get_blob_client("Coltefinanciera/SARO/Campos_api/Catalogos.xlsx")

with open("Catalogos.xlsx", "wb") as f:
    f.write(blob_client.download_blob().readall())
print("Archivo descargado")

catalogo_sacE = pd.read_excel("Catalogos.xlsx", sheet_name=1)

# Configuracion de la conexion a la base de datos

connection_string_sql = (
    "Driver={ODBC Driver 17 for SQL Server};"
    "Server=coltefinanciera-rcp-server.database.windows.net;"
    "Database=ColtefinancieraDB_PRD;"
    "UID=admin_colte;"
    "PWD=Pronus2024*;"
)
# Crear la conexion
con_pronus_dg = pyodbc.connect(connection_string_sql)

eros_completo = (
    pd.read_sql("SELECT * FROM EROS", con_pronus_dg)
    .apply(lambda col: col.str.strip() if col.dtype == "object" else col)
)
organigrama = (
    pd.read_sql("SELECT * FROM Organigrama", con_pronus_dg)
    .apply(lambda col: col.str.strip() if col.dtype == "object" else col)
)

eros = (
    eros_completo.query("Estado not in ['Cerrado', 'Finalizado']")
    .merge(
        organigrama[['Subproceso', 'ID_Subproceso']],  # Seleccionar columnas relevantes
        left_on='nombre_subproceso',                   # Columna en eros_completo
        right_on='Subproceso',                         # Columna en organigrama
        how='left'                                     # Mantener todas las filas de eros
    )
    .drop(columns=['Subproceso'])
    .merge(
        catalogo_sacE[['Nombre.Municipio', 'Nombre.Departamento']],      
        left_on='Zona_geografica',
        right_on='Nombre.Municipio',
        how='left'        
    )
    .drop(columns=['Nombre.Municipio'])
)

eros_directora = eros[(eros['Nombre'] == 'Lady Katherine Molano Diaz') | 
                      (eros['Nombre'] == 'Yessica Alejandra Atehortua Madriga')]

eros_saro = eros[
    ~eros['Nombre'].isin(['Lady Katherine Molano Diaz', 'Yessica Alejandra Atehortua Madriga'])
]


tabla_gestor_director = pd.DataFrame({
    "ID_Caso_limpio" : eros_directora.ID_Ero,
    "ID_Caso" : "CE-" + eros_directora.ID_Ero.astype(str) + "-" + eros_directora.Tipo.astype(str),
    "Nombre" : "NA",
    "Responsable" : "Delegado",
    "Aprobacion" : 0,
    "Iteracion" : 0,
    "Modificado" : 0
})

tabla_gestor_saro = pd.DataFrame({
    "ID_Caso_limpio" : eros_saro.ID_Ero,
    "ID_Caso" : "CE-" + eros_saro.ID_Ero.astype(str) + "-" + eros_saro.Tipo.astype(str),
    "Nombre" : eros_saro['Nombre'],
    "Responsable" : "Delegado",
    "Aprobacion" : 0,
    "Iteracion" : 1,
    "Modificado" : 0
})

# Unir las tablas gestor
tabla_gestor = (
    pd.concat([tabla_gestor_director, tabla_gestor_saro], ignore_index=True)
    .assign(Nombre = lambda x: x['Nombre'].map({
        "Dayana Alviares Gonzalez" : "ALVIARES GONZALEZ DAYANA",
        "Mayra Juliza Sanchez Rodriguez" : "SANCHEZ RODRIGUEZ MAYRA JULIZA",
        "Sergio Alberto Giraldo Salazar" : "GIRALDO SALAZAR SERGIO ALBERTO",
        "NA" : "NA"
    }))
)

# Hacemos merge para traer la Iteracion desde tabla_gestor
eros= (
    eros
    .merge(
    tabla_gestor[["ID_Caso_limpio", "Iteracion", "Nombre"]], how="left", left_on="ID_Ero", right_on="ID_Caso_limpio")
    .drop(columns=["ID_Caso_limpio"])
)

tabla_gestor.drop(columns=["ID_Caso_limpio"], inplace=True)

# Crear la tabla casos eros

tabla_casos_eros = pd.DataFrame({
    "ID_Caso" : "CE-" + eros.ID_Ero.astype(str) + "-" + eros.Tipo.astype(str),
    "Tipo" : eros.Tipo,
    "FechaI" : eros.FechaI,
    "FechaF" : eros.FechaF,
    "FechaD" : eros.FechaD,
    "RON1" : eros.RON1,
    "RON2" : eros.RON2,
    "RON3" : eros.RON3,
    "Linea1" : eros.Linea1,
    "Linea2" : eros.Linea2,
    "Proceso" : eros.ID_Subproceso,
    "Descripcion_Ero" : eros.Descripcion_Ero,
    "Producto" : eros.Producto,
    "TipoPerdida" : eros.TipoPerdida,
    "FechaRegistro" : eros.FechaRegistro,
    "Divisa" : eros.Divisa,
    "QBruta" : eros.QBruta,
    "Recup" : eros.Recup,
    "FechaRecuperacion" : eros.FechaRecuperacion,
    "QSeguros" : eros.QSeguros,
    "QOtros" : eros.QOtros,
    "RTotal" : eros.RTotal,
    "Pneta" : eros.Pneta,
    "Iteracion" : eros.Iteracion,
    "Departamento" : eros['Nombre.Departamento'],
    "Municipio" : eros.Zona_geografica,
    "Prioridad" : eros.Prioridad,
    "Area" : eros.Area,
    "Canal" : eros.Canal,
    "Riesgo" : eros.Codigo_riesgo,
    "CuentaPUCperdida" : eros.CuentaPUCperdida,
    "Divisa_seguros" : eros.Divisa,
    "CuentaPUCseguros" : eros.CuentaPUCseguros,
    "FechaRecuperacionOtros" : eros.FechaRecuperacionOtros,
    "Divisa_otros" : eros.Divisa,
    "CuentaPUCotros" : eros.CuentaPUCotros,
    "GestorCaso" : eros.Nombre_y,
    "Usuario": eros.RegistradoPor,
    "Estado" : eros.Estado,
    "FechaReportado" : eros.FechaReportado
})

tabla_casos_eros.to_excel("Casos_eros_recuperados.xlsx", index=False)

# Subir datos a SQL


cursor = con_pronus_dg.cursor()

# 1. Datos para la tabla GESTOR
datos_gestor = [
    tuple(x) for x in tabla_gestor[
        ["ID_Caso", "Nombre", "Responsable", "Aprobacion", "Iteracion", "Modificado"]
    ].values
]

query_gestor = """
    INSERT INTO Gestor (ID_Caso, Nombre, Responsable, Aprobacion, Iteracion, Modificado)
    VALUES (?, ?, ?, ?, ?, ?)
"""

cursor.executemany(query_gestor, datos_gestor)
con_pronus_dg.commit()
cursor.close()
con_pronus_dg.close()

