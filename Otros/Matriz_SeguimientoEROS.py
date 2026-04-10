# Script para realizar la migración de la matriz de seguimiento EROS

globals().clear()  # Borra todas las variables globales

# Importar librerias
import pyodbc
import pandas as pd
import numpy as np
from azure.storage.blob import BlobServiceClient
from sqlalchemy import create_engine
import urllib.parse

# Cargamos bases

connection_string = "DefaultEndpointsProtocol=https;AccountName=" \
"pronuscontrolprdstgeacct;AccountKey=Nrzu/" \
"ZzrHutwj+GbzU4GGXuF6uXgdixUE28ZLzw5xeJ6L2GqUtwFtGSewEr5i34OOGacAT7hSHOo+AStt7TU3g==;" \
"EndpointSuffix=core.windows.net"

blob_client = (
    BlobServiceClient.from_connection_string(connection_string)
    .get_container_client("rcp")
    .get_blob_client("Coltefinanciera/SARO/Info Colte/Seguimiento_Eventos/Matriz de seguimiento a eventos - Octubre 2024.xlsx")
)

with open("Matriz de seguimiento a eventos - Octubre 2024.xlsx", "wb") as f:
    f.write(blob_client.download_blob().readall())
print("Archivo descargado")

seguimiento_ero = pd.read_excel("Matriz de seguimiento a eventos - Octubre 2024.xlsx",
                                header=3).drop(columns=['Unnamed: 2'])

# Configuracion de la conexion a la base de datos

connection_string_sql = (
    "Driver={ODBC Driver 17 for SQL Server};"
    "Server=coltefinanciera-rcp-server.database.windows.net;"
    "Database=ColtefinancieraDB;"
    "UID=admin_colte;"
    "PWD=Pronus2024*;"
)
# Crear la conexion
#con_pronus_dg = pyodbc.connect(connection_string_sql)

# Codificar la cadena para usarla en SQLAlchemy
params = urllib.parse.quote_plus(connection_string_sql)
engine = create_engine(f"mssql+pyodbc:///?odbc_connect={params}")

eros_completo = (
    pd.read_sql("SELECT * FROM EROS", engine)
    .apply(lambda col: col.str.strip() if col.dtype == "object" else col)
)

mensajes_eros = (
    pd.read_sql("SELECT * FROM MensajesEROS", engine)
    .apply(lambda col: col.str.strip() if col.dtype == "object" else col)
)

plan_accion_eros = (
    pd.read_sql("SELECT * FROM PlanAccionEROS", engine)
    .apply(lambda col: col.str.strip() if col.dtype == "object" else col)
)

historial_eros = (
    pd.read_sql("SELECT * FROM CasosEROS", engine)
    .apply(lambda col: col.str.strip() if col.dtype == "object" else col)
)