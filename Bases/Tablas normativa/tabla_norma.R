
fname <- tempfile()
storage_download(cont,"Coltefinanciera/SARO/input/tablas_norma.xlsx",fname,overwrite=T)
lineas_negocio <- read_excel(fname,sheet = 'Hoja2')
