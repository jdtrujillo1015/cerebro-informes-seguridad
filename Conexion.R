# Conexión a Athena. La configuración se lee de variables de entorno
# definidas en .Renviron (no se sube al repositorio; ver .Renviron.example).

if (file.exists(".Renviron")) readRenviron(".Renviron")

variable_requerida <- function(nombre) {
  valor <- Sys.getenv(nombre)
  if (!nzchar(valor)) stop("Falta la variable de entorno ", nombre, " (ver .Renviron.example)")
  valor
}

conectar_athena <- function(
    schema    = variable_requerida("ATHENA_SCHEMA"),
    region    = variable_requerida("ATHENA_REGION"),
    workgroup = variable_requerida("ATHENA_WORKGROUP")
) {
  DBI::dbConnect(
    odbc::odbc(),
    Driver             = variable_requerida("ATHENA_DRIVER"),
    AwsRegion          = region,
    Workgroup          = workgroup,
    Schema             = schema,
    AuthenticationType = variable_requerida("ATHENA_AUTH_TYPE"),
    AWSProfile         = variable_requerida("ATHENA_AWS_PROFILE"),
    StringColumnLength = 65535
  )
}
