setup_dslite <- function() {

  skip_if_not_installed("DSLite")
  skip_if_not_installed("dsBase")
  skip_if_not_installed("dsApply")

  env <- new.env(parent = baseenv())

  utils::data("CNSIM1", package = "DSLite", envir = env)
  utils::data("CNSIM2", package = "DSLite", envir = env)

  allowed.functions <- c(
    "base::length",
    "dsBase::corDS",
    "dsBase::covDS",
    "dsBase::rowColCalcDS",
    "dsBase::meanDS",
    "dsBase::meanSdGpDS",
    "dsBase::varDS",
    "dsBase::histogramDS1",
    "dsBase::histogramDS2",
    "dsBase::quantileMeanDS",
    "dsBase::numNaDS",
    "dsBase::table1DDS",
    "dsBase::boxPlotGG_data_Treatment_numericDS",
    "dsBase::boxPlotGGDS",
    "dsBase::isValidDS",
    "dsBase::classDS"
  )

  withr::local_options(
    list(
      datashield.env = env,
      applyDS.allowed.functions = paste(allowed.functions, collapse = " ")
    ),
    .local_envir = parent.frame()
  )

  env$dslite.server1 <- DSLite::newDSLiteServer(
    tables = list(table1 = env$CNSIM1)
  )

  env$dslite.server2 <- DSLite::newDSLiteServer(
    tables = list(table2 = env$CNSIM2)
  )

  builder <- DSI::newDSLoginBuilder()

  builder$append(
    server = "server1",
    driver = "DSLiteDriver",
    url = "dslite.server1"
  )

  builder$append(
    server = "server2",
    driver = "DSLiteDriver",
    url = "dslite.server2"
  )

  cur_conn <- DSI::datashield.login(builder$build())

  withr::defer(
    DSI::datashield.logout(cur_conn),
    envir = parent.frame()
  )

  DSI::datashield.assign.table(
    cur_conn,
    "pooled",
    table = list(server1 = "table1", server2 = "table2")
  )

  return(cur_conn)
}
