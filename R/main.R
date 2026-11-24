#' data_query
#'
#' Retrieves non-CO2 emissions data based on large queries.
#'
#' This function allows you to specify and fetch non-CO2 emissions data from a GCAM project or database.
#'
#' @param db_path Path to the GCAM database. Required for accessing the database.
#' @param db_name Name of the GCAM database. Required for identifying the database.
#' @param prj_name Name of the GCAM project. Can be an existing project or a new one. Accepts extensions such as .dat and .proj.
#' @param scenarios Names of the scenarios to consider. Defaults to all scenarios available in the project or database.
#' @param type Type of non-CO2 emissions query. Must be one of 'nonCO2 emissions by region' or 'nonCO2 emissions by subsector'.
#' @param desired_regions Regions to include in the report. Defaults to 'All'. Specify a vector for specific regions. To view available options, run `available_regions()`. Note: The dataset will include only the specified regions, which will make up "World".
#' @param GCAM_version Name of the GCAM compatible version. Run `available_GCAM_versions()` to see the list of supported options.
#' @param queries_nonCO2_file Full path to an XML query file (including file name and extension) for long non-CO2 queries: "nonCO2 emissions by sector (excluding resource production)" and "nonCO2 emissions by region". Defaults to the nonCO2 query file compatible with the specified `GCAM_version`.
#'
#' @return A dataframe containing the data retrieved from the specified non-CO2 emissions query.
#' @export
data_query <- function(type, db_path, db_name, prj_name, scenarios,
                       desired_regions = "All", GCAM_version = 'v8.2',
                       queries_nonCO2_file = NULL) {
  if (identical(desired_regions, "All")) {
    desired_regions <- NULL
  }

  dt <- data.frame()

  if(is.null(queries_nonCO2_file)) {
    xml <- transform_to_xml(get(paste('queries_nonCO2',GCAM_version,sep='_'), envir = asNamespace("gcamreport")))
  } else if (is.list(queries_nonCO2_file)) {
    xml <- transform_to_xml(queries_nonCO2_file)
  } else {
    xml <- xml2::read_xml(queries_nonCO2_file)
  }
  qq <- xml2::xml_find_first(xml, paste0("//*[@title='", type, "']"))

  for (sc in scenarios) {
    emiss_list <- get(paste('nonco2_emissions_list',GCAM_version,sep='_'), envir = asNamespace("gcamreport"))
    while (length(emiss_list) > 0) {
      current_emis <- emiss_list[1:min(21, length(emiss_list))]
      qq_sec <- gsub("current_emis", paste0("(@name = '", paste(current_emis, collapse = "' or @name = '"), "')"), qq)

      prj_tmp <- rgcam::addSingleQuery(
        conn = rgcam::localDBConn(db_path,
          db_name,
          migabble = FALSE
        ),
        proj = prj_name,
        qn = type,
        query = qq_sec,
        scenario = sc,
        regions = desired_regions,
        clobber = TRUE,
        transformations = NULL,
        saveProj = FALSE,
        warn.empty = FALSE
      )

      tmp <- data.frame(prj_tmp[[sc]][type])
      if (nrow(tmp) > 0) {
        dt <- dplyr::bind_rows(dt, tmp)
      }
      rm(prj_tmp)

      if (length(emiss_list) > 21) {
        emiss_list <- emiss_list[(21 + 1):length(emiss_list)]
      } else {
        emiss_list <- c()
      }
    }
  }
  # Rename columns
  new_colnames <- sub(".*\\.(.*)", "\\1", names(dt))
  names(dt) <- new_colnames

  return(dt)
}


#' load_project
#'
#' Loads a specified GCAM project into the global environment.
#'
#' This function imports a GCAM project from the specified path and makes it available in the global environment.
#'
#' @param project_path Full path to the GCAM project file, including the project name and extension (e.g., .dat, .proj). This file is loaded into the global environment.
#' @param desired_regions Regions to include in the project data. Defaults to 'All'. Specify a vector to include specific regions. To view available regions, run `available_regions()`. Note: Only the specified regions will be included in the dataset, forming the "World" for the project.
#' @param scenarios Names of the scenarios to consider from the project. Defaults to all scenarios available within the project. If specific scenarios are needed, provide a vector of scenario names.
#' @param GCAM_version Name of the GCAM compatible version. Run `available_GCAM_versions()` to see the list of supported options.
#'
#' @return The function loads the specified GCAM project into the global environment. It does not return a value, but the project data becomes available for use in further analysis or reporting.
#' @export
load_project <- function(project_path, desired_regions = "All", scenarios = NULL, GCAM_version = 'v8.2') {
  # rm variable "prj" from the environment if exists
  if (exists("prj")) rm(prj, envir = .GlobalEnv)

  rlang::inform("Loading project...")

  # load the project
  prj <- rgcam::loadProject(project_path)

  # check the scnarios are present in the prj
  if (is.null(scenarios)) {
    scenarios.global <<- rgcam::listScenarios(prj)
  } else {
    scenarios.global <<- dplyr::intersect(scenarios, rgcam::listScenarios(prj))
    # check the user input
    if (length(scenarios) > length(scenarios.global)) {
      check_scen <- dplyr::setdiff(scenarios, rgcam::listScenarios(prj))
      tmp <- paste(check_scen, collapse = ", ")
      if (length(check_scen) > 1) stop("The desired scenarios ", tmp, " are not present in the loaded project.\n")
      if (length(check_scen) == 1) stop("The desired scenario ", tmp, " is not present in the loaded project.\n")
    }
    # drop unnecessary scenarios
    for (i in rgcam::listScenarios(prj)[!rgcam::listScenarios(prj) %in% scenarios]) {
      prj <- rgcam::dropScenarios(prj, i)
    }
  }

  # filter the regions if not all of them are considered (desired_regions != 'All')
  if (!(identical(desired_regions, "All"))) {
    # for all scenarios in prj
    for (s in names(prj)) {
      # for all variables in prj
      for (v in names(prj[[s]])) {
        prj[[s]][[v]] <- filter_loading_regions(prj[[s]][[v]], desired_regions, v, GCAM_version)
      }
    }
  }

  prj <<- prj
}


#' create_project
#'
#' Creates and loads a specified GCAM project into the global environment.
#'
#' This function allows for the creation of a new GCAM project or loading an existing one. It sets up the project with specified scenarios, regions, and variables, and saves it locally if needed. The project is then made available in the global environment for further use.
#'
#' @param db_path Optional. Full path to the GCAM database. Required if creating a new project.
#' @param db_name Optional. Name of the GCAM database. Required if creating a new project.
#' @param prj_name Name of the GCAM project. Can be an existing project name (loads the project) or a new project name (creates a new project). Accepts extensions: .dat and .proj.
#' @param scenarios Names of the scenarios to include. Defaults to all scenarios available in the project or database.
#' @param desired_regions Regions to include in the report. Defaults to 'All'. Specify a vector for specific regions. To view available options, run `available_regions()`. Note: The dataset will include only the specified regions, forming the "World" for the project.
#' @param desired_variables Variables to include in the report. Defaults to 'All'. Specify a vector for specific variables. To view available options, run `available_variables()`. Note: Global variables like "Emissions" will only account for selected variables. For example, selecting "Emissions" and "Emissions|CO2" will make "Emissions" account only for "Emissions|CO2", excluding other variables such as "Emissions|CH4" or "Emissions|NH3".
#' @param GCAM_version Name of the GCAM compatible version. Run `available_GCAM_versions()` to see the list of supported options.
#' @param queries_general_file Optional. Full path to a general XML query file (including file name and extension). Defaults to a general query file compatible with the specified `GCAM_version` that reports all standardized variables.
#' @param queries_nonCO2_file Optional. Full path to an XML query file (including file name and extension) for non-CO2 queries, such as "nonCO2 emissions by subsector (excluding resource production)" and "nonCO2 emissions by region". Defaults to a non-CO2 query file compatible with the specified `GCAM_version`.
#'
#' @return Loads the specified project into the global environment and saves the project locally if it is created. The function sets up the project with the given parameters and makes it available for further analysis and reporting.
#' @export
create_project <- function(db_path, db_name, prj_name, scenarios = NULL,
                           desired_regions = "All", desired_variables = "All",
                           GCAM_version = 'v8.2',
                           queries_general_file = NULL, queries_nonCO2_file = NULL) {
  Internal_variable <- Variable <- required <- available_scenarios <- name <- NULL

  # rm variable "prj" from the environment if exists
  if (exists("prj")) rm(prj, envir = .GlobalEnv)

  rlang::inform("Project does not exists. Creating project...")

  # create the project
  conn <- rgcam::localDBConn(db_path,
    db_name,
    migabble = FALSE
  )

  available_scenarios <- rgcam::listScenariosInDB(conn) %>%
    dplyr::pull(name)
  # check user input
  if (is.null(scenarios)) {
    scenarios <- available_scenarios
  } else {
    check_scen <- dplyr::setdiff(scenarios, available_scenarios)
    tmp <- paste(check_scen, collapse = ", ")
    if (length(check_scen) > 1) stop("The desired scenarios ", tmp, " are not present in the database.\n")
    if (length(check_scen) == 1) stop("The desired scenario ", tmp, " is not present in the database.\n")
  }

  # read the query file
  if(is.null(queries_general_file)) {
    queries_short <- get(paste('queries_general',GCAM_version,sep='_'), envir = asNamespace("gcamreport"))
  } else {
    queries_short <- rgcam::parse_batch_query(queries_general_file)
  }

  if(is.null(queries_nonCO2_file)) {
    queries_nonCO2_file <- queries_large <- get(paste('queries_nonCO2',GCAM_version,sep='_'), envir = asNamespace("gcamreport"))
  } else {
    queries_large <- rgcam::parse_batch_query(queries_nonCO2_file)
  }

  # subset the queries necessary for the selected variables
  if (!(length(desired_variables) == 1 && desired_variables == "All")) {
    # create a mapping with the Variables, Internal variables, functions to load
    # them, and the dependencies
    required_internal_variables <- get(paste('var_fun_map',GCAM_version,sep='_'), envir = asNamespace("gcamreport")) %>%
      dplyr::rename("Internal_variable" = "name") %>%
      dplyr::left_join(
        get(paste('template',GCAM_version,sep='_'), envir = asNamespace("gcamreport")) %>%
          dplyr::filter(!is.na(Internal_variable)),
        by = "Internal_variable",
        multiple = "all"
      ) %>%
      dplyr::mutate(required = dplyr::if_else(Variable %in% desired_variables, TRUE, FALSE))

    # create a vector with the required queries for the desired variables
    required_queries <- c()
    for (req_int_var in unique(required_internal_variables %>%
      dplyr::filter(required == TRUE) %>%
      dplyr::pull(Variable))) {
      required_queries <- c(
        required_queries,
        load_query(
          required_internal_variables[which(required_internal_variables$Variable == req_int_var), ],
          required_internal_variables,
          c()
        )
      )
    }
    required_queries <- unique(required_queries[!is.na(required_queries)])
    required_queries <- unlist(strsplit(required_queries, split = "|", fixed = TRUE))

    # save the read-to-use queries in a vector
    queries_touse_short <- queries_short[names(queries_short) %in% unlist(strsplit(required_queries, "\\|"))]
    queries_touse_large <- queries_large[names(queries_large) %in% unlist(strsplit(required_queries, "\\|"))]
  } else {
    # save the read-to-use queries in a vector. These are all the possible queries
    queries_touse_short <- queries_short
    queries_touse_large <- queries_large
  }

  # load all queries for all desired scenarios informing the user
  for (sc in scenarios) {
    rlang::inform(paste("Start reading queries for", sc, "scenario"))

    for (qn in names(queries_touse_short)) {
      rlang::inform(paste("Read", qn, "query"))

      bq <- queries_touse_short[[qn]]

      # subset regions if necessary
      if (!(identical(desired_regions, "All"))) {
        bq$regions <- desired_regions
      }

      # ensure that USA region is read in these queries, which are mapped only to USA
      if (bq$title %in% c('ag export to the world center (USA) (Intl. Armington competition)')) {
        table <- suppressMessages({
          rgcam::runQuery(conn, bq$query, sc, 'USA', warn.empty = FALSE)
        })
      } else {
        table <- suppressMessages({
          rgcam::runQuery(conn, bq$query, sc, bq$regions, warn.empty = FALSE)
        })
      }
      if (nrow(table) > 0) {
        prj_tmp <- rgcam::addQueryTable(
          project = prj_name, qdata = table,
          queryname = qn, clobber = FALSE,
          saveProj = FALSE, show_col_types = FALSE
        )
        if (exists("prj")) {
          prj <- rgcam::mergeProjects(prj_name, list(prj, prj_tmp), clobber = FALSE, saveProj = FALSE)
        } else {
          prj <- prj_tmp
        }
        rm(prj_tmp)
      } else {
        warning(paste(qn, "query is empty!"))
      }
    }
  }
  if (!exists("prj")) {
    prj <- NULL
  }

  # Add 'nonCO2' large queries manually (they are too big to use the usual method)
  var_fun_map <- get(paste('var_fun_map',GCAM_version,sep='_'), envir = asNamespace("gcamreport"))

  nonCO2_emiss_sec_query <- var_fun_map[var_fun_map$name == 'co2_ets_bysec',][["queries"]][[1]][1]
  if (!nonCO2_emiss_sec_query %in% rgcam::listQueries(prj) &&
     nonCO2_emiss_sec_query %in% names(queries_touse_large)) {

    # rm variable "prj_tmp" from the environment if exists
    if (exists("prj_tmp")) rm(prj_tmp)

    dt_sec <- data_query(nonCO2_emiss_sec_query,
                         db_path, db_name, prj_name, scenarios, desired_regions, GCAM_version, queries_nonCO2_file)
    prj_tmp <- rgcam::addQueryTable(
      project = prj_name, qdata = dt_sec, saveProj = FALSE,
      queryname = nonCO2_emiss_sec_query, clobber = FALSE
    )

    if (!is.null(prj)) {
      prj <- rgcam::mergeProjects(prj_name, list(prj, prj_tmp), clobber = FALSE, saveProj = FALSE)
    } else {
      prj <- prj_tmp
    }
    rm(prj_tmp)
  }
  nonCO2_emiss_reg_query <- var_fun_map[var_fun_map$name == 'co2_ets_byreg',][["queries"]][[1]][1]
  if (!nonCO2_emiss_reg_query %in% rgcam::listQueries(prj) &&
      nonCO2_emiss_reg_query %in% names(queries_touse_large)) {

    # rm variable "prj_tmp" from the environment if exists
    if (exists("prj_tmp")) rm(prj_tmp)

    dt_reg <- data_query(nonCO2_emiss_reg_query,
                         db_path, db_name, prj_name, scenarios, desired_regions, GCAM_version, queries_nonCO2_file)
    prj_tmp <- rgcam::addQueryTable(
      project = prj_name, qdata = dt_reg, saveProj = FALSE,
      queryname = nonCO2_emiss_reg_query, clobber = FALSE
    )
    if (!is.null(prj)) {
      prj <- rgcam::mergeProjects(prj_name, list(prj, prj_tmp), clobber = FALSE, saveProj = FALSE)
    } else {
      prj <- prj_tmp
    }
    rm(prj_tmp)
  }

  # Fill with an empty datatable the possible 'CO2 price' query if necessary
  if (!"CO2 prices" %in% rgcam::listQueries(prj) &&
    "CO2 prices" %in% names(queries_touse_short)) {
    # rm variable "prj_tmp" from the environment if exists
    if (exists("prj_tmp")) rm(prj_tmp)

    l <- length(rgcam::listScenarios(prj))
    dt <- data.frame(
      Units = rep(NA, l),
      scenario = rgcam::listScenarios(prj),
      year = rep(NA, l),
      market = rep(NA, l),
      value = rep(NA, l)
    )
    prj_tmp <- rgcam::addQueryTable(
      project = prj_name, qdata = dt, saveProj = F,
      queryname = "CO2 prices", clobber = TRUE
    )
    if (!is.null(prj)) {
      prj <- rgcam::mergeProjects(prj_name, list(prj, prj_tmp), clobber = TRUE, saveProj = FALSE)
    } else {
      prj <- prj_tmp
    }
    rm(prj_tmp)
  }

  # save the project
  rgcam::saveProject(prj, file = file.path(db_path, paste(db_name, prj_name, sep = "_")))
  rlang::inform(paste0("rgcam project saved in ",file.path(db_path, paste(db_name, prj_name, sep = "_"))))

  scenarios.global <<- rgcam::listScenarios(prj)

  prj <<- prj
}


#' load_variable
#'
#' Recursively loads the specified variable and its dependent variables.
#'
#' This internal function is used to load a given variable from the GCAM project along with any dependent variables that are required for its proper context and calculations.
#'
#' @param var The name of the variable to be loaded. This should be specified as a character string.
#' @param GCAM_version Name of the GCAM compatible version. Run `available_GCAM_versions()` to see the list of supported options.
#' @param GWP_version Global Warming Potential (GWP) version: 'AR5' (default), 'AR6', or 'AR4'.
#'
#' @return Loads the specified variable and its dependencies into the environment. This function does not return a value but ensures that the variable and its dependencies are available for further processing.
#'
#' @keywords internal
#' @export
load_variable <- function(var, GCAM_version = 'v8.2', GWP_version = 'AR5') {

  # base case: if variable already loaded, return
  if (exists(as.character(var$name))) {
    loaded_internal_variables.global <<- c(loaded_internal_variables.global, as.character(var$name))
    return()
  }

  # if the variable has dependencies, load them
  if (!is.na(var$dependencies)) {
    for (d in var$dependencies[[1]]) {
      load_variable(.myGlobals$variables.global[which(.myGlobals$variables.global$name == d), ], GCAM_version, GWP_version)
    }
  }

  # print the variable's name
  print(var$name)

  # load the variable
  arguments <- formals(var$fun)
  if ('GCAM_version' %in% names(arguments) && 'GWP_version' %in% names(arguments)) {
    get(var$fun)(GCAM_version, GWP_version)
  } else if ('GCAM_version' %in% names(arguments) && !'GWP_version' %in% names(arguments)) {
    get(var$fun)(GCAM_version)
  } else if (!'GCAM_version' %in% names(arguments) && 'GWP_version' %in% names(arguments)) {
    get(var$fun)(GWP_version)
  } else {
    get(var$fun)()
  }

  # keep record of the loaded variables
  loaded_internal_variables.global <<- c(loaded_internal_variables.global, as.character(var$name))
}


#' load_query
#'
#' Recursively loads the necessary queries for the specified variables.
#'
#' This internal function is used to recursively load queries required for a given variable and its dependencies. It ensures that all necessary queries are available for processing the specified variables.
#'
#' @param var The name of the variable for which queries are to be loaded. This should be provided as a character string.
#' @param base_data A dataframe containing the internal variables required for the queries. This dataframe should include necessary context and metadata for query loading.
#' @param final_queries A vector of query names or identifiers that need to be loaded. This parameter specifies which queries are to be retrieved for the variable.
#'
#' @return The function ensures that the specified queries are loaded and available. It does not return a value directly but updates the internal state to include the necessary queries.
#'
#' @keywords internal
#' @export
load_query <- function(var, base_data, final_queries) {
  # if the variable has dependencies, load them
  if (!is.na(var$dependencies)) {
    for (d in var$dependencies[[1]]) {
      tmp <- load_query(
        base_data[which(base_data$Internal_variable == d), ][1, ],
        base_data,
        final_queries
      )
      final_queries <- c(final_queries, tmp)
    }
  }

  # record the required query
  final_queries <- c(final_queries, var$queries[[1]])
  return(final_queries)
}


#' available_regions
#'
#' Retrieves and optionally prints a list of all available regions for the IAMC reporting dataset.
#'
#' This function provides a list of regions that are available for use in IAMC reporting. By default, it prints this list, but it can also be used to obtain the list programmatically.
#'
#' @param print Logical. If TRUE (default), prints the list of available regions to the console. If FALSE, suppresses the printing and only returns the list.
#' @param GCAM_version Name of the GCAM compatible version. Run `available_GCAM_versions()` to see the list of supported options.
#'
#' @return A vector of character strings representing the names of all available regions. If `print` is TRUE, the function also prints this list to the console.
#'
#' @export
available_regions <- function(print = TRUE, GCAM_version) {
  region <- NULL

  av_reg <- get(paste('reg_agg',GCAM_version,sep='_'), envir = asNamespace("gcamreport")) %>%
    dplyr::pull(GCAM_region) %>%
    unique()

  if (print) {
    for (it in av_reg) {
      print(it)
    }
  }

  return(invisible(av_reg))
}


#' Get available aggregated regions
#'
#' Retrieves a list of all aggregated region categories available for IAMC reporting.
#'
#' This function returns the names of all supported regional aggregations (e.g., R5, R9, R10).
#' To view the native GCAM regions that make up a specific aggregated group, pass the group name
#' to `show_GCAMregions_in_agg_region()`.
#'
#' @param print Logical. If `TRUE` (default), prints the list of available aggregated regions to the console.
#' @param GCAM_version Character string. The compatible GCAM version. Run `available_GCAM_versions()` to view supported options.
#'
#' @return A character vector containing the names of all available aggregated regions.
#' @export
available_agg_regions <- function(print = TRUE, GCAM_version) {
  region <- NULL

  av_cont <- c('World',
               get(paste('reg_agg',GCAM_version,sep='_'), envir = asNamespace("gcamreport")) %>%
                 dplyr::select(-GCAM_region) %>%
                 tidyr::pivot_longer(cols = everything(), names_to = "level", values_to = "agg_region") %>%
                 dplyr::distinct() %>%
                 tidyr::drop_na(agg_region) %>%
                 dplyr::mutate(level = factor(level, levels = c("R10", "R9", "R5"))) %>%
                 dplyr::arrange(level, agg_region) %>%
                 dplyr::pull(agg_region))

  if (print) {
    for (it in av_cont) {
      print(it)
    }
  }

  return(invisible(av_cont))
}


#' Get native GCAM regions within an aggregated region
#'
#' Retrieves the specific underlying GCAM regions that comprise a selected aggregated region group.
#'
#' This function is useful for mapping high-level reporting regions back to their constituent
#' native GCAM regions (e.g., mapping "European Union (R9)" to its individual countries/basins).
#'
#' @param agg_region Character string or vector. The name of the aggregated region(s) to query. Run `available_agg_regions()` to view supported options.
#' @param GCAM_version Character string. The compatible GCAM version. Run `available_GCAM_versions()` to view supported options.
#' @param print Logical. If `TRUE` (default), prints the list of native GCAM regions to the console.
#'
#' @return A character vector representing the native GCAM regions defined under the specified `agg_region`.
#' @export
show_GCAMregions_in_agg_region <- function(print = TRUE, agg_region, GCAM_version) {
  region <- NULL

  av_agg_regions <- get(paste('reg_agg',GCAM_version,sep='_'), envir = asNamespace("gcamreport")) %>%
    tidyr::pivot_longer(cols = -GCAM_region, names_to = "level", values_to = "agg_region_name") %>%
    dplyr::select(-level) %>%
    dplyr::distinct()

  missing_agg_region <- agg_region[!agg_region %in% unique(av_agg_regions$agg_region_name)]
  if (length(missing_agg_region) > 1) {
    stop(sprintf(
      "Invalid `agg_region`: '%s'. Available aggregated regions are: %s. Please choose one of these items",
      paste(unique(agg_region), collapse = ", "), paste(unique(av_agg_regions$agg_region_name), collapse = ", ")
    ))
  }

  av_regions <- av_agg_regions %>%
    dplyr::filter(agg_region_name %in% agg_region) %>%
    dplyr::pull(GCAM_region) %>%
    unique()

  if (print) {
    for (it in av_regions) {
      print(it)
    }
  }

  return(invisible(av_regions))
}


#' available_variables
#'
#' Retrieves and optionally prints a list of all available variables. for the IAMC reporting dataset.
#'
#' This function provides a list of variables that are available for use in IAMC reporting. By default, it prints this list, but it can also be used to obtain the list programmatically.
#'
#' @param print Logical. If TRUE (default), prints the list of available variables to the console. If FALSE, suppresses the printing and only returns the list.
#' @param GCAM_version Name of the GCAM compatible version. Run `available_GCAM_versions()` to see the list of supported options.
#'
#' @return A vector of character strings representing the names of all available variables. If `print` is TRUE, the function also prints this list to the console.
#'
#' @export
available_variables <- function(print = TRUE, GCAM_version) {
  Internal_variable <- NULL

  av_var <- get(paste('template',GCAM_version,sep='_'), envir = asNamespace("gcamreport")) %>%
    dplyr::filter(!is.na(Internal_variable) & Internal_variable != "")

  if (print) {
    for (it in unique(av_var$Variable)) {
      print(it)
    }
  }

  return(invisible(unique(av_var$Variable)))
}



#' generate_report
#'
#' Main function for generating a GCAM project report. This function handles:
#' - Creating or loading a GCAM project.
#' - Standardizing the data and saving it in RData, CSV, and XLSX formats.
#' - Running vetting verifications.
#' - Launching the User Interface (UI).
#'
#' You can specify the regions and/or variables to be reported and provide:
#' - Either `db_path`, `db_name`, `prj_name`, and `scenarios` to create a new project
#'   and generate the report.
#' - Or `prj_name` and `scenarios` to produce a report from an existing project.
#'
#' The resulting RData output can be used to manually call `launch_gcamreport_ui`.
#'
#' @param db_path A character string specifying the full path to the GCAM database.
#'   Required if creating a new project.
#' @param db_name A character string specifying the name of the GCAM database.
#'   Required if creating a new project.
#' @param prj_name A character string specifying the name of the GCAM project.
#'   Can be an existing project name (loads the project) or a new project name
#'   (creates a new project). Accepts `.dat` extensions.
#' @param scenarios A character vector of specific scenarios to consider.
#'   If `NULL` (default), all scenarios present in the project or database are evaluated.
#' @param final_year A numeric value specifying the final reporting year.
#'   Defaults to `2100`. Note: `final_year` must be at least `2025` and must align
#'   with available 5-year intervals (e.g., 2025, 2030, 2035).
#' @param desired_variables A character vector of variables to include in the report.
#'   Defaults to `'All'`. Run `available_variables()` to view all possibilities.
#'   Note 1: You can use the `*` notation (as detailed in the
#'   [Dataset Generation Tutorial](https://bc3lc.github.io/gcamreport/articles/Dataset_Generation_Tutorial.html#example-5-specify-the-variables))
#'   to select multiple variables from the same family.
#'   Note 2: Global variables like `"Emissions"` will only aggregate the selected sub-variables.
#'   For example, if you select `"Emissions"` and `"Emissions|CO2"`, `"Emissions"` will
#'   only account for CO2 and will ignore missing variables like `"Emissions|CH4"`.
#'   Note 3: Specify `'SCI'` to automatically include all variables required for the
#'   Scenario Compass evaluation (see the `scenariocompass_evaluation` parameter).
#' @param inverse_desired_variables Logical (`TRUE`/`FALSE`). If `TRUE`, the report will
#'   include all available variables *except* those explicitly listed in `desired_variables`.
#'   Defaults to `FALSE`.
#' @param ignore A character vector of user-introduced policy names to ignore during
#'   processing of physical quantities. Otherwise, unmapped policies will trigger an error.
#'   Note: This mimics the behavior of adding the policy names or residual outputs to
#'   mapping files as `NoReported`.
#' @param desired_regions A character vector of specific regions to include in the report.
#'   Defaults to `'All'`. Run `available_regions()` to view all possibilities.
#'   Note: The generated dataset will restrict `"World"` totals to only include these specified regions.
#' @param desired_agg_regions A character vector of continent/region groups to include in the report.
#'   Defaults to `'All'`. Run `available_agg_regions()` to view all possibilities.
#'   Note: The generated dataset will restrict `"World"` totals to only include these specified regional groups.
#' @param save_output Logical (`TRUE`/`FALSE`) or a character string (`'csv'`, `'xlsx'`).
#'   Determines whether the resulting dataset should be saved to disk. If `'csv'` or `'xlsx'`,
#'   the data is saved exclusively in that format. Defaults to `TRUE` (saves both).
#' @param output_file A character string specifying the full file path and name for the saved data.
#'   If `NULL`, it defaults to the directory of the database or project file, appending
#'   `'standardized'` to the filename. Extension will be automatically added.
#' @param GCAM_version A character string specifying the GCAM version used for regional
#'   mappings and queries (e.g., `'v8.2'`). Run `available_GCAM_versions()` to see supported options.
#'   Defaults to `'v8.2'`.
#' @param GWP_version A character string specifying the Global Warming Potential (GWP) version.
#'   Supported options are `'AR4'`, `'AR5'`, or `'AR6'`. Defaults to `'AR6'`.
#' @param scenariocompass_evaluation Logical (`TRUE`/`FALSE`). Determines whether to
#'   evaluate the standardized output against the Scenario Compass criteria.
#'   Defaults to `FALSE`.
#' @param scenariocompass_regions A character vector of specific regions to assess
#'   during the Scenario Compass evaluation. Only used if `scenariocompass_evaluation`
#'   is `TRUE`. If `NULL` (the default), it evaluates all regions present in the
#'   standardized dataset. You can provide `'World'`, `'Regional'`, or specific
#'   GCAM region names.
#' @param scenariocompass_scenarios A character vector of specific scenarios to assess
#'   during the Scenario Compass evaluation. Only used if `scenariocompass_evaluation`
#'   is `TRUE`. If `NULL` (the default), all scenarios present in the standardized dataset
#'   are evaluated.
#' @param queries_general_file A character string specifying the full path to a general XML
#'   query file (including name and extension). If `NULL` (the default), it uses a default
#'   query file compatible with the specified `GCAM_version` to report all standardized variables.
#' @param queries_nonCO2_file A character string specifying the full path to an XML query
#'   file (including name and extension) for non-CO2 long queries.
#'   If `NULL` (the default), it uses a default non-CO2 query file compatible with the specified `GCAM_version`.
#' @param launch_ui Logical (`TRUE`/`FALSE`). Determines whether to automatically launch
#'   the User Interface upon completion. Defaults to `TRUE`.
#' @param interactive Logical (`TRUE`/`FALSE`). If `TRUE`, the console will pause and ask
#'   for user input when warnings appear. If `FALSE`, warnings are collected and displayed
#'   silently at the end of the script execution. Defaults to `FALSE`.
#' @param all_tier1 Logical (`TRUE`/`FALSE`). If `TRUE`, forces all Tier 1 Variables to be
#'   introduced into the standardized report with a value of `0`. Defaults to `FALSE`.
#' @return A data frame containing the standardized GCAM reporting dataset,
#'   filtered and processed according to the specified variables, regions, and
#'   scenarios. If `scenariocompass_evaluation` is `TRUE`, another dataset will
#'   be produced to include the evaluation criteria outcomes. Notice the function
#'   may save the dataset to disk (if `save_output` is enabled) and launch the
#'   interactive User Interface (if `launch_ui` is `TRUE`).
#' @export
generate_report <- function(db_path = NULL, db_name = NULL, prj_name, scenarios = NULL, final_year = 2100,
                            desired_variables = "All", inverse_desired_variables = FALSE,
                            ignore = NULL, desired_regions = "All", desired_agg_regions = "All",
                            save_output = TRUE, output_file = NULL, launch_ui = TRUE, interactive = F,
                            GCAM_version = 'v8.2', GWP_version = 'AR6',
                            scenariocompass_evaluation = FALSE,
                            scenariocompass_regions = NULL, scenariocompass_scenarios = NULL,
                            queries_general_file = NULL, queries_nonCO2_file = NULL,
                            all_tier1 = F) {
  region <- name <- Variable <- Internal_variable <- required <- prj_loaded <- NULL

  # boolean variable
  prj_loaded <- FALSE
  GCAM_version <- as.character(GCAM_version)

  # check that GCAM_version is available
  if (is.character(GCAM_version)) {
    if (!GCAM_version %in% gcamreport::available_GCAM_versions) {
      stop(sprintf(
        "Invalid GCAM_version '%s'. Available versions are: %s. Please choose one of these versions.",
        GCAM_version, paste(gcamreport::available_GCAM_versions, collapse = ", ")
      ))
    }
  } else {
    stop(sprintf(
      "GCAM_version must be a character string, but you provided a value of type '%s'. Please specify the GCAM_version as a string, e.g., GCAM_version = 'v8.2'.",
      class(GCAM_version)
    ))
  }
  .myGlobals$GCAM_version <- GCAM_version

  # check that GWP_version is available
  if (is.character(GWP_version)) {
    if (!GWP_version %in% gcamreport::available_GWP_versions) {
      stop(sprintf(
        "Invalid GWP_version '%s'. Available versions are: %s. Please choose one of these versions.",
        GWP_version, paste(gcamreport::available_GWP_versions, collapse = ", ")
      ))
    }
  } else {
    stop(sprintf(
      "GWP_version must be a character string, but you provided a value of type '%s'. Please specify the GWP_version as a string, e.g., GWP_version = 'AR5'.",
      class(GWP_version)
    ))
  }

  # check that desired_regions and desired_agg_regions are not specified at the same time
  if (!identical(desired_regions, "All") && !identical(desired_agg_regions, "All")) {
    stop("You specified both 'desired_regions' and 'desired_agg_regions'. Only one can be specified at a time.\n")
  }

  # check that the desired_regions are available
  if (!(identical(desired_regions, "All"))) {
    check_reg <- dplyr::setdiff(desired_regions, available_regions(print = FALSE, GCAM_version = GCAM_version))
    if (length(check_reg) > 0) {
      tmp <- paste(check_reg, collapse = ", ")
      if (length(check_reg) > 1) {
        stop(sprintf("The desired regions %s are not available for reporting. Please check the available regions by running `available_regions()` in your console.\nFurther information at https://bc3lc.github.io/gcamreport/articles/Dataset_Generation_Tutorial.html#example-4-specify-the-regions-or-regions-groups.", tmp))
      } else if (length(check_reg) == 1) {
        stop(sprintf("The desired region %s is not available for reporting. Please check the available regions by running `available_regions()` in your console.\nFurther information at https://bc3lc.github.io/gcamreport/articles/Dataset_Generation_Tutorial.html#example-4-specify-the-regions-or-regions-groups.", tmp))
      }
    }
  }
  # check that the desired_agg_regions are available
  if (!(length(desired_agg_regions) == 1 && desired_agg_regions == "All")) {
    check_cont <- dplyr::setdiff(desired_agg_regions, available_agg_regions(print = FALSE, GCAM_version = GCAM_version))
    if (length(check_cont) > 0) {
      tmp <- paste(check_cont, collapse = ", ")
      if (length(check_cont) > 1) {
        stop(sprintf("The desired aggregated regions %s are not available for reporting. Please check the available aggregated regions by running `available_agg_regions()` in your console.\n
                     Further information at https://bc3lc.github.io/gcamreport/articles/Dataset_Generation_Tutorial.html#example-4-specify-the-regions-or-regions-groups.", tmp))
      } else if (length(check_cont) == 1) {
        stop(sprintf("The desired aggregated region %s is not available for reporting. Please check the available aggregated regions by running `available_agg_regions()` in your console.\n
                     Further information at https://bc3lc.github.io/gcamreport/articles/Dataset_Generation_Tutorial.html#example-4-specify-the-regions-or-regions-groups.", tmp))
      }
    }
    desired_regions <- show_GCAMregions_in_agg_region(print = F,
                                                      agg_region = desired_agg_regions,
                                                      GCAM_version = GCAM_version)
  }
  # check that the desired_variables are available
  if (!(length(desired_variables) == 1 && desired_variables == "All")) {
    original_desired_variables <- desired_variables

    # append the SCI selection
    if ('sci' %in% tolower(desired_variables)) {
      desired_variables <- union(setdiff(desired_variables, "SCI"),
                                 unique(scenarioevaluationcriteria::load_criteria("reference-data")$variable))
      desired_variables <- desired_variables[desired_variables %in% available_variables(print = F, GCAM_version = GCAM_version)]
    }

    # consider the * symbol
    contains_star <- grepl("\\*", desired_variables)
    if (sum(contains_star) > 0) {
      contains_star <- desired_variables[contains_star]
      avail_variables <- available_variables(print = F, GCAM_version = GCAM_version)

      no_pattern <- c()
      for (elem in contains_star) {
        pattern <- sub("\\*.*", "", elem)
        tmp <- c(desired_variables, start_with_pattern(avail_variables, pattern))
        # check user input
        if (length(desired_variables) == length(tmp)) no_pattern <- c(no_pattern, elem)
        desired_variables <- tmp
      }
      if (length(no_pattern) > 1) {
        stop(sprintf(
          "There are no variables containing the patterns %s available for reporting. Please check the available variables by running `available_variables()` in your console./n
          Further information at https://bc3lc.github.io/gcamreport/articles/Dataset_Generation_Tutorial.html#example-5-specify-the-variables.",
          paste(no_pattern, collapse = ", ")
        ))
      } else if (length(no_pattern) == 1) {
        stop(sprintf(
          "There is no variable containing the pattern %s available for reporting. Please check the available variables by running `available_variables()` in your console./n
          Further information at https://bc3lc.github.io/gcamreport/articles/Dataset_Generation_Tutorial.html#example-5-specify-the-variables.",
          no_pattern
        ))
      }

      # remove elements containing '*'
      contains_star <- grepl("\\*", desired_variables)
      desired_variables <- dplyr::setdiff(desired_variables, desired_variables[contains_star])

      # clean
      desired_variables <- sort(unique(desired_variables))
    }

    # check if inverse of desired variables
    if (inverse_desired_variables) {
      desired_variables <- dplyr::setdiff(available_variables(print = FALSE, GCAM_version = GCAM_version), desired_variables)
    }

    # check the user input
    check_var <- dplyr::setdiff(desired_variables, available_variables(print = FALSE, GCAM_version = GCAM_version))
    if (length(check_var) > 0) {
      tmp <- paste(check_var, collapse = ", ")
      if (length(check_var) > 1) {
        stop(sprintf("The variables %s are not available for reporting. Please check the available variables by running `available_variables()` in your console./n
          Further information at https://bc3lc.github.io/gcamreport/articles/Dataset_Generation_Tutorial.html#example-5-specify-the-variables.", tmp))
      } else if (length(check_var) == 1) {
        stop(sprintf("The variable %s is not available for reporting. Please check the available variables by running `available_variables()` in your console./n
          Further information at https://bc3lc.github.io/gcamreport/articles/Dataset_Generation_Tutorial.html#example-5-specify-the-variables.", tmp))
      }
    }
    if (length(desired_variables) == 0) {
      tmp <- paste(original_desired_variables, collapse = ", ")
      if (length(original_desired_variables) > 1) {
        stop(sprintf("The variables %s are not available for reporting. Please check the available variables by running `available_variables()` in your console./n
          Further information at https://bc3lc.github.io/gcamreport/articles/Dataset_Generation_Tutorial.html#example-5-specify-the-variables.", tmp))
      } else if (length(original_desired_variables) == 1) {
        stop(sprintf("The variables %s are not available for reporting. Please check the available variables by running `available_variables()` in your console./n
          Further information at https://bc3lc.github.io/gcamreport/articles/Dataset_Generation_Tutorial.html#example-5-specify-the-variables.", tmp))
      }
    }
  }
  # show parameters inconsistency (but keep going)
  if (inverse_desired_variables && any(desired_variables == 'All')) {
    cat("INFO: `inverse_desired_variables` being ignored since `desired_variables = All` was introduced.")
  }

  # check that the prj_name is correctly defined
  if (!endsWith(prj_name, ".dat") && !endsWith(prj_name, ".prj")) {
    # check the prj_name extension and fix it if necessary
    prj_name <- paste0(prj_name, ".dat")
  }

  # load or create the GCAM prj
  if (file.exists(prj_name)) {
    # check if the project exists and load it if possible
    prj_loaded <- TRUE
    load_project(prj_name, desired_regions, scenarios, GCAM_version)
    # update desired_regions with the regions present in the project
    desired_regions <- filter_desired_regions(desired_regions)
  } else {
    # create project
    # check that all the paths are specified
    if (is.null(db_path)) stop("The 'db_path' parameter is required to create a GCAM project but was not specified.")
    if (is.null(db_name)) stop("The 'db_name' parameter is required to create a GCAM project but was not specified.")

    # create project
    create_project(
      db_path = db_path, db_name = db_name, prj_name = prj_name, scenarios = scenarios,
      desired_regions = desired_regions, desired_variables = desired_variables,
      GCAM_version = GCAM_version, queries_general_file = queries_general_file,
      queries_nonCO2_file = queries_nonCO2_file
    )
  }

  # compute available years
  years_in_prj <- listYears(prj)
  years_in_prj <- years_in_prj[!is.na(years_in_prj)]
  if (length(years_in_prj) == 0) {
    stop('The prj (considering only the selected regions and variables) is empty. Please, check that it is the expected behaviour and/or add more regions/variables to the desired output.')
  }
  # make final_year as a global variable
  final_year.global <<- min(final_year, max(years_in_prj))
  sprintf('INFO: The years %s are read from the GCAM database.',
          paste(years_in_prj[years_in_prj <= final_year.global], collapse = ', '))

  # base year
  base_year <<- dplyr::if_else(2021 %in% years_in_prj, 2021, 2015)
  years_in_prj <- setdiff(years_in_prj, NA)
  # base year prima: year used for multiple computations
  base_year_p <<- dplyr::if_else(base_year == 2021, base_year, 2020)
  # gcam model years
  gcam_years <<- years_in_prj[years_in_prj >= 1990 & years_in_prj <= final_year.global]
  # gcamreport available reporting years
  available_reporting_years <<- years_in_prj[years_in_prj >= 2005 & years_in_prj <= final_year.global]
  # gcamreport available final year
  available_final_year <<- years_in_prj[years_in_prj >= 2025]


  # check that final_year is >= 2025
  if (final_year.global < 2025) {
    stop(sprintf(
      "'final_year' is set to '%s' but must be at least 2025. Please select a valid year: %s.\n",
      final_year.global, paste(available_final_year, collapse = ", ")))
  }
  # check that final_year is availabe (5-year interval)
  if (!final_year.global %in% available_final_year) {
    stop(sprintf(
      "'final_year' is set to '%s' but must align with the available years in your project data. Please select a valid year: %s.\n",
      final_year.global, paste(available_final_year, collapse = ", ")))
  }


  # final reporting columns
  reporting_columns.global <<- append(c("Model", "Scenario", "Region", "Variable", "Unit"), as.character(available_reporting_years[available_reporting_years <= final_year.global]))

  # desired variables to have in the report
  template_internal_variable <- get(paste('template',GCAM_version,sep='_'), envir = asNamespace("gcamreport"))[['Internal_variable']]
  variables_base <- data.frame(
    "name" = unique(template_internal_variable)[!is.na(unique(template_internal_variable)) & unique(template_internal_variable) != ""],
    "required" = TRUE,
    stringsAsFactors = FALSE
  )

  # consider only the desired variables
  if (length(desired_variables) == 1 && desired_variables == "All") {
    variables.global <- variables_base
  } else {
    variables.global <- variables_base %>%
      dplyr::mutate(required = dplyr::if_else(
        !name %in% unique(get(paste('template',GCAM_version,sep='_'), envir = asNamespace("gcamreport")) %>%
                            dplyr::filter(Variable %in% desired_variables) %>%
                            dplyr::pull(Internal_variable)),
        FALSE, required
      ))
  }

  # make ignore a global variable
  .myGlobals$ignore.global <- ignore

  # make interactive a global variable
  .myGlobals$interactive.global <- interactive

  rlang::inform("Loading data, performing checks, and saving output...")

  # consider the dependencies and checking functions
  variables.global <- merge(variables.global,
                             get(paste('var_fun_map',GCAM_version,sep='_'), envir = asNamespace("gcamreport")),
                             by = "name", all = TRUE) %>%
    tidyr::replace_na(list(required = FALSE))
  .myGlobals$variables.global <- variables.global

  # for all desired variables, load the corresponding data
  loaded_internal_variables.global <<- c()
  years_in_prj <<- years_in_prj
  desired_regions.global <<- desired_regions
  desired_variables.global <<- desired_variables
  for (i in 1:nrow(.myGlobals$variables.global)) {
    if (.myGlobals$variables.global$required[i]) {
      load_variable(.myGlobals$variables.global[i, ], GCAM_version, GWP_version)
    }
  }

  # set the default output_file based on the prj_name or the db_path & db_name
  if (is.null(output_file)) {
    if (prj_loaded) {
      output_file <- gsub("\\.dat$", "", prj_name)
      output_file <- paste0(output_file, "_standardized")
    } else {
      output_file <- file.path(db_path, paste0(gsub("\\.dat$", "", prj_name), "_standardized"))
    }
  } else {
    output_file <- tools::file_path_sans_ext(output_file)
  }

  # bind and save results
  do_bind_results(GCAM_version, all_tier1)
  save(report, file = paste0(output_file, ".RData"))

  if (save_output == TRUE || tolower(save_output) %in% c("csv", "xlsx")) {
    if (save_output == TRUE || "csv" %in% tolower(save_output)) {
      write.csv(report, file.path(paste0(output_file, ".csv")), row.names = FALSE)
      rlang::inform(paste0("Standardized dataset saved in ",file.path(paste0(output_file, ".csv"))))
    }
    if (save_output == TRUE || "xlsx" %in% tolower(save_output)) {
      writexl::write_xlsx(report, file.path(paste0(output_file, ".xlsx")))
      rlang::inform(paste0("Standardized dataset saved in ",file.path(paste0(output_file, ".xlsx"))))
    }
  }

  # checks, vetting, and errors summary
  standardization_checker <- list()
  vet <- do_check_inf()
  standardization_checker[[stringr::str_sub(as.character(vet$message),
                                    end = stringr::str_locate(as.character(vet$message), ":") - 1
  )[1]]] <- vet
  vet <- do_check_na()
  standardization_checker[[stringr::str_sub(as.character(vet$message),
                                    end = stringr::str_locate(as.character(vet$message), ":") - 1
  )[1]]] <- vet

  rlang::inform("Running Standardization process checker")
  for (e in standardization_checker) {
    print(e$message)
  }
  standardization_checker <<- standardization_checker
  rlang::inform("To view the standardization checker summary details, type `'standardization_checker'`:\n")
  rlang::inform("==============================================================\n")

  if (scenariocompass_evaluation) {
    scenariocompass_checker(
      report = report,
      desired_scenarios = scenariocompass_scenarios,
      desired_regions = scenariocompass_regions,
      GCAM_version = GCAM_version,
      save_output = save_output,
      output_file = output_file
    )
  }

  # remove internal variables from the environment
  rm(list = loaded_internal_variables.global, envir = .GlobalEnv)
  rm(list = c("loaded_internal_variables.global"), envir = .GlobalEnv)
  rm(list = c("ignore.global", "variables.global", "interactive.global"), envir = .myGlobals)
  gc()

  if (launch_ui) {
    rlang::inform("Launching UI...")

    # launch ui
    launch_gcamreport_ui(data = report, GCAM_version = GCAM_version,
                         .through_generate_report = T)
  }
}


#' launch_gcamreport_ui
#'
#' Launches the Shiny interactive user interface for exploring GCAM report data.
#'
#' This function starts a Shiny application that provides an interactive interface for exploring and analyzing the standardized data generated by the `gcamreport::generate_report` function.
#'
#' @param data_path Optional. Path to an RData file containing the standardized data. If provided, this file will be used to load the data into the Shiny application. You can obtain this dataset using `gcamreport::generate_report`.
#' @param data Optional. An R dataframe or list containing the standardized data. If provided, this data will be used directly in the Shiny application. You can obtain this dataset using `gcamreport::generate_report`.
#' @param GCAM_version Name of the GCAM compatible version. Run `available_GCAM_versions()` to see the list of supported options.
#'
#' @return Launches the Shiny interactive UI. This function does not return a value but starts the Shiny application for user interaction.
#'
#' @export
launch_gcamreport_ui <- function(data_path = NULL, data = NULL,
                                 GCAM_version = 'v8.2', .through_generate_report = F) {
  # check the user input
  if (is.null(data_path) && is.null(data)) {
    stop("Error: Neither 'data_path' nor 'data' has been provided. Please specify at least one of these: 'data_path' to point to the location of the dataset file or 'data' to provide the dataset directly.")
  } else if (!is.null(data_path) && !is.null(data)) {
    stop("Error: Both 'data_path' and 'data' have been provided. Please specify only one: either 'data_path' to point to the dataset file or 'data' to provide the dataset directly. Providing both is not allowed.")
  }

  # load data
  if (!is.null(data_path)) {
    data <- assign("data", get(load(data_path)))
  }

  # make the requested GCAM version visible to the Shiny server/UI code, which
  # looks up the bare global `GCAM_version` (e.g. reset_first_load(), server.R)
  if (!.through_generate_report) GCAM_version <<- GCAM_version

  # define the dataset for launching the ui
  sdata <<- suppressWarnings(
    data %>%
      tidyr::separate(Variable, into = c("col1", "col2", "col3", "col4", "col5", "col6", "col7"), sep = "([\\|])", extra = "merge", remove = FALSE)
  )

  # create vector of available years for launching the ui
  available_years <<- as.numeric(names(sdata)[13:length(names(sdata))])

  # develop a nested list of the variables and regions for launching the ui
  cols.global <<- unique(sdata[, grepl("col", names(sdata))])
  tree_vars <<- do_mount_tree(cols.global, names(cols.global), selec = TRUE)

  reg_agg <- do_reshape_regions(get(paste('reg_agg',GCAM_version,sep='_'), envir = asNamespace("gcamreport")))
  tree_reg <<- do_mount_tree(reg_agg, names(reg_agg), selec = TRUE)

  # save a list of all variables
  all_varss <<- do_collapse_df(cols.global)

  shiny::runApp("inst/gcamreport_ui")
}
