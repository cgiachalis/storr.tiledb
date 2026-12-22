
#' @importFrom R6.tiledb TileDBGroup TileDBArray

#' @title Generate a `CAS` Object
#'
#' @description An R6 class for creating a content addressable storage.
#'
#' @returns A `CAS` object.
#'
#' @export
#'
#' @examples
#' uri <- tempfile()
#'
#' dr <- CAS$new(uri)
#'
#'
#' @keywords internal
#'
CAS <- R6::R6Class(
  inherit = TileDBGroup,
  classname = "CAS",

  public = list(
   #' @description Create CAS.
   #'
   #' @param compression_level Set an integer value for ZSTD compression level.
   #' @param algo Select a hash algorithm to be used.
   #' @param keep_open Should `CAS` be kept opened after creation? Default is
   #' `TRUE`; the mode will be `"WRITE"`.
   #' @param serial_format Select serialization format: `"rds"` (default), `"qs2"`
   #' or `"qdata"`. For the latter two, the `qs2` package is required.
   #' @param driver_schemas An object of class [TileDBDriverSchemas] with user
   #' defined storage schemas; See [driver_schemas()]. If given, the `compression_level`
   #'  argument will be ignored.
   #'
   #' @return The object, invisibly
   #'
   create = function(compression_level = -7,
                     algo = NULL,
                     serial_format = c("rds", "qs2", "qdata"),
                     keep_open = TRUE,
                     driver_schemas = NULL) {

     if (self$exists()) {
       cli::cli_abort("R6Class: {.cls {self$class()}} object already exists.", call = NULL)
     }

     uri_root <- self$uri
     uri_keys <- file_path(uri_root, "tbl_keys")
     uri_data <- file_path(uri_root, "tbl_data")

     # Default to 'md5' hash algorithm
     if (is.null(algo)) {
       algo <- "md5"
     }

     algo <- validate_hash_algo(algo)

     serial_format <- match.arg(serial_format)

     if ((serial_format == "qs2" || serial_format == "qdata") && !requireNamespace("qs2", quietly = TRUE)) {
       cli::cli_abort("Serialization format: {.val {serial_format}} requires {.pkg qs2} package.", call = NULL)
     }

     if (is.null(driver_schemas)) {
       .schema_keys <- schema_keys(compression_level, ctx = self$ctx)
       .schema_data <- schema_data(compression_level, ctx = self$ctx)
     } else {

       if (!inherits(driver_schemas, "TileDBDriverSchemas")) {
         cli::cli_abort("{.arg driver_schemas} should be {.cls TileDBDriverSchemas} class.", call = NULL)
       }

       .schema_keys <- driver_schemas$SchemaKeys$schema()
       .schema_data <- driver_schemas$SchemaData$schema()

     }

     super$create(mode = "WRITE")

     ok1 <- tiledb::tiledb_array_create(uri_keys, schema = .schema_keys)
     ok2 <- tiledb::tiledb_array_create(uri_data, schema = .schema_data)

     arr1 <- TileDBArray$new(uri_keys, ctx = self$ctx)
     arr2 <- TileDBArray$new(uri_data, ctx = self$ctx)

     self$set_member(arr1)
     self$set_member(arr2)

     self$set_metadata(list(type = "storr",
                            hash_algo = algo,
                            serial_format = serial_format))

     private$.hash_algo <- algo
     private$.serial_format <- serial_format

     if (keep_open) {
       self$close()
       self$open("WRITE", instantiate = TRUE)
     } else {
       self$close()
     }

     invisible(self)
   },

   #' @description Open `CAS` object for read or write.
   #'
   #' Setting`instantiate` argument to `TRUE`, all members will be instantiated
   #' and cached on opening. They can be accessed via `members` active field, i.e., using
   #' `<member>$object` element.
   #'
   #' @param mode Mode to open : either `"READ"` or `"WRITE"`. Default is `"READ"`.
   #' @param instantiate Should be all members be instantiated at opening?
   #'  Default is `FALSE`.
   #'
   #' @return The object, invisibly.
   #'
   open = function(mode = "READ", instantiate = FALSE) {

     super$open(mode = mode)

     type <- self$get_metadata("type")

     if (type != "storr" || is.null(type)) {

       cli::cli_abort("Not a {.arg TileDB Storr} at URI: {.url {self$uri}}",
                      call = NULL)

     }

     # Retrieve serialisation format
     serial_format <- self$get_metadata("serial_format")

     if (is.null(serial_format)) {
       cli::cli_abort("Serialization format not found.", call = NULL)
     }

     if (!serial_format %in% c("rds", "qs2", "qdata")) {
       cli::cli_abort("Unknown serialization format {.val {serial_format}}.", call = NULL)
     }

     if ((serial_format == "qs2" || serial_format == "qdata") && !requireNamespace("qs2", quietly = TRUE)) {
       cli::cli_abort("Serialization format: {.val {serial_format}} requires {.pkg qs2} package.", call = NULL)
     }

     private$.serial_format <- serial_format
     # Pick the right un-serialise function
     private$unserialize <- make_unserialize_object(serial_format)

     algo <- self$get_metadata("hash_algo")

     # Case where 'hash_algo' key is not present
     #
     if (is.null(algo)) {

       algo <- "md5"

       if (mode != "WRITE") {
         self$close()
         super$open("WRITE")
       }
       cli::cli_warn("Hash algorithm not found, defaulting to 'md5'", call = NULL)
       self$set_metadata(list(hash_algo = algo))

       # Flush metadata
       self$reopen(mode)

     }

     private$.hash_algo <- algo

     if (instantiate) {
       private$instantiate_members()
       private$.members_instantiated <- TRUE
     }

     invisible(self)

   },

   #' @description Close the group object.
   #'
   #' All instantiated group members will be closed if opened, and before
   #' closing the group object.
   #'
   #' @return The object, invisibly.
   #'
   close = function() {

     super$close()
     private$.members_instantiated <- NULL

     invisible(self)
   },


   #' @description Delete CAS.
   #'
   #' @return The object, invisibly.
   #'
   destroy = function() {

     self$close()

     duri <- tiledb::tiledb_object_rm(self$uri, ctx = self$ctx)

     private$.mode <- NULL
     private$.object_type <- NULL

     invisible(self)
   },

   #' @description Filter `tbl_keys` by key and namespace
   #'
   #' @param key `r roxy_key`
   #' @param namespace `r roxy_namespace`
   #' @param attrnames A character vector with tiledb attributes (columns).
   #'
   #' @return A `data.table.
   #'
   filter_keys = function(key, namespace, attrnames = character()) {

     arrobj <- private$keys_array()

     sp <- list(namespace = namespace, key = key)
     arr <- arrobj$tiledb_array(attrs = attrnames,
                                selected_points = sp,
                                return_as = "arrow",
                                ctx = self$ctx)

     dt <- data.table::as.data.table(arr[])

     # TODO: Remove when TileDB fixes it
     if (attrnames == "expires_at" || length(attrnames) == 0) {
       expires_at <- NULL
       dt[expires_at <= 0 , expires_at := as.POSIXct(NA)]
     }

     dt
   },

   #' @description Print directory contents.
   #'
   #' @param what Select directory: 'all' for storr, 'keys' for `tbl_keys`
   #' array and 'data' for `tbl_data` array.
   #'
   #' @return A character vector with file paths, invisibly.
   #'
   dir_tree = function(what = c("all", "keys", "data")) {
     what <- match.arg(what)

     uri <- switch (what,
       all = {
         self$uri
       },
       keys = {
         self$members$tbl_keys$uri
       },
       data = {
         self$members$tbl_data$uri
       }
     )

     R6.tiledb::vfs_dir_tree(uri, vfs = private$vfs(), ctx = self$ctx)
   },

   #' @description Dump the Storr structure to string.
   #'
   #'
   #' @return A `character` string, invisibly.
   #'
   dump = function() {
     super$dump("Storr Directory")
   }

  ),

  active = list(

    #' @field hash_algorithm Hash algorithm
    #'
    hash_algorithm = function(value) {

      private$check_object_exists()

      if (!missing(value)) {

        private$check_scalar_character(value)
        value <- validate_hash_algo(value)

        mode <- self$mode

        if (mode != "WRITE") {
          on.exit({self$reopen(mode)})
          self$reopen("WRITE")
        }

        self$set_metadata(list(hash_algo = value))
        private$.hash_algo <- value

      }

      private$.hash_algo
    },

    #' @field serial_format Serialization format
    #'
    serial_format = function(value) {

      private$check_object_exists()

      if (!missing(value)) {
        private$check_read_only("serial_format")
      }

      private$.serial_format
    },

    #' @field members_instantiated Have the members been instantiated?
    #'
    members_instantiated = function(value) {

      private$check_object_exists()

      if (!missing(value)) {
        private$check_read_only("members_instantiated")
      }

      if (is.null(private$.members_instantiated)) {
        private$.members_instantiated <- FALSE
      }

      private$.members_instantiated

    },

    #' @field size Return directory size
    #'
    size = function(value) {

      private$check_object_exists()

      if (!missing(value)) {
        private$check_read_only("size")
      }

      R6.tiledb::vfs_size(self$uri, vfs = private$vfs())
    }
  ),

  private = list(

    # @field Query for instantiated members
    #
    .members_instantiated = NULL,

    # @field Hash algorithm to be used
    #
    .hash_algo = NULL,

    # @field Cache a 'tiledb_vfs' object
    #
    .vfs = NULL,

    # @description Get the 'tiledb_vfs' object
    #
    vfs = function() {
      if (is.null(private$.vfs)) {
        private$.vfs <- R6.tiledb::new_vfs(self$ctx)
      }
      private$.vfs
    },

    # Cache serialization format: 'rds', 'qs2' or 'qdata'
    .serial_format = NULL,

    # Unserialise function given the serialization format
    unserialize = NULL,

    # @description Instantiate group members.
    #
    instantiate_members = function() {

      members <- private$.member_cache

      dev_null <- lapply(members, function(.m) {

        obj <- if (is.null(.m$object)) {
          private$log_debug0("instantiate_members", "Constructing member '{}' type {}", .m$name, .m$type)
          obj <- private$construct_member(.m$uri, .m$type)
        } else {
          .m$object
        }

        if (!obj$is_open()) {
          obj$open(self$mode)

        } else {
          obj$reopen(self$mode)
        }

        private$log_debug0("instantiate_members", "Adding cached member '{}' type {}", .m$name, .m$type)

        # Explicitly add the new member to member_cache
        private$add_cache_member(.m$name, obj)
      })

      invisible(NULL)
    },

    # @description Get cached 'tbl_keys' array object
    #
    keys_array = function() {
    # TODO: should we check for cached first?
      self$members$tbl_keys$object
    },

    # @description Get cached 'tbl_data' array object
    #
    data_array = function() {
      self$members$tbl_data$object
    },

    # @description Query 'tbl_keys' array by single attribute
    #
    query_hash = function(key, namespace) {

      p <- storr::join_key_namespace(key, namespace)
      arrobj <- private$keys_array()

      # Slice array
      sp <- list(namespace = namespace, key = key)
      arr <- arrobj$tiledb_array(attrs = "hash",
                                 selected_points = sp,
                                 return_as = "arrow",
                                 ctx = self$ctx)


      dta <- data.table::as.data.table(arr[], key = c("namespace", "key"))
      dta[.(namespace, key), "hash", with = FALSE,
             env = list(namespace = I(namespace), key = I(key))][[1]]

    },

    # Create query condition to get expired or not-expired keys
    #
    # @param expired `TRUE` for expired key condition, `FALSE` for un-expired
    #     condition.
    expiry_qc = function(expired = TRUE) {

      op <- if (expired) {
        "LE"
      } else {
        "GT"
      }

      # Ignore NA datetimes
      qc_dttm1 <- tiledb::tiledb_query_condition_init(attr = "expires_at",
                                                      value = as.POSIXct(NA),
                                                      dtype = "DATETIME_MS",
                                                      op = "NE",
                                                      qc = tiledb::tiledb_query_condition(self$ctx))
      # Expired datetimes ('expires_at' <= now)
      qc_dttm2 <- tiledb::tiledb_query_condition_init(attr = "expires_at",
                                                      value = Sys.time(),
                                                      dtype = "DATETIME_MS",
                                                      op = op,
                                                      qc = tiledb::tiledb_query_condition(self$ctx))

      qc <- tiledb::tiledb_query_condition_combine(qc_dttm1, qc_dttm2, "AND")

      qc
    }
  ) # private
)
