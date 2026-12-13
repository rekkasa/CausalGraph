# Internal helpers for the portable graph bundle format.
#
# A bundle contains one CausalJSON 0.2 DAG plus two companion documents. Every
# cross-file reference uses local CausalJSON node IDs, never node labels.

.causalJsonSchemaUrl <- paste0(
  "https://opencausal.org/causaljson/0.2/causaljson.schema.json"
)

.bundlePhenotypesFile   <- "phenotypes.json"
.bundlePackageStateFile <- "package-state.json"
.bundleCausalFileSuffix <- ".causal.json"
.bundleFormatVersion    <- 1L

# Internal: derive the deterministic local CausalJSON node ID for a label.
#' @noRd
.makeNodeId <- function(name) {
  if (!is.character(name) || length(name) != 1L || is.na(name)) {
    stop("'name' must be a single non-empty character string.", call. = FALSE)
  }
  hash <- as.character(openssl::sha256(charToRaw(enc2utf8(name))))
  paste0("n_", substr(hash, 1L, 32L))
}

#' @noRd
.formatBundleTime <- function(value) {
  if (!inherits(value, "POSIXct") ||
      length(value) != 1L ||
      is.na(value)) {
    stop("Study metadata must contain a valid creation time.", call. = FALSE)
  }
  format(value, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

#' @noRd
.parseBundleTime <- function(text) {
  if (!is.character(text) || length(text) != 1L || is.na(text)) {
    return(as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC"))
  }
  normalized <- sub("Z$", "+0000", text)
  normalized <- sub(
    "([+-][0-9]{2}):([0-9]{2})$",
    "\\1\\2",
    normalized
  )
  as.POSIXct(
    normalized,
    format = "%Y-%m-%dT%H:%M:%OS%z",
    tz     = "UTC"
  )
}

#' @noRd
.sha256Text <- function(text) {
  .plainHash(as.character(
    openssl::sha256(charToRaw(enc2utf8(text)))
  ))
}

#' @noRd
.sha256File <- function(path) {
  fileSize <- file.info(path)$size
  if (is.na(fileSize)) {
    stop(sprintf("Cannot read file: '%s'.", path), call. = FALSE)
  }
  fileBytes <- readBin(path, what = "raw", n = fileSize)
  .plainHash(as.character(openssl::sha256(fileBytes)))
}

#' @noRd
.plainHash <- function(hashValue) {
  unclass(as.character(hashValue))
}

#' @noRd
.toBundleJson <- function(document) {
  as.character(jsonlite::toJSON(
    document,
    auto_unbox = TRUE,
    pretty     = TRUE,
    null       = "null",
    na         = "null",
    digits     = NA
  ))
}

#' @noRd
.toBundleFileText <- function(document) {
  paste0(.toBundleJson(document), "\n")
}

#' @noRd
.parseBundleText <- function(text, label) {
  tryCatch(
    jsonlite::fromJSON(text, simplifyVector = FALSE),
    error = function(parseError) {
      stop(sprintf(
        "%s is not valid JSON: %s",
        label,
        conditionMessage(parseError)
      ), call. = FALSE)
    }
  )
}

#' @noRd
.readBundleJsonFile <- function(path, label) {
  tryCatch(
    jsonlite::read_json(path, simplifyVector = FALSE),
    error = function(parseError) {
      stop(sprintf(
        "Could not parse %s '%s': %s",
        label,
        path,
        conditionMessage(parseError)
      ), call. = FALSE)
    }
  )
}

#' @noRd
.bundleSchemaPath <- function(fileName) {
  schemaPath <- system.file(
    "schema",
    fileName,
    package = "OmopCausalGraph"
  )
  if (!nzchar(schemaPath) || !file.exists(schemaPath)) {
    stop(sprintf(
      "Bundled schema '%s' was not found. Reinstall OmopCausalGraph.",
      fileName
    ), call. = FALSE)
  }
  schemaPath
}

#' @noRd
.validateBundleSchema <- function(document, fileName, label) {
  schema <- .readBundleJsonFile(
    .bundleSchemaPath(fileName),
    sprintf("%s schema", label)
  )
  .validateJsonSchema(document, schema, label)
}

# ---- Internal JSON Schema draft 2020-12 validator ---------------------------
#
# Only the keyword subset used by the bundled schemas is implemented. Unknown
# assertion keywords fail closed so an updated schema cannot be accepted while
# silently skipping rules. `format` is treated as an assertion because the
# bundle format relies on date-time and URI values.

.jsonSchemaKnownKeywords <- c(
  "$ref", "$defs", "$schema", "$id", "$comment", "$anchor",
  "title", "description", "default", "examples", "deprecated",
  "readOnly", "writeOnly",
  "type", "enum", "const", "required", "properties",
  "additionalProperties", "items", "minItems", "maxItems",
  "minLength", "maxLength", "pattern", "format",
  "minimum", "maximum", "exclusiveMinimum", "exclusiveMaximum",
  "anyOf", "allOf", "oneOf", "not"
)

#' @noRd
.validateJsonSchema <- function(document, schema, label) {
  errors <- .jsonSchemaErrors(
    value        = document,
    schema       = schema,
    rootSchema   = schema,
    instancePath = "",
    schemaPath   = "#"
  )
  if (length(errors) > 0L) {
    shownErrors <- utils::head(errors, 20L)
    stop(sprintf(
      "%s does not conform to its JSON Schema:\n  %s",
      label,
      paste(shownErrors, collapse = "\n  ")
    ), call. = FALSE)
  }
  invisible(TRUE)
}

#' @noRd
.jsonSchemaErrors <- function(value, schema, rootSchema, instancePath,
                              schemaPath) {
  errors <- character(0)
  addError <- function(message) {
    location <- if (nzchar(instancePath)) instancePath else "/"
    errors <<- c(errors, sprintf(
      "%s (%s): %s",
      location,
      schemaPath,
      message
    ))
  }

  if (!is.list(schema) || is.null(names(schema))) {
    addError("schema node is not a JSON object")
    return(errors)
  }

  unknownKeywords <- setdiff(
    names(schema),
    .jsonSchemaKnownKeywords
  )
  if (length(unknownKeywords) > 0L) {
    addError(sprintf(
      "unsupported schema keyword(s): %s",
      paste(unknownKeywords, collapse = ", ")
    ))
  }

  schemaReference <- schema[["$ref"]]
  if (!is.null(schemaReference)) {
    referencedSchema <- .resolveJsonSchemaReference(
      rootSchema,
      schemaReference
    )
    errors <- c(errors, .jsonSchemaErrors(
      value        = value,
      schema       = referencedSchema,
      rootSchema   = rootSchema,
      instancePath = instancePath,
      schemaPath   = schemaReference
    ))
  }

  typeSpec <- schema[["type"]]
  if (!is.null(typeSpec)) {
    typeNames <- unlist(typeSpec, use.names = FALSE)
    typeMatches <- vapply(
      typeNames,
      function(typeName) .jsonTypeMatches(value, typeName),
      logical(1)
    )
    if (!any(typeMatches)) {
      addError(sprintf(
        "must be of type %s, not %s",
        paste(typeNames, collapse = " or "),
        .jsonValueTypeName(value)
      ))
    }
  }

  enumValues <- schema[["enum"]]
  if (!is.null(enumValues)) {
    enumMatches <- vapply(
      enumValues,
      function(candidate) .jsonValuesEqual(value, candidate),
      logical(1)
    )
    if (!any(enumMatches)) {
      addError(sprintf(
        "must equal one of %s",
        paste(vapply(
          enumValues,
          .jsonValueDescription,
          character(1)
        ), collapse = ", ")
      ))
    }
  }

  constValue <- schema[["const"]]
  if ("const" %in% names(schema) &&
      !.jsonValuesEqual(value, constValue)) {
    addError(sprintf(
      "must equal %s",
      .jsonValueDescription(constValue)
    ))
  }

  if (.isJsonObject(value)) {
    requiredProperties <- unlist(
      schema[["required"]],
      use.names = FALSE
    )
    if (length(requiredProperties) > 0L) {
      missingProperties <- setdiff(requiredProperties, names(value))
      if (length(missingProperties) > 0L) {
        addError(sprintf(
          "missing required property/properties: %s",
          paste(missingProperties, collapse = ", ")
        ))
      }
    }

    properties <- schema[["properties"]]
    if (!is.null(properties)) {
      for (propertyName in names(properties)) {
        if (propertyName %in% names(value)) {
          errors <- c(errors, .jsonSchemaErrors(
            value        = value[[propertyName]],
            schema       = properties[[propertyName]],
            rootSchema   = rootSchema,
            instancePath = paste0(instancePath, "/", propertyName),
            schemaPath   = paste0(
              schemaPath,
              "/properties/",
              propertyName
            )
          ))
        }
      }
    }

    additionalProperties <- schema[["additionalProperties"]]
    declaredProperties   <- names(properties) %||% character(0)
    extraProperties      <- setdiff(names(value), declaredProperties)
    if (isFALSE(additionalProperties) &&
        length(extraProperties) > 0L) {
      addError(sprintf(
        "additional property/properties not allowed: %s",
        paste(extraProperties, collapse = ", ")
      ))
    } else if (is.list(additionalProperties) &&
               length(extraProperties) > 0L) {
      for (propertyName in extraProperties) {
        errors <- c(errors, .jsonSchemaErrors(
          value        = value[[propertyName]],
          schema       = additionalProperties,
          rootSchema   = rootSchema,
          instancePath = paste0(instancePath, "/", propertyName),
          schemaPath   = paste0(schemaPath, "/additionalProperties")
        ))
      }
    }
  }

  if (.isJsonArray(value)) {
    itemSchema <- schema[["items"]]
    if (!is.null(itemSchema)) {
      if (!is.list(itemSchema) || is.null(names(itemSchema))) {
        addError("tuple-style array validation is not supported")
      } else {
        for (itemIndex in seq_along(value)) {
          errors <- c(errors, .jsonSchemaErrors(
            value        = value[[itemIndex]],
            schema       = itemSchema,
            rootSchema   = rootSchema,
            instancePath = paste0(instancePath, "/", itemIndex - 1L),
            schemaPath   = paste0(schemaPath, "/items")
          ))
        }
      }
    }

    minimumItems <- schema[["minItems"]]
    if (!is.null(minimumItems) && length(value) < minimumItems) {
      addError(sprintf(
        "must contain at least %d item(s)",
        as.integer(minimumItems)
      ))
    }
    maximumItems <- schema[["maxItems"]]
    if (!is.null(maximumItems) && length(value) > maximumItems) {
      addError(sprintf(
        "must contain at most %d item(s)",
        as.integer(maximumItems)
      ))
    }
  }

  if (is.character(value) && length(value) == 1L && !is.na(value)) {
    minimumLength <- schema[["minLength"]]
    if (!is.null(minimumLength) && nchar(value) < minimumLength) {
      addError(sprintf(
        "must contain at least %d character(s)",
        as.integer(minimumLength)
      ))
    }
    maximumLength <- schema[["maxLength"]]
    if (!is.null(maximumLength) && nchar(value) > maximumLength) {
      addError(sprintf(
        "must contain at most %d character(s)",
        as.integer(maximumLength)
      ))
    }
    pattern <- schema[["pattern"]]
    if (!is.null(pattern) && !.jsonPatternMatches(value, pattern)) {
      addError(sprintf(
        "does not match pattern %s",
        .jsonValueDescription(pattern)
      ))
    }
    format <- schema[["format"]]
    if (!is.null(format)) {
      formatError <- .jsonFormatError(value, format)
      if (nzchar(formatError)) addError(formatError)
    }
  }

  if (is.numeric(value) && length(value) == 1L && !is.na(value)) {
    minimum <- schema[["minimum"]]
    if (!is.null(minimum) && value < minimum) {
      addError(sprintf("must be at least %s", minimum))
    }
    maximum <- schema[["maximum"]]
    if (!is.null(maximum) && value > maximum) {
      addError(sprintf("must be at most %s", maximum))
    }
    exclusiveMinimum <- schema[["exclusiveMinimum"]]
    if (!is.null(exclusiveMinimum) && value <= exclusiveMinimum) {
      addError(sprintf(
        "must be greater than %s",
        exclusiveMinimum
      ))
    }
    exclusiveMaximum <- schema[["exclusiveMaximum"]]
    if (!is.null(exclusiveMaximum) && value >= exclusiveMaximum) {
      addError(sprintf(
        "must be less than %s",
        exclusiveMaximum
      ))
    }
  }

  anyOf <- schema[["anyOf"]]
  if (!is.null(anyOf)) {
    branchErrors <- lapply(anyOf, function(branchSchema) {
      .jsonSchemaErrors(
        value        = value,
        schema       = branchSchema,
        rootSchema   = rootSchema,
        instancePath = instancePath,
        schemaPath   = paste0(schemaPath, "/anyOf")
      )
    })
    if (!any(vapply(branchErrors, length, integer(1)) == 0L)) {
      addError("does not match any allowed schema branch")
    }
  }

  allOf <- schema[["allOf"]]
  if (!is.null(allOf)) {
    for (branchSchema in allOf) {
      errors <- c(errors, .jsonSchemaErrors(
        value        = value,
        schema       = branchSchema,
        rootSchema   = rootSchema,
        instancePath = instancePath,
        schemaPath   = paste0(schemaPath, "/allOf")
      ))
    }
  }

  oneOf <- schema[["oneOf"]]
  if (!is.null(oneOf)) {
    branchErrors <- lapply(oneOf, function(branchSchema) {
      .jsonSchemaErrors(
        value        = value,
        schema       = branchSchema,
        rootSchema   = rootSchema,
        instancePath = instancePath,
        schemaPath   = paste0(schemaPath, "/oneOf")
      )
    })
    matchedBranches <- sum(
      vapply(branchErrors, length, integer(1)) == 0L
    )
    if (matchedBranches == 0L) {
      addError("does not match any allowed schema branch")
    } else if (matchedBranches > 1L) {
      addError("matches more than one exclusive schema branch")
    }
  }

  notSchema <- schema[["not"]]
  if (!is.null(notSchema)) {
    notErrors <- .jsonSchemaErrors(
      value        = value,
      schema       = notSchema,
      rootSchema   = rootSchema,
      instancePath = instancePath,
      schemaPath   = paste0(schemaPath, "/not")
    )
    if (length(notErrors) == 0L) {
      addError("must not match the excluded schema")
    }
  }

  errors
}

#' @noRd
.resolveJsonSchemaReference <- function(rootSchema, reference) {
  if (!is.character(reference) ||
      length(reference) != 1L ||
      !startsWith(reference, "#/")) {
    stop(sprintf(
      "Only local JSON Schema references are supported, not '%s'.",
      reference
    ), call. = FALSE)
  }
  pointerParts <- strsplit(
    substring(reference, 3L),
    "/",
    fixed = TRUE
  )[[1]]
  pointerParts <- gsub("~1", "/", pointerParts, fixed = TRUE)
  pointerParts <- gsub("~0", "~", pointerParts, fixed = TRUE)
  target <- rootSchema
  for (pointerPart in pointerParts) {
    if (!is.list(target) || is.null(target[[pointerPart]])) {
      stop(sprintf(
        "JSON Schema reference '%s' could not be resolved.",
        reference
      ), call. = FALSE)
    }
    target <- target[[pointerPart]]
  }
  target
}

#' @noRd
.isJsonObject <- function(value) {
  is.list(value) && !is.null(names(value))
}

#' @noRd
.bundleLookup <- function(values, key, fallback = NULL) {
  matchingIndex <- match(key, names(values))
  if (is.na(matchingIndex)) return(fallback)
  unname(values[matchingIndex])
}

#' @noRd
.isJsonArray <- function(value) {
  is.list(value) && is.null(names(value))
}

#' @noRd
.jsonTypeMatches <- function(value, typeName) {
  switch(typeName,
    object = .isJsonObject(value),
    array = .isJsonArray(value),
    string = is.character(value) &&
      length(value) == 1L &&
      !is.na(value),
    integer = is.numeric(value) &&
      length(value) == 1L &&
      !is.na(value) &&
      value == floor(value),
    number = is.numeric(value) &&
      length(value) == 1L &&
      !is.na(value),
    boolean = is.logical(value) &&
      length(value) == 1L &&
      !is.na(value),
    null = is.null(value),
    FALSE
  )
}

#' @noRd
.jsonValuesEqual <- function(left, right) {
  if (is.null(left) || is.null(right)) {
    return(is.null(left) && is.null(right))
  }
  if (is.numeric(left) && is.numeric(right)) {
    if (length(left) != 1L || length(right) != 1L) return(FALSE)
    return(isTRUE(all.equal(
      as.numeric(left),
      as.numeric(right),
      check.attributes = FALSE
    )))
  }
  if (is.list(left) && is.list(right)) {
    if (length(left) != length(right)) return(FALSE)
    if (is.null(names(left)) != is.null(names(right))) return(FALSE)
    if (!is.null(names(left))) {
      if (!setequal(names(left), names(right))) return(FALSE)
      return(all(vapply(
        names(left),
        function(propertyName) {
          .jsonValuesEqual(
            left[[propertyName]],
            right[[propertyName]]
          )
        },
        logical(1)
      )))
    }
    return(all(vapply(
      seq_along(left),
      function(itemIndex) {
        .jsonValuesEqual(left[[itemIndex]], right[[itemIndex]])
      },
      logical(1)
    )))
  }
  identical(left, right)
}

#' @noRd
.jsonValueTypeName <- function(value) {
  if (is.null(value)) return("null")
  if (.isJsonObject(value)) return("object")
  if (.isJsonArray(value)) return("array")
  if (is.character(value) && length(value) == 1L) return("string")
  if (is.logical(value) && length(value) == 1L) return("boolean")
  if (is.numeric(value) && length(value) == 1L) {
    if (!is.na(value) && value == floor(value)) return("integer")
    return("number")
  }
  paste(class(value), collapse = "/")
}

#' @noRd
.jsonValueDescription <- function(value) {
  if (is.null(value)) return("null")
  if (is.character(value) && length(value) == 1L) {
    return(jsonlite::toJSON(value, auto_unbox = TRUE))
  }
  if (is.logical(value) && length(value) == 1L) {
    return(if (isTRUE(value)) "true" else "false")
  }
  if (is.numeric(value) && length(value) == 1L) {
    return(format(value, trim = TRUE, scientific = FALSE))
  }
  .jsonValueTypeName(value)
}

# JSON Schema patterns are usually anchored. Enforce a full-string match so a
# trailing newline cannot slip through because PCRE's `$` matches before it.
#' @noRd
.jsonPatternMatches <- function(value, pattern) {
  grepl(
    paste0("\\A(?:", pattern, ")\\z"),
    value,
    perl = TRUE
  )
}

#' @noRd
.jsonFormatError <- function(value, format) {
  if (identical(format, "date-time")) {
    dateTimePattern <- paste0(
      "^[0-9]{4}-[0-9]{2}-[0-9]{2}T",
      "[0-9]{2}:[0-9]{2}:[0-9]{2}",
      "(\\.[0-9]+)?",
      "(Z|[+-][0-9]{2}:[0-9]{2})$"
    )
    if (!grepl(dateTimePattern, value, perl = TRUE)) {
      return("must be an ISO 8601 date-time")
    }
    if (is.na(.parseBundleTime(value))) {
      return("must be a valid ISO 8601 date-time")
    }
    return("")
  }
  if (identical(format, "uri")) {
    if (!grepl(
      "^[A-Za-z][A-Za-z0-9+.-]*:[^[:space:]]+$",
      value,
      perl = TRUE
    )) {
      return("must be an absolute URI")
    }
    return("")
  }
  ""
}

# ---- Value normalisation and publication metadata ---------------------------

#' @noRd
.bundleNullableString <- function(value, fieldName) {
  if (is.null(value) || length(value) == 0L) {
    return(NA_character_)
  }
  if (!is.character(value) || length(value) != 1L) {
    stop(sprintf(
      "Study metadata field '%s' must be a single character string or NA.",
      fieldName
    ), call. = FALSE)
  }
  if (is.na(value)) {
    return(NA_character_)
  }
  value
}

#' @noRd
.bundleRequiredString <- function(value, fieldName) {
  if (!is.character(value) ||
      length(value) != 1L ||
      is.na(value) ||
      !nzchar(trimws(value))) {
    stop(sprintf(
      "'%s' must be a single non-empty character string.",
      fieldName
    ), call. = FALSE)
  }
  value
}

#' @noRd
.isValidOrcid <- function(value) {
  grepl(
    "\\A[0-9]{4}-[0-9]{4}-[0-9]{4}-[0-9]{3}[0-9X]\\z",
    value,
    perl = TRUE
  )
}

#' @noRd
.bundleDescription <- function(description, metadata) {
  candidate <- description
  if (is.null(candidate) ||
      length(candidate) == 0L ||
      (length(candidate) == 1L && is.na(candidate))) {
    candidate <- metadata$description
  }
  if (is.null(candidate) || length(candidate) == 0L) {
    return(list(value = NA_character_, missing = TRUE))
  }
  if (!is.character(candidate) || length(candidate) != 1L) {
    stop(
      "'description' must be a single character string.",
      call. = FALSE
    )
  }
  if (is.na(candidate) || !nzchar(trimws(candidate))) {
    return(list(value = NA_character_, missing = TRUE))
  }
  list(value = candidate, missing = FALSE)
}

#' @noRd
.bundleLicense <- function(license) {
  if (is.null(license) ||
      length(license) == 0L ||
      (length(license) == 1L && is.na(license))) {
    return(list(value = NA_character_, missing = TRUE))
  }
  if (!is.character(license) ||
      length(license) != 1L ||
      !nzchar(license)) {
    stop(
      "'license' must be a single SPDX licence identifier.",
      call. = FALSE
    )
  }
  if (!grepl("\\A[A-Za-z0-9.+-]+\\z", license, perl = TRUE)) {
    stop(
      paste0(
        "'license' must be a single SPDX licence identifier, ",
        "for example 'CC-BY-4.0'."
      ),
      call. = FALSE
    )
  }
  list(value = license, missing = FALSE)
}

#' @noRd
.bundleAuthors <- function(authors, metadata) {
  if (is.null(authors)) {
    authorName <- .bundleNullableString(metadata$author, "author")
    if (is.na(authorName) || !nzchar(trimws(authorName))) {
      return(list(value = NULL, missing = TRUE))
    }
    authorAgent <- list(name = authorName)
    authorOrcid <- .bundleNullableString(metadata$orcid, "orcid")
    if (!is.na(authorOrcid) && nzchar(authorOrcid)) {
      if (!.isValidOrcid(authorOrcid)) {
        stop(sprintf(
          paste0(
            "Study metadata ORCID '%s' is not a valid ORCID iD. ",
            "Supply a structured 'authors' list instead."
          ),
          authorOrcid
        ), call. = FALSE)
      }
      authorAgent$orcid <- authorOrcid
    }
    return(list(value = list(authorAgent), missing = FALSE))
  }

  agentFieldNames <- c(
    "given_name", "family_name", "name", "type", "orcid", "affiliations"
  )
  if (is.list(authors) &&
      length(authors) > 0L &&
      !is.null(names(authors)) &&
      any(names(authors) %in% agentFieldNames)) {
    authors <- list(authors)
  }
  if (!is.list(authors) || length(authors) == 0L) {
    stop(
      "'authors' must be a non-empty list of CausalJSON agent objects.",
      call. = FALSE
    )
  }
  normalizedAuthors <- lapply(seq_along(authors), function(authorIndex) {
    .normalizeBundleAgent(authors[[authorIndex]], authorIndex)
  })
  list(value = normalizedAuthors, missing = FALSE)
}

#' @noRd
.normalizeBundleAgent <- function(agent, authorIndex) {
  agentLabel <- sprintf("authors[[%d]]", authorIndex)
  if (!is.list(agent) || is.null(names(agent)) || length(agent) == 0L) {
    stop(sprintf(
      "%s must be a CausalJSON agent object.",
      agentLabel
    ), call. = FALSE)
  }
  allowedFields <- c(
    "given_name", "family_name", "name", "type", "orcid", "affiliations"
  )
  unknownFields <- setdiff(names(agent), allowedFields)
  if (length(unknownFields) > 0L) {
    stop(sprintf(
      "%s contains unsupported field(s): %s.",
      agentLabel,
      paste(unknownFields, collapse = ", ")
    ), call. = FALSE)
  }

  cleanAgent <- list()
  for (fieldName in c(
    "given_name", "family_name", "name", "type", "orcid"
  )) {
    fieldValue <- agent[[fieldName]]
    if (!is.null(fieldValue)) {
      if (!is.character(fieldValue) ||
          length(fieldValue) != 1L ||
          is.na(fieldValue) ||
          !nzchar(trimws(fieldValue))) {
        stop(sprintf(
          "%s$%s must be a single non-empty character string.",
          agentLabel,
          fieldName
        ), call. = FALSE)
      }
      cleanAgent[[fieldName]] <- fieldValue
    }
  }
  if (!("family_name" %in% names(cleanAgent)) &&
      !("name" %in% names(cleanAgent))) {
    stop(sprintf(
      paste0(
        "%s must contain either 'family_name' (for a person) ",
        "or 'name' (for an organisation or mononym)."
      ),
      agentLabel
    ), call. = FALSE)
  }
  if ("type" %in% names(cleanAgent) &&
      !cleanAgent$type %in% c("person", "organisation")) {
    stop(sprintf(
      "%s$type must be 'person' or 'organisation'.",
      agentLabel
    ), call. = FALSE)
  }
  if ("orcid" %in% names(cleanAgent) &&
      !.isValidOrcid(cleanAgent$orcid)) {
    stop(sprintf(
      "%s$orcid is not a valid ORCID iD.",
      agentLabel
    ), call. = FALSE)
  }

  affiliations <- agent[["affiliations"]]
  if (!is.null(affiliations) && length(affiliations) > 0L) {
    if (!is.list(affiliations) || !is.null(names(affiliations))) {
      stop(sprintf(
        "%s$affiliations must be an unnamed list of affiliation objects.",
        agentLabel
      ), call. = FALSE)
    }
    cleanAgent$affiliations <- lapply(
      seq_along(affiliations),
      function(affiliationIndex) {
        .normalizeBundleAffiliation(
          affiliations[[affiliationIndex]],
          agentLabel,
          affiliationIndex
        )
      }
    )
  }
  cleanAgent
}

#' @noRd
.normalizeBundleAffiliation <- function(affiliation, agentLabel,
                                        affiliationIndex) {
  affiliationLabel <- sprintf(
    "%s$affiliations[[%d]]",
    agentLabel,
    affiliationIndex
  )
  if (!is.list(affiliation) ||
      is.null(names(affiliation)) ||
      length(affiliation) == 0L) {
    stop(sprintf(
      "%s must be an affiliation object.",
      affiliationLabel
    ), call. = FALSE)
  }
  unknownFields <- setdiff(names(affiliation), c("name", "ror"))
  if (length(unknownFields) > 0L) {
    stop(sprintf(
      "%s contains unsupported field(s): %s.",
      affiliationLabel,
      paste(unknownFields, collapse = ", ")
    ), call. = FALSE)
  }
  affiliationName <- affiliation[["name"]]
  if (!is.character(affiliationName) ||
      length(affiliationName) != 1L ||
      is.na(affiliationName) ||
      !nzchar(trimws(affiliationName))) {
    stop(sprintf(
      "%s$name must be a single non-empty character string.",
      affiliationLabel
    ), call. = FALSE)
  }
  cleanAffiliation <- list(name = affiliationName)
  ror <- affiliation[["ror"]]
  if (!is.null(ror)) {
    validRor <- is.character(ror) &&
      length(ror) == 1L &&
      !is.na(ror) &&
      grepl(
        "\\Ahttps://ror\\.org/0[a-hj-km-np-tv-z0-9]{6}[0-9]{2}\\z",
        ror,
        perl = TRUE
      )
    if (!validRor) {
      stop(sprintf(
        "%s$ror must be a full ROR URL.",
        affiliationLabel
      ), call. = FALSE)
    }
    cleanAffiliation$ror <- ror
  }
  cleanAffiliation
}

# ---- Node IDs and document construction -------------------------------------

# Internal: return the complete CausalJSON node ID map for a graph, assigning
# and persisting deterministic IDs for nodes that do not have one yet.
#' @noRd
.bundleNodeIdMap <- function(graph) {
  nodeNames <- graph$constructs()$name
  if (anyDuplicated(nodeNames) > 0L) {
    stop("Node names must be unique before exporting a bundle.", call. = FALSE)
  }
  nodeIds <- graph$nodeIds()
  if (is.null(nodeIds)) nodeIds <- character(0)

  missingNames <- setdiff(nodeNames, names(nodeIds))
  if (length(missingNames) > 0L) {
    for (nodeName in missingNames) {
      newNodeId <- .makeNodeId(nodeName)
      if (newNodeId %in% unname(nodeIds)) {
        stop(sprintf(
          "Could not assign a unique bundle node ID to '%s'.",
          nodeName
        ), call. = FALSE)
      }
      nodeIds <- c(
        nodeIds,
        stats::setNames(newNodeId, nodeName)
      )
    }
  }
  nodeIds <- nodeIds[nodeNames]
  if (anyDuplicated(unname(nodeIds)) > 0L) {
    stop("Bundle node IDs must be unique.", call. = FALSE)
  }
  invalidIds <- unname(nodeIds)[
    !grepl("\\A[A-Za-z0-9_]{1,64}\\z", unname(nodeIds), perl = TRUE)
  ]
  if (length(invalidIds) > 0L) {
    stop(sprintf(
      "Invalid bundle node ID(s): %s.",
      paste(invalidIds, collapse = ", ")
    ), call. = FALSE)
  }
  if (length(nodeNames) > 0L) {
    graph$setNodeIdsImpl(nodeIds)
  }
  nodeIds
}

#' @noRd
.buildCausalJsonDocument <- function(graph, description, authors, license,
                                     nodeIds) {
  studyMetadata <- graph$metadata()
  constructs    <- graph$constructs()
  edges         <- graph$edges()
  roles         <- graph$roles()

  causalNodes <- lapply(seq_len(nrow(constructs)), function(nodeIndex) {
    nodeName  <- constructs$name[nodeIndex]
    nodeRoles <- roles$role[roles$node == nodeName]
    nodeRecord <- list(
      id    = unname(nodeIds[nodeName]),
      label = nodeName
    )
    if ("exposure" %in% nodeRoles) {
      nodeRecord$role <- "exposure"
    } else if ("outcome" %in% nodeRoles) {
      nodeRecord$role <- "outcome"
    }
    if ("unobserved" %in% nodeRoles) {
      nodeRecord$unmeasured <- TRUE
    }
    nodeRecord
  })

  causalEdges <- lapply(seq_len(nrow(edges)), function(edgeIndex) {
    edgeRecord <- list(
      source = unname(nodeIds[edges$cause[edgeIndex]]),
      target = unname(nodeIds[edges$effect[edgeIndex]]),
      type   = "directed"
    )
    evidenceNote <- edges$evidence[edgeIndex]
    if (!is.na(evidenceNote)) {
      edgeRecord$justification <- evidenceNote
    }
    edgeRecord
  })

  list(
    `$schema` = .causalJsonSchemaUrl,
    graph = list(
      title       = studyMetadata$name,
      description = description,
      type        = "dag",
      created     = .formatBundleTime(studyMetadata$created),
      authors     = authors,
      license     = license
    ),
    nodes = causalNodes,
    edges = causalEdges
  )
}

#' @noRd
.bindingAlternativeRecord <- function(bindingData, alias) {
  if (!is.list(bindingData)) {
    stop(sprintf(
      "Binding alternative '%s' must be a named list.",
      alias
    ), call. = FALSE)
  }
  bindingType <- bindingData$type
  validTypes  <- c(
    "atlasJson", "capr", "PhenotypeLibrary", "demographics"
  )
  if (!is.character(bindingType) ||
      length(bindingType) != 1L ||
      !bindingType %in% validTypes) {
    stop(sprintf(
      "Binding alternative '%s' has an invalid type.",
      alias
    ), call. = FALSE)
  }

  alternativeRecord <- list(alias = alias, type = bindingType)
  if (bindingType %in% c("atlasJson", "capr")) {
    alternativeRecord$json   <- bindingData$json
    alternativeRecord$sha256 <- .plainHash(bindingData$sha256)
  }
  if (identical(bindingType, "PhenotypeLibrary")) {
    alternativeRecord$phenotypeId <- as.integer(bindingData$phenotypeId)
    alternativeRecord$commitHash  <- bindingData$commitHash
    alternativeRecord$repo        <- bindingData$repo
    alternativeRecord$resolved    <- isTRUE(bindingData$resolved)
    if (isTRUE(bindingData$resolved)) {
      alternativeRecord$json   <- bindingData$json
      alternativeRecord$sha256 <- .plainHash(bindingData$sha256)
    }
  }
  if (identical(bindingType, "demographics")) {
    alternativeRecord$column <- bindingData$column
  }
  alternativeRecord
}

#' @noRd
.buildPhenotypesDocument <- function(graph, causalFile, causalHash, nodeIds) {
  bindings <- graph$bindings()
  bindingRecords <- lapply(names(bindings), function(nodeName) {
    if (!nodeName %in% names(nodeIds)) {
      stop(sprintf(
        "Phenotype bindings reference unknown node '%s'.",
        nodeName
      ), call. = FALSE)
    }
    nodeBinding <- bindings[[nodeName]]
    alternatives <- lapply(
      names(nodeBinding$alternatives),
      function(alias) {
        .bindingAlternativeRecord(
          nodeBinding$alternatives[[alias]],
          alias
        )
      }
    )
    list(
      nodeId       = unname(nodeIds[nodeName]),
      active       = nodeBinding$active,
      alternatives = alternatives
    )
  })

  list(
    formatVersion = .bundleFormatVersion,
    causalJson = list(
      file   = causalFile,
      sha256 = causalHash
    ),
    bindings = bindingRecords
  )
}

# Internal: interpret adjustment set keys without assuming labels lack "__".
#' @noRd
.adjustmentSetRecords <- function(adjustmentSets, roles, nodeIds) {
  exposures <- roles$node[roles$role == "exposure"]
  outcomes  <- roles$node[roles$role == "outcome"]
  candidatePairs <- expand.grid(
    exposure = exposures,
    outcome  = outcomes,
    stringsAsFactors = FALSE
  )
  candidateKeys <- paste0(
    candidatePairs$exposure,
    "__",
    candidatePairs$outcome
  )
  adjustmentRecords <- lapply(names(adjustmentSets), function(key) {
    matchingIndexes <- which(candidateKeys == key)
    if (length(matchingIndexes) != 1L) {
      stop(sprintf(
        paste0(
          "Adjustment set key '%s' cannot be mapped unambiguously ",
          "to one exposure-outcome pair."
        ),
        key
      ), call. = FALSE)
    }
    exposureName <- candidatePairs$exposure[matchingIndexes]
    outcomeName  <- candidatePairs$outcome[matchingIndexes]
    chosenNodes  <- as.character(adjustmentSets[[key]]$nodes)
    if (is.null(adjustmentSets[[key]]$nodes)) chosenNodes <- character(0)
    missingNodes <- setdiff(chosenNodes, names(nodeIds))
    if (length(missingNodes) > 0L) {
      stop(sprintf(
        "Adjustment set for '%s' references unknown node(s): %s.",
        key,
        paste(missingNodes, collapse = ", ")
      ), call. = FALSE)
    }
    list(
      exposureNodeId = unname(nodeIds[exposureName]),
      outcomeNodeId  = unname(nodeIds[outcomeName]),
      index          = as.integer(adjustmentSets[[key]]$index),
      nodes          = I(unname(nodeIds[chosenNodes]))
    )
  })

  adjustmentRecords
}

#' @noRd
.buildPackageStateDocument <- function(graph, causalFile, causalHash, nodeIds) {
  studyMetadata <- graph$metadata()
  constructs    <- graph$constructs()
  roles         <- graph$roles()

  nodeRecords <- lapply(seq_len(nrow(constructs)), function(nodeIndex) {
    conceptId <- constructs$conceptId[nodeIndex]
    if (is.na(conceptId)) {
      conceptId <- NA_integer_
    } else {
      if (!is.numeric(conceptId) ||
          length(conceptId) != 1L ||
          conceptId != floor(conceptId) ||
          conceptId <= 0L) {
        stop(sprintf(
          "Node '%s' has an invalid concept ID.",
          constructs$name[nodeIndex]
        ), call. = FALSE)
      }
      conceptId <- as.integer(conceptId)
    }
    domain <- constructs$domain[nodeIndex]
    if (is.na(domain)) {
      domain <- NA_character_
    } else if (!domain %in% omop_domains) {
      stop(sprintf(
        "Node '%s' has an invalid OMOP domain.",
        constructs$name[nodeIndex]
      ), call. = FALSE)
    }
    list(
      id        = unname(nodeIds[constructs$name[nodeIndex]]),
      name      = constructs$name[nodeIndex],
      conceptId = conceptId,
      domain    = domain
    )
  })

  roleRecords <- lapply(seq_len(nrow(roles)), function(roleIndex) {
    list(
      nodeId = unname(nodeIds[roles$node[roleIndex]]),
      role   = roles$role[roleIndex]
    )
  })

  adjustmentRecords <- .adjustmentSetRecords(
    graph$adjustmentSets(),
    roles,
    nodeIds
  )

  list(
    formatVersion = .bundleFormatVersion,
    package = list(
      name    = "OmopCausalGraph",
      version = as.character(utils::packageVersion("OmopCausalGraph"))
    ),
    causalJson = list(
      file   = causalFile,
      sha256 = causalHash
    ),
    study = list(
      name        = studyMetadata$name,
      version     = .bundleRequiredString(
        studyMetadata$version,
        "study version"
      ),
      description = .bundleNullableString(
        studyMetadata$description,
        "description"
      ),
      created     = .formatBundleTime(studyMetadata$created),
      author      = .bundleNullableString(
        studyMetadata$author,
        "author"
      ),
      orcid       = .bundleNullableString(
        studyMetadata$orcid,
        "orcid"
      )
    ),
    nodes = nodeRecords,
    roles = roleRecords,
    adjustmentSets = adjustmentRecords
  )
}

# ---- Cross-file validation ---------------------------------------------------

#' @noRd
.checkBundleConsistency <- function(causalJson, phenotypes, packageState) {
  errors <- character(0)
  errors <- c(errors, .checkCausalSupportedFields(causalJson))

  causalNodeInfo <- .checkCausalNodes(causalJson)
  errors <- c(errors, causalNodeInfo$errors)
  causalIds <- causalNodeInfo$ids
  idToName  <- causalNodeInfo$idToName

  packageNodeInfo <- .checkPackageNodes(
    packageState,
    causalIds,
    idToName
  )
  errors <- c(errors, packageNodeInfo$errors)
  stateIdToName <- packageNodeInfo$idToName

  errors <- c(errors, .checkCausalEdges(causalJson, stateIdToName))

  packageRoleInfo <- .checkPackageRoles(packageState, stateIdToName)
  errors <- c(errors, packageRoleInfo$errors)
  errors <- c(
    errors,
    .checkCausalRoleAgreement(
      causalJson,
      packageRoleInfo$roleMap,
      stateIdToName
    )
  )
  errors <- c(
    errors,
    .checkPhenotypeBindings(phenotypes, causalIds, stateIdToName)
  )
  errors <- c(
    errors,
    .checkPackageAdjustmentSets(
      packageState,
      stateIdToName,
      packageRoleInfo$roleMap
    )
  )
  errors <- c(errors, .checkBundleStudyMetadata(causalJson, packageState))
  errors <- c(
    errors,
    .checkBundleCompanionAgreement(phenotypes, packageState)
  )

  if (length(errors) > 0L) {
    stop(paste(
      c("Bundle validation failed:", errors),
      collapse = "\n  "
    ), call. = FALSE)
  }
  invisible(TRUE)
}

#' @noRd
.checkCausalSupportedFields <- function(causalJson) {
  errors <- character(0)
  addError <- function(message) {
    errors <<- c(errors, message)
  }

  if (!is.list(causalJson) || !.isJsonObject(causalJson)) {
    addError("CausalJSON document must be an object.")
    return(errors)
  }
  if (!identical(
    causalJson[["$schema"]],
    .causalJsonSchemaUrl
  )) {
    addError(sprintf(
      "CausalJSON $schema must be '%s'.",
      .causalJsonSchemaUrl
    ))
  }

  graphObject <- causalJson[["graph"]]
  graphFields <- if (is.list(graphObject)) names(graphObject) else {
    character(0)
  }
  allowedGraphFields <- c(
    "title", "description", "type", "created", "authors", "license"
  )
  extraGraphFields <- setdiff(graphFields, allowedGraphFields)
  if (length(extraGraphFields) > 0L) {
    addError(sprintf(
      "CausalJSON graph contains unsupported field(s): %s.",
      paste(extraGraphFields, collapse = ", ")
    ))
  }
  if (!identical(graphObject[["type"]], "dag")) {
    addError("Only CausalJSON graphs of type 'dag' are supported.")
  }

  nodes <- causalJson[["nodes"]]
  if (is.list(nodes)) {
    for (nodeIndex in seq_along(nodes)) {
      extraNodeFields <- setdiff(
        names(nodes[[nodeIndex]]),
        c("id", "label", "role", "unmeasured")
      )
      if (length(extraNodeFields) > 0L) {
        addError(sprintf(
          "Node %d contains unsupported field(s): %s.",
          nodeIndex,
          paste(extraNodeFields, collapse = ", ")
        ))
      }
    }
  }

  edges <- causalJson[["edges"]]
  if (is.list(edges)) {
    for (edgeIndex in seq_along(edges)) {
      extraEdgeFields <- setdiff(
        names(edges[[edgeIndex]]),
        c("source", "target", "type", "justification")
      )
      if (length(extraEdgeFields) > 0L) {
        addError(sprintf(
          "Edge %d contains unsupported field(s): %s.",
          edgeIndex,
          paste(extraEdgeFields, collapse = ", ")
        ))
      }
      if (!identical(edges[[edgeIndex]][["type"]], "directed")) {
        addError(sprintf(
          "Edge %d is not directed; only 'directed' edges are supported.",
          edgeIndex
        ))
      }
    }
  }

  excludedEdges <- causalJson[["excluded_edges"]]
  if (!is.null(excludedEdges) && length(excludedEdges) > 0L) {
    addError("CausalJSON excluded_edges are not supported.")
  }
  errors
}

#' @noRd
.checkCausalNodes <- function(causalJson) {
  errors <- character(0)
  nodes  <- causalJson[["nodes"]]
  ids    <- vapply(
    nodes,
    function(nodeRecord) nodeRecord[["id"]],
    character(1)
  )
  labels <- vapply(
    nodes,
    function(nodeRecord) nodeRecord[["label"]],
    character(1)
  )
  if (anyDuplicated(ids) > 0L) {
    errors <- c(errors, sprintf(
      "Duplicate CausalJSON node ID(s): %s.",
      paste(unique(ids[duplicated(ids)]), collapse = ", ")
    ))
  }
  if (anyDuplicated(labels) > 0L) {
    errors <- c(errors, sprintf(
      paste0(
        "Duplicate node label(s) are not representable by ",
        "OmopCausalGraph: %s."
      ),
      paste(unique(labels[duplicated(labels)]), collapse = ", ")
    ))
  }
  list(
    errors  = errors,
    ids     = ids,
    labels  = labels,
    idToName = stats::setNames(labels, ids)
  )
}

#' @noRd
.checkPackageNodes <- function(packageState, causalIds, causalIdToName) {
  errors <- character(0)
  nodes  <- packageState[["nodes"]]
  ids    <- vapply(
    nodes,
    function(nodeRecord) nodeRecord[["id"]],
    character(1)
  )
  nodeNames <- vapply(
    nodes,
    function(nodeRecord) nodeRecord[["name"]],
    character(1)
  )

  if (anyDuplicated(ids) > 0L) {
    errors <- c(errors, "Duplicate package-state node ID(s).")
  }
  if (anyDuplicated(nodeNames) > 0L) {
    errors <- c(errors, "Duplicate package-state node name(s).")
  }
  if (!setequal(ids, causalIds)) {
    missingIds  <- setdiff(causalIds, ids)
    unexpected  <- setdiff(ids, causalIds)
    detailParts <- character(0)
    if (length(missingIds) > 0L) {
      detailParts <- c(detailParts, sprintf(
        "missing from package-state: %s",
        paste(missingIds, collapse = ", ")
      ))
    }
    if (length(unexpected) > 0L) {
      detailParts <- c(detailParts, sprintf(
        "unknown in package-state: %s",
        paste(unexpected, collapse = ", ")
      ))
    }
    errors <- c(errors, sprintf(
      "CausalJSON and package-state node sets differ (%s).",
      paste(detailParts, collapse = "; ")
    ))
  }

  for (nodeIndex in seq_along(nodes)) {
    nodeRecord <- nodes[[nodeIndex]]
    nodeId     <- nodeRecord[["id"]]
    if (nodeId %in% names(causalIdToName) &&
        !identical(nodeRecord[["name"]], causalIdToName[[nodeId]])) {
      errors <- c(errors, sprintf(
        paste0(
          "Node name mismatch for ID '%s': CausalJSON label is '%s', ",
          "package-state name is '%s'."
        ),
        nodeId,
        causalIdToName[[nodeId]],
        nodeRecord[["name"]]
      ))
    }
    conceptId <- nodeRecord[["conceptId"]]
    if (!is.null(conceptId)) {
      validConceptId <- is.numeric(conceptId) &&
        length(conceptId) == 1L &&
        !is.na(conceptId) &&
        conceptId == floor(conceptId) &&
        conceptId > 0L
      if (!validConceptId) {
        errors <- c(errors, sprintf(
          "Node '%s' has an invalid OMOP concept ID.",
          nodeRecord[["name"]]
        ))
      }
    }
    domain <- nodeRecord[["domain"]]
    if (!is.null(domain)) {
      if (!is.character(domain) ||
          length(domain) != 1L ||
          is.na(domain) ||
          !domain %in% omop_domains) {
        errors <- c(errors, sprintf(
          "Node '%s' has an invalid OMOP domain.",
          nodeRecord[["name"]]
        ))
      }
    }
  }

  list(
    errors   = errors,
    idToName = stats::setNames(nodeNames, ids)
  )
}

#' @noRd
.checkCausalEdges <- function(causalJson, idToName) {
  errors <- character(0)
  edges  <- causalJson[["edges"]]
  if (length(edges) == 0L) return(errors)

  knownIds <- names(idToName)
  workingEdges <- data.frame(
    cause    = character(0),
    effect   = character(0),
    stringsAsFactors = FALSE
  )
  seenPairs <- character(0)
  for (edgeIndex in seq_along(edges)) {
    edgeRecord <- edges[[edgeIndex]]
    sourceId   <- edgeRecord[["source"]]
    targetId   <- edgeRecord[["target"]]
    if (!sourceId %in% knownIds) {
      errors <- c(errors, sprintf(
        "Edge %d has unknown source node ID '%s'.",
        edgeIndex,
        sourceId
      ))
    }
    if (!targetId %in% knownIds) {
      errors <- c(errors, sprintf(
        "Edge %d has unknown target node ID '%s'.",
        edgeIndex,
        targetId
      ))
    }
    if (identical(sourceId, targetId)) {
      errors <- c(errors, sprintf(
        "Edge %d is a self-loop on '%s'.",
        edgeIndex,
        .bundleLookup(idToName, sourceId, sourceId)
      ))
      next
    }
    edgeKey <- paste(sourceId, targetId, sep = "\r")
    if (edgeKey %in% seenPairs) {
      errors <- c(errors, sprintf(
        "Duplicate edge '%s -> %s'.",
        .bundleLookup(idToName, sourceId, sourceId),
        .bundleLookup(idToName, targetId, targetId)
      ))
    }
    seenPairs <- c(seenPairs, edgeKey)

    if (sourceId %in% knownIds && targetId %in% knownIds) {
      cyclePath <- detectCycle(
        workingEdges,
        sourceId,
        targetId
      )
      if (!is.null(cyclePath)) {
        errors <- c(errors, sprintf(
          "Edges contain a cycle: %s.",
          paste(idToName[cyclePath], collapse = " -> ")
        ))
      }
    }
    workingEdges <- rbind(
      workingEdges,
      data.frame(
        cause  = sourceId,
        effect = targetId,
        stringsAsFactors = FALSE
      )
    )
  }
  errors
}

#' @noRd
.checkPackageRoles <- function(packageState, idToName) {
  errors <- character(0)
  roles  <- packageState[["roles"]]
  if (length(roles) == 0L) {
    return(list(errors = errors, roleMap = list()))
  }

  nodeIds   <- vapply(
    roles,
    function(roleRecord) roleRecord[["nodeId"]],
    character(1)
  )
  roleNames <- vapply(
    roles,
    function(roleRecord) roleRecord[["role"]],
    character(1)
  )
  validRoles <- c(
    "exposure", "outcome", "unobserved", "adjusted", "selected"
  )
  unknownRoles <- setdiff(roleNames, validRoles)
  if (length(unknownRoles) > 0L) {
    errors <- c(errors, sprintf(
      "Unknown package role(s): %s.",
      paste(unknownRoles, collapse = ", ")
    ))
  }
  unknownIds <- setdiff(nodeIds, names(idToName))
  if (length(unknownIds) > 0L) {
    errors <- c(errors, sprintf(
      "Roles reference unknown node ID(s): %s.",
      paste(unknownIds, collapse = ", ")
    ))
  }
  roleKeys <- paste(nodeIds, roleNames, sep = "\r")
  if (anyDuplicated(roleKeys) > 0L) {
    errors <- c(errors, "Duplicate node-role assignments.")
  }

  roleMap <- split(roleNames, nodeIds)
  for (nodeId in names(roleMap)) {
    nodeRoles <- roleMap[[nodeId]]
    nodeLabel <- .bundleLookup(idToName, nodeId, nodeId)
    if ("exposure" %in% nodeRoles && "adjusted" %in% nodeRoles) {
      errors <- c(errors, sprintf(
        "Node '%s' has both exposure and adjusted roles.",
        nodeLabel
      ))
    }
    if ("outcome" %in% nodeRoles && "adjusted" %in% nodeRoles) {
      errors <- c(errors, sprintf(
        "Node '%s' has both outcome and adjusted roles.",
        nodeLabel
      ))
    }
    if ("exposure" %in% nodeRoles && "outcome" %in% nodeRoles) {
      errors <- c(errors, sprintf(
        "Node '%s' has both exposure and outcome roles.",
        nodeLabel
      ))
    }
  }
  list(errors = errors, roleMap = roleMap)
}

#' @noRd
.checkCausalRoleAgreement <- function(causalJson, roleMap, idToName) {
  errors <- character(0)
  for (nodeRecord in causalJson[["nodes"]]) {
    nodeId      <- nodeRecord[["id"]]
    nodeLabel   <- .bundleLookup(idToName, nodeId, nodeId)
    packageRoles <- roleMap[[nodeId]] %||% character(0)
    causalRole  <- nodeRecord[["role"]]
    causalUnmeasured <- isTRUE(nodeRecord[["unmeasured"]])
    packageUnmeasured <- "unobserved" %in% packageRoles
    hasExposure <- "exposure" %in% packageRoles
    hasOutcome  <- "outcome" %in% packageRoles

    if (identical(causalRole, "exposure") && !hasExposure) {
      errors <- c(errors, sprintf(
        "CausalJSON marks '%s' as exposure but package-state does not.",
        nodeLabel
      ))
    }
    if (identical(causalRole, "outcome") && !hasOutcome) {
      errors <- c(errors, sprintf(
        "CausalJSON marks '%s' as outcome but package-state does not.",
        nodeLabel
      ))
    }
    if (is.null(causalRole) && (hasExposure || hasOutcome)) {
      errors <- c(errors, sprintf(
        paste0(
          "Package-state marks '%s' as exposure or outcome but ",
          "CausalJSON role is absent."
        ),
        nodeLabel
      ))
    }
    if (identical(causalRole, "covariate") &&
        (hasExposure || hasOutcome)) {
      errors <- c(errors, sprintf(
        paste0(
          "CausalJSON marks '%s' as covariate but package-state ",
          "marks it as exposure or outcome."
        ),
        nodeLabel
      ))
    }
    if (!identical(causalUnmeasured, packageUnmeasured)) {
      errors <- c(errors, sprintf(
        "CausalJSON and package-state disagree on whether '%s' is unmeasured.",
        nodeLabel
      ))
    }
  }
  errors
}

#' @noRd
.checkPhenotypeBindings <- function(phenotypes, causalIds, idToName) {
  errors <- character(0)
  bindings <- phenotypes[["bindings"]]
  if (length(bindings) == 0L) return(errors)

  seenNodeIds <- character(0)
  for (bindingIndex in seq_along(bindings)) {
    bindingRecord <- bindings[[bindingIndex]]
    nodeId        <- bindingRecord[["nodeId"]]
    nodeLabel     <- .bundleLookup(idToName, nodeId, nodeId)
    if (!nodeId %in% causalIds) {
      errors <- c(errors, sprintf(
        "Phenotype binding %d references unknown node ID '%s'.",
        bindingIndex,
        nodeId
      ))
    }
    if (nodeId %in% seenNodeIds) {
      errors <- c(errors, sprintf(
        "Duplicate phenotype binding entry for node '%s'.",
        nodeLabel
      ))
    }
    seenNodeIds <- c(seenNodeIds, nodeId)

    alternatives <- bindingRecord[["alternatives"]]
    aliases <- vapply(
      alternatives,
      function(alternative) alternative[["alias"]],
      character(1)
    )
    if (anyDuplicated(aliases) > 0L) {
      errors <- c(errors, sprintf(
        "Duplicate phenotype alias for node '%s'.",
        nodeLabel
      ))
    }
    activeAlias <- bindingRecord[["active"]]
    if (!activeAlias %in% aliases) {
      errors <- c(errors, sprintf(
        "Active phenotype alias '%s' is not registered for node '%s'.",
        activeAlias,
        nodeLabel
      ))
    }
    for (alternative in alternatives) {
      errors <- c(
        errors,
        .checkPhenotypeAlternative(alternative, nodeLabel)
      )
    }
  }
  errors
}

#' @noRd
.checkPhenotypeAlternative <- function(alternative, nodeLabel) {
  errors <- character(0)
  bindingType <- alternative[["type"]]
  addError <- function(message) {
    errors <<- c(errors, sprintf("%s: %s", nodeLabel, message))
  }

  if (bindingType %in% c("atlasJson", "capr")) {
    errors <- c(
      errors,
      .checkEmbeddedBindingJson(alternative, nodeLabel)
    )
  }
  if (identical(bindingType, "PhenotypeLibrary")) {
    phenotypeId <- alternative[["phenotypeId"]]
    validPhenotypeId <- is.numeric(phenotypeId) &&
      length(phenotypeId) == 1L &&
      !is.na(phenotypeId) &&
      phenotypeId == floor(phenotypeId) &&
      phenotypeId > 0L
    if (!validPhenotypeId) {
      addError("PhenotypeLibrary phenotypeId must be a positive integer.")
    }
    commitHash <- alternative[["commitHash"]]
    if (!is.character(commitHash) ||
        length(commitHash) != 1L ||
        !grepl("\\A[0-9a-fA-F]{40}\\z", commitHash, perl = TRUE)) {
      addError("PhenotypeLibrary commitHash must be 40 hexadecimal characters.")
    }
    repo <- alternative[["repo"]]
    if (!is.character(repo) ||
        length(repo) != 1L ||
        is.na(repo) ||
        !nzchar(trimws(repo))) {
      addError("PhenotypeLibrary repo must be a non-empty string.")
    }
    if (isTRUE(alternative[["resolved"]])) {
      errors <- c(
        errors,
        .checkEmbeddedBindingJson(alternative, nodeLabel)
      )
    }
  }
  if (identical(bindingType, "demographics")) {
    if (!alternative[["column"]] %in% .demographicsColumns) {
      addError("Demographics column is not a supported PERSON column.")
    }
  }
  errors
}

#' @noRd
.checkEmbeddedBindingJson <- function(alternative, nodeLabel) {
  errors <- character(0)
  jsonText <- alternative[["json"]]
  if (!is.character(jsonText) ||
      length(jsonText) != 1L ||
      is.na(jsonText) ||
      !nzchar(jsonText)) {
    return(sprintf(
      "%s: embedded binding JSON is missing.",
      nodeLabel
    ))
  }
  parseError <- tryCatch(
    {
      jsonlite::fromJSON(jsonText)
      NULL
    },
    error = function(condition) conditionMessage(condition)
  )
  if (!is.null(parseError)) {
    errors <- c(errors, sprintf(
      "%s: embedded binding JSON is invalid: %s",
      nodeLabel,
      parseError
    ))
  }
  storedHash <- alternative[["sha256"]]
  if (!is.character(storedHash) ||
      length(storedHash) != 1L ||
      !identical(.sha256Text(jsonText), storedHash)) {
    errors <- c(errors, sprintf(
      "%s: embedded binding SHA-256 does not match its JSON.",
      nodeLabel
    ))
  }
  errors
}

#' @noRd
.checkPackageAdjustmentSets <- function(packageState, idToName, roleMap) {
  errors <- character(0)
  adjustmentSets <- packageState[["adjustmentSets"]]
  if (length(adjustmentSets) == 0L) return(errors)

  seenKeys <- character(0)
  for (entryIndex in seq_along(adjustmentSets)) {
    entry <- adjustmentSets[[entryIndex]]
    exposureId <- entry[["exposureNodeId"]]
    outcomeId  <- entry[["outcomeNodeId"]]
    if (!exposureId %in% names(idToName)) {
      errors <- c(errors, sprintf(
        "Adjustment set %d references unknown exposure node ID '%s'.",
        entryIndex,
        exposureId
      ))
      next
    }
    if (!outcomeId %in% names(idToName)) {
      errors <- c(errors, sprintf(
        "Adjustment set %d references unknown outcome node ID '%s'.",
        entryIndex,
        outcomeId
      ))
      next
    }
    if (!"exposure" %in% (roleMap[[exposureId]] %||% character(0))) {
      errors <- c(errors, sprintf(
        "Adjustment set %d exposure '%s' lacks the exposure role.",
        entryIndex,
        .bundleLookup(idToName, exposureId, exposureId)
      ))
    }
    if (!"outcome" %in% (roleMap[[outcomeId]] %||% character(0))) {
      errors <- c(errors, sprintf(
        "Adjustment set %d outcome '%s' lacks the outcome role.",
        entryIndex,
        .bundleLookup(idToName, outcomeId, outcomeId)
      ))
    }
    chosenNodeIds <- unlist(entry[["nodes"]], use.names = FALSE)
    missingNodeIds <- setdiff(chosenNodeIds, names(idToName))
    if (length(missingNodeIds) > 0L) {
      errors <- c(errors, sprintf(
        "Adjustment set %d references unknown node ID(s): %s.",
        entryIndex,
        paste(missingNodeIds, collapse = ", ")
      ))
    }
    if (anyDuplicated(chosenNodeIds) > 0L) {
      errors <- c(errors, sprintf(
        "Adjustment set %d contains duplicate node IDs.",
        entryIndex
      ))
    }
    if (identical(as.integer(entry[["index"]]), 0L) &&
        length(chosenNodeIds) > 0L) {
      errors <- c(errors, sprintf(
        "Adjustment set %d has index 0 but lists node IDs.",
        entryIndex
      ))
    }
    adjustmentKey <- paste0(
      .bundleLookup(idToName, exposureId, exposureId),
      "__",
      .bundleLookup(idToName, outcomeId, outcomeId)
    )
    if (adjustmentKey %in% seenKeys) {
      errors <- c(errors, sprintf(
        "Duplicate adjustment set for pair '%s'.",
        adjustmentKey
      ))
    }
    seenKeys <- c(seenKeys, adjustmentKey)
  }
  errors
}

#' @noRd
.checkBundleStudyMetadata <- function(causalJson, packageState) {
  errors <- character(0)
  study <- packageState[["study"]]
  if (!identical(study[["name"]], causalJson[["graph"]][["title"]])) {
    errors <- c(errors, sprintf(
      paste0(
        "Study name mismatch: CausalJSON title is '%s', ",
        "package-state name is '%s'."
      ),
      causalJson[["graph"]][["title"]],
      study[["name"]]
    ))
  }
  if (!identical(study[["created"]], causalJson[["graph"]][["created"]])) {
    errors <- c(errors, paste0(
      "Creation time differs between CausalJSON and package-state."
    ))
  }
  if (!is.character(study[["version"]]) ||
      length(study[["version"]]) != 1L ||
      is.na(study[["version"]]) ||
      !nzchar(trimws(study[["version"]]))) {
    errors <- c(errors, "Package-state study version is missing.")
  }
  errors
}

#' @noRd
.checkBundleCompanionAgreement <- function(phenotypes, packageState) {
  errors <- character(0)
  if (!identical(
    phenotypes[["causalJson"]][["file"]],
    packageState[["causalJson"]][["file"]]
  )) {
    errors <- c(
      errors,
      "Companion documents name different CausalJSON files."
    )
  }
  if (!identical(
    phenotypes[["causalJson"]][["sha256"]],
    packageState[["causalJson"]][["sha256"]]
  )) {
    errors <- c(
      errors,
      "Companion documents record different CausalJSON hashes."
    )
  }
  errors
}

#' @noRd
.checkCompanionFileReference <- function(phenotypes, packageState,
                                         causalFile, causalHash) {
  errors <- character(0)
  companionDocuments <- list(
    phenotypes    = phenotypes,
    `package-state` = packageState
  )
  for (documentName in names(companionDocuments)) {
    document <- companionDocuments[[documentName]]
    documentReference <- document[["causalJson"]]
    if (!identical(documentReference[["file"]], causalFile)) {
      errors <- c(errors, sprintf(
        "%s names CausalJSON file '%s', expected '%s'.",
        documentName,
        documentReference[["file"]] %||% "<missing>",
        causalFile
      ))
    }
    if (!identical(documentReference[["sha256"]], causalHash)) {
      errors <- c(errors, sprintf(
        "%s records a CausalJSON SHA-256 that does not match the file.",
        documentName
      ))
    }
  }
  errors
}

#' @noRd
.checkBundlePackageVersion <- function(bundleVersion) {
  runningVersion <- as.character(utils::packageVersion("OmopCausalGraph"))
  bundleMajor <- as.integer(strsplit(
    bundleVersion,
    ".",
    fixed = TRUE
  )[[1]][1])
  runningMajor <- as.integer(strsplit(
    runningVersion,
    ".",
    fixed = TRUE
  )[[1]][1])
  if (is.na(bundleMajor) || is.na(runningMajor)) {
    stop("Could not interpret the bundle package version.", call. = FALSE)
  }
  if (bundleMajor != runningMajor) {
    stop(sprintf(
      paste0(
        "Major version mismatch: bundle was written by OmopCausalGraph ",
        "v%s, running package is v%s. Manual migration is not automated."
      ),
      bundleVersion,
      runningVersion
    ), call. = FALSE)
  }
  if (!identical(bundleVersion, runningVersion)) {
    warning(sprintf(
      paste0(
        "Bundle was written by OmopCausalGraph v%s, running package is v%s. ",
        "Proceeding; review package-state compatibility after import."
      ),
      bundleVersion,
      runningVersion
    ), call. = FALSE)
  }
  invisible(TRUE)
}
