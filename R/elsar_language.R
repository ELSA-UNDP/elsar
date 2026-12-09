# Language of plot text ----------------------------------------------------------
#
# Every piece of text elsar draws on a plot (axis titles, legend labels, the
# default action names, degree labels, number formats) comes from here, so
# plots can be made in the languages the documentation is translated into.

# Text of each language, by key. Keep the keys and their order the same in
# every language; elsar_labels() documents them.
.elsar_text <- list(
  en = c(
    protect = "Protect",
    manage = "Manage",
    restore = "Restore",
    urban_greening = "Urban Greening",
    do_nothing = "Do Nothing",
    existing_pas = "Existing PAs",
    new_protection = "New protection (ELSA)",
    pa_expansion = "PA expansion",
    pa_corridor = "Corridor between PAs",
    pa_new = "New PA",
    pa_small_new = "Small new area",
    sa_coastal_management = "Coastal management",
    sa_sustainable_agriculture = "Sustainable agriculture",
    sa_sustainable_grazing = "Sustainable grazing",
    sa_sustainable_forest_management = "Sustainable forest management",
    sa_other_management = "Other management",
    sa_mangrove_restoration = "Mangrove restoration",
    sa_wetland_restoration = "Wetland restoration",
    sa_riparian_restoration = "Riparian restoration",
    sa_coastal_restoration = "Coastal restoration",
    sa_forest_restoration = "Forest restoration",
    sa_other_restoration = "Other ecosystem restoration",
    no_data = "No data",
    pct_of_action = "% of action area",
    pct_change_area = "Change in area (%)",
    baseline = "Baseline",
    national = "National",
    pct_of_region = "% of region",
    pct_of_planning_area = "% of planning area",
    pct_of_layer = "% of layer within planning area",
    area = "Area",
    target = "Target",
    representation = "Representation",
    allocated = "Area allocated",
    total = "Total",
    outside = "Outside",
    inside = "Inside",
    data = "Data",
    other = "other",
    west = "W",
    east = "E",
    south = "S",
    north = "N"
  ),
  es = c(
    protect = "Protecci\u00f3n",
    manage = "Manejo",
    restore = "Restauraci\u00f3n",
    urban_greening = "Enverdecimiento urbano",
    do_nothing = "Sin acci\u00f3n",
    existing_pas = "\u00c1reas protegidas existentes",
    new_protection = "Nueva protecci\u00f3n (ELSA)",
    pa_expansion = "Ampliaci\u00f3n de \u00e1reas protegidas",
    pa_corridor = "Corredor entre \u00e1reas protegidas",
    pa_new = "Nueva \u00e1rea protegida",
    pa_small_new = "\u00c1rea nueva peque\u00f1a",
    sa_coastal_management = "Manejo costero",
    sa_sustainable_agriculture = "Agricultura sostenible",
    sa_sustainable_grazing = "Pastoreo sostenible",
    sa_sustainable_forest_management = "Manejo forestal sostenible",
    sa_other_management = "Otro manejo",
    sa_mangrove_restoration = "Restauraci\u00f3n de manglares",
    sa_wetland_restoration = "Restauraci\u00f3n de humedales",
    sa_riparian_restoration = "Restauraci\u00f3n ribere\u00f1a",
    sa_coastal_restoration = "Restauraci\u00f3n costera",
    sa_forest_restoration = "Restauraci\u00f3n forestal",
    sa_other_restoration = "Restauraci\u00f3n de otros ecosistemas",
    no_data = "Sin datos",
    pct_of_action = "% de la superficie de la acci\u00f3n",
    pct_change_area = "Cambio de superficie (%)",
    baseline = "Referencia",
    national = "Nacional",
    pct_of_region = "% de la regi\u00f3n",
    pct_of_planning_area = "% del \u00e1rea de planificaci\u00f3n",
    pct_of_layer = "% de la capa en el \u00e1rea de planificaci\u00f3n",
    area = "Superficie",
    target = "Meta",
    representation = "Representaci\u00f3n",
    allocated = "\u00c1rea asignada",
    total = "Total",
    outside = "Fuera",
    inside = "Dentro",
    data = "Datos",
    other = "otros",
    west = "O",
    east = "E",
    south = "S",
    north = "N"
  ),
  fr = c(
    protect = "Protection",
    manage = "Gestion",
    restore = "Restauration",
    urban_greening = "Verdissement urbain",
    do_nothing = "Aucune action",
    existing_pas = "Aires prot\u00e9g\u00e9es existantes",
    new_protection = "Nouvelle protection (ELSA)",
    pa_expansion = "Extension d'aires prot\u00e9g\u00e9es",
    pa_corridor = "Corridor entre aires prot\u00e9g\u00e9es",
    pa_new = "Nouvelle aire prot\u00e9g\u00e9e",
    pa_small_new = "Petite nouvelle aire",
    sa_coastal_management = "Gestion c\u00f4ti\u00e8re",
    sa_sustainable_agriculture = "Agriculture durable",
    sa_sustainable_grazing = "P\u00e2turage durable",
    sa_sustainable_forest_management = "Gestion foresti\u00e8re durable",
    sa_other_management = "Autre gestion",
    sa_mangrove_restoration = "Restauration des mangroves",
    sa_wetland_restoration = "Restauration des zones humides",
    sa_riparian_restoration = "Restauration des zones riveraines",
    sa_coastal_restoration = "Restauration c\u00f4ti\u00e8re",
    sa_forest_restoration = "Restauration foresti\u00e8re",
    sa_other_restoration = "Restauration d'autres \u00e9cosyst\u00e8mes",
    no_data = "Pas de donn\u00e9es",
    pct_of_action = "% de la superficie de l'action",
    pct_change_area = "Variation de superficie (%)",
    baseline = "R\u00e9f\u00e9rence",
    national = "National",
    pct_of_region = "% de la r\u00e9gion",
    pct_of_planning_area = "% de la zone de planification",
    pct_of_layer = "% de la couche dans la zone de planification",
    area = "Superficie",
    target = "Cible",
    representation = "Repr\u00e9sentation",
    allocated = "Surface allou\u00e9e",
    total = "Total",
    outside = "Ext\u00e9rieur",
    inside = "Int\u00e9rieur",
    data = "Donn\u00e9es",
    other = "autres",
    west = "O",
    east = "E",
    south = "S",
    north = "N"
  ),
  pt = c(
    protect = "Prote\u00e7\u00e3o",
    manage = "Manejo",
    restore = "Restaura\u00e7\u00e3o",
    urban_greening = "Esverdeamento urbano",
    do_nothing = "Sem a\u00e7\u00e3o",
    existing_pas = "\u00c1reas protegidas existentes",
    new_protection = "Nova prote\u00e7\u00e3o (ELSA)",
    pa_expansion = "Amplia\u00e7\u00e3o de \u00e1reas protegidas",
    pa_corridor = "Corredor entre \u00e1reas protegidas",
    pa_new = "Nova \u00e1rea protegida",
    pa_small_new = "Pequena \u00e1rea nova",
    sa_coastal_management = "Manejo costeiro",
    sa_sustainable_agriculture = "Agricultura sustent\u00e1vel",
    sa_sustainable_grazing = "Pastoreio sustent\u00e1vel",
    sa_sustainable_forest_management = "Manejo florestal sustent\u00e1vel",
    sa_other_management = "Outro manejo",
    sa_mangrove_restoration = "Restaura\u00e7\u00e3o de manguezais",
    sa_wetland_restoration = "Restaura\u00e7\u00e3o de \u00e1reas \u00famidas",
    sa_riparian_restoration = "Restaura\u00e7\u00e3o rip\u00e1ria",
    sa_coastal_restoration = "Restaura\u00e7\u00e3o costeira",
    sa_forest_restoration = "Restaura\u00e7\u00e3o florestal",
    sa_other_restoration = "Restaura\u00e7\u00e3o de outros ecossistemas",
    no_data = "Sem dados",
    pct_of_action = "% da \u00e1rea da a\u00e7\u00e3o",
    pct_change_area = "Varia\u00e7\u00e3o da \u00e1rea (%)",
    baseline = "Refer\u00eancia",
    national = "Nacional",
    pct_of_region = "% da regi\u00e3o",
    pct_of_planning_area = "% da \u00e1rea de planejamento",
    pct_of_layer = "% da camada na \u00e1rea de planejamento",
    area = "\u00c1rea",
    target = "Meta",
    representation = "Representa\u00e7\u00e3o",
    allocated = "\u00c1rea alocada",
    total = "Total",
    outside = "Fora",
    inside = "Dentro",
    data = "Dados",
    other = "outros",
    west = "O",
    east = "L",
    south = "S",
    north = "N"
  ),
  ru = c(
    protect = "\u041e\u0445\u0440\u0430\u043d\u0430",
    manage = "\u0423\u043f\u0440\u0430\u0432\u043b\u0435\u043d\u0438\u0435",
    restore = "\u0412\u043e\u0441\u0441\u0442\u0430\u043d\u043e\u0432\u043b\u0435\u043d\u0438\u0435",
    urban_greening = "\u0413\u043e\u0440\u043e\u0434\u0441\u043a\u043e\u0435 \u043e\u0437\u0435\u043b\u0435\u043d\u0435\u043d\u0438\u0435",
    do_nothing = "\u0411\u0435\u0437 \u0434\u0435\u0439\u0441\u0442\u0432\u0438\u0439",
    existing_pas = "\u0421\u0443\u0449\u0435\u0441\u0442\u0432\u0443\u044e\u0449\u0438\u0435 \u041e\u041e\u041f\u0422",
    new_protection = "\u041d\u043e\u0432\u0430\u044f \u043e\u0445\u0440\u0430\u043d\u0430 (ELSA)",
    pa_expansion = "\u0420\u0430\u0441\u0448\u0438\u0440\u0435\u043d\u0438\u0435 \u041e\u041e\u041f\u0422",
    pa_corridor = "\u041a\u043e\u0440\u0438\u0434\u043e\u0440 \u043c\u0435\u0436\u0434\u0443 \u041e\u041e\u041f\u0422",
    pa_new = "\u041d\u043e\u0432\u0430\u044f \u041e\u041e\u041f\u0422",
    pa_small_new = "\u041c\u0430\u043b\u044b\u0439 \u043d\u043e\u0432\u044b\u0439 \u0443\u0447\u0430\u0441\u0442\u043e\u043a",
    sa_coastal_management = "\u0423\u043f\u0440\u0430\u0432\u043b\u0435\u043d\u0438\u0435 \u043f\u0440\u0438\u0431\u0440\u0435\u0436\u043d\u044b\u043c\u0438 \u0437\u043e\u043d\u0430\u043c\u0438",
    sa_sustainable_agriculture = "\u0423\u0441\u0442\u043e\u0439\u0447\u0438\u0432\u043e\u0435 \u0441\u0435\u043b\u044c\u0441\u043a\u043e\u0435 \u0445\u043e\u0437\u044f\u0439\u0441\u0442\u0432\u043e",
    sa_sustainable_grazing = "\u0423\u0441\u0442\u043e\u0439\u0447\u0438\u0432\u044b\u0439 \u0432\u044b\u043f\u0430\u0441",
    sa_sustainable_forest_management = "\u0423\u0441\u0442\u043e\u0439\u0447\u0438\u0432\u043e\u0435 \u043b\u0435\u0441\u043e\u043f\u043e\u043b\u044c\u0437\u043e\u0432\u0430\u043d\u0438\u0435",
    sa_other_management = "\u0414\u0440\u0443\u0433\u043e\u0435 \u0443\u043f\u0440\u0430\u0432\u043b\u0435\u043d\u0438\u0435",
    sa_mangrove_restoration = "\u0412\u043e\u0441\u0441\u0442\u0430\u043d\u043e\u0432\u043b\u0435\u043d\u0438\u0435 \u043c\u0430\u043d\u0433\u0440\u043e\u0432\u044b\u0445 \u043b\u0435\u0441\u043e\u0432",
    sa_wetland_restoration = "\u0412\u043e\u0441\u0441\u0442\u0430\u043d\u043e\u0432\u043b\u0435\u043d\u0438\u0435 \u0432\u043e\u0434\u043d\u043e-\u0431\u043e\u043b\u043e\u0442\u043d\u044b\u0445 \u0443\u0433\u043e\u0434\u0438\u0439",
    sa_riparian_restoration = "\u0412\u043e\u0441\u0441\u0442\u0430\u043d\u043e\u0432\u043b\u0435\u043d\u0438\u0435 \u043f\u0440\u0438\u0440\u0435\u0447\u043d\u044b\u0445 \u0437\u043e\u043d",
    sa_coastal_restoration = "\u0412\u043e\u0441\u0441\u0442\u0430\u043d\u043e\u0432\u043b\u0435\u043d\u0438\u0435 \u043c\u043e\u0440\u0441\u043a\u0438\u0445 \u043f\u043e\u0431\u0435\u0440\u0435\u0436\u0438\u0439",
    sa_forest_restoration = "\u0412\u043e\u0441\u0441\u0442\u0430\u043d\u043e\u0432\u043b\u0435\u043d\u0438\u0435 \u043b\u0435\u0441\u043e\u0432",
    sa_other_restoration = "\u0412\u043e\u0441\u0441\u0442\u0430\u043d\u043e\u0432\u043b\u0435\u043d\u0438\u0435 \u0434\u0440\u0443\u0433\u0438\u0445 \u044d\u043a\u043e\u0441\u0438\u0441\u0442\u0435\u043c",
    no_data = "\u041d\u0435\u0442 \u0434\u0430\u043d\u043d\u044b\u0445",
    pct_of_action = "% \u043f\u043b\u043e\u0449\u0430\u0434\u0438 \u0434\u0435\u0439\u0441\u0442\u0432\u0438\u044f",
    pct_change_area = "\u0418\u0437\u043c\u0435\u043d\u0435\u043d\u0438\u0435 \u043f\u043b\u043e\u0449\u0430\u0434\u0438 (%)",
    baseline = "\u0418\u0441\u0445\u043e\u0434\u043d\u044b\u0439 \u0432\u0430\u0440\u0438\u0430\u043d\u0442",
    national = "\u0421\u0442\u0440\u0430\u043d\u0430 \u0432 \u0446\u0435\u043b\u043e\u043c",
    pct_of_region = "% \u0440\u0435\u0433\u0438\u043e\u043d\u0430",
    pct_of_planning_area = "% \u0442\u0435\u0440\u0440\u0438\u0442\u043e\u0440\u0438\u0438 \u043f\u043b\u0430\u043d\u0438\u0440\u043e\u0432\u0430\u043d\u0438\u044f",
    pct_of_layer = "% \u0441\u043b\u043e\u044f \u0432 \u043f\u0440\u0435\u0434\u0435\u043b\u0430\u0445 \u0442\u0435\u0440\u0440\u0438\u0442\u043e\u0440\u0438\u0438 \u043f\u043b\u0430\u043d\u0438\u0440\u043e\u0432\u0430\u043d\u0438\u044f",
    area = "\u041f\u043b\u043e\u0449\u0430\u0434\u044c",
    target = "\u0426\u0435\u043b\u044c",
    representation = "\u041f\u0440\u0435\u0434\u0441\u0442\u0430\u0432\u043b\u0435\u043d\u043d\u043e\u0441\u0442\u044c",
    allocated = "\u0412\u044b\u0434\u0435\u043b\u0435\u043d\u043d\u0430\u044f \u043f\u043b\u043e\u0449\u0430\u0434\u044c",
    total = "\u0418\u0442\u043e\u0433\u043e",
    outside = "\u0412\u043d\u0435",
    inside = "\u0412\u043d\u0443\u0442\u0440\u0438",
    data = "\u0414\u0430\u043d\u043d\u044b\u0435",
    other = "\u043f\u0440\u043e\u0447\u0435\u0435",
    west = "\u00a0\u0437.\u00a0\u0434.",
    east = "\u00a0\u0432.\u00a0\u0434.",
    south = "\u00a0\u044e.\u00a0\u0448.",
    north = "\u00a0\u0441.\u00a0\u0448."
  )
)

# Decimal and thousands marks of each language
.elsar_number_marks <- list(
  en = c(decimal = ".", big = ","),
  es = c(decimal = ",", big = "."),
  fr = c(decimal = ",", big = "\u202f"),
  pt = c(decimal = ",", big = "."),
  ru = c(decimal = ",", big = "\u00a0")
)

# Keys of the standard actions, in the ELSA tool's raster value order
.action_keys <- c("protect", "manage", "restore", "urban_greening", "do_nothing")

#' Text used in elsar plots, in the chosen language
#'
#' @description
#' Returns the text elsar draws on plots: default action names, legend labels,
#' axis titles and degree labels. Plots are in English by default. Set the
#' language once per session and every plot, default action scheme and
#' summary uses it:
#'
#' ```r
#' options(elsar.language = "es")
#' ```
#'
#' Supported languages are English (`"en"`), Spanish (`"es"`), French
#' (`"fr"`), Portuguese (`"pt"`) and Russian (`"ru"`), the languages of the
#' elsar documentation. Numbers follow the language's decimal and thousands
#' marks (e.g. `1.234,5` in Spanish), and map graticules use its compass
#' letters (e.g. `79,5°O`).
#'
#' To change single pieces of text, in any language, set
#' `options(elsar.labels = c(key = "text"))`, e.g.
#' `options(elsar.labels = c(pct_of_region = "% de la provincia"))`.
#'
#' Arguments that take text (such as `pa_label`, `national_label` or the
#' `labels` of an action scheme) still take precedence for a single call.
#'
#' @section Keys:
#' \describe{
#'   \item{`protect`, `manage`, `restore`, `urban_greening`, `do_nothing`}{
#'     Names of the standard ELSA actions, used by [elsar_action_scheme()]
#'     and [elsar_palette()].}
#'   \item{`existing_pas`, `new_protection`}{Legend labels for existing
#'     protected areas and new protection proposed by ELSA.}
#'   \item{`pa_expansion`, `pa_corridor`, `pa_new`, `pa_small_new`}{Names of
#'     the Protect sub-actions from [add_protect_sub_actions()].}
#'   \item{`sa_coastal_management`, `sa_sustainable_agriculture`,
#'     `sa_sustainable_grazing`, `sa_sustainable_forest_management`,
#'     `sa_other_management`, `sa_mangrove_restoration`,
#'     `sa_wetland_restoration`, `sa_riparian_restoration`,
#'     `sa_coastal_restoration`, `sa_forest_restoration`,
#'     `sa_other_restoration`}{Names of the default sub-actions in
#'     [elsar_sub_action_catalogue()].}
#'   \item{`no_data`, `pct_of_action`}{Legend label for missing values, and axis
#'     title, in [elsar_plot_values()].}
#'   \item{`pct_change_area`, `baseline`}{Axis title and baseline label in
#'     [elsar_plot_sensitivity()].}
#'   \item{`national`}{Name of the national row in summaries.}
#'   \item{`pct_of_region`, `pct_of_planning_area`, `pct_of_layer`, `area`}{
#'     Axis titles of bar charts. The area title is followed by the units.}
#'   \item{`target`}{Label of the target line.}
#'   \item{`representation`, `allocated`, `total`}{Axis title, reference-line
#'     label and hover label in [elsar_plot_representation()].}
#'   \item{`outside`, `inside`}{Legend labels of 0/1 layers.}
#'   \item{`data`}{Prefix of the data source in map captions.}
#'   \item{`other`}{Added in brackets to a parent action's name for the
#'     default remaining sub-action, e.g. "Restore (other)", in
#'     [elsar_sub_actions()].}
#'   \item{`west`, `east`, `south`, `north`}{Compass letters of graticule
#'     labels.}
#' }
#'
#' @param language Character. Language code. Defaults to the
#'   `elsar.language` option, or `"en"`.
#'
#' @return A named character vector, one element per key.
#'
#' @family elsar style
#' @export
#'
#' @examples
#' elsar_labels()
#' elsar_labels("es")[c("protect", "pct_of_region")]
#'
#' # Make every plot in Spanish, with provinces instead of regions
#' old <- options(
#'   elsar.language = "es",
#'   elsar.labels = c(pct_of_region = "% de la provincia")
#' )
#' elsar_action_scheme()
#' options(old)
elsar_labels <- function(language = getOption("elsar.language", "en")) {
  language <- .check_language(language)
  text <- .elsar_text[[language]]
  overrides <- getOption("elsar.labels")
  if (is.null(overrides)) {
    return(text)
  }
  overrides <- unlist(overrides)
  assertthat::assert_that(
    is.character(overrides), !is.null(names(overrides)), all(nzchar(names(overrides))),
    msg = "The 'elsar.labels' option must be a named character vector, e.g. c(pct_of_region = \"% of province\")."
  )
  unknown <- setdiff(names(overrides), names(text))
  assertthat::assert_that(
    length(unknown) == 0,
    msg = paste0(
      "Unknown key(s) in the 'elsar.labels' option: ", toString(unknown),
      ". See ?elsar_labels for the keys."
    )
  )
  text[names(overrides)] <- overrides
  text
}

.check_language <- function(language) {
  assertthat::assert_that(
    assertthat::is.string(language),
    msg = "The language must be a single language code, e.g. \"es\"."
  )
  language <- tolower(language)
  assertthat::assert_that(
    language %in% names(.elsar_text),
    msg = paste0(
      "Language '", language, "' is not supported. Use one of: ",
      toString(names(.elsar_text)), "."
    )
  )
  language
}

.language <- function() .check_language(getOption("elsar.language", "en"))

# One piece of text in the current language
.txt <- function(key) elsar_labels()[[key]]

# Default names of the standard actions, in the current language
.action_names <- function() unname(elsar_labels()[.action_keys])

.number_marks <- function() .elsar_number_marks[[.language()]]

# Label functions for values on bar charts. English keeps the short scale
# (1.2K, 3.4M); other languages write the full number with their own marks,
# since the K/M/B suffixes are English.
.label_pct <- function(accuracy = NULL) {
  marks <- .number_marks()
  scales::label_percent(scale = 1, accuracy = accuracy, big.mark = marks[["big"]],
                        decimal.mark = marks[["decimal"]])
}

.label_area <- function(accuracy = NULL) {
  if (.language() == "en") {
    return(scales::label_number(scale_cut = scales::cut_short_scale(), accuracy = accuracy))
  }
  marks <- .number_marks()
  scales::label_number(
    accuracy = accuracy %||% 1,
    big.mark = marks[["big"]], decimal.mark = marks[["decimal"]]
  )
}

# Scales for a map graticule drawn with coord_sf(datum = .map_datum(TRUE)):
# - degree labels in the current language (English keeps sf's own labels);
# - fewer longitude lines on narrow maps, whose degree labels would otherwise
#   run into each other (e.g. a tall region in a regional panel). `extent` is
#   the map's c(xmin, xmax, ymin, ymax) in its own CRS.
# Returns NULL when sf's defaults already fit.
.graticule_scales <- function(graticule = TRUE, extent = NULL) {
  if (!isTRUE(graticule)) {
    return(NULL)
  }
  n_lon <- .n_lon_lines(extent)
  localised <- .language() != "en" || !is.null(getOption("elsar.labels"))
  # Longer compass labels (e.g. Russian "в. д.") need one line fewer
  if (!is.null(n_lon) && localised && max(nchar(elsar_labels()[c("west", "east")])) > 2) {
    n_lon <- max(2, n_lon - 1)
  }
  x_breaks <- if (is.null(n_lon)) ggplot2::waiver() else function(lon) .thin_breaks(lon, n_lon)
  if (!localised && is.null(n_lon)) {
    return(NULL)
  }

  if (!localised) {
    return(list(ggplot2::scale_x_continuous(breaks = x_breaks)))
  }
  text <- elsar_labels()
  decimal <- .number_marks()[["decimal"]]
  degrees <- function(negative, positive) {
    function(x) {
      num <- format(abs(x), decimal.mark = decimal, trim = TRUE, drop0trailing = TRUE)
      hemi <- ifelse(x < 0, negative, ifelse(x > 0, positive, ""))
      ifelse(is.na(x), NA_character_, paste0(num, "\u00b0", hemi))
    }
  }
  list(
    ggplot2::scale_x_continuous(breaks = x_breaks, labels = degrees(text[["west"]], text[["east"]])),
    ggplot2::scale_y_continuous(labels = degrees(text[["south"]], text[["north"]]))
  )
}

# At most `n` round breaks inside `range`. pretty() treats n only as a hint,
# so look at its grids from coarse to fine and take the first with 2 to n
# breaks inside the range; if none has, keep every second (third, ...) break
# of the coarsest grid with more than n.
.thin_breaks <- function(range, n) {
  grids <- lapply(1:10, function(k) {
    b <- pretty(range, n = k)
    b[b >= min(range) & b <= max(range)]
  })
  sizes <- lengths(grids)
  fits <- which(sizes >= 2 & sizes <= n)
  if (length(fits) > 0) {
    return(grids[[fits[which.max(sizes[fits])]]])
  }
  over <- which(sizes > n)
  if (length(over) == 0) {
    return(grids[[which.max(sizes)]])
  }
  b <- grids[[over[which.min(sizes[over])]]]
  b[seq(1, length(b), by = ceiling(length(b) / n))]
}

# Number of longitude lines to aim for, from the map's width to height ratio:
# 3 on tall, narrow maps, 4 on roughly square ones, and sf's default (NULL)
# on wide maps.
.n_lon_lines <- function(extent) {
  if (is.null(extent)) {
    return(NULL)
  }
  e <- as.vector(extent)
  if (length(e) != 4 || any(!is.finite(e)) || e[4] <= e[3]) {
    return(NULL)
  }
  aspect <- (e[2] - e[1]) / (e[4] - e[3])
  if (aspect < 0.8) 3 else if (aspect < 1.25) 4 else NULL
}

# Reduce an action label to a language-independent key, so labels written by
# the ELSA tool (in any supported language, or with the tool's own names such
# as "Reduce Pressures") match the scheme's labels.
.label_key <- function(x) {
  key <- .normalise_label(x)
  synonyms <- c(reducepressures = "manage", urbanadapt = "urbangreening",
                nothing = "donothing", noaction = "donothing")
  for (lang in names(.elsar_text)) {
    names_in_lang <- .normalise_label(.elsar_text[[lang]][.action_keys])
    synonyms[names_in_lang] <- gsub("_", "", .action_keys)
  }
  ifelse(key %in% names(synonyms), synonyms[key], key)
}

.normalise_label <- function(x) {
  x <- tolower(as.character(x))
  x <- chartr(
    "\u00e1\u00e0\u00e2\u00e3\u00e4\u00e9\u00e8\u00ea\u00eb\u00ed\u00ec\u00ee\u00ef\u00f3\u00f2\u00f4\u00f5\u00f6\u00fa\u00f9\u00fb\u00fc\u00e7\u00f1",
    "aaaaaeeeeiiiiooooouuuucn",
    x
  )
  gsub("[^\\p{L}\\p{N}]", "", x, perl = TRUE)
}
