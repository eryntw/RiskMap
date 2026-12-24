# 090_report.R
library(targets)
library(tarchetypes)

# CHANGED: 2 workers is plenty here, and the duplicate tar_option_set() is gone
tar_option_set(packages = yaml::read_yaml("settings/packages.yaml")$packages, 
               controller = crew::crew_controller_local(workers = 2))

# tars -------
tars <- yaml::read_yaml("_targets.yaml")
tar_source()

# targets --------
tar_plan(
  ## dependencies -------
  # ADDED: file_deps was used below but never defined
  tarchetypes::tar_files(
    file_deps,
    c(
      # report source: index.Rmd, sections and any child Rmds
      fs::path_rel(envTargets::get_deps()[[1]]),
      # made by 080_report_prep.R
      "report/_bookdown.yaml",
      "report/all_refs.bib",
      "report/bib_style.csl",
      "common/Styles.docx",
      "common/dew_docx.lua",
      "common/gt_word.R",   # prints gt tables in Word
      # results and settings used in the aims and methodology chapters (0010, 0020 to 0022)
      "settings/scenarios.yaml",
      "data/reference_profiles.csv",   # cut-offs quoted in 0020
      fs::path(tars$mapsdm$store, "objects", "sdm_tables"),   # species tables, from 030
      fs::path(tars$zone$store, "objects", "zone_thresholds"),   # from 040
      fs::path(tars$coin_prep$store, "objects", c("imeta_a", "imeta_p", "coin_a", "coin_p")),
      targets::tar_read(imeta_path, store = tars$coin_prep$store)   # ExposureTraits.xlsx
      # TODO: add every other RiskMap/Exposure result that the sections read, e.g.
      # , fs::path(tars$<script>$store, "objects", "<target>")
    )
  ),
  
  ## render --------
  
  ### html --------
  
  report_html_directory = 
    fs::dir_create(fs::path(tars$report$store, "compiled_html")), # the directory needs to exist or format = "file" on render_with_deps will fail
  
  tar_target(report,
             envTargets::render_with_deps(input_directory = "report",
                                          deps = file_deps |> unlist() |> unname(),
                                          # extra dots as run from inside /report
                                          output_dir = fs::path("..", report_html_directory)
             ),
             format = "file"
  ),
  
  ### docx -------
  tar_target(report_docx_directory,
             fs::dir_create(fs::path(tars$report$store, "compiled_docx"))
             # the directory needs to exist or format = "file" on render_with_deps will fail
  ),
  
  tar_target(report_docx,
             {
               report # ADDED: wait for the html, as both renders write report/_main.Rmd
               
               envTargets::render_with_deps(
                 input_directory = "report",
                 deps = file_deps |> unlist() |> unname(),
                 # extra dots as run from inside /report
                 output_dir = fs::path("..", report_docx_directory), 
                 output_format = 
                   bookdown::word_document2(toc = FALSE,
                                            reference_docx = here::here("common", "Styles.docx"),
                                            fig_caption = TRUE,
                                            # CHANGED: the DEW heading styles number themselves
                                            number_sections = FALSE,
                                            # keep Figure 3.1, not Figure 1
                                            global_numbering = FALSE,
                                            pandoc_args = paste0("--lua-filter=",
                                                                 here::here("common", "dew_docx.lua")))
               )
             },
             format = "file"
  )
)
library(targets)
library(tarchetypes)

tar_option_set(packages = yaml::read_yaml("settings/packages.yaml")$packages, 
               controller = crew::crew_controller_local(workers = 2))

# tars -------
tars <- yaml::read_yaml("_targets.yaml")
tar_source()

# targets --------
tar_plan(
  ## dependencies -------
  tarchetypes::tar_files(
    file_deps,
    c(
      # report source: index.Rmd, sections and any child Rmds
      fs::path_rel(envTargets::get_deps()[[1]]),
      # made by 080_report_prep.R
      "report/_bookdown.yaml",
      "report/all_refs.bib",
      "report/bib_style.csl",
      "common/Styles.docx",
      "common/dew_docx.lua",
      "common/gt_word.R",   # prints gt tables in Word
      # results and settings used in 0010_aims.Rmd and 0020_methodology.Rmd
      "settings/scenarios.yaml",
      fs::path(tars$mapsdm$store, "objects", "sdm_tables"),   # species tables, from 030
      fs::path(tars$coin_prep$store, "objects", c("imeta_a", "imeta_p", "coin_a", "coin_p")),
      targets::tar_read(imeta_path, store = tars$coin_prep$store)   # ExposureTraits.xlsx
      # TODO: add every other RiskMap/Exposure result that the sections read, e.g.
      # , fs::path(tars$<script>$store, "objects", "<target>")
    )
  ),
  
  ## render --------
  
  ### html --------
  
  report_html_directory = 
    fs::dir_create(fs::path(tars$report$store, "compiled_html")), # the directory needs to exist or format = "file" on render_with_deps will fail
  
  tar_target(report,
             envTargets::render_with_deps(input_directory = "report",
                                          deps = file_deps |> unlist() |> unname(),
                                          # extra dots as run from inside /report
                                          output_dir = fs::path("..", report_html_directory)
             ),
             format = "file"
  ),
  
  ### docx -------
#   tar_target(report_docx_directory,
#              fs::dir_create(fs::path(tars$report$store, "compiled_docx"))
#              # the directory needs to exist or format = "file" on render_with_deps will fail
#   ),
#   
#   tar_target(report_docx,
#              {
#                report # wait for the html, as both renders write report/_main.Rmd
#                
#                envTargets::render_with_deps(
#                  input_directory = "report",
#                  deps = file_deps |> unlist() |> unname(),
#                  # extra dots as run from inside /report
#                  output_dir = fs::path("..", report_docx_directory), 
#                  output_format = 
#                    bookdown::word_document2(toc = FALSE,
#                                             reference_docx = here::here("common", "Styles.docx"),
#                                             fig_caption = TRUE,
#                                             # the DEW heading styles number themselves
#                                             number_sections = FALSE,
#                                             # keep Figure 3.1, not Figure 1
#                                             global_numbering = FALSE,
#                                             pandoc_args = paste0("--lua-filter=",
#                                                                  here::here("common", "dew_docx.lua")))
#                )
#              },
#              format = "file"
#   )
# )
