
library(TreeStan)
treestan_options(refresh = 0)

project_root <- rprojroot::find_rstudio_root_file()
study_folder <- file.path(project_root, "studies", "wsw3-joint-analysis")

d <- readRDS(file.path(study_folder, "data", "data.rds"))$mpt_data_long |>
  within({
    contrasts(task_focus) <- "contr.sum"
    contrasts(us_valence) <- "contr.helmert"
  })

# Trial-level model
exp3_trial_model <- TreeStan::fit_mpt(
  model = file.path(project_root, "model-equations", "wsw-6.eqn")
  , data = d
  , response = "mpt_response"
  , formula = list(
    ~ task_focus + (1 | sid)
    , a ~ task_focus * evaluative_rating + (evaluative_rating | sid)
  )
  , lm_formula = evaluative_rating ~ us_valence * (task_focus + delta(D) + delta(C) + delta(d)) + (us_valence | sid)
  , restrictions = list(G = 1/4)
  , parameterization = "latent_location"
  , refresh = if(interactive()) 20L else 0L
)


dir.create(file.path(study_folder, "model-objects"), showWarnings = FALSE)
saveRDS(model, file = file.path(study_folder, "model-objects", "treestan-trial-regression.rds"))
