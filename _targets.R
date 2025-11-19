library(targets)
library(tarchetypes)
library(crew)
library(here)

tar_option_set(
  controller = crew_controller_local(workers = 2),
  packages = c(
    "broom",
    "fastRG",
    "geigen",
    "ggplot2",
    "ggraph",
    "glmnet",
    "glue",
    "haven",
    "here",
    "igraph",
    "irlba",
    "janitor",
    "MASS",
    "R.matlab",
    "scales",
    "tidygraph",
    "tidyverse",
    "wordspace"
  ),
  format = "qs",
  deployment = "worker",
  storage = "worker",
  retrieval = "worker"
)

tar_source()

# this is not particularly efficient -- does one target per simulated
# dataset. should chunk for efficiency

list(
  tar_target(
    sim_params,
    expand_grid(
      n = c(100, 180, 330, 600, 1100, 2000),
      rep = 1:20,
      corr = c(0, 0.25, 0.5, 0.75, 1),

      # if total number of traits is less than 2 things break
      num_good_traits = c(2, 5, 10),
      num_bad_traits = c(0, 3, 10),
      k = 5
    )
  ),

  tar_target(
    ard_data,
    simulate_ard_data(sim_params),
    pattern = map(sim_params),
    iteration = "list"
  ),

  tar_target(
    estimates,
    get_estimates(ard_data, sim_params),
    pattern = map(ard_data, sim_params),
    iteration = "list"
  ),

  tar_target(
    loss,
    calculate_loss(estimates, ard_data, sim_params),
    pattern = map(estimates, ard_data, sim_params),
    iteration = "list"
  ),

  tar_target(
    combined_results,
    bind_rows(loss)
  ),

  # tar_target(
  #   pilot_results,
  #   get_pilot_traits(ard_data),
  #   pattern = map(ard_data),
  #   iteration = "list"
  # ),

  tar_target(
    sin_theta_loss_plot,
    create_sin_theta_loss_plot(
      combined_results,
      path = here(
        "figures",
        "manuscript",
        "simulations",
        "sin-theta.png"
      )
    ),
    format = "file"
  ),

  tar_target(
    entrywise_loss_plot,
    create_entrywise_loss_plot(
      combined_results,
      path = here(
        "figures",
        "manuscript",
        "simulations",
        "entrywise-mse.png"
      )
    ),
    format = "file"
  ),

  tar_target(
    spectrum_loss_plot,
    create_spectrum_loss_plot(
      combined_results,
      path = here(
        "figures",
        "manuscript",
        "simulations",
        "spectrum-loss.png"
      )
    ),
    format = "file"
  ),

  tar_target(
    sin_theta_loss_plot_slides,
    create_sin_theta_loss_plot_slides(combined_results),
    format = "file"
  ),

  tar_target(
    entrywise_loss_plot_slides,
    create_entrywise_loss_plot_slides(combined_results),
    format = "file"
  ),

  tar_target(
    spectrum_loss_plot_slides,
    create_spectrum_loss_plot_slides(combined_results),
    format = "file"
  ),

  tar_target(
    sim_params_spec_flip,
    expand_grid(
      n = c(100, 180, 330, 600, 1100, 2000),
      rep = 1:20,
      corr = "variable",
      num_good_traits = 5,
      num_bad_traits = 0,
      k = 5
    )
  ),

  tar_target(
    ard_data_spec_flip,
    simulate_ard_data_spec_flip(sim_params_spec_flip),
    pattern = map(sim_params_spec_flip),
    iteration = "list"
  ),

  tar_target(
    estimates_spec_flip,
    get_estimates(ard_data_spec_flip, sim_params_spec_flip),
    pattern = map(ard_data_spec_flip, sim_params_spec_flip),
    iteration = "list"
  ),

  tar_target(
    loss_spec_flip,
    calculate_loss(
      estimates_spec_flip,
      ard_data_spec_flip,
      sim_params_spec_flip
    ),
    pattern = map(
      estimates_spec_flip,
      ard_data_spec_flip,
      sim_params_spec_flip
    ),
    iteration = "list"
  ),

  tar_target(
    combined_results_spec_flip,
    bind_rows(loss_spec_flip)
  ),

  tar_target(
    sin_theta_loss_plot_spec_flip,
    create_sin_theta_loss_plot(
      combined_results_spec_flip,
      path = here(
        "figures",
        "manuscript",
        "simulations",
        "spec-flip",
        "sin-theta.png"
      )
    ),
    format = "file"
  ),

  tar_target(
    entrywise_loss_plot_spec_flip,
    create_entrywise_loss_plot(
      combined_results_spec_flip,
      path = here(
        "figures",
        "manuscript",
        "simulations",
        "spec-flip",
        "entrywise-mse.png"
      )
    ),
    format = "file"
  ),

  tar_target(
    spectrum_loss_plot_spec_flip,
    create_spectrum_loss_plot(
      combined_results_spec_flip,
      path = here(
        "figures",
        "manuscript",
        "simulations",
        "spec-flip",
        "spectrum-loss.png"
      )
    ),
    format = "file"
  ),

  tar_target(
    sim_params_repeated,
    expand_grid(
      n = c(100, 180, 330, 600, 1100, 2000),
      rep = 1:20,
      corr = 0.5,
      num_good_traits = 5,
      num_bad_traits = 0,
      k = 5
    )
  ),

  tar_target(
    ard_data_repeated,
    simulate_ard_data_repeated(sim_params_repeated),
    pattern = map(sim_params_repeated),
    iteration = "list"
  ),

  tar_target(
    estimates_repeated,
    get_estimates(ard_data_repeated, sim_params_repeated),
    pattern = map(ard_data_repeated, sim_params_repeated),
    iteration = "list"
  ),

  tar_target(
    loss_repeated,
    calculate_loss(estimates_repeated, ard_data_repeated, sim_params_repeated),
    pattern = map(estimates_repeated, ard_data_repeated, sim_params_repeated),
    iteration = "list"
  ),

  tar_target(
    combined_results_repeated,
    bind_rows(loss_repeated)
  ),

  # tar_target(
  #   pilot_results,
  #   get_pilot_traits(ard_data),
  #   pattern = map(ard_data),
  #   iteration = "list"
  # ),

  tar_target(
    sin_theta_loss_plot_repeated,
    create_sin_theta_loss_plot(
      combined_results_repeated,
      path = here(
        "figures",
        "manuscript",
        "simulations",
        "repeated",
        "sin-theta.png"
      )
    ),
    format = "file"
  ),

  tar_target(
    entrywise_loss_plot_repeated,
    create_entrywise_loss_plot(
      combined_results_repeated,
      path = here(
        "figures",
        "manuscript",
        "simulations",
        "repeated",
        "entrywise-mse.png"
      )
    ),
    format = "file"
  ),

  tar_target(
    spectrum_loss_plot_repeated,
    create_spectrum_loss_plot(
      combined_results_repeated,
      path = here(
        "figures",
        "manuscript",
        "simulations",
        "repeated",
        "spectrum-loss.png"
      )
    ),
    format = "file"
  ),

  tar_target(
    cleaned_breza2020_hyderabad_data,
    prepare_hyderabad_ard_data(),
    format = "file"
  ),

  tar_target(
    cleaned_breza2020_karnataka_data,
    prepare_karnataka_data(),
    format = "file"
  ),

  tar_target(
    breza2020_table3,
    replicate_breza2020_table3()
  ),

  tar_target(
    cleaned_microfinance_data,
    prepare_microfinance_data(),
    format = "file"
  ),

  tar_target(
    microfinance_graph,
    make_microfinance_graph()
  ),

  tar_target(
    microfinance_pilot_results,
    run_pilot_microfinance(microfinance_graph),
    format = "file"
  ),

  tar_target(
    microfinance_network_figure,
    make_microfinance_figure(microfinance_graph),
    format = "file"
  ),

  tar_target(
    blockmodel_figure,
    make_blockmodel_figure(),
    format = "file"
  )
)
