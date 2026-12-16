# Build the natural-product presence weights.
#
# A product is present in a region when its most recent score is filled.
# A score of 0 is still a score, so the product is present.
# A missing score means there is no evidence the product occurs there.
#
# fofm is fish oil and fish meal. orna is ornamentals.
# resid is fish residues. mine is coastal mining.
# These names match the sectors in the vulnerability matrix.
#
# Saved file: layers/np_weight.csv
# Columns: rgn_id, product, weight
#   weight is 1 or 0.
# A row is also added to layers.csv.
# sync_layers() deletes the file and rewrites layers.csv.
# Run np_weights() after it.

np_weights <- function(layers_dir = here::here("layers")) {
  sources <- tibble(
    product = c("fofm", "orna", "resid", "mine"),
    layer_id = c("NP_FOFM_scores", "NP_ORNA_scores", "NP_RESD_scores", "NP_MINE_scores")
  )

  presence <- sources %>%
    rowwise() %>%
    group_split() %>%
    lapply(function(source) {
      layer_region_present(
        file.path(layers_dir, paste0(source$layer_id, ".csv")),
        source$product,
        "status",
        source$layer_id
      ) %>%
        rename(product = habitat)
    }) %>%
    bind_rows()

  product_order <- unique(sources$product)

  weights <- expand_grid(
    rgn_id = goc_regions(),
    product = product_order
  ) %>%
    left_join(presence, by = c("rgn_id", "product")) %>%
    mutate(
      weight = as.integer(!is.na(present) & present),
      product = factor(product, levels = product_order)
    ) %>%
    arrange(product, rgn_id) %>%
    mutate(product = as.character(product)) %>%
    select(rgn_id, product, weight)

  destination <- file.path(layers_dir, "np_weight.csv")
  write_csv(weights, destination)
  message("Saved ", nrow(weights), " rows to ", destination)
  register_weight_layer(
    "np_weight",
    "Natural product presence weights",
    "1 when that product has a score in the latest year. Products are fish oil and fish meal, ornamentals, fish residues, and coastal mining."
  )

  weights
}
