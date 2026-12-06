IRTClass <- R6::R6Class(
  "IRTClass",
  inherit = IRTBase,
  private = jamirtMerge(jamirtSharedPrivate)
)

jamirtFinalize(IRTClass)
