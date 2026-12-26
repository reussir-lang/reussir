get_property(dialect_libs GLOBAL PROPERTY MLIR_DIALECT_LIBS)

add_mlir_library(MLIRReussirAnalysis
  BorrowAnalysis.cpp
  EquivalenceAnalysis.cpp
  PjrtDonationAnalysis.cpp
  RcLowerBoundAnalysis.cpp
  TokenCompatibility.cpp
  LINK_LIBS PUBLIC
    immer
    MLIRAnalysis
    MLIRIR
    MLIRSupport
    MLIRValueBoundsOpInterface
    ${dialect_libs}
)


if(REUSSIR_USE_SNMALLOC)
  target_compile_definitions(obj.MLIRReussirAnalysis PRIVATE REUSSIR_USE_SNMALLOC)
endif()
