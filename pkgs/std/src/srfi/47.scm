;;; SRFI 47: Array. The (srfi 63) procedures, with prototypes under their old names (ac64, as8, ...).
;;; Deviations: arrays are heterogeneous (prototypes do not coerce values to the named
;;; precision), and the equal? extension for arrays is not provided.
(library (srfi 47)
  (export array? array-rank array-dimensions
          make-array make-shared-array
          array-in-bounds? array-ref array-set!
          ac64 ac32 ar64 ar32
          as64 as32 as16 as8
          au64 au32 au16 au8
          at1)
  (import
    (rnrs)
    (rename (srfi 63)
      (A:floC64b ac64) (A:floC32b ac32)
      (A:floR64b ar64) (A:floR32b ar32)
      (A:fixZ64b as64) (A:fixZ32b as32) (A:fixZ16b as16) (A:fixZ8b as8)
      (A:fixN64b au64) (A:fixN32b au32) (A:fixN16b au16) (A:fixN8b au8)
      (A:bool at1))
    (only (srfi 63) array? array-rank array-dimensions make-array make-shared-array
          array-in-bounds? array-ref array-set!)))
