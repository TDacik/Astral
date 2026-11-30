(set-info :source Astral)
(set-info :status unsat)

(declare-sort Ref_LS 0)

(declare-datatype LS ((c_LS (next Ref_LS))))

(declare-heap (Ref_LS LS))

(define-fun-rec nonterminating_ls ((x Ref_LS) (y Ref_LS)) Bool
  (exists ((n Ref_LS))
    (sep
      (distinct x y)
      (pto x (c_LS n))
      (nonterminating_ls n y)
    )
  )
)

(declare-const x Ref_LS)
(declare-const y Ref_LS)

(assert (nonterminating_ls x y))

(check-sat)
