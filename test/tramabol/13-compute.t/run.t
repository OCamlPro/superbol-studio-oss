  $ tramabol compute.cob
  +008.00
  +003.50
  -018.50 -18
  +04
  -03
  -012.50
  21
  Terminated with status: 0
  $ tramabol size-error.cob
  20
  size error 11
  no size error 30
  division by zero 30
  30
  Terminated with status: 0
  $ tramabol size-error.cob --fatal-division-by-zero
  20
  size error 11
  no size error 30
  division by zero 30
  size-error.cob:22.23-22.28:
    19              compute X = A / Z
    20                on size error display "division by zero " X
    21              end-compute
    22 >            compute X = A / Z
  ----                          ^^^^^
    23              display X
    24              stop run.
  Error: Division by zero
  [1]
