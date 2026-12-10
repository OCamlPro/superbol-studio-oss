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
  Error: Size error: division by zero
  [1]
  $ tramabol size-error.cob --fatal-size-error
  size-error.cob:8.11-8.28:
     5          77 Z             PIC 9      VALUE 0.
     6          77 X             PIC 99     VALUE 11.
     7          procedure division.
     8 >            compute X = A * 2
  ----              ^^^^^^^^^^^^^^^^^
     9              display X
    10              move 11 to X
  Error: Size error
  [1]
  $ tramabol divisions.cob
  60
  60
  Terminated with status: 0
  $ tramabol divisions.cob --fatal-division-by-zero
  60
  divisions.cob:11.31-11.36:
     8          procedure division.
     9              compute X = A / B + A / B
    10              display X
    11 >            compute X = A / B + A / Z
  ----                                  ^^^^^
    12              display X
    13              stop run.
  Error: Size error: division by zero
  [1]
  $ tramabol divisions.cob --fatal-size-error
  60
  divisions.cob:11.31-11.36:
     8          procedure division.
     9              compute X = A / B + A / B
    10              display X
    11 >            compute X = A / B + A / Z
  ----                                  ^^^^^
    12              display X
    13              stop run.
  Error: Size error: division by zero
  [1]
