  $ tramabol handlers.cob
  size error 8 98
  ok 9
  size error 9
  I=9
  size error -8
  nested ok -9
  truncated 8
  overflow at 9
  end 9
  Terminated with status: 0
  $ tramabol exits.cob
  after exit program
  p
  Terminated with status: 0
  $ tramabol fatal.cob
  guarded 90
  70
  20
  Terminated with status: 0
  $ tramabol fatal.cob --fatal-division-by-zero
  guarded 90
  70
  20
  Terminated with status: 0
  $ tramabol fatal.cob --fatal-size-error
  guarded 90
  70
  fatal.cob:11.11-11.22:
     8              end-add
     9              subtract 20 from X
    10              display X
    11 >            add 50 to X
  ----              ^^^^^^^^^^^
    12              display X
    13              stop run.
  Error: Size error
  [1]
