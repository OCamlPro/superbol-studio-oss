  $ tramabol relations.cob
  01 OK
  02 OK
  03 OK
  04 OK
  05 OK
  06 OK
  07 OK
  08 OK
  09 OK
  10 OK
  11 OK
  12 OK
  13 OK
  Terminated with status: 0
  $ tramabol logic.cob
  01 OK
  02 OK
  03 OK
  04 OK
  05 OK
  06 OK
  07 OK
  08 OK
  09 OK
  10 OK
  Terminated with status: 0
  $ tramabol classes.cob
  01 OK
  02 OK
  03 OK
  04 OK
  05 OK
  06 OK
  07 OK
  08 OK
  09 OK
  10 OK
  11 OK
  12 OK
  13 OK
  14 OK
  Terminated with status: 0
  $ tramabol condition-names.cob
  01 OK
  02 OK
  03 OK
  04 OK
  05 OK
  06 OK
  07 OK
  08 OK
  1 unset
  2 set
  3 unset
  Terminated with status: 0
  $ tramabol arithmetic.cob
  01 OK
  02 OK
  03 OK
  04 OK
  05 OK
  06 OK
  07 OK
  08 OK
  09 OK
  10 OK
  11 OK
  12 OK
  13 OK
  14 OK
  15 OK
  01
  02
  03
  Terminated with status: 0
  $ tramabol loops.cob
  03 03
  02 01
  01
  02
  03
  Terminated with status: 0
  $ tramabol division-by-zero.cob
  OK
  different
  done
  Terminated with status: 0
  $ tramabol division-by-zero.cob --fatal-division-by-zero
  OK
  division-by-zero.cob:8.14-8.19:
     5          77 Z             PIC 9      VALUE 0.
     6          procedure division.
     7              if A / 1 = 1 display "OK" end-if
     8 >            if A / Z = 1 then
  ----                 ^^^^^
     9                display "equal"
    10              else
  Error: Division by zero
  [1]
