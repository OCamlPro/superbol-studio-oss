  $ tramabol statement.cob
  statement.cob:6.11-6.23:
     3          working-storage section.
     4          77 I             PIC 9     VALUE 1.
     5          procedure division.
     6 >            initialize I
  ----              ^^^^^^^^^^^^
     7              display I.
  Error: unsupported statement
  [1]
  $ tramabol nested.cob
  nested.cob:9.15-9.27:
     6              if I = 1 then
     7                perform
     8                  display "KO"
     9 >                initialize I
  ----                  ^^^^^^^^^^^^
    10                end-perform
    11              end-if.
  Error: unsupported statement
  [1]
  $ tramabol condition.cob
  condition.cob:6.30-6.40:
     3          working-storage section.
     4          77 I             PIC 9     VALUE 1.
     5          procedure division.
     6 >            if I + 1 > 1 and I is boolean then
  ----                                 ^^^^^^^^^^
     7                display "KO"
     8              end-if
  Error: unsupported condition
  condition.cob:9.14-9.23:
     6              if I + 1 > 1 and I is boolean then
     7                display "KO"
     8              end-if
     9 >            if I b-and 1 = 1 then
  ----                 ^^^^^^^^^
    10                display "KO"
    11              end-if
  Error: unsupported expression
  [1]
