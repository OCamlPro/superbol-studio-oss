       program-id. groups.
       data division.
       working-storage section.
       01 G.
          02 T          OCCURS 2.
             03 TA      PIC X     VALUE "a".
             03 U       OCCURS 3.
                04 UB   PIC X     VALUE "b".
                04 UN   PIC 9     VALUE 1.
       procedure division.
           display "[" G "]"
           move "x" to TA (2)
           move "y" to UB (2 3)
           move 5 to UN (1 2)
           display "[" G "]"
           stop run.
