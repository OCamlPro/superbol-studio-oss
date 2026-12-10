       program-id. prog.
       data division.
       working-storage section.
       77 A             PIC 99     VALUE 60.
       77 B             PIC 9      VALUE 2.
       77 Z             PIC 9      VALUE 0.
       procedure division.
           if A / B = 30 display "OK" end-if
           if A / B = A / Z
             display "equal"
           else
             display "different"
           end-if
           display "done"
           stop run.
