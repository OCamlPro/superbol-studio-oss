       program-id. prog.
       data division.
       working-storage section.
       77 A             PIC 9      VALUE 1.
       77 Z             PIC 9      VALUE 0.
       procedure division.
           if A / 1 = 1 display "OK" end-if
           if A / Z = 1 then
             display "equal"
           else
             display "different"
           end-if
           display "done"
           stop run.
