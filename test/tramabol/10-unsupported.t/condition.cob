       program-id. prog.
       data division.
       working-storage section.
       77 I             PIC 9     VALUE 1.
       procedure division.
           if I + 1 > 1 and I is boolean then
             display "KO"
           end-if
           if I b-and 1 = 1 then
             display "KO"
           end-if
           stop run.
