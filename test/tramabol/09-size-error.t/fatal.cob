       program-id. prog.
       data division.
       working-storage section.
       77 X             PIC 99     VALUE 90.
       procedure division.
           add 20 to X
             on size error display "guarded " X
           end-add
           subtract 20 from X
           display X
           add 50 to X
           display X
           stop run.
