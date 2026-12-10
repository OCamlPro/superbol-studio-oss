       program-id. prog.
       data division.
       working-storage section.
       77 A             PIC 99     VALUE 60.
       77 B             PIC 9      VALUE 2.
       77 Z             PIC 9      VALUE 0.
       77 X             PIC 99     VALUE 11.
       procedure division.
           compute X = A / B + A / B
           display X
           compute X = A / B + A / Z
           display X
           stop run.
