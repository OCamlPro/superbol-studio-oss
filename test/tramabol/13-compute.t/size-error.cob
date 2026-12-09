       program-id. prog.
       data division.
       working-storage section.
       77 A             PIC 99     VALUE 60.
       77 Z             PIC 9      VALUE 0.
       77 X             PIC 99     VALUE 11.
       procedure division.
           compute X = A * 2
           display X
           move 11 to X
           compute X = A * 2
             on size error display "size error " X
             not on size error display "KO"
           end-compute
           compute X = A / 2
             on size error display "KO"
             not on size error display "no size error " X
           end-compute
           compute X = A / Z
             on size error display "division by zero " X
           end-compute
           compute X = A / Z
           display X
           stop run.
