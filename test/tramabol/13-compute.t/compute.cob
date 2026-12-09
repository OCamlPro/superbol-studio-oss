       program-id. prog.
       data division.
       working-storage section.
       77 A             PIC 99     VALUE 7.
       77 B             PIC S99V9  VALUE -2.5.
       77 X             PIC S999V99.
       77 Y             PIC S99.
       77 R             PIC S99.
       procedure division.
           compute X = A + 1
           display X
           compute X = A / 2
           display X
           compute X Y = A * B - 1
           display X " " Y
           compute R rounded = A / 2
           display R
           compute R rounded = B
           display R
           compute X = (A + 3) ** 2 / -8
           display X
           compute A = A * 2 + A
           display A
           stop run.
