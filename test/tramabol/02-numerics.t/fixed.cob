       program-id. prog.
       data division.
       working-storage section.
       77 B             PIC S99V9  VALUE -2.5.
       77 D             PIC S99V99.
       procedure division.
           display B
           move -1.75 to D
           display D
           move 12.5 to D
           display D
           stop run.
