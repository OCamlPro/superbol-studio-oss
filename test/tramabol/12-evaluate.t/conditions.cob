       program-id. prog.
       data division.
       working-storage section.
       77 A             PIC 9     VALUE 1.
       77 B             PIC 9     VALUE 2.
       01 C             PIC 9     VALUE 3.
          88 ODD        VALUES 1 3 5 7 9.
       procedure division.
           evaluate true
             when A = 2           display "KO"
             when A = 1 and B = 2 display "first"
             when other           display "KO"
           end-evaluate
           evaluate false
             when A = 1           display "KO"
             when B = 1           display "second"
           end-evaluate
           evaluate A = 1
             when B = 1           display "KO"
             when B = 2           display "third"
           end-evaluate
           evaluate A = 2
             when B = 2           display "KO"
             when B = 1           display "fourth"
           end-evaluate
           evaluate ODD
             when false           display "KO"
             when true            display "fifth"
           end-evaluate
           evaluate true
             when ODD             display "sixth"
           end-evaluate
           stop run.
