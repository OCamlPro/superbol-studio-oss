       >>SOURCE FORMAT IS FREE
       program-id. prog.
       data division.
       working-storage section.
       77 N             PIC S99   VALUE -5.
       77 M             PIC 99    VALUE 7.
       77 A             PIC X(3)  VALUE "abc".
       77 B             PIC X(5)  VALUE "abd".
       77 S             PIC X(3)  VALUE SPACES.
       procedure division.
           if N < M         display "01 OK" else display "01 KO" end-if
           if N > M         display "02 KO" else display "02 OK" end-if
           if M = 7         display "03 OK" else display "03 KO" end-if
           if M not = 7     display "04 KO" else display "04 OK" end-if
           if M <> 6        display "05 OK" else display "05 KO" end-if
           if M >= 7        display "06 OK" else display "06 KO" end-if
           if M <= 6        display "07 KO" else display "07 OK" end-if
           if M not < 8     display "08 KO" else display "08 OK" end-if
           if A < B         display "09 OK" else display "09 KO" end-if
           if A = "abc  "   display "10 OK" else display "10 KO" end-if
           if S = SPACE     display "11 OK" else display "11 KO" end-if
           if N < ZERO      display "12 OK" else display "12 KO" end-if
           if A > LOW-VALUE display "13 OK" else display "13 KO" end-if
           stop run.
