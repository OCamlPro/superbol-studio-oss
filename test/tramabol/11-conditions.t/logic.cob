       >>SOURCE FORMAT IS FREE
       program-id. prog.
       data division.
       working-storage section.
       77 M             PIC 99    VALUE 7.
       77 A             PIC X(3)  VALUE "abc".
       procedure division.
           if M = 7 and A = "abc"            display "01 OK" else display "01 KO" end-if
           if M = 7 and A = "abd"            display "02 KO" else display "02 OK" end-if
           if M = 8 or A = "abc"             display "03 OK" else display "03 KO" end-if
           if not (M = 8 or A = "abd")       display "04 OK" else display "04 KO" end-if
           if M = 8 or M = 7 and A = "abd"   display "05 KO" else display "05 OK" end-if
           if (M = 8 or M = 7) and A = "abc" display "06 OK" else display "06 KO" end-if
           if M = 6 or 7 or 8                display "07 OK" else display "07 KO" end-if
           if M > 1 and not < 5              display "08 OK" else display "08 KO" end-if
           if M > 1 and < 5                  display "09 KO" else display "09 OK" end-if
           if A = "xyz" or "abc"             display "10 OK" else display "10 KO" end-if
           stop run.
