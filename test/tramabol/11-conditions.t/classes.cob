       >>SOURCE FORMAT IS FREE
       program-id. prog.
       data division.
       working-storage section.
       77 N             PIC S99   VALUE -5.
       77 P             PIC S99   VALUE 12.
       77 Z             PIC S99   VALUE 0.
       77 D             PIC X(3)  VALUE "123".
       77 U             PIC X(3)  VALUE "ABC".
       77 L             PIC X(3)  VALUE "abc".
       77 X             PIC X(3)  VALUE "a1c".
       procedure division.
           if N negative         display "01 OK" else display "01 KO" end-if
           if N positive         display "02 KO" else display "02 OK" end-if
           if P positive         display "03 OK" else display "03 KO" end-if
           if Z zero             display "04 OK" else display "04 KO" end-if
           if Z not zero         display "05 KO" else display "05 OK" end-if
           if P not negative     display "06 OK" else display "06 KO" end-if
           if D numeric          display "07 OK" else display "07 KO" end-if
           if X numeric          display "08 KO" else display "08 OK" end-if
           if U alphabetic       display "09 OK" else display "09 KO" end-if
           if X alphabetic       display "10 KO" else display "10 OK" end-if
           if U alphabetic-upper display "11 OK" else display "11 KO" end-if
           if L alphabetic-upper display "12 KO" else display "12 OK" end-if
           if L alphabetic-lower display "13 OK" else display "13 KO" end-if
           if N numeric          display "14 OK" else display "14 KO" end-if
           stop run.
