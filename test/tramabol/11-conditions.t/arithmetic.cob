       >>SOURCE FORMAT IS FREE
       program-id. prog.
       data division.
       working-storage section.
       77 A             PIC 99     VALUE 7.
       77 B             PIC S99V9  VALUE -2.5.
       77 C             PIC 9      VALUE 3.
       77 I             PIC 99.
       procedure division.
           if A + 1 = 8              display "01 OK" else display "01 KO" end-if
           if A - C * 2 = 1          display "02 OK" else display "02 KO" end-if
           if (A - C) * 2 = 8        display "03 OK" else display "03 KO" end-if
           if A / 2 = 3.5            display "04 OK" else display "04 KO" end-if
           if B * 2 = -5             display "05 OK" else display "05 KO" end-if
           if - B > 2                display "06 OK" else display "06 KO" end-if
           if A ** 2 = 49            display "07 OK" else display "07 KO" end-if
           if C ** -1 < 1            display "08 OK" else display "08 KO" end-if
           if A + B positive         display "09 OK" else display "09 KO" end-if
           if A - 7 zero             display "10 OK" else display "10 KO" end-if
           if A - 8 negative         display "11 OK" else display "11 KO" end-if
           if A + 1 > C and < 10     display "12 OK" else display "12 KO" end-if
           if A = C + 4              display "13 OK" else display "13 KO" end-if
           if A > 1 + 1 * 2 ** 2     display "14 OK" else display "14 KO" end-if
           if 2 * C - 1 not = A - 2  display "15 KO" else display "15 OK" end-if
           perform varying I from 1 by 1 until I * I > 10
             display I
           end-perform
           stop run.
