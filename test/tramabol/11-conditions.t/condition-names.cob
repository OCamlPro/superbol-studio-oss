       >>SOURCE FORMAT IS FREE
       program-id. prog.
       data division.
       working-storage section.
       01 C             PIC 99    VALUE 3.
          88 SMALL      VALUE 0 THRU 4.
          88 ODD        VALUE 1 3 5 7 9.
          88 SEVEN      VALUE 7.
       01 K             PIC X     VALUE "b".
          88 VOWEL      VALUES "a" "e" "i" "o" "u".
       procedure division.
           if SMALL             display "01 OK" else display "01 KO" end-if
           if ODD               display "02 OK" else display "02 KO" end-if
           if SEVEN             display "03 KO" else display "03 OK" end-if
           if VOWEL             display "04 KO" else display "04 OK" end-if
           if not SMALL and ODD display "05 KO" else display "05 OK" end-if
           move 7 to C
           if SMALL             display "06 KO" else display "06 OK" end-if
           if SEVEN and ODD     display "07 OK" else display "07 KO" end-if
           move "e" to K
           if VOWEL             display "08 OK" else display "08 KO" end-if
           stop run.
