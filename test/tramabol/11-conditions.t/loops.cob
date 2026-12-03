       program-id. prog.
       data division.
       working-storage section.
       77 I             PIC 99    VALUE 0.
       77 J             PIC 99    VALUE 0.
          88 J-DONE     VALUE 3 THRU 99.
       procedure division.
           perform until I >= 5 or J-DONE
             add 1 to I
             add 1 to J
           end-perform
           display I " " J
           move 0 to J
           perform with test after until not I > 2 and not J-DONE
             subtract 1 from I
             add 1 to J
           end-perform
           display I " " J
           perform varying I from 1 by 1 until I > 9 or I = 4
             display I
           end-perform
           stop run.
