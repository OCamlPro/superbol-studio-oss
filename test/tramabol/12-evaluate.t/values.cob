       program-id. prog.
       data division.
       working-storage section.
       77 I             PIC 99    VALUE 0.
       77 S             PIC X(3)  VALUE "abc".
       procedure division.
           perform varying I from 1 by 1 until I > 7
             evaluate I
               when 1
                 display I " one"
               when 2 when 3
                 display I " two or three"
               when 4 thru 5
                 display I " four to five"
               when not 7
                 display I " not seven"
               when other
                 display I " other"
             end-evaluate
           end-perform
           evaluate S
             when "xyz"       display "KO"
             when "abc"       display "abc"
           end-evaluate
           evaluate I + 1
             when 9           display "nine"
             when other       display "KO"
           end-evaluate
           evaluate I
             when < 5         display "KO"
             when > 5 and < 9 display "between"
           end-evaluate
           evaluate I
             when 0           display "KO"
           end-evaluate
           display "done"
           stop run.
