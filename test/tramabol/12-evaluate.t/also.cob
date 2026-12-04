       program-id. prog.
       data division.
       working-storage section.
       77 A             PIC 9     VALUE 0.
       77 B             PIC 9     VALUE 0.
       procedure division.
           perform varying A from 1 by 1 until A > 2
             after B from 1 by 1 until B > 2
               evaluate A also B also true
                 when 1 also 1 also any
                   display A B " one one"
                 when 1 also any also B > 1
                   display A B " one any"
                 when 2 also not 1 also true
                   display A B " two not one"
                 when other
                   display A B " other"
               end-evaluate
           end-perform
           stop run.
