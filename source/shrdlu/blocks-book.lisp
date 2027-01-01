;appendix C: sample BLOCKS theorems
;verbatim, except for two misprints: the missing space in (#PICKUP $?EV $?X), and in
;TCTE-PICKUP the parentheses (THCONSE was closed after (THSUCCEED)). The remembered
;event now succeeds at once with THSUCCEED, and otherwise the rest of the body is tried.
(DEFTHEOREM TA-CONTAIN
            (THANTE (X Y Z)
                    (#AT $?X ?)
                    (THGOAL (#MANIP $?X))
                    (THGOAL (#SUPPORT $?Y $?X))
                    (THOR (THAND (THGOAL (#IS $?Y #BOX))
                                 (THVSETQ $_Z $?Y))
                          (THGOAL (#CONTAIN $?Z $?Y)))
                    (THASSERT (#CONTAIN $?Z $?X))))
(DEFTHEOREM TC-MAKESPACE
            (THCONSE (SURF SIZE OBJ SPACE X (WHY (EV)) EV)
                     (#FINDSPACE $?SURF $?SIZE $?OBJ $?SPACE)
                     (THNOT (THGOAL (#IS $?SURF #BOX)))
                     (MEMORY)
                     TAG
                     (THAND (THGOAL (#SUPPORT $?SURF $_X))
                            (THGOAL (#GET-RID-OF $?X)
                                    (THUSE TC-GET-RID-OF)))
                     (THOR (THGOAL (#FINDSPACE $?SURF
                                               $?SIZE
                                               $?OBJ
                                               $?SPACE)
                                   (THUSE TC-FINDSPACE))
                           (THGO TAG))
                     (MEMOREND (#MAKESPACE $?EV $?SURF))))
(DEFTHEOREM TC-MORE
            (THCONSE (MEASURE X Y)
                     (#MORE $?MEASURE $?X $?Y)
                     (THVSETQ $_MEASURE
                              (GET $?MEASURE (QUOTE MEASFN)))
                     (GREATERP ($?MEASURE $?X)
                               ($?MEASURE $?Y))))
(DEFTHEOREM TC-ON
            (THCONSE (X Y Z)
                     (#ON $?X $?Y)
                     (THOR (THGOAL (#SUPPORT $?Y $?X))
                           (THAND (THASVAL $?X)
                                  (THGOAL (#SUPPORT $_Z $?X))
                                  (THGOAL (#ON $?Z $?Y)
                                          (THUSE TC-ON))))))
(DEFTHEOREM TC-PICKUP
            (THCONSE (X (WHY (EV)) EV)
                     (#PICKUP $?X)
                     (MEMORY)
                     (THGOAL (#GRASP $?X) (THUSE TC-GRASP))
                     (THGOAL (#RAISEHAND)
                             (THNODB)
                             (THUSE TC-RAISEHAND))
                     (MEMOREND (#PICKUP $?EV $?X))))
(DEFTHEOREM TCT-PICKUP
            (THCONSE (X EV TIME)
                     (#PICKUP $?X $?TIME)
                     (THOR (THAND (THGOAL (#PICKUP $?EV $?X))
                                  (TIMECHK $?EV $?TIME))
                           (THGOAL (#PICKUP $?EV $?X $?TIME)
                                   (THUSE TCTE-PICKUP)))))
(DEFTHEOREM TCTE-PICKUP
            (THCONSE (X EV EVENT TIME)
                     (#PICKUP $?EV $?X $?TIME)
                     (THOR (THAND (THGOAL (#PICKUP $?EV $?X))
                                  (TIMECHK $?EV $?TIME)
                                  (THSUCCEED))
                           T)
            (THAMONG $?EVENT EVENTLIST)
            (MEMQ (GET $?EVENT (QUOTE TYPE))
                  (QUOTE (#PUTON #GET-RID-OF)))
            (TIMECHK $?EVENT $?TIME)
            (THOR (THGOAL (#PUTON $?EVENT $?X ?))
                  (THGOAL (#GET-RID-OF $?EVENT $?X)))
            (THVSETQ $_EV (MAKESYM (QUOTE E)))
            (AND (PUTPROP $?EV
                          (PUTPROP $?EV
                                   (GET $?EVENT (QUOTE END))
                                   (QUOTE START))
                          (QUOTE END))
                 (PUTPROP $?EV (QUOTE #PICKUP) (QUOTE TYPE))
                 (PUTPROP $?EV $?EVENT (QUOTE WHY))
                 (SETQ EVENTLIST (CONS $?EV EVENTLIST))
                 (THASSERT (#PICKUP $?EV $?X)))))
(DEFTHEOREM TE-CONTAIN (THERASING (X Y)
                                  (#AT $?X ?)
                                  (THGOAL (#CONTAIN $_Y $?X))
                                  (THERASE (#CONTAIN $?Y $?X))))
