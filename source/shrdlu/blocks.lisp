;the rest of BLOCKS. TC-CLEARTOP, TC-GET-RID-OF, TC-GRASP, TC-PUT and TC-PUTON follow
;figure 55, with the memory (section 3.4.5) added in the style of appendix C.
;The others are reconstructed from figure 56 and sections 3.4.2 - 3.4.5.
(DEFTHEOREM TC-CLEARTOP
  (THCONSE (X Y (WHY (EV)) EV) (#CLEARTOP $?X)
           (MEMORY)
      GO   (THCOND ((THGOAL (#SUPPORT $?X $_Y))
                    (THGOAL (#GET-RID-OF $?Y) (THUSE TC-GET-RID-OF))
                    (THGO GO))
                   ((THASSERT (#CLEARTOP $?X))
                    (MEMOREND (#CLEARTOP $?EV $?X))))))
(DEFTHEOREM TC-GET-RID-OF
  (THCONSE (X Y (WHY (EV)) EV) (#GET-RID-OF $?X)
           (MEMORY)
           (THOR (THAND (THGOAL (#GRASPING $?X))
                        (THGOAL (#UNGRASP) (THUSE TC-UNGRASP)))
                 (THGOAL (#PUTON $?X :TABLE) (THUSE TC-PUTON))
                 (THAND (THGOAL (#IS $_Y #BLOCK))
                        (THGOAL (#PUTON $?X $?Y) (THUSE TC-PUTON))))
           (MEMOREND (#GET-RID-OF $?EV $?X))))
(DEFTHEOREM TC-GRASP
  (THCONSE (X Y) (#GRASP $?X)
           (THGOAL (#MANIP $?X))
           (THCOND ((THGOAL (#GRASPING $?X)))
                   ((THCOND ((THGOAL (#GRASPING $_Y))
                             (THGOAL (#GET-RID-OF $?Y) (THUSE TC-GET-RID-OF)))
                            (T))
                    (THGOAL (#CLEARTOP $?X) (THUSE TC-CLEARTOP))
                    ;clearing the top may have left something else in the hand
                    (THCOND ((THGOAL (#GRASPING $_Y))
                             (THGOAL (#UNGRASP) (THUSE TC-UNGRASP)))
                            (T))
                    (THSETQ $_Y (TOPCENTER $?X))
                    (THGOAL (#MOVEHAND $?Y) (THUSE TC-MOVEHAND))
                    (THASSERT (#GRASPING $?X))
                    (PRIMITIVE (LIST (QUOTE GRASP) $?X))
                    (TOUCH $?X)))))
(DEFTHEOREM TC-PUT
  (THCONSE (X Y Z) (#PUT $?X $?Y)
           (CLEAR $?Y (SIZE $?X) $?X)
           (THGOAL (#GRASP $?X) (THUSE TC-GRASP))
           (CLEAR $?Y (SIZE $?X) $?X)
           (THSETQ $_Z (TCENT $?Y (SIZE $?X)))
           (THGOAL (#MOVEHAND $?Z) (THUSE TC-MOVEHAND))))
(DEFTHEOREM TC-PUTON
  (THCONSE (X Y Z (WHY (EV)) EV) (#PUTON $?X $?Y)
           (MEMORY)
           (NOT (EQ $?X $?Y))
           (THGOAL (#MANIP $?X))
           (THNOT (THGOAL (#IS $?Y #PYRAMID)))
           (THNOT (THGOAL (#ON $?Y $?X) (THUSE TC-ON)))
           (THGOAL (#FINDSPACE $?Y $E (SIZE $?X) $?X $_Z)
                   (THUSE TC-FINDSPACE TC-MAKESPACE))
           (THGOAL (#PUT $?X $?Z) (THUSE TC-PUT))
           (MEMOREND (#PUTON $?EV $?X $?Y))))
(DEFTHEOREM TC-PUTIN
  (THCONSE (X Y Z (WHY (EV)) EV) (#PUTIN $?X $?Y)
           (MEMORY)
           (NOT (EQ $?X $?Y))
           (THGOAL (#MANIP $?X))
           (THGOAL (#IS $?Y #BOX))
           (THGOAL (#FINDSPACE $?Y $E (SIZE $?X) $?X $_Z) (THUSE TC-FINDSPACE))
           (THGOAL (#PUT $?X $?Z) (THUSE TC-PUT))
           (MEMOREND (#PUTIN $?EV $?X $?Y))))
(DEFTHEOREM TC-FINDSPACE
  (THCONSE (SURF SIZE OBJ SPACE) (#FINDSPACE $?SURF $?SIZE $?OBJ $?SPACE)
           (THAMONG $?SPACE (SPACES $?SURF $?SIZE $?OBJ))))
;move the hand; what it holds moves along, and the facts about it are kept up to date
(DEFTHEOREM TC-MOVEHAND
  (THCONSE (X Y) (#MOVEHAND $?X)
           (THCOND ((THGOAL (#GRASPING $_Y))
                    (CLEAR (BOTTOM $?X $?Y) (SIZE $?Y) $?Y)
                    (THERASE (#AT $?Y ?) (THUSE TE-SUPP TE-CONTAIN))
                    (THASSERT (#AT $?Y $E (BOTTOM $?X $?Y)) (THUSE TA-SUPP TA-CONTAIN))
                    (RECORD $?Y (BOTTOM $?X $?Y)))
                   (T))
           (PRIMITIVE (LIST (QUOTE MOVETO) $?X))))
(DEFTHEOREM TC-RAISEHAND
  (THCONSE (X) (#RAISEHAND)
           (THSETQ $_X (RAISED))
           (THGOAL (#MOVEHAND $?X) (THUSE TC-MOVEHAND))))
(DEFTHEOREM TC-UNGRASP
  (THCONSE (X (WHY (EV)) EV) (#UNGRASP)
           (MEMORY)
           (THCOND ((THGOAL (#GRASPING $_X))
                    (THGOAL (#SUPPORT ? $?X))
                    (THERASE (#GRASPING $?X))
                    (PRIMITIVE (QUOTE (UNGRASP)))
                    (MEMOREND (#UNGRASP $?EV $?X)))
                   (T))))
(DEFTHEOREM TC-STACKUP
  (THCONSE (X Y (WHY (EV)) EV) (#STACKUP $?X)
           (MEMORY)
           (THVSETQ $_Y (SORTSIZE $?X))
           (STACKABLE $?Y)
           (THGOAL (#PUTON $E (CAR $?Y) :TABLE) (THUSE TC-PUTON))
           (THGOAL (#UNGRASP) (THUSE TC-UNGRASP))
      GO   (THCOND ((NULL (CDR $?Y))
                    (MEMOREND (#STACKUP $?EV $?X)))
                   (T
                    (THGOAL (#PUTON $E (CADR $?Y) $E (CAR $?Y)) (THUSE TC-PUTON))
                    (THGOAL (#UNGRASP) (THUSE TC-UNGRASP))
                    (THVSETQ $_Y (CDR $?Y))
                    (THGO GO)))))
;what a change of place brings about
(DEFTHEOREM TE-SUPP
  (THERASING (X Y) (#AT $?X ?)
             (THGOAL (#SUPPORT $_Y $?X))
             (THERASE (#SUPPORT $?Y $?X))
             (THCOND ((THGOAL (#SUPPORT $?Y ?)))
                     ((THGOAL (#MANIP $?Y)) (THASSERT (#CLEARTOP $?Y)))
                     (T))))
(DEFTHEOREM TA-SUPP
  (THANTE (X Y Z) (#AT $?X $?Y)
          (THVSETQ $_Z (SUPPORTER $?X))
          (THCOND ((NOT $?Z))
                  (T (THCOND ((THERASE (#CLEARTOP $?Z))) (T))
                     (THASSERT (#SUPPORT $?Z $?X))))))
;properties and relations that are not stored
(DEFTHEOREM TC-ASMUCH
  (THCONSE (MEASURE X Y) (#ASMUCH $?MEASURE $?X $?Y)
           (THVSETQ $_MEASURE (GET $?MEASURE (QUOTE MEASFN)))
           (NOTLESSP ($?MEASURE $?X) ($?MEASURE $?Y))))
(DEFTHEOREM TC-LOC
  (THCONSE (R X Y) (#LOC $?R $?X $?Y)
           (THAMONG $?X (PLACED))
           (THAMONG $?Y (PLACED))
           (LOCP $?R $?X $?Y TIME)))
(DEFTHEOREM TC-STACK
  (THCONSE (X) (#IS $?X #STACK) (THAMONG $?X (STACKS))))
(DEFTHEOREM TC-PART
  (THCONSE (X Y) (#PART $?Y $?X) (THASVAL $?X) (THAMONG $?Y (PARTS $?X))))
;the same with a time
(DEFTHEOREM TCT-SUPPORT
  (THCONSE (X Y TIME I P) (#SUPPORT $?X $?Y $?TIME)
           (THAMONG $?I (MOMENTS $?TIME))
           (THAMONG $?P (SUPPORTED $?I))
           (THAMONG $?X (LIST (CAR $?P)))
           (THAMONG $?Y (LIST (CADR $?P)))))
(DEFTHEOREM TCT-CONTAIN
  (THCONSE (X Y Z TIME) (#CONTAIN $?X $?Y $?TIME)
           (THGOAL (#IS $?X #BOX))
           (THGOAL (#ON $?Y $?X $?TIME) (THUSE TCT-ON))))
(DEFTHEOREM TCT-ON
  (THCONSE (X Y Z TIME) (#ON $?X $?Y $?TIME)
           (THOR (THGOAL (#SUPPORT $?Y $?X $?TIME) (THUSE TCT-SUPPORT))
                 (THAND (THASVAL $?X)
                        (THGOAL (#SUPPORT $_Z $?X $?TIME) (THUSE TCT-SUPPORT))
                        (THGOAL (#ON $?Z $?Y $?TIME) (THUSE TCT-ON))))))
(DEFTHEOREM TCT-LOC
  (THCONSE (R X Y TIME I) (#LOC $?R $?X $?Y $?TIME)
           (THAMONG $?I (MOMENTS $?TIME))
           (THAMONG $?X (PLACED))
           (THAMONG $?Y (PLACED))
           (LOCP $?R $?X $?Y $?I)))
;events
(DEFTHEOREM TCTE-TOUCH
  (THCONSE (X EV TIME) (#TOUCH $?EV $?X $?TIME)
           (THGOAL (#TOUCH $?EV $?X)) (TIMECHK $?EV $?TIME)))
(DEFTHEOREM TCTE-PUTON
  (THCONSE (X Y EV TIME) (#PUTON $?EV $?X $?Y $?TIME)
           (THGOAL (#PUTON $?EV $?X $?Y)) (TIMECHK $?EV $?TIME)))
(DEFTHEOREM TCTE-PUTIN
  (THCONSE (X Y EV TIME) (#PUTIN $?EV $?X $?Y $?TIME)
           (THGOAL (#PUTIN $?EV $?X $?Y)) (TIMECHK $?EV $?TIME)))
(DEFTHEOREM TCTE-CLEARTOP
  (THCONSE (X EV TIME) (#CLEARTOP $?EV $?X $?TIME)
           (THGOAL (#CLEARTOP $?EV $?X)) (TIMECHK $?EV $?TIME)))
(DEFTHEOREM TCTE-STACKUP
  (THCONSE (X EV TIME) (#STACKUP $?EV $?X $?TIME)
           (THGOAL (#STACKUP $?EV $?X)) (TIMECHK $?EV $?TIME)))
(DEFTHEOREM TCTE-DROP
  (THCONSE (X EV TIME) (#DROP $?EV $?X $?TIME)
           (THGOAL (#DROP $?EV $?X)) (TIMECHK $?EV $?TIME)))
(PUTPROP (QUOTE #SIZE) (QUOTE #SIZE) (QUOTE MEASFN))
(PUTPROP (QUOTE #HEIGHT) (QUOTE #HEIGHT) (QUOTE MEASFN))
(PUTPROP (QUOTE #WIDTH) (QUOTE #WIDTH) (QUOTE MEASFN))
(PUTPROP (QUOTE #LENGTH) (QUOTE #LENGTH) (QUOTE MEASFN))
(PUTPROP (QUOTE #THICKNESS) (QUOTE #THICKNESS) (QUOTE MEASFN))
