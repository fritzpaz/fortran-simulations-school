*************************************************************************
* This program simulates midnight
* Written by: F. Stapfer Paz
* CMS 495 - Dr. Fuse
* February 5rd, 2021
*************************************************************************

       PROGRAM Midnight                                                      ! Main Program
*------------------------------------------------------------------------
       ! declaring variables
       INTEGER :: count, amountToBank, die                           
       INTEGER :: player1Done = 0, player2Done = 0
       INTEGER :: player1score, player2score, dice, diceBanked = 0
       CHARACTER char
       ! declaring arrays and initializing them
       INTEGER, DIMENSION (6) :: roll, bank , pick
       DATA bank /6 * 0.0/, pick /6 * 0.0/

       ! random initialization
       CALL SYSTEM_CLOCK(count)
       CALL SRAND(count)

       ! start
       WRITE(*,*) ''
       WRITE(*,*) 'Welcome to Midnight!'
       WRITE(*,*) '--------------------'
       WRITE(*,*) ''
       CALL sleep(1)

       ! player-select/game over logic
1      IF(player1Done .eq. 0) THEN
              ! player 1's turn
              WRITE(*,*) 'Player 1''s turn to play'
              CALL sleep(1)
       ELSE IF(player2Done .eq. 0) THEN
              ! player 2's turn
              CALL sleep(2)
              WRITE(*,*) ''
              WRITE(*,*) 'Player 2''s turn to play'
              CALL sleep(1)
       ELSE 
              ! show winner
              WRITE(*,*) 'Calculating scores...'
              CALL sleep(1)
              WRITE(*,*) '...'
              CALL sleep(1)
              WRITE(*,*) ''
              WRITE(*,*) 'Player 1 Score: ', player1score
              CALL sleep(1)
              WRITE(*,*) 'Player 2 Score: ', player2score
              WRITE(*,*) ''
              CALL sleep(1)
              ! if player 1 won
              IF(player1score .gt. player2score) THEN
                     ! if player 2 got dq-ed
                     IF(player2score .eq. -1) THEN
                            WRITE(*,*) 'Player 2 doesn''t have a 1 & 4.'
                     ENDIF
                     WRITE(*,*) 'Player 1 Wins!'
              ! if player 2 won
              ELSE IF(player2score .gt. player1score) THEN
                     ! if player 1 got dq-ed
                     IF(player1score .eq. -1) THEN
                            WRITE(*,*) 'Player 1 doesn''t have a 1 & 4.'
                     ENDIF
                     WRITE(*,*) 'Player 2 Wins!'
              ! if it was a tie
              ELSE
                     WRITE(*,*) 'IT''S A TIE!'
                     ! if both players got dq-ed
                     IF(player1score .eq. -1) THEN
                          WRITE(*,*) 'Both Players don''t have a 1 & 4.'
                     ENDIF
              ENDIF
              ! end the program
              CALL sleep(1)
              WRITE(*,*) 'Press any key to terminate the program.'
              READ(*,*) char
              STOP
       ENDIF
       
       ! roll the dice
20     WRITE(*,*) 'Rolling', (6 - diceBanked), 'dice'
       WRITE(*,*) '[...]'
       CALL sleep( 1 )
       
       ! get value of each roll
       DO i = 1, (6 - diceBanked)
              ! random value 1 to 6
              x = rand()
              roll(i) = int(x * 6 + 1)
              WRITE(*,*) 'Die #', i, ': ', int(x * 6 + 1)
              call sleep (1)
       ENDDO

       ! bank dice
21     WRITE(*,*) 'How many dice do you wish to bank?'
       Read(*,*) amountToBank
       ! make sure player banks at least 1 dice
       IF(amountToBank .lt. 1) THEN
              WRITE(*,*) 'ERR: MUST BANK AT LEAST 1 DIE'
              GOTO 21
       ! and no more than the remaining dice dice
       ELSE IF(amountToBank .gt. 6) THEN
              WRITE(*,*) 'ERR: THERE ARE ONLY 6 DICE'
              GOTO 21
       ENDIF


       ! get player's banking input
       DO i = 1, amountToBank
22            WRITE(*,*) 'What dice # do you want to bank?'
              READ(*,*) dice

              ! check if chosen die is valid
              IF((dice .lt. 1).or.(dice .gt. (6 - diceBanked))) THEN
                     WRITE(*,*) 'ERR: INVALID DICE NUMBER'
                     GOTO 22
              ENDIF

              ! can't pick the same dice twice in the same roll
              DO k = 1, (6 - diceBanked)
                     IF(pick(k) .eq. dice) THEN
                            WRITE(*,*) 'ERR: DIE ALREADY PICKED'
                            GOTO 22
                     ENDIF
              ENDDO

              ! if dice is new, store it in picks
              pick(i) = dice

              ! store dice in bank
              DO j = 1, 6
                     IF(bank(j) .eq. 0) THEN
                            bank(j) = roll(dice)
                            EXIT
                     ENDIF
              ENDDO
              IF(bank(6) .ne. 0) THEN
                     EXIT
              ENDIF
       ENDDO

       ! reset pick
       DO k = 1, 6
              pick(k) = 0
       ENDDO 

       ! check if player's turns/game is over
       IF(bank(6) .ne. 0) THEN
              CALL sleep(1)
              WRITE(*,*) 'Your bank is full.'
              ! if it is player 1's turn go to player 2
              IF(player1Done .eq. 0) THEN
                     ! calculate player 1's score
                     player1Done = 1
                     CALL score(bank, rScore)
                     player1score = rScore

                     ! reset the bank
                     DO i = 1, 6
                            bank(i) = 0
                            diceBanked = 0
                     ENDDO

                     ! end of player 1's turn text
                     CALL sleep(1)
                     WRITE(*,*) ''
                     WRITE(*,*) '======================================'
                     WRITE(*,*) 'Player 1''s turn is over.'
                     GOTO 1
              ! if it is player 2's turn end the game
              ELSE IF(player2Done .eq. 0) THEN
                     ! calculate player 2's score
                     player2Done = 1
                     CALL score(bank, rScore)
                     player2score = rScore
                     
                     ! reset the bank
                     DO i = 1, 6
                            bank(i) = 0
                            diceBanked = 0
                     ENDDO

                     ! end of player 2's turn text
                     CALL sleep(1)
                     WRITE(*,*) ''
                     WRITE(*,*) '======================================'
                     WRITE(*,*) 'Player 2''s turn is over.'
                     GOTO 1
              ENDIF
       ENDIF
       
       ! roll dice again if turn/game isn't over and update banked dice
       diceBanked = diceBanked + amountToBank
       WRITE(*,*) 'BANK:', bank
       GOTO 20     

       STOP
       END
*------------------------------------------------------------------------
*------------------------------------------------------------------------

       SUBROUTINE score(bank, rScore)                                        ! subroutine to calculate score
*------------------------------------------------------------------------
       ! declare and initialize variables
       INTEGER, DIMENSION(6) :: bank 
       rScore = -5
       ! 'booleans' to check if players have 1 and 4 dice
       has1 = 0                                  
       has4 = 0
       ! loop through bank to look for 1 and 4
       DO i = 1, 6
              ! make boolean true if dice is in bank
              IF(bank(i) .eq. 1) THEN
                     has1 = 1
              ELSE IF(bank(i) .eq. 4) THEN
                     has4 = 1
              ENDIF
       ENDDO   
       ! if player has the dice numbered 1 and 4  
       IF((has1 .ne. 0) .and. (has4 .ne. 0)) THEN
              ! add up scores (without counting the 1 and 4 dice)  
              DO i = 1, 6
                     rScore = rScore + bank(i)
              ENDDO
       ! if player doesn't disqualify him.
       ELSE
              rScore = 0
       ENDIF

       END
*------------------------------------------------------------------------


