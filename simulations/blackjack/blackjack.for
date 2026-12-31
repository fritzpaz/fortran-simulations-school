*************************************************************************
* This program simulates blackjack
* Written by: F. Stapfer Paz
* CMS 495 - Dr. Fuse
* February 5rd, 2021
*************************************************************************

       MODULE CARDS                                                          ! Cards Module
*------------------------------------------------------------------------
              ! define the card data structure
              TYPE CARD
                     INTEGER :: suit
                     INTEGER :: rank
              END TYPE CARD
       END
*------------------------------------------------------------------------
*------------------------------------------------------------------------

       PROGRAM BlackJack                                                     ! Main Program
*------------------------------------------------------------------------
       ! import the card data structure
       USE CARDS

       ! create deck of card
       TYPE(CARD), DIMENSION (52) :: deck
       TYPE(CARD) :: c
       INTEGER :: dealt = 0

       ! create hands (we are using 5 Card Charlie rule)
       TYPE(CARD), DIMENSION (5) :: pHand, dHand
       INTEGER :: pScore = 0, dScore = 0
       INTEGER :: pSoft = 0, dSoft = 0
       INTEGER :: pWins = 0, rounds = 0

       ! declare variables
       INTEGER :: suit, rank
       CHARACTER chr

       ! random initialization
       INTEGER :: count
       CALL SYSTEM_CLOCK(count)
       CALL SRAND(count)
       
       ! print start
       CALL sleep(1)
       WRITE(*,*) ''
       WRITE(*,*) 'Welcome to BlackJack!'
       WRITE(*,*) ''
       CALL sleep(1)
       
       ! populate deck of cards (sorted)
       DO i = 1, 4
              DO j = 1, 13
                     deck((i-1)*13 + j)%suit = i
                     deck((i-1)*13 + j)%rank = j
              ENDDO
       ENDDO

       ! reset game each round
10     DO i = 1, 5
              pHand(i)%suit = -1
              pHand(i)%rank = -1
              dHand(i)%suit = -1
              dHand(i)%rank = -1
       ENDDO
       pScore = 0
       dScore = 0
       pSoft = 0
       dSoft = 0

       WRITE(*,*) '===================================================='
       WRITE(*,*) 'Round', rounds + 1
       WRITE(*,*) '===================================================='
       WRITE(*,*) ''
       CALL sleep(1)
       WRITE(*,*) 'Shuffling deck...'
       CALL shuffle(deck, dealt)
       CALL sleep(1)
       WRITE(*,*) 'Dealing cards...'
       WRITE(*,*) ''
       CALL sleep(1)

       ! deal two cards two the player, and two cards to the dealer
       CALL deal(deck, c, dealt)
       pHand(1) = c
       CALL deal(deck, c, dealt)
       dHand(1) = c
       CALL deal(deck, c, dealt)
       pHand(2) = c
       CALL deal(deck, c, dealt)
       dHand(2) = c
       
       ! print your hand
11     CALL sleep(1)
       WRITE(*,*) 'Your hand:'
       DO i = 1, 5
              IF(pHand(i)%rank .ne. -1) THEN
                     CALL printCard(pHand(i))
              ENDIF
       ENDDO
       CALL scoreHand(pHand, pScore, pSoft)
       WRITE(*,*) 'Score:', pScore
       WRITE(*,*) ''
       CALL sleep(1)

       ! print dealer's 1st card (2nd one is hidden)
       WRITE(*,*) 'Dealer''s card:'
       CALL printCard(dHand(1))
       WRITE(*,*) ''

       ! check if player is done
       IF(pHand(5)%rank .eq. -1) THEN
              IF(pScore .lt. 21) THEN
                     ! print prompt
111                  CALL sleep(1)
                     WRITE(*,*) 'What will you do?'
                     WRITE(*,*) '"1" HIT'
                     WRITE(*,*) '"2" STAY'

                     ! get input
                     READ(*,*) chr
                     
                     ! HIT
                     IF(chr .eq. '1') THEN
                            DO i = 1, 5
                                   IF(pHand(i)%rank .eq. -1) THEN
                                          CALL deal(deck, c, dealt)
                                          pHand(i) = c
                                          GOTO 11
                                   ENDIF
                            ENDDO
                     ELSE IF(chr .eq. '2') THEN
                            GOTO 12
                     ELSE
                            WRITE(*,*) 'ERR: Input Invalid'
                            GOTO 111
                     ENDIF
              ELSE IF(pScore .eq. 21) THEN
                     GOTO 12
              ELSE IF(pScore .gt. 21) THEN
                     WRITE(*,*) 'You bust!'
                     rounds = rounds + 1
                     GOTO 99
              ENDIF
       ELSE
              ! 5 Card Charlie beats the dealer's 21
              WRITE(*,*) 'You win, 5 Card Charlie!'
              pWins = pWins + 1
              rounds = rounds + 1
              GOTO 99
       ENDIF

       ! check the dealer's score and see who won
12     CALL sleep(1)
       WRITE(*,*) 'Your hand:'
       DO i = 1, 5
              IF(pHand(i)%rank .ne. -1) THEN
                     CALL printCard(pHand(i))
              ENDIF
       ENDDO
       CALL scoreHand(pHand, pScore, pSoft)
       WRITE(*,*) 'Score:', pScore
       WRITE(*,*) ''
       CALL sleep(1)

       ! print dealer's hand
13     call sleep(1)
       WRITE(*,*) 'Dealer''s hand:'
       DO i = 1, 5
              IF(dHand(i)%rank .ne. -1) THEN
                     CALL printCard(dHand(i))
              ENDIF
       ENDDO
       CALL scoreHand(dHand, dScore, dSoft)
       WRITE(*,*) 'Score:', dScore
       WRITE(*,*) ''
       CALL sleep(1)

       ! dealer decision
       IF(dScore .le. 16) THEN
              WRITE(*,*) 'The Dealer hits'
              DO i = 1, 5
                     IF(dHand(i)%rank .eq. -1) THEN
                            CALL deal(deck, c, dealt)
                            dHand(i) = c
                            GOTO 13
                     ENDIF
              ENDDO
       ELSE
              WRITE(*,*) 'The Dealer stays'
       ENDIF

       ! print final scores
       CALL sleep(1)       
       IF(dScore .gt. 21) THEN
              WRITE(*,*) 'The Dealer bust!'
              WRITE(*,*) 'You win this round.'
              pWins = pWins + 1
              rounds = rounds + 1
              GOTO 99
       ELSE
              WRITE(*,*) 'Final scores:'
              WRITE(*,*) 'Player: ', pScore
              WRITE(*,*) 'Dealer: ', dScore
              WRITE(*,*) ''
              CALL sleep(1)
              IF(pScore .gt. dScore) THEN
                     WRITE(*,*) 'You beat the dealer!'
                     pWins = pWins + 1
                     rounds = rounds + 1
                     GOTO 99
              ELSE IF(dScore .gt. pScore) THEN
                     WRITE(*,*) 'The dealer beat you!'
                     rounds = rounds + 1
                     GOTO 99
              ELSE 
                     WRITE(*,*) 'You tied! Play this round again!'
                     GOTO 99
              ENDIF
       ENDIF


       ! round over
99     WRITE(*,*) ''
       WRITE(*,*) '===================================================='
       WRITE(*,*) 'Rounds: ', rounds
       WRITE(*,*) 'Wins: ', pWins
       WRITE(*,*) ''
       CALL sleep(1)
       IF(rounds .lt. 100) THEN
              WRITE(*,*) 'Do you wish to play another round?'
              WRITE(*,*) '"1" Yes'
              WRITE(*,*) '"2" No'
              CALL sleep(1)
       
              READ(*,*) chr
              IF(chr .eq. '1') THEN
                     GOTO 10
              ELSE IF(chr .eq. '2') THEN
                     GOTO 100
              ELSE
                     GOTO 99
              ENDIF
       ELSE
              WRITE(*,*) 'GAME OVER: Maximum Number of Rounds Reached'
              GOTO 100
       ENDIF
       
       ! end the program
100    CALL sleep(1)
       WRITE(*,*) 'Press any key to terminate the program.'
       READ(*,*) chr

       STOP
       END
*------------------------------------------------------------------------
*------------------------------------------------------------------------

       SUBROUTINE deal (deck, c, dealt)                                     ! Function to deal a card c
*------------------------------------------------------------------------
       ! import the card data structure
       USE CARDS

       ! declare and initialize variables
       TYPE(CARD), DIMENSION(52) :: deck
       TYPE(CARD) :: c
       INTEGER :: randCard, dealt
       CHARACTER chr

       ! if deck is empty
       IF(dealt .eq. 52) THEN
              WRITE(*,*) ''
              WRITE(*,*) '========================================='
     &                   //'==========='
              WRITE(*,*) 'You ran out of cards.'
              WRITE(*,*) 'I can deal another 52 cards, or end the game.'
              WRITE(*,*) ''
              WRITE(*,*) 'What do you want to do?'
              WRITE(*,*) '"1" Keep Playing'
              WRITE(*,*) '"2" End the Game'
              WRITE(*,*) ''

              READ(*,*) chr
              IF(chr .eq. '1') THEN
                     WRITE(*,*) ''
                     CALL sleep(1)
                     WRITE(*,*) 'Shuffling cards...'
                     WRITE(*,*) ''
                     dealt = 0
                     DO j = 1, 4
                            DO k = 1, 13
                                   deck((j-1)*13 + k)%suit = j
                                   deck((j-1)*13 + k)%rank = k
                            ENDDO
                     ENDDO
                     dealt = 0
              ELSE
                     CALL sleep(1)
                     WRITE(*,*) 'Press any key to terminate the' 
     &                          //' program.'
                     READ(*,*) chr
              ENDIF
       ENDIF

       ! get a random card that hasn't been dealt before
       randCard = (rand() * (52 - dealt)) + 1
       c = deck(randCard)
       
       DO i = randCard, (52 - dealt - 1)
              deck(i) = deck(i + 1)
       ENDDO
       deck(52-dealt)%suit = -1
       deck(52-dealt)%rank = -1

       dealt = dealt + 1

       END
*------------------------------------------------------------------------


       SUBROUTINE shuffle (deck, dealt)                                     ! Function to shuffle deck
*------------------------------------------------------------------------
       ! import the card data structure
       USE CARDS

       ! declare and initialize variables
       TYPE(CARD), DIMENSION(52) :: deck, newdeck
       TYPE(CARD) :: c
       INTEGER :: randCard, dealt, tdealt

       ! store dealt
       tdealt = dealt

       ! setup newdeck to allow for empty cards by default
       DO i = 1, 52
              newdeck(i)%rank = -1
              newdeck(i)%suit = -1
       ENDDO

       ! shuffle cards
       DO i = 1, 52 - dealt
              CALL deal(deck, c, dealt)

              newdeck(i) = c
       ENDDO

       ! update variables for return
       deck = newdeck
       dealt = tdealt
       END
*------------------------------------------------------------------------
       

       SUBROUTINE scoreHand (hand, score, soft)                              ! Function to get hand score
*------------------------------------------------------------------------
       ! import the card data structure
       USE CARDS

       ! declare and initialize variables
       TYPE(CARD), DIMENSION(5) :: hand     
       INTEGER :: score, soft

       score = 0
       ! loop through hand
       DO i = 1, 5
              IF(hand(i)%rank .ne. -1) THEN
                     ! get score
                     SELECT CASE (hand(i)%rank)
                     CASE(2:10)
                            score = score + hand(i)%rank
                     CASE(1)
                            score = score + 11
                            ! number of aces
                            soft = soft + 1
                     CASE(11)
                            score = score + 10
                     CASE(12)
                            score = score + 10
                     CASE(13)
                            score = score + 10
                     END SELECT

                     ! make sure aces don't make you go over 21
                     IF((soft .gt. 0) .and. (score .gt. 21)) THEN
                            DO j = 1, soft
                                   IF(score - 10 .le. 21) THEN
                                          score = score - 10
                                          soft = soft - 1
                                   ENDIF
                            ENDDO
                     ENDIF
              ENDIF
       ENDDO

       END
*------------------------------------------------------------------------


       SUBROUTINE printCard (c)                                             ! Function to print a card c
*------------------------------------------------------------------------
       ! import the card data structure
       USE CARDS

       ! declare and initialize variables
       TYPE(CARD) :: c       

       ! declare strings
       CHARACTER(len = 8) :: s
       CHARACTER(len = 5) :: r
              
       ! get suit
       SELECT CASE (c%suit)
              CASE (1)
                     s = 'HEARTS'
              CASE (2)
                     s = 'SPADES'
              CASE (3)
                     s = 'DIAMONDS'
              CASE (4)
                     s = 'CLUBS'
              CASE (-1)
                     s = 'CARD'
       END SELECT

       ! get rank
       SELECT CASE (c%rank)
              CASE(2:9)
                     r = '    '//char(c%rank + 48)
              CASE(10)
                     r = '   10'
              CASE(1)
                     r = '  ACE'
              CASE(11)
                     r = ' JACK'
              CASE(12)
                     r = 'QUEEN'
              CASE(13)
                     r = ' KING'
              CASE(-1)
                     r = 'EMPTY'
       END SELECT
       
       !print card
       WRITE(*,*) r//' of '// s

       END
*------------------------------------------------------------------------
