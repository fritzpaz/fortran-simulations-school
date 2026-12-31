! Code for Buffon's Needle
! Estimate PI by dropping toothpicks across an area with many tiles

       PROGRAM Toothpicks
       
              ! declare variables
              REAL :: x1, y1, x2, y2, length
              INTEGER :: boxSize, tileSize, numToothpicks, line
              REAL :: theta, pi, count1
       
              ! random initialization
              INTEGER :: count = 0
              CALL SYSTEM_CLOCK(count)
              CALL SRAND(60*count)
              count1 = 1                                        
       
              ! drop toothpicks                                         ! measurements simulate real-world system
 1            boxSize = 120                                             ! total area was 4x4 tiles on the floor
              tileSize = 30                                             ! tiles were 30x30cm
              length = 7                                                ! length of toothpick was 7cm
              
              ! get number of toothpicks
              WRITE(*,*) 'How many toothpicks should be dropped?'       ! prompt user
              READ(*,*) numToothpicks                                   ! get input

              ! main loop                               
              DO i = 1, numToothpicks                                   ! for each toothpick
                     theta = (90*rand())                                ! get random angle theta
                     theta = theta*(3.14/180)                           ! put theta in radians
                                          
                     x1 = (rand() * boxSize)                            ! starting position x 
                     y1 = (rand() * boxSize)                            ! starting position y
                     x2 = x1 + (length * cos(theta))                    ! find endpoint of toothpick in the x-axis
                     y2 = y1 + (length * sin(theta))                    ! find endpoint of toothpick in the y-axis

                     ! drop the toothpick
                     DO j = 1, (boxSize / (tileSize))                   ! for each line on our "grid"
                            line = j * 30
                            ! check if toothpick crosses a line in the x-axis                               
                            IF(((line.gt.x1).and.(line.lt.x2)).or.((line.lt.x1).and.(line.gt.x2))) THEN
                                   count1 = count1 + 1                  ! crosses a line in the x-axis
                            ENDIF
                            ! check if toothpick crosses a line in the y-axis
                            IF(((line.gt.y1).and.(line.lt.y2)).or.((line.lt.y1).and.(line.gt.y2))) THEN
                                   count1 = count1 + 1                  ! crosses a line in the y-axis
                            ENDIF
                     ENDDO
              ENDDO

              ! calculate pi
              pi = (4.0 * length) / (tileSize * (count1 / REAL(numToothpicks)))
              ! print pi
              WRITE(*,*) "count: ", count1, "|  ", "pi: ", pi

              ! wait for input to terminate
              READ(*,*) exit
              END PROGRAM Toothpicks