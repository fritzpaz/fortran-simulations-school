!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! - This program models the orbits of planets (Venus to Neptune) in the Solar
! System, outputting each planet's x and y position (with the Sun's center
! being defined as a (0,0) point) for a user-defined number of temporally
! equivalently spaced datapoints over 3 complete planetary orbits around
! the Sun. The program will output the data as a comma-delimited
! file containing the orbital data of each planet organized as such:
! PLANET DATA
! TIMEPOINT (EARTH YEARS), X POSITION, Y POSITION
! T1                     , X1        , Y1
! T2                     , X2        , Y2
! ...
! TN                     , XN        , YN
!
! - Written by: Fritz and Christian
! - CMS 495 - Dr. Fuse
! - Apr. 2, 2021
! - planet information from : https://nssdc.gsfc.nasa.gov/
! - printing comma delimited files from: https://community.intel.com/t5/Intel-Fortran-Compiler/Is-it-possible-to-write-output-results-into-an-Excel-file/td-p/985374
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
      !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
      !! CREATING PLANET DATA STRUCTURE
      MODULE PLANETS                                                    ! - Planets Module

         !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
         !! DEFINE THE PLANET DATA STRUCTURE
         TYPE PLANET
            CHARACTER(8) :: name                                        ! - name of the planet
            REAL(8)      :: dist                                        ! - distance from Sun in Au, a
            REAL(8)      :: period                                      ! - period of the planet (time it takes,
                                                                        !   in earth years, to orbit Sun p^2=a^3)
            REAL(8)      :: x, y                                        ! - x and y position, relative to the Sun
                                                                        !  (0,0) at some time t
         END TYPE PLANET
      END

      !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
      !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
      !! PROGRAM
      PROGRAM PlanetFormation

         !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
         !! PROGRAM PREP WORK
         !! IMPORT PLANET DATA STRUCTURE
         USE PLANETS                                                    ! - import planets module
         TYPE(PLANET), DIMENSION(7) :: ss                               ! - create array of planets (solar system)

         !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
         !! VARIABLE DECLARATION
         INTEGER   :: pNum, datpoi, j, i                                ! - planetNumber, numberOfDatapoints, j looper

         !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
         !! OPEN FILE THAT WILL HOUSE OUTPUT
         OPEN(unit = 1, file = 'planetOrbits.csv')

         !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
         !! INITIALIZE THE SOLAR SYSTEM'S PLANET'S VALUES
         CALL Initsolar(ss)

         !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
         !! PROGRAM START
         !! WELCOME SCREEN
         WRITE(*,*) 'Welcome to the Planet Orbit Software.'
         WRITE(*,*) 'This program will model the orbit of a planet in'
         WRITE(*,*) 'the Solar System (Venus to Neptune) and output'
         WRITE(*,*) 'its (x,y) position (relative to the center of the'
         WRITE(*,*) 'Sun (0,0)) for a number (of your choosing) of'
         WRITE(*,*) 'equally spaced (temporally) datapoints over'
         WRITE(*,*) '3 complete planetary orbits around the Sun. This'
         WRITE(*,*) 'program will output the orbit position coordinates'
         WRITE(*,*) 'in a comma-delimited file "planetOrbits.csv" that'
         WRITE(*,*) 'can be opened in Excel to chart the planetary'
         WRITE(*,*) 'orbits on a grid. The file output will be'
         WRITE(*,*) 'organized as such:'
         WRITE(*,*) ''
         WRITE(*,*) 'PLANET DATA'
         WRITE(*,*) 'TIMEPOINT (EARTH YEARS), X POSITION, Y POSITION'
         WRITE(*,*) 'T1                     , X1        , Y1'
         WRITE(*,*) 'T2                     , X2        , Y2'
         WRITE(*,*) '                  ...                  '
         WRITE(*,*) 'TN                     , XN        , YN'
		 WRITE(*,*) '~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~'

         !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
         !! GET REQUESTED PLANET
21       WRITE(*,*) 'For what planet would you like orbital position'
         WRITE(*,*) 'data?'
         WRITE(*,*) '[0] ALL'
         WRITE(*,*) '[1] Venus'
         WRITE(*,*) '[2] Earth'
         WRITE(*,*) '[3] Mars'
         WRITE(*,*) '[4] Jupiter'
         WRITE(*,*) '[5] Saturn'
         WRITE(*,*) '[6] Uranus'
         WRITE(*,*) '[7] Neptune'

         READ(*,*) pNum                                                 ! - read planet number
         IF((pNum.LT.0).or.(pNum.GT.7)) THEN                            ! - check if input is within bounds
            WRITE(*,*) 'Input invalid.'                                 ! - if not in bounds ask for input again
            GOTO 21
         ENDIF

         !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
         !! GET NUMBER OF REQUESTED DATAPOINTS FROM USER
22       WRITE(*,*) 'How many position datapoints would you like for'
         WRITE(*,*) 'your selected planet(s)?'

         READ(*,*) datpoi                                               ! - ask user for num datapoints they want
         IF((datpoi.LT.4).or.(datpoi.GT.200)) THEN                      ! - check if input is within bounds
            WRITE(*,*) 'Input out of bounds (4-200).'                   ! - if not ask for input again
            GOTO 22
         ENDIF

         datpoi = datpoi - 1                                            ! - datpoi-1 to allow for t=0 output

         !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
         !! USER WANTS DATA FOR ALL THE PLANETS IN THE SS
         IF(pNum.eq.0) THEN
            DO i = 1, 7                                                 ! - for each planet i in solar systems array
               CALL printPlanetData(ss, i, datpoi)
            ENDDO

         !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
         !! USER WANTS DATA FOR ONE PLANET IN SS
         ELSE
            CALL printPlanetData(ss,pNum,datpoi)
         ENDIF

         !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
         !! PROGRAM IS COMPLETE
         WRITE(*,*) 'Calculations finished, please open'                ! terminate the program
         WRITE(*,*) 'planetOrbits.csv as a comma delimited file in'
         WRITE(*,*) 'Excel for your results.'
         CLOSE (UNIT=1)                                                 ! text file
       END

      !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
      !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
      !! SUBROUTINE PRINTPLANETDATA
      SUBROUTINE printPlanetData (ss, pNumS, datpoi)                    ! - prints planet data and position data

         !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
         !! VARIABLE AND FORMAT DECLARATION
         USE PLANETS                                                    ! - import planets module
         TYPE(PLANET), DIMENSION(7) ::  ss                              ! - declare solar system as an array of planets
         INTEGER                        pNumS, datpoi                   ! - planet number being queried, num datapoints needed

         REAL                           inter	                        ! - time interval between datapoints for a
                                                                        !   specific planet
999      FORMAT(A12, A12, A12)
998      FORMAT(F12.6, F12.6, F12.6)

         !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
         !! CALCULATE INTERVAL
         inter = (3.0 * ss(pNumS)%period) / datpoi                      ! - calculate time interval between each datapoint
                                                                        !   (= the time it takes for a planet to complete
                                                                        !   3 orbits divided by the number of datapoints 
                                                                        !   the user wanted)
         !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
         !! PRINT TO CONSOLE
         WRITE(*,*) '--------------------------------------------------'
         WRITE(*,*) 'Planet:', ss(pNumS)%name                           ! - print planet name
         WRITE(*,*) 'Period (Ear.yr):', ss(pNumS)%period                ! - print planet period
         WRITE(*,*) 'Distance from Sun (Au):',ss(pNumS)%dist            ! - print planet distance from Sun
         WRITE(*,*) 'Time between points (days):',inter*365.0           ! - print interval (based on data points)
         WRITE(*,999) 'Time (Ea.yr)', ' X (Au)', ' Y (Au)'              ! - print for table format

         !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
         !! PRINT TO FILE                                               ! - repeat print for console but print to
         WRITE(1,*) 'Planet,', ss(pNumS)%name                           !   file in a comma-delimited format instead
         WRITE(1,*) 'Period (Ear. yr),', ss(pNumS)%period
         WRITE(1,*) 'Distance from Sun (Au),', ss(pNumS)%dist
         WRITE(1,*) 'Time between points (days),', inter*365.0
         WRITE(1,*) 'Time (Ea.yr),X (Au),Y (Au)'

         DO j = 0, datpoi                                               ! - loop through to determine time t
            CALL getPosition(ss(pNumS),inter*j)                         ! - get position of the planet at time t (t = inter*j
            WRITE(*,998) inter*j, ss(pNumS)%x, ss(pNumS)%y              ! - print position of the planet at time t to console
            WRITE(1,*) inter*j,',', ss(pNumS)%x,',', ss(pNumS)%y        ! - write data to text file (comma-delimited)
         ENDDO

         !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
         !! PRINT CONSOLE AND FILE SPACING
         WRITE(*,*)'---------------------------------------------------'
         WRITE(1,*)''
         WRITE(1,*)''

       !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
       !! END SUBROUTINE
       END SUBROUTINE

       !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
       !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
       !! SUBROUTINE INITIALIZE SOLAR SYSTEM
       SUBROUTINE Initsolar(solarsystem)

          !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
          ! VARIABLE DECLARATION
          USE PLANETS                                                   ! import planets module
          TYPE(PLANET), DIMENSION(7) :: solarsystem                     ! declare solar system as an array of planets

          !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
          !! INITIALIZE PLANETS
          ! VENUS
          solarsystem(1)%name = 'VENUS'
          solarsystem(1)%dist = 0.72333199
          CALL getPeriod(solarsystem(1))

          !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
          ! EARTH
          solarsystem(2)%name = 'EARTH'
          solarsystem(2)%dist = 1.0
          CALL getPeriod(solarsystem(2))

          !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
          ! MARS
          solarsystem(3)%name = 'MARS'
          solarsystem(3)%dist = 1.52366231
          CALL getPeriod(solarsystem(3))

          !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
          ! JUPITER
          solarsystem(4)%name = 'JUPITER'
          solarsystem(4)%dist = 5.20336301
          CALL getPeriod(solarsystem(4))

          !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
          ! SATURN
          solarsystem(5)%name = 'SATURN'
          solarsystem(5)%dist = 9.53707032
          CALL getPeriod(solarsystem(5))

          !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
          ! URANUS
          solarsystem(6)%name = 'URANUS'
          solarsystem(6)%dist = 19.19126393
          CALL getPeriod(solarsystem(6))

          !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
          ! NEPTUNE
          solarsystem(7)%name = 'NEPTUNE'
          solarsystem(7)%dist = 30.06896348
          CALL getPeriod(solarsystem(7))

       !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
       !! END SUBROUTINE
       END SUBROUTINE

       !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
       !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
       !! SUBROUTINE TO FIND A PLANETS PERIOD USING (period) p^2 = (sun dist) a^3
       SUBROUTINE getPeriod(planit)

          !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
          !! VARIABLE DECLARATION
          USE PLANETS                                                   ! import planets module
          TYPE(PLANET) :: planit                                        ! define planet

          !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
          !! PERIOD CALCULATION
          planit%period = SQRT(((planit%dist)**3))                      ! calculate period in earth years

       !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
       !! END SUBROUTINE
       END

       !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
       !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
       !! SUBROUTINE TO GET PLANETARY POSITION
       SUBROUTINE getPosition(planit, time)

          !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
          !! VARIABLE DECLARATION
          USE PLANETS                                                   ! import planets module
          TYPE(PLANET) :: planit                                        ! define planet
          REAL :: time                                                  ! define timepoint
          REAL(8) :: pc                                                 ! define pc (proportionality constant)

          !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
          !! CALCULATE POSITION AT TIME T
          pc = (2 * 3.1416) / planit%period                             ! calculate proportionality constant
          planit%x = planit%dist * COS(pc * (time))                     ! x-position in relation to central body as function of time
          planit%y = planit%dist * SIN(pc * (time))                     ! y-position in relation to central body as function of time

       !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
       !! END SUBROUTINE
       END SUBROUTINE

       !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
       !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!