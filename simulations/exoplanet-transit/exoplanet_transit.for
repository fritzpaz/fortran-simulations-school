! CMS 495 Final Exam Question 1 v2
! Fritz Stapfer Paz
! Dr. Fuse
! May 3, 2021
!
! This program outputs the brightness of an M2 star, and simulates the transit of a planet around it.
! See readme.txt for explanation on difference between Question 1 and Question 1 v2.
!
!=======================================================================
      ! CREATING PLANET DATA STRUCTURE
      MODULE PLANETS                                                    ! Planets Module

        ! DEFINE THE PLANET TYPE
        TYPE PLANET
            CHARACTER(20)   :: name                                     ! planet name
            REAL(8)         :: dist                                     ! distance from sun
            REAL(8)         :: ecc                                      ! planet's eccentricity
            REAL(8)         :: period                                   ! planet's period
            REAL(8)         :: x, y                                     ! planet's position
            REAL(8)         :: r                                        ! planet's radius
        END TYPE PLANET       
        
        ! DEFINE THE STAR TYPE
        TYPE STAR
            REAL(8)         :: avgLum                                   ! average luminosity
            REAL(8)         :: flicker                                  ! amount the star flickers
            REAL(8)         :: lum                                      ! current luminosity
            REAL(8)         :: totalLum                                 ! total luminosity
            REAL(8)         :: lpa                                      ! luminosity per area
            REAL(8)         :: area                                     ! star's area
            REAL(8)         :: intArea                                  ! intersectionArea
            REAL(8)         :: x, y                                     ! star's position
            REAL(8)         :: r                                        ! star's radius
        END TYPE STAR
      END

!=======================================================================
      ! MAIN PROGRAM
      PROGRAM PlanetTransit
        ! IMPORT PLANET MODULE
        USE PLANETS                                                     ! import planets module

        ! DECLARE VARIABLES
        INTEGER                     :: a, i, j, k
        CHARACTER(4)                :: exit
        REAL(8)                     :: inter, d, tinter
        TYPE(STAR)                  :: s
        TYPE(PLANET), DIMENSION(5)  :: ps

        ! RANDOM INITIALIZATION
        INTEGER :: count
        CALL SYSTEM_CLOCK(count)
        CALL SRAND(count)

        ! OPEN OUTPUT FILE
        OPEN(unit = 1, file = 'transitP1.csv')
        OPEN(unit = 2, file = 'transitP2.csv')
        OPEN(unit = 3, file = 'transitP3.csv')
        OPEN(unit = 4, file = 'transitP4.csv')
        OPEN(unit = 5, file = 'transitP5.csv')

        ! INITIALIZE STAR
        CALL initStar(s)

        ! INITIALIZE PLANETS
        CALL initPlanets(ps)

        ! PRINT LUMINOSITY FOR ALL THE PLANETS
        DO i = 1, 5
            ! PRINT TO CONSOLE
            WRITE(*,*) ''
            WRITE(*,*) 'Planet      #', i                               ! console
            WRITE(*,*) 'Name:        ', ps(i)%name                      ! console
            WRITE(*,*) 'Exporting Data [...]'                           ! console

            ! PRINT DATA
            inter = (3.5 * ps(i)%period) / 100000                       ! calculate time interval

            WRITE(i,*) 'Planet Name:',',',ps(i)%name                    ! print header to file
            WRITE(i,*) ''                                               ! print header to file
            WRITE(i,*) 'TIME',',','Luminosity'                          ! print header to file
            DO j = 1, 100000                                            ! loop
                CALL getPosition(ps(i),inter*j)                         ! get planet's position
                IF (ps(i)%y.ge.y) THEN                                  ! if planet is in front of star
                    d = ABS(s%x - ps(i)%x)                              ! calculate distance
                    IF(d.le.(1.05*(s%r + ps(i)%r))) THEN                ! if planet is about to transit       
                        DO k = 1, 1000                                  ! 1000 times each cycle
                            CALL getIntersectionArea(s, ps(i))          !   get intersection area
                            CALL getStarLuminosity(s)                   !   get luminosity
                            tinter = inter*j + (inter*(k/1000))         !   get the sub interval
                            WRITE(i,*) tinter,',',s%totalLum            !   print data to file   
                        ENDDO
                    ELSE
                        CALL getIntersectionArea(s, ps(i))              !   get intersection area
                        CALL getStarLuminosity(s)                       !   get luminosity
                        WRITE(i,*) inter*j,',',s%totalLum               !   print data to file
                    ENDIF
                ELSE                                                    ! if planet is behind the star
                    s%intArea = 0                                       !   no intersection
                    CALL getStarLuminosity(s)                           !   get luminosity
                    WRITE(i,*) inter*j,',',s%totalLum                   !   print data to file
                ENDIF
            END DO
            WRITE(*,*) 'DATA EXPORTED'
        END DO
        CLOSE(unit = 1)
        CLOSE(unit = 2)
        CLOSE(unit = 3)
        CLOSE(unit = 4)
        CLOSE(unit = 5)

        WRITE(*,*) ''
        WRITE(*,*) '-------------------------------------------------'
        WRITE(*,*) 'Data Exported. Please see files'
        WRITE(*,*) ''
        WRITE(*,*) 'Program Shutting Down in 10s'
        CALL sleep(10)
      END

!=======================================================================
      ! INITIALIZE STAR
      ! star data: 
      SUBROUTINE initStar(s)
            ! DECLARE VARIABLES
            USE PLANETS
            TYPE(STAR) :: s
            ! INITIALIZE STAR
            s%avgLum = 0.0234
            s%flicker = s%avgLum * 0.01
            s%lum = s%avgLum
            s%totalLum = s%lum
            s%r = (0.469 * 6.597E5) / 1.496E8
            s%area = 3.1416 * (s%r**2)
            s%lpa = s%lum / s%area
            s%intArea = 0
            s%x = 0
            s%y = 0
      END SUBROUTINE

!=======================================================================
      ! INITIALIZE PLANETS
      SUBROUTINE initPlanets(ps)
            USE PLANETS
            TYPE(PlANET), DIMENSION(5) :: ps

            ! Mercury
            ps(1)%name = 'Mercury'
            ps(1)%dist = 1.0
            ps(1)%ecc = 0
            ps(1)%r = 2439.7 / 1.496E8
            CALL getPeriod(ps(1))

            ! Earth
            ps(2)%name = 'Earth'
            ps(2)%dist = 1
            ps(2)%ecc = 0
            ps(2)%r = 6378.1 / 1.496E8
            CALL getPeriod(ps(2))

            ! Jupiter
            ps(3)%name = 'Jupiter'
            ps(3)%dist = 1.0
            ps(3)%ecc = 0
            ps(3)%r = 71492.0 / 1.496E8
            CALL getPeriod(ps(3))

            ! Earth
            ps(4)%name = 'Super Earth (2x)'
            ps(4)%dist = 1.0
            ps(4)%ecc = 0
            ps(4)%r = (6378.1 * 2.0) / 1.496E8
            CALL getPeriod(ps(4))

            ! Jupiter
            ps(5)%name = 'Mini Jupiter (0.5x)'
            ps(5)%dist = 1.0
            ps(5)%ecc = 0
            ps(5)%r = 71492.0 / (2.0 * 1.496E8)
            CALL getPeriod(ps(5))
      END SUBROUTINE
  
!=======================================================================
      ! FIND A PLANETS PERIOD USING p^2 = a^3
      ! WHERE p = period AND a = distance
      SUBROUTINE getPeriod(p)
         ! DECLARE VARIABLES
         USE PLANETS                                                    ! import planets module
         TYPE(PLANET) :: p                                              ! define planet

         ! CALCULATE PERIOD
         p%period = SQRT(((p%dist)**3))                                 ! calculate period in earth years
      END
      
!=======================================================================
      ! GET THE INTERSECTION AREA
      ! MATH FROM https://diego.assencio.com/?index=8d6ca3d82151bad815f78addf9b5c1c6
      SUBROUTINE getIntersectionArea(s, p)
        ! DECLARE VARIABLES
        USE PLANETS                                                     ! import planets module
        TYPE(STAR)      :: s                                            ! star
        TYPE(PLANET)    :: p                                            ! planet
        REAL(8)        :: d, d1, d2, b1, b2                            ! variables

        ! CALCULATE INTERSECTION
        d = ABS(s%x - p%x)                                              ! calculate distance
        IF(d.ge.(s%r + p%r)) THEN                                       ! if planet is not in front of star
            s%intArea = 0                                               !   intersection = 0
        ELSE IF(d.le.(s%r - p%r)) THEN                                  ! if planet is fully inside of star
            s%intArea = (3.1416 * (p%r**2))                             !   intersection = planet's area
        ELSE                                                            ! if planet is on the edges
            d1 = (s%r**2 - p%r**2 + d**2)/(2*d)                         !   math from link above
            d2 = d - d1                                                 !   math from link above
            b1 = (s%r**2 * acos(d1/s%r) - (d1*SQRT((s%r**2)-(d1**2))))  !   math from link above
            b2 = (p%r**2 * acos(d2/p%r) - (d2*SQRT((p%r**2)-(d2**2))))  !   math from link above
            s%intArea = b1 + b2                                         !   intersection area
        END IF
      END SUBROUTINE

!=======================================================================
      ! GET THE STAR'S LUMINOSITY
      SUBROUTINE getStarLuminosity(s)
        ! DECLARE VARIABLES
        USE PLANETS                                                     ! import planets module
        TYPE(STAR) :: s                                                 ! star
        REAL(8) :: f, sa                                               ! variables
        INTEGER :: sign                                                 ! random sign

        ! GET BASE LUMINOSITY (without planet)
        IF (rand().gt.0.5) THEN                                         ! get random negative or positive sign
            sign = 1                                                    ! positive
        ELSE
            sign = -1                                                   ! negative
        ENDIF

        f = s%flicker * 0.001 * rand() * sign                           ! get random flicker variation
        IF (s%lum.gt.(s%avgLum - s%flicker).and.                        ! make sure that the flicker
     &      s%lum.lt.(s%avgLum + s%flicker)) THEN                       ! variation is within
                s%lum = s%lum + f                                       ! flicker bounds
        ELSE IF (s%lum.le.(s%avgLum - s%flicker)) THEN
            s%lum = s%lum + ABS(f)
        ELSE IF (s%lum.ge.(s%avgLum + s%flicker)) THEN
            s%lum = s%lum - ABS(f)
        END IF

        ! CALCULATE LUMINOSITY WITH PLANET
        s%lpa = s%lum/s%area;                                           ! calculate luminosity per area
        sa = s%area - s%intArea;                                        ! calculate visible area
        s%totalLum = sa * s%lpa;                                        ! calculate total luminosity
      END SUBROUTINE


      ! GET PLANET'S POSITION
      SUBROUTINE getPosition(p, time)
         ! DECLARE VARIABLES
         USE PLANETS                                                    ! import planets module
         TYPE(PLANET) :: p                                              ! define planet
         REAL(8) :: time                                               ! define timepoint
         REAL(8) :: pc                                                 ! define pc (proportionality constant)

         ! CALCULATE POSITION
         pc = (2 * 3.1416) / p%period                                   ! calculate proportionality constant
         e = p%ecc * p%dist                                             ! eccentricity constant
         p%x = (p%dist + e) * COS(pc * (time))                          ! x-position in relation to central body as function of time adjusted for eccentricity
         p%y = p%dist * SIN(pc * (time))                                ! y-position in relation to central body as function of time
      END SUBROUTINE