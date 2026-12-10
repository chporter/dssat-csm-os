!=======================================================================
      MODULE IPCOHO_MOD
!=======================================================================
!     FileX / cultivar file parameters
      CHARACTER*1 PLME
      REAL PLTPOP, SDWTPL, WTFSD, WTPSD

!     Species parameters
      REAL ALPHL, ALPHS, PCHOLFF, PCHOSTF, ICMP, 
     &  MAXNMINE, NMOBMX, NVSMOB, 
     &  PROLFF, PROLFI, PROSTF, PROSTI, SENDAY, 
     &  SENCLV, SENCSV, SENNLV, SENNSV, TCMP
      REAL SENMAX(4), XSENMX(4)

!     Species quality parameters
!          Cellulose, hemicellulose, lignin
      REAL CELLFI, HCLLFI, LIGLFI,   !initial leaf
     &     CELSTI, HCLSTI, LIGSTI,   !initial stem
     &     CELLFS, HCLLFS, LIGLFS,   !slope leaf
     &     CELSTS, HCLSTS, LIGSTS,   !slope stem
     &     CELLFN, HCLLFN, LIGLFN,   !minimum leaf
     &     CELSTN, HCLSTN, LIGSTN,   !minimum stem
     &     CELLFX, HCLLFX, LIGLFX,   !maximum leaf
     &     CELSTX, HCLSTX, LIGSTX    !maximum stem

!     Indicates that quality parameters are available
      LOGICAL CalcQual

      REAL, DIMENSION(6) ::
     &     XLHEMTEM, !Temperature array
     &     YLHEMTEM, !Rel effect on leaf cohort initial hemicellulose
     &     XSHEMTEM, !Temperature array
     &     YSHEMTEM  !Rel effect on stem cohort initial hemicellulose

      CONTAINS

!=======================================================================
!  IPCOHO, Subroutine, C.H. Porter
!-----------------------------------------------------------------------
!  Reads input data for COHORTS subroutine
!-----------------------------------------------------------------------
!  REVISION       HISTORY
!  11/18/2025 CHP Adapted from IPDMND.
!=======================================================================
      SUBROUTINE IPCOHO(
     &  FILEIO, FILECC, MODEL)                     !Input

!-----------------------------------------------------------------------
      IMPLICIT NONE
      EXTERNAL GETLUN, ERROR, FIND, IGNORE, WARNING
!-----------------------------------------------------------------------
      CHARACTER*30, INTENT(IN) :: FILEIO
      CHARACTER*92, INTENT(IN) :: FILECC
      CHARACTER*8 , INTENT(IN) :: MODEL

      CHARACTER*6   ERRKEY
      PARAMETER (ERRKEY = 'IPCOHO')
      CHARACTER*6   SECTION
      CHARACTER*78, DIMENSION(4) :: MSG
      CHARACTER*80  C80

      INTEGER LUNCRP, LUNIO, ERR, LINC, LNUM, FOUND, ISECT
      INTEGER II, I

      CalcQual = .FALSE.

!****************************************************************************
!     Read FileIO
!-----------------------------------------------------------------------
      CALL GETLUN('FILEIO', LUNIO)
      OPEN (LUNIO, FILE = FILEIO,STATUS = 'OLD',IOSTAT=ERR)
      IF (ERR .NE. 0) CALL ERROR(ERRKEY,ERR,FILEIO,0)
      LNUM = 0

!-----------------------------------------------------------------------
!    Read Planting Details Section
!-----------------------------------------------------------------------
      SECTION = '*PLANT'
      CALL FIND(LUNIO, SECTION, LINC, FOUND) ; LNUM = LNUM + LINC
      IF (FOUND == 0) THEN
        CALL ERROR(SECTION, 42, FILEIO, LNUM)
      ELSE
        READ(LUNIO,'(24X,F6.0,5X,A1,24X,F6.0)',IOSTAT=ERR)
     &          PLTPOP, PLME, SDWTPL ; LNUM = LNUM + 1
        IF (ERR .NE. 0) CALL ERROR(ERRKEY,ERR,FILEIO,LNUM)
      ENDIF

!-----------------------------------------------------------------------
!    Read Cultivar Section
!-----------------------------------------------------------------------
      SECTION = '*CULTI'
      CALL FIND(LUNIO, SECTION, LINC, FOUND) ; LNUM = LNUM + LINC
      IF (FOUND == 0) THEN
        CALL ERROR(SECTION, 42, FILEIO, LNUM)
      ELSE
        READ(LUNIO,'(96X,F6.0)',IOSTAT=ERR) WTPSD
        LNUM = LNUM + 1
        IF (ERR .NE. 0) CALL ERROR(ERRKEY,ERR,FILEIO,LNUM)
      ENDIF

      CLOSE (LUNIO)

!****************************************************************************
!-----------------------------------------------------------------------
!     Read species file
!-----------------------------------------------------------------------
      CALL GETLUN('FILEC', LUNCRP)
      OPEN (LUNCRP,FILE = FILECC, STATUS = 'OLD',IOSTAT=ERR)
      LNUM = 0
      IF (ERR .NE. 0) CALL ERROR(ERRKEY,ERR,FILECC,LNUM)
!-----------------------------------------------------------------------
!    Find and Read Plant Composition Section
!-----------------------------------------------------------------------
      SECTION = '!*PLAN'
      CALL FIND(LUNCRP, SECTION, LINC, FOUND) ; LNUM = LNUM + LINC
      IF (FOUND .EQ. 0) THEN
        CALL ERROR(SECTION, 42, FILECC, LNUM)
      ELSE
        CALL IGNORE(LUNCRP,LNUM,ISECT,C80)
        READ(C80,'(F6.0,6X,2F6.0,6X,F6.0)',IOSTAT=ERR) 
     &    PROLFI, PROLFF, PROSTI, PROSTF
        IF (ERR .NE. 0) CALL ERROR(ERRKEY,ERR,FILECC,LNUM)

        IF (MODEL(1:5) == 'PRFRM') THEN
          CalcQual = .TRUE.
          DO I = 1, 11
            CALL IGNORE(LUNCRP,LNUM,ISECT,C80)
          ENDDO
          READ(C80,'(2F6.0)',IOSTAT=ERR) PCHOLFF, PCHOSTF
          IF (ERR .NE. 0) CALL ERROR(ERRKEY,ERR,FILECC,LNUM)

!*************************************************************************
!         For now, these new parameters are optional. If available, 
!           forage quality will be calculated.
!         New parameters for cellulose, hemicellulose, and lignin
          CALL IGNORE(LUNCRP,LNUM,ISECT,C80)
!         Initial leaf cellulose, hemicellulose, lignin (fraction)
          READ(C80,'(6F6.0)',IOSTAT=ERR) CELLFI, HCLLFI, LIGLFI, 
!         Initial stem cellulose, hemicellulose, lignin (fraction)
     &                                   CELSTI, HCLSTI, LIGSTI
          IF (ERR .NE. 0) CalcQual = .FALSE.

          CALL IGNORE(LUNCRP,LNUM,ISECT,C80)
!         Rate of change of leaf cellulose, hemicellulose, lignin (fraction/PTD)
          READ(C80,'(6F6.0)',IOSTAT=ERR) CELLFS, HCLLFS, LIGLFS, 
!         Rate of change of stem cellulose, hemicellulose, lignin (fraction/PTD)
     &                                   CELSTS, HCLSTS, LIGSTS
          IF (ERR .NE. 0) CalcQual = .FALSE.

          CALL IGNORE(LUNCRP,LNUM,ISECT,C80)
!         Maximum leaf cellulose, hemicellulose, lignin (fraction)
          READ(C80,'(6F6.0)',IOSTAT=ERR) CELLFX, HCLLFX, LIGLFX, 
!         Minimum stem cellulose, hemicellulose, lignin (fraction)
     &                                   CELSTX, HCLSTX, LIGSTX
          IF (ERR .NE. 0) CalcQual = .FALSE.

          CALL IGNORE(LUNCRP,LNUM,ISECT,C80)
!         Minimum leaf cellulose, hemicellulose, lignin (fraction)
          READ(C80,'(6F6.0)',IOSTAT=ERR) CELLFN, HCLLFN, LIGLFN, 
!         Minimum stem cellulose, hemicellulose, lignin (fraction)
     &                                   CELSTN, HCLSTN, LIGSTN
          IF (ERR .NE. 0) CalcQual = .FALSE.

!         Temperature effect on new cohort hemicellulose content
          CALL IGNORE(LUNCRP, LNUM, ISECT, C80)
!         Temperature array
          READ(C80,'(6F6.0)',IOSTAT=ERR) XLHEMTEM
          IF (ERR .NE. 0) CalcQual = .FALSE.
          CALL IGNORE(LUNCRP, LNUM, ISECT, C80)
!         Relative effect on leaf
          READ(C80,'(6F6.0)',IOSTAT=ERR) YLHEMTEM
          IF (ERR .NE. 0) CalcQual = .FALSE.

          CALL IGNORE(LUNCRP, LNUM, ISECT, C80)
!         Temperature array
          READ(C80,'(6F6.0)',IOSTAT=ERR) XSHEMTEM
          IF (ERR .NE. 0) CalcQual = .FALSE.
          CALL IGNORE(LUNCRP, LNUM, ISECT, C80)
!         Relative effect on stem
          READ(C80,'(6F6.0)',IOSTAT=ERR) YSHEMTEM
          IF (ERR .NE. 0) CalcQual = .FALSE.

          IF (.NOT. CalcQual) THEN
            MSG(1) = "One or more leaf or stem composition " //
     &               "variables is missing or invalid."
            MSG(2) = "If you want forage quality calculations, " //
     &               "add cellulose, hemicellulose, "
            MSG(3) = "  and lignin values to the species file."
            WRITE(MSG(4),'(A,A)') "Species file: ", TRIM(FILECC)
            CALL WARNING(4, ERRKEY, MSG)
          ENDIF
        ENDIF
!*************************************************************************

      ENDIF
!-----------------------------------------------------------------------
!    Find and Read Carbon and Nitrogen Mining Section
!-----------------------------------------------------------------------
      REWIND(LUNCRP)
      LNUM = 0
      SECTION = '!*CARB'
      CALL FIND(LUNCRP, SECTION, LINC, FOUND) ; LNUM = LNUM + LINC
      IF (FOUND .EQ. 0) THEN
        CALL ERROR(SECTION, 42, FILECC, LNUM)
      ELSE
        CALL IGNORE(LUNCRP,LNUM,ISECT,C80)
        READ(C80,'(18X,2F6.0)',IOSTAT=ERR) NMOBMX, NVSMOB
        IF (ERR .NE. 0) CALL ERROR(ERRKEY,ERR,FILECC,LNUM)

        CALL IGNORE(LUNCRP,LNUM,ISECT,C80)  !Skip the next line
        CALL IGNORE(LUNCRP,LNUM,ISECT,C80)
        READ(C80,'(2F6.0)',IOSTAT=ERR) ALPHL, ALPHS
        IF (ERR .NE. 0) CALL ERROR(ERRKEY,ERR,FILECC,LNUM)

        SELECT CASE (MODEL(1:5))
        CASE ('CRGRO')
          CALL IGNORE(LUNCRP,LNUM,ISECT,C80)  
          READ(C80,'(F6.0)',IOSTAT=ERR) MAXNMINE
          IF (ERR .NE. 0) CALL ERROR(ERRKEY,ERR,FILECC,LNUM)

        CASE ('PRFRM')
          DO I = 1, 7
            CALL IGNORE(LUNCRP,LNUM,ISECT,C80)  
          ENDDO
          READ(C80,'(4F6.0)',IOSTAT=ERR) SENNLV, SENCLV, SENNSV, SENCSV
          IF (ERR .NE. 0) CALL ERROR(ERRKEY,ERR,FILECC,LNUM)

          CALL IGNORE(LUNCRP,LNUM,ISECT,C80)  
          CALL IGNORE(LUNCRP,LNUM,ISECT,C80)  
          READ(C80,'(F6.0)',IOSTAT=ERR) MAXNMINE
          IF (ERR .NE. 0) CALL ERROR(ERRKEY,ERR,FILECC,LNUM)
        END SELECT
      ENDIF

!-----------------------------------------------------------------------
!    Find and Read Vegetative Partitioning Parameters
!-----------------------------------------------------------------------
      REWIND(LUNCRP)
      LNUM = 0
      SECTION = '!*VEGE'
      CALL FIND(LUNCRP, SECTION, LINC, FOUND) ; LNUM = LNUM + LINC
      IF (FOUND .EQ. 0) THEN
        CALL ERROR(SECTION, 42, FILECC, LNUM)
      ELSE
        CALL IGNORE(LUNCRP,LNUM,ISECT,C80)
        CALL IGNORE(LUNCRP,LNUM,ISECT,C80)
        CALL IGNORE(LUNCRP,LNUM,ISECT,C80)
        CALL IGNORE(LUNCRP,LNUM,ISECT,C80)
        READ(C80,'(F6.0)',IOSTAT=ERR) WTFSD
        IF (ERR .NE. 0) CALL ERROR(ERRKEY,ERR,FILECC,LNUM)
      ENDIF

!-----------------------------------------------------------------------
!    Find and Read Senescence Section
!    NOTE: First search for Section finds '!*LEAF GROWTH PARAMETERS'
!          Second search finds '!*LEAF SENESCENCE FACTORS'
!-----------------------------------------------------------------------
      SECTION = '!*LEAF'
      CALL FIND(LUNCRP, SECTION, LINC, FOUND) ; LNUM = LNUM + LINC
      IF (FOUND .EQ. 0) THEN
        CALL ERROR(SECTION, 42, FILECC, LNUM)
      ENDIF

      CALL FIND(LUNCRP, SECTION, LINC, FOUND) ; LNUM = LNUM + LINC
      IF (FOUND .EQ. 0) THEN
        CALL ERROR(SECTION, 42, FILECC, LNUM)
      ELSE
        CALL IGNORE(LUNCRP,LNUM,ISECT,C80)  
        READ(C80,'(12X,F6.0)',IOSTAT=ERR) SENDAY
        IF (ERR .NE. 0) CALL ERROR(ERRKEY,ERR,FILECC,LNUM)

        CALL IGNORE(LUNCRP,LNUM,ISECT,C80)
        READ(C80,'(2F6.0)',IOSTAT=ERR) ICMP, TCMP
        IF (ERR .NE. 0) CALL ERROR(ERRKEY,ERR,FILECC,LNUM)

        CALL IGNORE(LUNCRP,LNUM,ISECT,C80)
        READ(C80,'(24X,4F6.0)',IOSTAT=ERR)
     &      (XSENMX(II),II=1,4)
        IF (ERR .NE. 0) CALL ERROR(ERRKEY,ERR,FILECC,LNUM)

        CALL IGNORE(LUNCRP,LNUM,ISECT,C80)
        READ(C80,'(24X,4F6.0)',IOSTAT=ERR)
     &      (SENMAX(II),II=1,4)
        IF (ERR .NE. 0) CALL ERROR(ERRKEY,ERR,FILECC,LNUM)

      ENDIF

!-----------------------------------------------------------------------
      CLOSE(LUNCRP)

!-----------------------------------------------------------------------
      RETURN
!-----------------------------------------------------------------------
      END  SUBROUTINE IPCOHO
!=======================================================================
      END MODULE IPCOHO_MOD
!=======================================================================

!***********************************************************************
!     Variable listing for COHORTS subroutine (updated 20 April 2009)
!***********************************************************************
! CELLFI       Initial leaf cellulose (fraction)
! CELLFN       Minimum leaf cellulose (fraction)
! CELLFS       Change per day leaf cellulose (fraction/PTD)
! CELLFX       Maximum leaf cellulose (fraction)
! CELSTI       Initial stem cellulose (fraction)
! CELSTN       Minimum stem cellulose (fraction)
! CELSTS       Change per day stem cellulose (fraction/PTD)
! CELSTX       Maximum stem cellulose (fraction)
! HCLLFI       Initial leaf hemicellulose (fraction)
! HCLLFN       Minimum leaf hemicellulose (fraction)
! HCLLFS       Change per day leaf hemicellulose (fraction/PTD)
! HCLLFX       Maximum leaf hemicellulose (fraction)
! HCLSTI       Initial stem hemicellulose (fraction)
! HCLSTN       Minimum stem hemicellulose (fraction)
! HCLSTS       Change per day stem hemicellulose (fraction/PTD)
! HCLSTX       Maximum stem hemicellulose (fraction)
! LIGLFI       Initial leaf lignin (fraction)
! LIGLFN       Minimum leaf lignin (fraction)
! LIGLFS,      Change per day leaf lignin (fraction/PTD)
! LIGLFX,      Maximum leaf lignin (fraction)
! LIGSTI,      Initial stem lignin (fraction)
! LIGSTN,      Minimum stem lignin (fraction)
! LIGSTS       Change per day stem lignin (fraction/PTD)
! LIGSTX       Maximum stem lignin (fraction)

! MAXNMINE     Maximum N mining rate (fraction/day)
! NGRLF        Maximum N demand for leaf growth (g[leaf N] / m2[ground] / d)
! NMOBMX       Maximum N mobilization rate (fraction/day)
! NMOBR        Stage-dependent potential N mining rate expressed as a
!                fraction of the maximum rate (NMOBMX) 
! NRUSLF       N actually mobilized from leaves in a day (g[N]/m2-d)
! NVSMOB       Relative rate of N mining during vegetative stage to that in 
!                reproductive stage 
! PORLFT       Proportion of leaf weight grown which will have been senesced 
!                if no water stress has occurred prior to this V-stage 
! PROLFF       Minimum leaf protein composition after N mining
!                (g[protein] / g[leaf])
! RATTP        Factor used in determining senescence due to water 
!               stress
! SENDAY       Maximum rate of leaf abscission due to water stress
!                (fraction/day)
! SENMAX(I)    Maximum proportion of total leaf weight as a function of 
!                V-stage (XSENMX(I)) which can be senesced due to water stress. 
! SHADEFAC(I)  Factor used to increase N mobilization of cohort I due to
!                shading
! XSENMX(I)    V-stage at which maximum fraction of cumulative leaf growth 
!                vulnerable to loss due to water stress is SENMAX(I).
!                (# leaf nodes)
!***********************************************************************

