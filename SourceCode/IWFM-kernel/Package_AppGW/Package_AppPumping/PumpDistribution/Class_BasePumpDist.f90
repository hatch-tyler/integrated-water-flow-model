!***********************************************************************
!  Integrated Water Flow Model (IWFM)
!  Copyright (C) 2005-2026
!  State of California, Department of Water Resources
!
!  This program is free software; you can redistribute it and/or
!  modify it under the terms of the GNU General Public License
!  as published by the Free Software Foundation; either version 2
!  of the License, or (at your option) any later version.
!
!  This program is distributed in the hope that it will be useful,
!  but WITHOUT ANY WARRANTY; without even the implied warranty of
!  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
!  GNU General Public License for more details.
!  (http://www.gnu.org/copyleft/gpl.html)
!
!  You should have received a copy of the GNU General Public License
!  along with this program; if not, write to the Free Software
!  Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA  02111-1307, USA.
!
!  For tecnical support, e-mail: IWFMtechsupport@water.ca.gov
!***********************************************************************
!
! Groundwater heads used to split pumping among the nodes of an element.
!
! Within each aquifer layer, an element pump's or a well's pumping is split
! among the nodes of its element by vertex area fraction x horizontal
! hydraulic conductivity x saturated thickness, so the split depends on the
! groundwater heads it is computed with. It is computed at the start of every
! time step (event f_iPumpDist_StepStart) and, with supply adjustment, again
! after every adjustment (event f_iPumpDist_Readjust). The versions of this
! type choose the heads for each event:
!
!   f_iPumpDist_LatestHeads (0): the heads of the latest solution (IWFM)
!   f_iPumpDist_StartHeads  (1): the heads at the start of the time step
!   f_iPumpDist_RecordedHeads (2): heads recorded from an earlier run
!
! Any version can record the heads of the last split of each time step to a
! file, which the recorded-heads version reads, so a run with fixed pumping
! can reproduce the split of a supply adjustment run.
!
! Record file (Fortran stream binary, native byte order):
!   header:    INTEGER(4) file version (1), number of nodes, number of layers
!   each step: INTEGER(4) time step number, CHARACTER(16) time stamp,
!              INTEGER(4) flag; if flag is 1, REAL(8) heads(nodes,layers)
!              in column-major order. Flag 0: the split used the heads at
!              the start of the time step and no heads follow.
!***********************************************************************
MODULE Class_BasePumpDist
  USE MessageLogger           , ONLY: MessageLoggerType
  USE IOInterface            , ONLY: GenericFileType
  USE TimeSeriesUtilities     , ONLY: TimeStepType           , &
                                      f_iTimeStampLength
  IMPLICIT NONE


! ******************************************************************
! ******************************************************************
! ******************************************************************
! ***
! *** VARIABLE DEFINITIONS
! ***
! ******************************************************************
! ******************************************************************
! ******************************************************************

  ! -------------------------------------------------------------
  ! --- PUBLIC ENTITIES
  ! -------------------------------------------------------------
  PRIVATE
  PUBLIC :: BasePumpDistType            , &
            f_iPumpDist_StepStart       , &
            f_iPumpDist_Readjust        , &
            f_iPumpDist_LatestHeads     , &
            f_iPumpDist_StartHeads      , &
            f_iPumpDist_RecordedHeads   , &
            f_iPumpDistFileVersion


  ! -------------------------------------------------------------
  ! --- EVENTS AND METHODS
  ! -------------------------------------------------------------
  INTEGER,PARAMETER :: f_iPumpDist_StepStart     = 1 , &   !Split at the start of a time step
                       f_iPumpDist_Readjust      = 2       !Split again after a supply adjustment
  INTEGER,PARAMETER :: f_iPumpDist_LatestHeads   = 0 , &
                       f_iPumpDist_StartHeads    = 1 , &
                       f_iPumpDist_RecordedHeads = 2
  INTEGER,PARAMETER :: f_iPumpDistFileVersion    = 1


  ! -------------------------------------------------------------
  ! --- BASE PUMPING DISTRIBUTION HEADS TYPE
  ! -------------------------------------------------------------
  TYPE,ABSTRACT :: BasePumpDistType
      TYPE(MessageLoggerType),POINTER :: Logger         => NULL()
      INTEGER                         :: NNodes         = 0
      INTEGER                         :: NLayers        = 0
      INTEGER                         :: iLastFlag      = 0          !0: the last split of the time step used the start-of-step heads; 1: other heads
      REAL(8),ALLOCATABLE             :: rLastHeads(:,:)             !Heads of the last split (node,layer)
      LOGICAL                         :: lRecord        = .FALSE.
      TYPE(GenericFileType)           :: RecordFile
  CONTAINS
      PROCEDURE(Abstract_SelectHeads),PASS,DEFERRED :: SelectHeads
      PROCEDURE,PASS                                :: New_Base
      PROCEDURE,PASS                                :: Kill_Base
      PROCEDURE,PASS                                :: BeginTimeStep
      PROCEDURE,PASS                                :: GetHeads
      PROCEDURE,PASS                                :: GetLastHeads
      PROCEDURE,PASS                                :: PrintResults
  END TYPE BasePumpDistType


  ! -------------------------------------------------------------
  ! --- ABSTRACT PROCEDURE INTERFACES
  ! -------------------------------------------------------------
  ABSTRACT INTERFACE

     !Heads to split pumping with at an event; iFlag is 0 if they are the start-of-step heads, 1 otherwise
     SUBROUTINE Abstract_SelectHeads(PumpDist,iEvent,rHeadGW,rHeads,iFlag)
        IMPORT                                 :: BasePumpDistType
        CLASS(BasePumpDistType)                :: PumpDist
        INTEGER,INTENT(IN)                     :: iEvent
        REAL(8),INTENT(IN)                     :: rHeadGW(:,:)
        REAL(8),INTENT(OUT)                    :: rHeads(:,:)
        INTEGER,INTENT(OUT)                    :: iFlag
     END SUBROUTINE Abstract_SelectHeads

  END INTERFACE


  ! -------------------------------------------------------------
  ! --- MISC. ENTITIES
  ! -------------------------------------------------------------
  INTEGER,PARAMETER                   :: ModNameLen = 20
  CHARACTER(LEN=ModNameLen),PARAMETER :: ModName    = 'Class_BasePumpDist::'



CONTAINS



! ******************************************************************
! ******************************************************************
! ******************************************************************
! ***
! *** CONSTRUCTOR
! ***
! ******************************************************************
! ******************************************************************
! ******************************************************************

  ! -------------------------------------------------------------
  ! --- INITIALIZE THE COMMON DATA; OPEN THE RECORD FILE IF ITS NAME IS GIVEN
  ! -------------------------------------------------------------
  SUBROUTINE New_Base(PumpDist,Logger,NNodes,NLayers,cRecordFileName,iStat)
    CLASS(BasePumpDistType)                    :: PumpDist
    TYPE(MessageLoggerType),POINTER,INTENT(IN) :: Logger
    INTEGER,INTENT(IN)                         :: NNodes,NLayers
    CHARACTER(LEN=*),INTENT(IN)                :: cRecordFileName
    INTEGER,INTENT(OUT)                        :: iStat

    PumpDist%Logger  => Logger
    PumpDist%NNodes  =  NNodes
    PumpDist%NLayers =  NLayers
    ALLOCATE (PumpDist%rLastHeads(NNodes,NLayers))
    PumpDist%rLastHeads = 0.0
    iStat = 0

    IF (cRecordFileName .EQ. '') RETURN
    CALL PumpDist%RecordFile%New(FileName=cRecordFileName,InputFile=.FALSE.,Descriptor='pumping distribution heads output',FileType='BIN',iStat=iStat)
    IF (iStat .EQ. -1) RETURN
    CALL PumpDist%RecordFile%WriteData(f_iPumpDistFileVersion)
    CALL PumpDist%RecordFile%WriteData(NNodes)
    CALL PumpDist%RecordFile%WriteData(NLayers)
    PumpDist%lRecord = .TRUE.

  END SUBROUTINE New_Base




! ******************************************************************
! ******************************************************************
! ******************************************************************
! ***
! *** DESTRUCTOR
! ***
! ******************************************************************
! ******************************************************************
! ******************************************************************

  ! -------------------------------------------------------------
  ! --- KILL THE COMMON DATA
  ! -------------------------------------------------------------
  SUBROUTINE Kill_Base(PumpDist)
    CLASS(BasePumpDistType) :: PumpDist

    IF (PumpDist%lRecord) CALL PumpDist%RecordFile%Kill()
    IF (ALLOCATED(PumpDist%rLastHeads)) DEALLOCATE (PumpDist%rLastHeads)
    PumpDist%lRecord   = .FALSE.
    PumpDist%NNodes    = 0
    PumpDist%NLayers   = 0
    PumpDist%iLastFlag = 0

  END SUBROUTINE Kill_Base




! ******************************************************************
! ******************************************************************
! ******************************************************************
! ***
! *** GETTERS
! ***
! ******************************************************************
! ******************************************************************
! ******************************************************************

  ! -------------------------------------------------------------
  ! --- HEADS TO SPLIT PUMPING WITH AT AN EVENT
  ! -------------------------------------------------------------
  SUBROUTINE GetHeads(PumpDist,iEvent,rHeadGW,rHeads)
    CLASS(BasePumpDistType) :: PumpDist
    INTEGER,INTENT(IN)      :: iEvent
    REAL(8),INTENT(IN)      :: rHeadGW(:,:)
    REAL(8),INTENT(OUT)     :: rHeads(:,:)

    CALL PumpDist%SelectHeads(iEvent,rHeadGW,rHeads,PumpDist%iLastFlag)
    PumpDist%rLastHeads = rHeads

  END SUBROUTINE GetHeads


  ! -------------------------------------------------------------
  ! --- HEADS OF THE LAST SPLIT, AND WHETHER THEY WERE THE START-OF-STEP HEADS (iFlag = 0)
  ! -------------------------------------------------------------
  SUBROUTINE GetLastHeads(PumpDist,iFlag,rHeads)
    CLASS(BasePumpDistType),INTENT(IN) :: PumpDist
    INTEGER,INTENT(OUT)                :: iFlag
    REAL(8),INTENT(OUT)                :: rHeads(:,:)

    iFlag  = PumpDist%iLastFlag
    rHeads = PumpDist%rLastHeads

  END SUBROUTINE GetLastHeads




! ******************************************************************
! ******************************************************************
! ******************************************************************
! ***
! *** MISC. METHODS
! ***
! ******************************************************************
! ******************************************************************
! ******************************************************************

  ! -------------------------------------------------------------
  ! --- PREPARE FOR A NEW TIME STEP (versions that read data override this)
  ! -------------------------------------------------------------
  SUBROUTINE BeginTimeStep(PumpDist,TimeStep,iStat)
    CLASS(BasePumpDistType)       :: PumpDist
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    INTEGER,INTENT(OUT)           :: iStat

    iStat = 0

  END SUBROUTINE BeginTimeStep


  ! -------------------------------------------------------------
  ! --- RECORD THE HEADS OF THE LAST SPLIT OF THE TIME STEP
  ! -------------------------------------------------------------
  SUBROUTINE PrintResults(PumpDist,TimeStep)
    CLASS(BasePumpDistType)       :: PumpDist
    TYPE(TimeStepType),INTENT(IN) :: TimeStep

    !Local variables
    CHARACTER(LEN=f_iTimeStampLength) :: cStamp

    IF (.NOT. PumpDist%lRecord) RETURN
    cStamp = TimeStep%CurrentDateAndTime
    CALL PumpDist%RecordFile%WriteData(TimeStep%CurrentTimeStep)
    CALL PumpDist%RecordFile%WriteData(cStamp)
    CALL PumpDist%RecordFile%WriteData(PumpDist%iLastFlag)
    IF (PumpDist%iLastFlag .EQ. 1) CALL PumpDist%RecordFile%WriteData(PumpDist%rLastHeads)

  END SUBROUTINE PrintResults

END MODULE Class_BasePumpDist
