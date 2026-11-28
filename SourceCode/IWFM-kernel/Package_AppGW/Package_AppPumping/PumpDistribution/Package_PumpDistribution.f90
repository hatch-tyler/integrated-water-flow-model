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
! Heads used to split pumping among the nodes of an element: selects the
! version of Class_BasePumpDist given by the PUMPDIST option of the pumping
! main file.
!***********************************************************************
MODULE Package_PumpDistribution
  USE MessageLogger                , ONLY: MessageLoggerType             , &
                                           f_iFatal
  USE GeneralUtilities             , ONLY: IntToText
  USE TimeSeriesUtilities          , ONLY: TimeStepType
  USE Class_BasePumpDist           , ONLY: BasePumpDistType              , &
                                           f_iPumpDist_StepStart         , &
                                           f_iPumpDist_Readjust          , &
                                           f_iPumpDist_LatestHeads       , &
                                           f_iPumpDist_StartHeads        , &
                                           f_iPumpDist_RecordedHeads
  USE Class_PumpDist_LatestHeads   , ONLY: PumpDist_LatestHeads_Type
  USE Class_PumpDist_StartHeads    , ONLY: PumpDist_StartHeads_Type
  USE Class_PumpDist_RecordedHeads , ONLY: PumpDist_RecordedHeads_Type
  IMPLICIT NONE


  PRIVATE
  PUBLIC :: PumpDistributionType          , &
            f_iPumpDist_StepStart         , &
            f_iPumpDist_Readjust          , &
            f_iPumpDist_LatestHeads       , &
            f_iPumpDist_StartHeads        , &
            f_iPumpDist_RecordedHeads


  ! -------------------------------------------------------------
  ! --- PUMPING DISTRIBUTION HEADS TYPE
  ! -------------------------------------------------------------
  TYPE PumpDistributionType
      PRIVATE
      INTEGER                             :: iMethod = f_iPumpDist_LatestHeads
      CLASS(BasePumpDistType),ALLOCATABLE :: Me
  CONTAINS
      PROCEDURE,PASS :: New
      PROCEDURE,PASS :: Kill
      PROCEDURE,PASS :: IsDefined
      PROCEDURE,PASS :: GetMethod
      PROCEDURE,PASS :: BeginTimeStep
      PROCEDURE,PASS :: GetHeads
      PROCEDURE,PASS :: GetLastHeads
      PROCEDURE,PASS :: PrintResults
  END TYPE PumpDistributionType


  ! -------------------------------------------------------------
  ! --- MISC. ENTITIES
  ! -------------------------------------------------------------
  INTEGER,PARAMETER                   :: ModNameLen = 26
  CHARACTER(LEN=ModNameLen),PARAMETER :: ModName    = 'Package_PumpDistribution::'



CONTAINS



  ! -------------------------------------------------------------
  ! --- INSTANTIATE: iMethod selects the version; cFileName is the file the
  ! --- heads are recorded to (methods 0 and 1; blank: not recorded) or read
  ! --- from (method 2)
  ! -------------------------------------------------------------
  SUBROUTINE New(PumpDist,Logger,iMethod,cFileName,NNodes,NLayers,iStat)
    CLASS(PumpDistributionType)                :: PumpDist
    TYPE(MessageLoggerType),POINTER,INTENT(IN) :: Logger
    INTEGER,INTENT(IN)                         :: iMethod,NNodes,NLayers
    CHARACTER(LEN=*),INTENT(IN)                :: cFileName
    INTEGER,INTENT(OUT)                        :: iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+3),PARAMETER :: ThisProcedure = ModName // 'New'

    iStat = 0
    CALL PumpDist%Kill()

    SELECT CASE (iMethod)
        CASE (f_iPumpDist_LatestHeads)
            ALLOCATE (PumpDist_LatestHeads_Type :: PumpDist%Me)
            CALL PumpDist%Me%New_Base(Logger,NNodes,NLayers,cFileName,iStat)

        CASE (f_iPumpDist_StartHeads)
            ALLOCATE (PumpDist_StartHeads_Type :: PumpDist%Me)
            CALL PumpDist%Me%New_Base(Logger,NNodes,NLayers,cFileName,iStat)

        CASE (f_iPumpDist_RecordedHeads)
            ALLOCATE (PumpDist_RecordedHeads_Type :: PumpDist%Me)
            SELECT TYPE (p => PumpDist%Me)
                TYPE IS (PumpDist_RecordedHeads_Type)
                    CALL p%New(Logger,cFileName,NNodes,NLayers,iStat)
            END SELECT

        CASE DEFAULT
            CALL Logger%SetLastMessage('Option '//TRIM(IntToText(iMethod))//' for the heads to split pumping with (PUMPDIST) is not recognized!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
    END SELECT
    PumpDist%iMethod = iMethod

  END SUBROUTINE New


  ! -------------------------------------------------------------
  ! --- KILL
  ! -------------------------------------------------------------
  SUBROUTINE Kill(PumpDist)
    CLASS(PumpDistributionType) :: PumpDist

    IF (ALLOCATED(PumpDist%Me)) THEN
        SELECT TYPE (p => PumpDist%Me)
            TYPE IS (PumpDist_RecordedHeads_Type)
                CALL p%Kill()
            CLASS DEFAULT
                CALL p%Kill_Base()
        END SELECT
        DEALLOCATE (PumpDist%Me)
    END IF
    PumpDist%iMethod = f_iPumpDist_LatestHeads

  END SUBROUTINE Kill


  ! -------------------------------------------------------------
  ! --- IS IT INSTANTIATED?
  ! -------------------------------------------------------------
  PURE FUNCTION IsDefined(PumpDist) RESULT(lDefined)
    CLASS(PumpDistributionType),INTENT(IN) :: PumpDist
    LOGICAL                                :: lDefined

    lDefined = ALLOCATED(PumpDist%Me)

  END FUNCTION IsDefined


  ! -------------------------------------------------------------
  ! --- METHOD (PUMPDIST OPTION)
  ! -------------------------------------------------------------
  PURE FUNCTION GetMethod(PumpDist) RESULT(iMethod)
    CLASS(PumpDistributionType),INTENT(IN) :: PumpDist
    INTEGER                                :: iMethod

    iMethod = PumpDist%iMethod

  END FUNCTION GetMethod


  ! -------------------------------------------------------------
  ! --- PREPARE FOR A NEW TIME STEP
  ! -------------------------------------------------------------
  SUBROUTINE BeginTimeStep(PumpDist,TimeStep,iStat)
    CLASS(PumpDistributionType)   :: PumpDist
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    INTEGER,INTENT(OUT)           :: iStat

    iStat = 0
    IF (ALLOCATED(PumpDist%Me)) CALL PumpDist%Me%BeginTimeStep(TimeStep,iStat)

  END SUBROUTINE BeginTimeStep


  ! -------------------------------------------------------------
  ! --- HEADS TO SPLIT PUMPING WITH AT AN EVENT (the given heads if not instantiated)
  ! -------------------------------------------------------------
  SUBROUTINE GetHeads(PumpDist,iEvent,rHeadGW,rHeads)
    CLASS(PumpDistributionType) :: PumpDist
    INTEGER,INTENT(IN)          :: iEvent
    REAL(8),INTENT(IN)          :: rHeadGW(:,:)
    REAL(8),INTENT(OUT)         :: rHeads(:,:)

    IF (ALLOCATED(PumpDist%Me)) THEN
        CALL PumpDist%Me%GetHeads(iEvent,rHeadGW,rHeads)
    ELSE
        rHeads = rHeadGW
    END IF

  END SUBROUTINE GetHeads


  ! -------------------------------------------------------------
  ! --- HEADS OF THE LAST SPLIT AND WHETHER THEY WERE THE START-OF-STEP HEADS (iFlag = 0)
  ! -------------------------------------------------------------
  SUBROUTINE GetLastHeads(PumpDist,iFlag,rHeads,iStat)
    CLASS(PumpDistributionType),INTENT(IN) :: PumpDist
    INTEGER,INTENT(OUT)                    :: iFlag
    REAL(8),INTENT(OUT)                    :: rHeads(:,:)
    INTEGER,INTENT(OUT)                    :: iStat

    iStat = 0
    IF (ALLOCATED(PumpDist%Me)) THEN
        CALL PumpDist%Me%GetLastHeads(iFlag,rHeads)
    ELSE
        iFlag  = 0
        rHeads = 0.0
    END IF

  END SUBROUTINE GetLastHeads


  ! -------------------------------------------------------------
  ! --- RECORD THE HEADS OF THE LAST SPLIT OF THE TIME STEP (if a record file is given)
  ! -------------------------------------------------------------
  SUBROUTINE PrintResults(PumpDist,TimeStep)
    CLASS(PumpDistributionType)   :: PumpDist
    TYPE(TimeStepType),INTENT(IN) :: TimeStep

    IF (ALLOCATED(PumpDist%Me)) CALL PumpDist%Me%PrintResults(TimeStep)

  END SUBROUTINE PrintResults

END MODULE Package_PumpDistribution
