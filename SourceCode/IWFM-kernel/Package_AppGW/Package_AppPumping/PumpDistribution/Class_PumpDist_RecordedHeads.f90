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
! Split pumping with heads recorded from an earlier run (see
! Class_BasePumpDist for the file format). With the adjusted pumping of a
! supply adjustment run as fixed data, this reproduces that run's split.
! A time step recorded with flag 0 uses this run's start-of-step heads.
!***********************************************************************
MODULE Class_PumpDist_RecordedHeads
  USE MessageLogger           , ONLY: MessageLoggerType      , &
                                      f_iFatal               , &
                                      MessageArray
  USE GeneralUtilities        , ONLY: IntToText
  USE IOInterface             , ONLY: GenericFileType
  USE TimeSeriesUtilities     , ONLY: TimeStepType           , &
                                      f_iTimeStampLength
  USE Class_BasePumpDist      , ONLY: BasePumpDistType       , &
                                      f_iPumpDistFileVersion
  IMPLICIT NONE

  PRIVATE
  PUBLIC :: PumpDist_RecordedHeads_Type

  TYPE,EXTENDS(BasePumpDistType) :: PumpDist_RecordedHeads_Type
      TYPE(GenericFileType) :: InFile
      INTEGER               :: iStepRead  = 0             !Time step of the record read last
      INTEGER               :: iFlagRead  = 0             !Flag of the record read last
      REAL(8),ALLOCATABLE   :: rHeadsRead(:,:)            !Heads of the record read last
  CONTAINS
      PROCEDURE,PASS :: New
      PROCEDURE,PASS :: Kill
      PROCEDURE,PASS :: BeginTimeStep
      PROCEDURE,PASS :: SelectHeads
  END TYPE PumpDist_RecordedHeads_Type

  INTEGER,PARAMETER                   :: ModNameLen = 30
  CHARACTER(LEN=ModNameLen),PARAMETER :: ModName    = 'Class_PumpDist_RecordedHeads::'


CONTAINS


  ! -------------------------------------------------------------
  ! --- OPEN THE FILE OF RECORDED HEADS AND CHECK ITS HEADER
  ! -------------------------------------------------------------
  SUBROUTINE New(PumpDist,Logger,cFileName,NNodes,NLayers,iStat)
    CLASS(PumpDist_RecordedHeads_Type)         :: PumpDist
    TYPE(MessageLoggerType),POINTER,INTENT(IN) :: Logger
    CHARACTER(LEN=*),INTENT(IN)                :: cFileName
    INTEGER,INTENT(IN)                         :: NNodes,NLayers
    INTEGER,INTENT(OUT)                        :: iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+3),PARAMETER :: ThisProcedure = ModName // 'New'
    INTEGER                               :: iVersion,iNNodes,iNLayers

    !The recorded heads are not recorded again
    CALL PumpDist%New_Base(Logger,NNodes,NLayers,'',iStat)
    IF (iStat .EQ. -1) RETURN
    ALLOCATE (PumpDist%rHeadsRead(NNodes,NLayers))
    PumpDist%rHeadsRead = 0.0

    IF (cFileName .EQ. '') THEN
        CALL Logger%SetLastMessage('Pumping distribution heads file (PUMPDISTFL) must be specified when pumping is split with recorded heads!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    CALL PumpDist%InFile%New(FileName=cFileName,InputFile=.TRUE.,Descriptor='pumping distribution heads',FileType='BIN',iStat=iStat)
    IF (iStat .EQ. -1) RETURN
    CALL PumpDist%InFile%ReadData(iVersion,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL PumpDist%InFile%ReadData(iNNodes,iStat)   ;  IF (iStat .EQ. -1) RETURN
    CALL PumpDist%InFile%ReadData(iNLayers,iStat)  ;  IF (iStat .EQ. -1) RETURN
    IF (iVersion .NE. f_iPumpDistFileVersion) THEN
        CALL Logger%SetLastMessage('Pumping distribution heads file has format version '//TRIM(IntToText(iVersion))//'; this program reads version '//TRIM(IntToText(f_iPumpDistFileVersion))//'!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    IF (iNNodes.NE.NNodes  .OR.  iNLayers.NE.NLayers) THEN
        MessageArray(1) = 'Pumping distribution heads file is for a model with '//TRIM(IntToText(iNNodes))//' nodes and '//TRIM(IntToText(iNLayers))//' layers;'
        MessageArray(2) = 'this model has '//TRIM(IntToText(NNodes))//' nodes and '//TRIM(IntToText(NLayers))//' layers!'
        CALL Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF

  END SUBROUTINE New


  ! -------------------------------------------------------------
  ! --- KILL
  ! -------------------------------------------------------------
  SUBROUTINE Kill(PumpDist)
    CLASS(PumpDist_RecordedHeads_Type) :: PumpDist

    CALL PumpDist%InFile%Kill()
    IF (ALLOCATED(PumpDist%rHeadsRead)) DEALLOCATE (PumpDist%rHeadsRead)
    PumpDist%iStepRead = 0
    PumpDist%iFlagRead = 0
    CALL PumpDist%Kill_Base()

  END SUBROUTINE Kill


  ! -------------------------------------------------------------
  ! --- READ THE RECORD OF A NEW TIME STEP
  ! -------------------------------------------------------------
  SUBROUTINE BeginTimeStep(PumpDist,TimeStep,iStat)
    CLASS(PumpDist_RecordedHeads_Type) :: PumpDist
    TYPE(TimeStepType),INTENT(IN)      :: TimeStep
    INTEGER,INTENT(OUT)                :: iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+13),PARAMETER :: ThisProcedure = ModName // 'BeginTimeStep'
    INTEGER                                :: iStep
    CHARACTER(LEN=f_iTimeStampLength)      :: cStamp

    iStat = 0

    !Record already read for this time step
    IF (PumpDist%iStepRead .EQ. TimeStep%CurrentTimeStep) RETURN

    CALL PumpDist%InFile%ReadData(iStep,iStat)
    IF (iStat .EQ. -1) THEN
        CALL PumpDist%Logger%SetLastMessage('Pumping distribution heads file has no record for time step '//TRIM(IntToText(TimeStep%CurrentTimeStep))//'!',f_iFatal,ThisProcedure)
        RETURN
    END IF
    CALL PumpDist%InFile%ReadData(cStamp,iStat)               ;  IF (iStat .EQ. -1) RETURN
    CALL PumpDist%InFile%ReadData(PumpDist%iFlagRead,iStat)   ;  IF (iStat .EQ. -1) RETURN
    IF (iStep.NE.TimeStep%CurrentTimeStep  .OR.  cStamp.NE.TimeStep%CurrentDateAndTime) THEN
        MessageArray(1) = 'The next record in the pumping distribution heads file is for time step '//TRIM(IntToText(iStep))//' ('//TRIM(cStamp)//');'
        MessageArray(2) = 'the simulation is at time step '//TRIM(IntToText(TimeStep%CurrentTimeStep))//' ('//TRIM(TimeStep%CurrentDateAndTime)//')!'
        CALL PumpDist%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    IF (PumpDist%iFlagRead .EQ. 1) THEN
        CALL PumpDist%InFile%ReadData(PumpDist%rHeadsRead,iStat)
        IF (iStat .EQ. -1) RETURN
    END IF
    PumpDist%iStepRead = iStep

  END SUBROUTINE BeginTimeStep


  ! -------------------------------------------------------------
  ! --- HEADS TO SPLIT PUMPING WITH AT AN EVENT
  ! -------------------------------------------------------------
  SUBROUTINE SelectHeads(PumpDist,iEvent,rHeadGW,rHeads,iFlag)
    CLASS(PumpDist_RecordedHeads_Type) :: PumpDist
    INTEGER,INTENT(IN)                 :: iEvent
    REAL(8),INTENT(IN)                 :: rHeadGW(:,:)
    REAL(8),INTENT(OUT)                :: rHeads(:,:)
    INTEGER,INTENT(OUT)                :: iFlag

    iFlag = PumpDist%iFlagRead
    IF (iFlag .EQ. 1) THEN
        rHeads = PumpDist%rHeadsRead
    ELSE
        rHeads = rHeadGW
    END IF

  END SUBROUTINE SelectHeads

END MODULE Class_PumpDist_RecordedHeads
