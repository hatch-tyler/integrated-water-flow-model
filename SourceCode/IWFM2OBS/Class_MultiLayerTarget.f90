!***********************************************************************
!  IWFM2OBS - Class_MultiLayerTarget
!  Transmissivity weights of the model layers screened by observation wells
!  (ported from the MultiLayerTarget utility)
!
!  The grid, the stratigraphy (and so the number of layers) come from the
!  preprocessor binary file and the horizontal hydraulic conductivity from
!  the groundwater main file, read by the IWFM kernel exactly as the
!  simulation reads them (conversion factors, parametric grids, overwrites).
!
!  Observation well file (tab or blank delimited, one header line):
!    NAME  X  Y  ELEMENT  BOS  TOS  LAYER  [more columns are ignored]
!  X, Y are multiplied by FACTXY to give model coordinates; BOS, TOS
!  (bottom and top of screen) are elevations in model units.
!  LAYER = -1: weight each layer by the transmissivity of the screened part
!              of its aquifer (thickness x Kh at the well); a screen that
!              meets no aquifer (e.g. it lies in an aquitard) uses the layer
!              nearest to its mid point
!  LAYER = k : layer k only (1 <= k <= number of layers)
!***********************************************************************
MODULE Class_MultiLayerTarget

  USE MessageLogger     , ONLY: MessageLoggerType , &
                                DefaultLogger     , &
                                f_iFatal          , &
                                f_iInfo
  USE GeneralUtilities  , ONLY: IntToText         , &
                                NativePathName    , &
                                UpperCase
  USE TimeSeriesUtilities, ONLY: TimeStepType          , &
                                 CTimeStep_To_RTimeStep, &
                                 SetSimulationTimeStep
  USE IOInterface       , ONLY: GenericFileType
  USE Class_AppGrid     , ONLY: AppGridType
  USE Class_Stratigraphy, ONLY: StratigraphyType
  USE Package_AppGW     , ONLY: AppGWType
  USE IWFM2OBS_Utilities, ONLY: SortStringsIndex  , &
                                BinarySearchStr

  IMPLICIT NONE

  PRIVATE
  PUBLIC :: MultiLayerTargetType

  CHARACTER(LEN=30), PARAMETER :: cModName = 'Class_MultiLayerTarget'

  TYPE :: MultiLayerTargetType
    INTEGER                        :: iNLayers = 0
    INTEGER                        :: iNWells  = 0
    CHARACTER(LEN=25), ALLOCATABLE :: cNames(:)      ! upper case, sorted
    REAL(8),           ALLOCATABLE :: rWeight(:,:)   ! (iNLayers, iNWells), sums to 1 per well
  CONTAINS
    PROCEDURE, PASS :: New
    PROCEDURE, PASS :: Kill
    PROCEDURE, PASS :: FindWell
  END TYPE MultiLayerTargetType

CONTAINS


  ! =====================================================================
  ! New - Read the model and the observation wells, compute the weights
  ! =====================================================================
  SUBROUTINE New(This, cPPBinaryFile, cGWMainFile, cSimDir, cBeginDateTime, cEndDateTime, &
                 cTimeUnit, cWellFile, rFactXY, iStat)
    CLASS(MultiLayerTargetType), INTENT(INOUT) :: This
    CHARACTER(LEN=*),            INTENT(IN)    :: cPPBinaryFile, cGWMainFile, cSimDir, &
                                                  cBeginDateTime, cEndDateTime, cTimeUnit, &
                                                  cWellFile
    REAL(8),                     INTENT(IN)    :: rFactXY
    INTEGER,                     INTENT(OUT)   :: iStat

    INTEGER, PARAMETER :: iUnit = 191
    TYPE(GenericFileType)  :: PPBinFile
    TYPE(AppGridType)      :: AppGrid
    TYPE(StratigraphyType) :: Strat
    TYPE(AppGWType)        :: AppGW
    TYPE(TimeStepType)     :: TimeStep
    TYPE(MessageLoggerType), POINTER :: pLogger
    REAL(8), ALLOCATABLE   :: rKh(:,:), rCoeff(:)
    INTEGER, ALLOCATABLE   :: iElemIndex(:), iElemIDs(:), iOrder(:)
    REAL(8), ALLOCATABLE   :: rTop(:), rBot(:), rKhW(:), rW(:,:)
    CHARACTER(LEN=25), ALLOCATABLE :: cNames(:)
    CHARACTER(LEN=2000)    :: cLine
    CHARACTER(LEN=25)      :: cName
    REAL(8)                :: rX, rY, rBOS, rTOS, rMid, rDist, rBest
    INTEGER                :: iErr, i, k, iElem, iLayer, iNL, iNV, iW, iLine
    INTEGER, ALLOCATABLE   :: iV(:)

    iStat = 0
    CALL This%Kill()

    ! ---- Grid and stratigraphy ----
    CALL PPBinFile%New(FileName=cPPBinaryFile, InputFile=.TRUE., IsTSFile=.FALSE., &
                       Descriptor='preprocessor binary', iStat=iStat)
    IF (iStat == -1) RETURN
    CALL AppGrid%New(DefaultLogger, PPBinFile, iStat)
    IF (iStat == -1) RETURN
    CALL Strat%New(DefaultLogger, AppGrid%NNodes, PPBinFile, iStat)
    IF (iStat == -1) RETURN
    CALL PPBinFile%Kill()
    iNL = Strat%NLayers
    This%iNLayers = iNL

    ! ---- Horizontal hydraulic conductivity, as the simulation uses it ----
    ALLOCATE(rKh(AppGrid%NNodes, iNL))
    TimeStep%TrackTime          = .TRUE.
    TimeStep%CurrentDateAndTime = cBeginDateTime
    TimeStep%EndDateAndTime     = cEndDateTime
    TimeStep%Unit               = cTimeUnit
    CALL CTimeStep_To_RTimeStep(TimeStep%Unit, TimeStep%DeltaT, TimeStep%DeltaT_InMinutes, iErr)
    CALL SetSimulationTimeStep(TimeStep%DeltaT_InMinutes)   ! as the simulation does (rate-type time series)
    pLogger => DefaultLogger
    CALL AppGW%GetAquiferKh_FromFile(pLogger, cGWMainFile, cSimDir, AppGrid, Strat, &
                                     TimeStep, rKh, iStat)
    IF (iStat == -1) RETURN

    ! Element ID -> index
    ALLOCATE(iElemIDs(AppGrid%NElements))
    CALL AppGrid%GetElementIDs(iElemIDs)
    ALLOCATE(iElemIndex(MAXVAL(iElemIDs)))
    iElemIndex = 0
    iElemIndex(iElemIDs) = [(i, i=1, AppGrid%NElements)]

    ! ---- Observation wells ----
    OPEN(UNIT=iUnit, FILE=NativePathName(cWellFile), STATUS='OLD', ACTION='READ', IOSTAT=iErr)
    IF (iErr /= 0) THEN
      CALL DefaultLogger%SetLastMessage('Cannot open observation well file: '//TRIM(cWellFile), &
           f_iFatal, cModName)
      iStat = -1; RETURN
    END IF
    ! Count wells (non-blank lines after the header)
    iW = -1
    DO
      READ(iUnit, '(A)', IOSTAT=iErr) cLine
      IF (iErr /= 0) EXIT
      IF (LEN_TRIM(cLine) > 0) iW = iW + 1
    END DO
    IF (iW <= 0) THEN
      CLOSE(iUnit)
      CALL DefaultLogger%SetLastMessage('No observation wells in: '//TRIM(cWellFile), &
           f_iFatal, cModName)
      iStat = -1; RETURN
    END IF
    ALLOCATE(cNames(iW), rW(iNL, iW), iOrder(iW), rTop(iNL), rBot(iNL), rKhW(iNL))
    rW = 0.0D0

    REWIND(iUnit)
    iW    = 0
    iLine = 0
    DO
      READ(iUnit, '(A)', IOSTAT=iErr) cLine
      IF (iErr /= 0) EXIT
      IF (LEN_TRIM(cLine) == 0) CYCLE
      iLine = iLine + 1
      IF (iLine == 1) CYCLE                             ! header
      READ(cLine, *, IOSTAT=iErr) cName, rX, rY, iElem, rBOS, rTOS, iLayer
      IF (iErr /= 0) THEN
        CLOSE(iUnit)
        CALL DefaultLogger%SetLastMessage('Cannot read line '//TRIM(IntToText(iLine))// &
             ' of '//TRIM(cWellFile)//': NAME X Y ELEMENT BOS TOS LAYER expected', &
             f_iFatal, cModName)
        iStat = -1; RETURN
      END IF
      iW = iW + 1
      cNames(iW) = UpperCase(ADJUSTL(cName))
      iOrder(iW) = iW

      IF (iLayer >= 1 .AND. iLayer <= iNL) THEN
        rW(iLayer, iW) = 1.0D0
        CYCLE
      ELSE IF (iLayer /= -1) THEN
        CLOSE(iUnit)
        CALL DefaultLogger%SetLastMessage('Well '//TRIM(cName)//': LAYER must be -1 (use the screen)'// &
             ' or a layer from 1 to '//TRIM(IntToText(iNL)), f_iFatal, cModName)
        iStat = -1; RETURN
      END IF

      ! Aquifer top, bottom and Kh at the well (FE interpolation in its element)
      IF (iElem < 1 .OR. iElem > SIZE(iElemIndex)) THEN
        k = 0
      ELSE
        k = iElemIndex(iElem)
      END IF
      IF (k == 0) THEN
        CLOSE(iUnit)
        CALL DefaultLogger%SetLastMessage('Well '//TRIM(cName)//': element '// &
             TRIM(IntToText(iElem))//' is not in the model', f_iFatal, cModName)
        iStat = -1; RETURN
      END IF
      iNV = AppGrid%NVertex(k)
      IF (ALLOCATED(rCoeff)) DEALLOCATE(rCoeff, iV)
      ALLOCATE(rCoeff(iNV), iV(iNV))
      iV = AppGrid%Vertex(1:iNV, k)
      CALL AppGrid%FEInterpolate_AtCell(k, rX*rFactXY, rY*rFactXY, rCoeff)
      rTop = MATMUL(rCoeff, Strat%TopElev(iV, :))
      rBot = MATMUL(rCoeff, Strat%BottomElev(iV, :))
      rKhW = MATMUL(rCoeff, rKh(iV, :))

      ! Transmissivity of the screened part of each aquifer layer
      rW(:, iW) = MAX(0.0D0, MIN(rTOS, rTop) - MAX(rBOS, rBot)) * rKhW
      IF (SUM(rW(:, iW)) > 0.0D0) THEN
        rW(:, iW) = rW(:, iW) / SUM(rW(:, iW))
      ELSE
        ! No transmissive overlap: the layer nearest to the screen's mid point
        rMid  = 0.5D0 * (rTOS + rBOS)
        rBest = HUGE(1.0D0)
        k = iNL
        DO i = 1, iNL
          IF (rTop(i) <= rBot(i)) CYCLE                 ! layer absent here
          rDist = MAX(0.0D0, rMid - rTop(i), rBot(i) - rMid)
          IF (rDist < rBest) THEN
            rBest = rDist
            k = i
          END IF
        END DO
        rW(:, iW) = 0.0D0
        rW(k, iW) = 1.0D0
      END IF
    END DO
    CLOSE(iUnit)

    ! Sort by name for lookup; names must be unique
    IF (iW > 1) CALL SortStringsIndex(cNames, iOrder, 1, iW)
    DO i = 2, iW
      IF (cNames(i) == cNames(i-1)) THEN
        CALL DefaultLogger%SetLastMessage('Well '//TRIM(cNames(i))//' is listed twice in '// &
             TRIM(cWellFile), f_iFatal, cModName)
        iStat = -1; RETURN
      END IF
    END DO
    This%iNWells = iW
    CALL MOVE_ALLOC(cNames, This%cNames)
    ALLOCATE(This%rWeight(iNL, iW))
    This%rWeight = rW(:, iOrder(1:iW))

    CALL DefaultLogger%LogMessage(TRIM(IntToText(iW))//' observation wells, '// &
         TRIM(IntToText(iNL))//' layers: transmissivity weights computed', f_iInfo, cModName)

  END SUBROUTINE New


  ! =====================================================================
  ! FindWell - Index of a well (name in upper case), 0 if not listed
  ! =====================================================================
  FUNCTION FindWell(This, cName) RESULT(iWell)
    CLASS(MultiLayerTargetType), INTENT(IN) :: This
    CHARACTER(LEN=*),            INTENT(IN) :: cName
    INTEGER :: iWell
    iWell = 0
    IF (This%iNWells > 0) iWell = BinarySearchStr(This%cNames, This%iNWells, cName)
  END FUNCTION FindWell


  SUBROUTINE Kill(This)
    CLASS(MultiLayerTargetType), INTENT(INOUT) :: This
    IF (ALLOCATED(This%cNames))  DEALLOCATE(This%cNames)
    IF (ALLOCATED(This%rWeight)) DEALLOCATE(This%rWeight)
    This%iNLayers = 0
    This%iNWells  = 0
  END SUBROUTINE Kill

END MODULE Class_MultiLayerTarget
