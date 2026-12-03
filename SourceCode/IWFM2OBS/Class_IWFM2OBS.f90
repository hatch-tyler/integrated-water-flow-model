!***********************************************************************
!  IWFM2OBS - Class_IWFM2OBS
!  Main orchestrator: input file, the four hydrograph types, layer
!  combination, time interpolation, PEST files
!
!  Combines the old iwfm2obs (time interpolation of simulated hydrographs
!  to the observation times) and MultiLayerTarget (transmissivity-weighted
!  average of the heads in the layers a well screens).
!
!  With a simulation main file on the first data line, the model's
!  hydrographs are read directly ("AUTO": the output the groundwater,
!  stream, tile drain and subsidence main files specify; or a ResultsExtract
!  input file, whose output is read). Hydrographs are named as IWFM
!  specifies them (ID HYDTYP LAYER X/NODE [Y] NAME): hydrographs with the
!  same NAME are the layers of one well. For each name:
!    - groundwater heads of a well in the multi-layer well file: the
!      transmissivity-weighted average of its layers (every layer with a
!      weight must have a hydrograph)
!    - subsidence: the sum over its layers
!    - otherwise a single hydrograph (two with one name is an error)
!  The layers are combined at every model time step (written in full to
!  <output>_ml_continuous<ext> for plotting), then interpolated in time
!  to the observations.
!  Without a simulation main file, model hydrograph SMP files are
!  interpolated as they are (no layer combination).
!***********************************************************************
MODULE Class_IWFM2OBS

  USE MessageLogger      , ONLY: MessageLoggerType , &
                                 DefaultLogger     , &
                                 LogLastMessage    , &
                                 f_iFatal          , &
                                 f_iWarn           , &
                                 f_iInfo
  USE GeneralUtilities   , ONLY: IntToText         , &
                                 NativePathName    , &
                                 UpperCase
  USE IWFM2OBS_Utilities , ONLY: StripAndClean     , &
                                 SortStringsIndex
  USE IOInterface        , ONLY: GenericFileType
  USE Class_SMP2SMP      , ONLY: SMP2SMPType       , &
                                 TokenizeSMPLine
  USE Class_HeadDifference, ONLY: HeadDifferenceType
  USE Class_MultiLayerTarget, ONLY: MultiLayerTargetType
  USE Class_HydrographReader, ONLY: HydrographReaderType
  USE Class_PESTOutput      , ONLY: PESTOutputType

  IMPLICIT NONE

  PRIVATE
  PUBLIC :: IWFM2OBSType

  CHARACTER(LEN=25), PARAMETER :: cModName = 'Class_IWFM2OBS'

  ! Hydrograph type indices (same as Class_HydrographReader)
  INTEGER, PARAMETER :: iSUBSID = 1
  INTEGER, PARAMETER :: iTILEDR = 2
  INTEGER, PARAMETER :: iSTREAM = 3
  INTEGER, PARAMETER :: iGWHEAD = 4
  INTEGER, PARAMETER :: iNUMHYD = 4

  CHARACTER(LEN=12), PARAMETER :: cHydName(4) = &
       (/ 'Subsidence  ', 'Tile Drain  ', 'Stream      ', 'Groundwater ' /)

  ! =====================================================================
  ! HydTypeConfigType - Configuration for one hydrograph type
  ! =====================================================================
  TYPE :: HydTypeConfigType
    CHARACTER(LEN=500) :: cHydFile  = ' '   ! AUTO, ResultsExtract input, or model SMP file
    CHARACTER(LEN=500) :: cObsFile  = ' '   ! Observation SMP file
    CHARACTER(LEN=500) :: cOutFile  = ' '   ! Output SMP file
    REAL(8)            :: rThreshold = 1.0D0 ! Extrapolation threshold (days)
    CHARACTER(LEN=500) :: cInsFile  = ' '   ! PEST instruction file (blank = none)
    CHARACTER(LEN=500) :: cPCFFile  = ' '   ! PEST PCF file (blank = none)
    LOGICAL            :: lActive   = .FALSE.
    LOGICAL            :: lDirect   = .FALSE. ! model hydrographs read directly (not an SMP file)
  END TYPE HydTypeConfigType

  ! =====================================================================
  ! IWFM2OBSType - Main orchestrator
  ! =====================================================================
  TYPE :: IWFM2OBSType
    TYPE(HydTypeConfigType)      :: HydConfig(iNUMHYD)
    TYPE(SMP2SMPType)            :: Interp
    TYPE(HeadDifferenceType)     :: HeadDiff
    TYPE(MultiLayerTargetType)   :: MultiLayer
    TYPE(HydrographReaderType)   :: HydReader
    LOGICAL                      :: lMultiLayer = .FALSE.
    LOGICAL                      :: lHeadDiff   = .FALSE.
    LOGICAL                      :: lModelMode  = .FALSE.
    CHARACTER(LEN=500)           :: cSimMainFile = ' '
    CHARACTER(LEN=500)           :: cHDiffFile  = ' '
    CHARACTER(LEN=500)           :: cObsWellFile = ' '
    REAL(8)                      :: rFactXY      = 1.0D0
  CONTAINS
    PROCEDURE, PASS :: New
    PROCEDURE, PASS :: Run
    PROCEDURE, PASS :: Kill
  END TYPE IWFM2OBSType

CONTAINS


  ! =====================================================================
  ! New - Read input file and initialize
  !
  !   Simulation main file (blank: model SMP files), date format, four
  !   hydrograph blocks of 6 lines (groundwater, stream, tile drain,
  !   subsidence), head differences (Y/N [+ file]), multi-layer target
  !   (Y/N [+ observation well file + FACTXY]); see iwfm2obs_template.in
  ! =====================================================================
  SUBROUTINE New(This, cInputFile, iStat)
    CLASS(IWFM2OBSType), INTENT(INOUT) :: This
    CHARACTER(LEN=*),    INTENT(IN)    :: cInputFile
    INTEGER,             INTENT(OUT)   :: iStat

    TYPE(GenericFileType) :: InFile
    CHARACTER(LEN=500) :: cLine, cClean
    CHARACTER(LEN=1)   :: cYN
    CHARACTER(LEN=500) :: cWorkDir
    INTEGER            :: iErr, iDateSpec, iHyd, i, iPos

    iStat = 0

    ! Working directory from input file path
    cWorkDir = cInputFile
    iPos = MAX(SCAN(cWorkDir, '/\', BACK=.TRUE.), 0)
    IF (iPos > 0) THEN
      cWorkDir = cWorkDir(1:iPos)
    ELSE
      cWorkDir = '.'
    END IF

    CALL InFile%New(FileName=cInputFile, InputFile=.TRUE., IsTSFile=.FALSE., &
                    Descriptor='IWFM2OBS input', iStat=iStat)
    IF (iStat == -1) RETURN

    ! ---- Simulation main file (first data line) and date format ----
    CALL InFile%ReadData(cLine, iStat)
    IF (iStat == -1) RETURN
    CALL StripAndClean(cLine, cClean)
    IF (TRIM(cClean) == '1' .OR. TRIM(cClean) == '2') THEN
      READ(cClean, *, IOSTAT=iErr) iDateSpec
    ELSE
      IF (LEN_TRIM(cClean) > 0) THEN
        This%cSimMainFile = cClean
        This%lModelMode   = .TRUE.
      END IF
      CALL InFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) RETURN
      CALL StripAndClean(cLine, cClean)
      READ(cClean, *, IOSTAT=iErr) iDateSpec
    END IF
    IF (iErr /= 0 .OR. (iDateSpec /= 1 .AND. iDateSpec /= 2)) THEN
      CALL DefaultLogger%SetLastMessage('Invalid date format (must be 1 or 2)', &
           f_iFatal, cModName)
      iStat = -1; RETURN
    END IF
    CALL This%Interp%Init(DefaultLogger, iDateSpec)

    ! ---- 4 hydrograph type blocks (6 lines each) ----
    DO iHyd = iGWHEAD, iSUBSID, -1
      CALL InFile%ReadData(cLine, iStat)
      IF (iStat == -1) THEN
        CALL DefaultLogger%SetLastMessage('Error reading '//TRIM(cHydName(iHyd))// &
             ' hydrograph file path', f_iFatal, cModName)
        RETURN
      END IF
      CALL StripAndClean(cLine, cClean)

      IF (LEN_TRIM(cClean) == 0) THEN
        DO i = 1, 5
          CALL InFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) RETURN
        END DO
        CYCLE
      END IF

      This%HydConfig(iHyd)%cHydFile = cClean
      This%HydConfig(iHyd)%lActive  = .TRUE.

      CALL InFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) RETURN
      CALL StripAndClean(cLine, This%HydConfig(iHyd)%cObsFile)
      CALL InFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) RETURN
      CALL StripAndClean(cLine, This%HydConfig(iHyd)%cOutFile)
      CALL InFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) RETURN
      CALL StripAndClean(cLine, cClean)
      READ(cClean, *, IOSTAT=iErr) This%HydConfig(iHyd)%rThreshold
      IF (iErr /= 0) This%HydConfig(iHyd)%rThreshold = 1.0D0
      CALL InFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) RETURN
      CALL StripAndClean(cLine, This%HydConfig(iHyd)%cInsFile)
      CALL InFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) RETURN
      CALL StripAndClean(cLine, This%HydConfig(iHyd)%cPCFFile)
    END DO

    ! ---- Head differences (Y/N, then file path if Y) ----
    CALL InFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) RETURN
    CALL StripAndClean(cLine, cClean)
    cYN = UpperCase(cClean(1:1))
    IF (cYN == 'Y') THEN
      This%lHeadDiff = .TRUE.
      CALL InFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) RETURN
      CALL StripAndClean(cLine, This%cHDiffFile)
    END IF

    ! ---- Multi-layer target (Y/N, then observation well file and FACTXY) ----
    CALL InFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) RETURN
    CALL StripAndClean(cLine, cClean)
    cYN = UpperCase(cClean(1:1))
    IF (cYN == 'Y') THEN
      This%lMultiLayer = .TRUE.
      CALL InFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) RETURN
      CALL StripAndClean(cLine, This%cObsWellFile)
      CALL InFile%ReadData(cLine, iStat)
      IF (iStat == 0) THEN
        CALL StripAndClean(cLine, cClean)
        READ(cClean, *, IOSTAT=iErr) This%rFactXY
      END IF
      IF (iStat /= 0 .OR. iErr /= 0) THEN
        CALL DefaultLogger%SetLastMessage('Multi-layer target: the line after the observation '// &
             'well file must be FACTXY, the factor that converts the well coordinates to '// &
             'model units (the element, node, stratigraphy and groundwater file lines are '// &
             'no longer needed: they are read from the simulation)', f_iFatal, cModName)
        iStat = -1; RETURN
      END IF
    END IF
    CALL InFile%Kill()

    ! ---- Model hydrographs: discover the model's output, or ResultsExtract output ----
    IF (This%lModelMode) THEN
      CALL DefaultLogger%LogMessage('Model discovery mode: parsing simulation main file...', &
           f_iInfo, cModName)
      CALL This%HydReader%DiscoverModelFiles(This%cSimMainFile, cWorkDir, iDateSpec, iStat)
      IF (iStat /= 0) THEN
        CALL LogLastMessage()
        CALL DefaultLogger%SetLastMessage('Failed to discover model files from: '// &
             TRIM(This%cSimMainFile), f_iFatal, cModName)
        RETURN
      END IF
      DO iHyd = 1, iNUMHYD
        ASSOCIATE (Cfg => This%HydConfig(iHyd))
          IF (.NOT. Cfg%lActive) CYCLE
          IF (UpperCase(Cfg%cHydFile) == 'AUTO') THEN
            Cfg%lDirect = This%HydReader%HydInfo(iHyd)%lActive
          ELSE IF (IsResultsExtractInput(Cfg%cHydFile)) THEN
            CALL This%HydReader%ReadResultsExtractInput(iHyd, Cfg%cHydFile, iStat)
            IF (iStat /= 0) RETURN
            Cfg%lDirect = .TRUE.
          END IF
          IF (Cfg%lDirect) CALL DefaultLogger%LogMessage('  '//TRIM(cHydName(iHyd))// &
               ': '//TRIM(IntToText(This%HydReader%HydInfo(iHyd)%iNHyd))//' hydrographs in '// &
               TRIM(This%HydReader%HydInfo(iHyd)%cOutFilePath), f_iInfo, cModName)
        END ASSOCIATE
      END DO
    END IF

    ! ---- Multi-layer target: layer weights from the model ----
    IF (This%lMultiLayer) THEN
      IF (.NOT. This%HydConfig(iGWHEAD)%lDirect) THEN
        CALL DefaultLogger%SetLastMessage('Multi-layer target needs the groundwater '// &
             'hydrographs of the model: give the simulation main file on the first line '// &
             'and AUTO or a ResultsExtract input file as the groundwater hydrograph file', &
             f_iFatal, cModName)
        iStat = -1; RETURN
      END IF
      CALL This%MultiLayer%New(This%HydReader%cPPBinaryFile, This%HydReader%cGWMainFile, &
           This%HydReader%cSimDir, This%HydReader%cBeginDateTime, This%HydReader%cEndDateTime, &
           This%HydReader%cTimeUnit, &
           This%cObsWellFile, &
           This%rFactXY, iStat)
      IF (iStat /= 0) RETURN
    END IF

    ! ---- Head differences ----
    IF (This%lHeadDiff) THEN
      CALL This%HeadDiff%New(DefaultLogger, This%cHDiffFile, iStat)
      IF (iStat /= 0) RETURN
    END IF

  END SUBROUTINE New


  ! =====================================================================
  ! IsResultsExtractInput - .TRUE. if the file's second data line is a
  !   ResultsExtract DATATYPE (HEAD, SUBSIDENCE, ...); an SMP file has a
  !   date there
  ! =====================================================================
  FUNCTION IsResultsExtractInput(cFile) RESULT(lRE)
    CHARACTER(LEN=*), INTENT(IN) :: cFile
    LOGICAL :: lRE
    CHARACTER(LEN=1000) :: cLine, cClean
    CHARACTER(LEN=30)   :: cTok
    INTEGER :: iUnit, iErr, n

    lRE = .FALSE.
    OPEN(NEWUNIT=iUnit, FILE=NativePathName(cFile), STATUS='OLD', ACTION='READ', IOSTAT=iErr)
    IF (iErr /= 0) RETURN
    n = 0
    DO
      READ(iUnit, '(A)', IOSTAT=iErr) cLine
      IF (iErr /= 0) EXIT
      IF (LEN_TRIM(cLine) == 0 .OR. SCAN(cLine(1:1), 'Cc*') > 0) CYCLE
      n = n + 1
      IF (n < 2) CYCLE
      CALL StripAndClean(cLine, cClean)
      READ(cClean, *, IOSTAT=iErr) cTok
      cTok = UpperCase(cTok)
      lRE  = (cTok == 'HEAD' .OR. cTok(1:10) == 'SUBSIDENCE')
      EXIT
    END DO
    CLOSE(iUnit)
  END FUNCTION IsResultsExtractInput


  ! =====================================================================
  ! Run - Execute the interpolation workflow
  ! =====================================================================
  SUBROUTINE Run(This, iStat)
    CLASS(IWFM2OBSType), INTENT(INOUT) :: This
    INTEGER,             INTENT(OUT)   :: iStat

    INTEGER :: iHyd
    LOGICAL :: lDone(iNUMHYD)

    iStat = 0
    lDone = .FALSE.

    DO iHyd = 1, iNUMHYD
      ASSOCIATE (Cfg => This%HydConfig(iHyd))
        IF (.NOT. Cfg%lActive) CYCLE
        CALL DefaultLogger%LogMessage('Processing '//TRIM(cHydName(iHyd))//' hydrographs...', &
             f_iInfo, cModName)

        IF (Cfg%lDirect) THEN
          CALL ProcessDirect(This, iHyd, iStat)
          IF (iStat /= 0) RETURN                  ! input errors (names, layers) are fatal
        ELSE IF (UpperCase(Cfg%cHydFile) == 'AUTO') THEN
          CALL DefaultLogger%LogMessage('  '//TRIM(cHydName(iHyd))// &
               ': AUTO specified but no hydrograph output found - skipping', f_iWarn, cModName)
          CYCLE
        ELSE
          CALL This%Interp%Interpolate(Cfg%cObsFile, Cfg%cHydFile, Cfg%cOutFile, &
                                       Cfg%rThreshold, iStat)
          IF (iStat /= 0) THEN
            CALL LogLastMessage()
            CALL DefaultLogger%LogMessage('  Error processing '//TRIM(cHydName(iHyd)), &
                 f_iWarn, cModName)
            iStat = 0
            CYCLE
          END IF
        END IF
        lDone(iHyd) = .TRUE.
      END ASSOCIATE
    END DO

    ! Groundwater output with multi-layer target: also as <output>_ml<ext>
    ! (same contents; the name CalcTypeHyd and PEST setups use)
    IF (This%lMultiLayer .AND. lDone(iGWHEAD)) &
      CALL CopyFile(This%HydConfig(iGWHEAD)%cOutFile, SuffixedName(This%HydConfig(iGWHEAD)%cOutFile, '_ml'))

    ! PEST instruction / PCF files from the output SMP files
    DO iHyd = 1, iNUMHYD
      IF (.NOT. lDone(iHyd)) CYCLE
      IF (LEN_TRIM(This%HydConfig(iHyd)%cInsFile) == 0) CYCLE
      CALL WritePESTFiles(This%HydConfig(iHyd), cHydName(iHyd), iStat)
      IF (iStat /= 0) THEN
        CALL LogLastMessage()
        CALL DefaultLogger%LogMessage('  Error writing PEST files for '//TRIM(cHydName(iHyd)), &
             f_iWarn, cModName)
        iStat = 0
      END IF
    END DO

  END SUBROUTINE Run


  ! =====================================================================
  ! SuffixedName - file name with a suffix before its extension
  ! =====================================================================
  FUNCTION SuffixedName(cFile, cSuffix) RESULT(cOut)
    CHARACTER(LEN=*), INTENT(IN) :: cFile, cSuffix
    CHARACTER(LEN=500) :: cOut
    INTEGER :: iDot
    iDot = SCAN(cFile, '.', BACK=.TRUE.)
    IF (iDot > SCAN(cFile, '/\', BACK=.TRUE.)) THEN
      cOut = cFile(1:iDot-1)//cSuffix//TRIM(cFile(iDot:))
    ELSE
      cOut = TRIM(cFile)//cSuffix
    END IF
  END FUNCTION SuffixedName


  SUBROUTINE CopyFile(cFrom, cTo)
    CHARACTER(LEN=*), INTENT(IN) :: cFrom, cTo
    CHARACTER(LEN=1000) :: cLine
    INTEGER :: iIn, iOut, iErr
    OPEN(NEWUNIT=iIn, FILE=NativePathName(cFrom), STATUS='OLD', ACTION='READ', IOSTAT=iErr)
    IF (iErr /= 0) RETURN
    OPEN(NEWUNIT=iOut, FILE=NativePathName(cTo), STATUS='REPLACE', IOSTAT=iErr)
    IF (iErr == 0) THEN
      DO
        READ(iIn, '(A)', IOSTAT=iErr) cLine
        IF (iErr /= 0) EXIT
        WRITE(iOut, '(A)') TRIM(cLine)
      END DO
      CLOSE(iOut)
      CALL DefaultLogger%LogMessage('Copied '//TRIM(cFrom)//' -> '//TRIM(cTo), f_iInfo, cModName)
    END IF
    CLOSE(iIn)
  END SUBROUTINE CopyFile


  ! =====================================================================
  ! WritePESTFiles - PEST instruction file (and PCF file) for one
  !   hydrograph type, generated from its output SMP file.
  !   Each output line becomes observation NAME = ID_NNNN (NNNN = the
  !   line's sequence number for that ID). The instruction reads the
  !   value from its exact columns in that line. The PCF line pairs NAME
  !   with the observed value of the same ID/date/time in the
  !   observation SMP file.
  ! =====================================================================
  SUBROUTINE WritePESTFiles(Config, cHydLabel, iStat)
    TYPE(HydTypeConfigType), INTENT(IN)  :: Config
    CHARACTER(LEN=*),        INTENT(IN)  :: cHydLabel
    INTEGER,                 INTENT(OUT) :: iStat

    TYPE(PESTOutputType)          :: PEST
    CHARACTER(LEN=1000)           :: cLine
    CHARACTER(LEN=100)            :: cTok(5)
    CHARACTER(LEN=60)             :: cName, cPrevID, cID
    CHARACTER(LEN=60),ALLOCATABLE :: cObsID(:), cIDs(:), cTmp(:)
    CHARACTER(LEN=12),ALLOCATABLE :: cObsDate(:), cObsTime(:)
    REAL(8),ALLOCATABLE           :: rObsVal(:)
    INTEGER,ALLOCATABLE           :: iSeq(:), iTmp(:)
    INTEGER :: iUnit, iErr, nTok, nObs, k, iObsPtr, iFound, nIDs, iID, iT, nLines, nMissing, nLong
    REAL(8) :: rVal

    iStat = 0

    !Observation records (for PCF values): count, then load
    OPEN(NEWUNIT=iUnit, FILE=NativePathName(TRIM(Config%cObsFile)), STATUS='OLD', IOSTAT=iErr)
    IF (iErr /= 0) THEN
      CALL DefaultLogger%SetLastMessage('Cannot open observation file: '//TRIM(Config%cObsFile), f_iFatal, cModName)
      iStat = -1; RETURN
    END IF
    nObs = 0
    DO
      READ(iUnit, '(A)', IOSTAT=iErr) cLine
      IF (iErr /= 0) EXIT
      CALL TokenizeSMPLine(cLine, cTok, nTok)
      IF (nTok >= 4) nObs = nObs + 1
    END DO
    ALLOCATE(cObsID(MAX(nObs,1)), cObsDate(MAX(nObs,1)), cObsTime(MAX(nObs,1)), rObsVal(MAX(nObs,1)))
    REWIND(iUnit)
    k = 0
    DO
      READ(iUnit, '(A)', IOSTAT=iErr) cLine
      IF (iErr /= 0) EXIT
      CALL TokenizeSMPLine(cLine, cTok, nTok)
      IF (nTok < 4) CYCLE
      READ(cTok(4), *, IOSTAT=iErr) rVal
      IF (iErr /= 0) CYCLE
      k = k + 1
      cObsID(k)   = UpperCase(cTok(1))
      cObsDate(k) = cTok(2)
      cObsTime(k) = cTok(3)
      rObsVal(k)  = rVal
    END DO
    nObs = k
    CLOSE(iUnit)

    !Open PEST files
    CALL PEST%New(DefaultLogger, Config%cInsFile, Config%cPCFFile, iStat)
    IF (iStat /= 0) RETURN

    !Walk the output SMP file
    OPEN(NEWUNIT=iUnit, FILE=NativePathName(TRIM(Config%cOutFile)), STATUS='OLD', IOSTAT=iErr)
    IF (iErr /= 0) THEN
      CALL DefaultLogger%SetLastMessage('Cannot open output file: '//TRIM(Config%cOutFile), f_iFatal, cModName)
      CALL PEST%Kill()
      iStat = -1; RETURN
    END IF
    ALLOCATE(cIDs(16), iSeq(16))
    nIDs = 0;  iID = 0;  cPrevID = ' '
    iObsPtr = 1;  nLines = 0;  nMissing = 0;  nLong = 0
    DO
      READ(iUnit, '(A)', IOSTAT=iErr) cLine
      IF (iErr /= 0) EXIT
      CALL TokenizeSMPLine(cLine, cTok, nTok)
      IF (nTok < 4) CYCLE
      cID = UpperCase(cTok(1))

      !Sequence number of this line for its ID
      IF (cID /= cPrevID) THEN
        cPrevID = cID
        iID = 0
        DO k = 1, nIDs
          IF (cIDs(k) == cID) THEN; iID = k; EXIT; END IF
        END DO
        IF (iID == 0) THEN
          IF (nIDs == SIZE(cIDs)) THEN
            !Grow explicitly (code is compiled with /assume:norealloc_lhs)
            ALLOCATE(cTmp(2*nIDs), iTmp(2*nIDs))
            cTmp(1:nIDs) = cIDs;  iTmp(1:nIDs) = iSeq
            CALL MOVE_ALLOC(cTmp, cIDs)
            CALL MOVE_ALLOC(iTmp, iSeq)
          END IF
          nIDs = nIDs + 1;  iID = nIDs
          cIDs(iID) = cID;  iSeq(iID) = 0
        END IF
      END IF
      iSeq(iID) = iSeq(iID) + 1
      WRITE(cName, '(A,A,I4.4)') TRIM(cTok(1)), '_', iSeq(iID)
      IF (LEN_TRIM(cName) > 20) nLong = nLong + 1

      !Value field: 3 blanks after the 8-character time, 15 characters wide
      !(see SMP2SMPType%WriteSMPLine)
      iT = INDEX(cLine, TRIM(cTok(3)))
      CALL PEST%WriteInsLine(cName, iT+11, iT+25)
      nLines = nLines + 1

      !Observed value: same ID, date and time (records are normally in the same order)
      iFound = 0
      DO k = iObsPtr, nObs
        IF (cObsID(k) == cID .AND. cObsDate(k) == cTok(2) .AND. cObsTime(k) == cTok(3)) THEN
          iFound = k; EXIT
        END IF
      END DO
      IF (iFound == 0) THEN
        DO k = 1, MIN(iObsPtr-1, nObs)
          IF (cObsID(k) == cID .AND. cObsDate(k) == cTok(2) .AND. cObsTime(k) == cTok(3)) THEN
            iFound = k; EXIT
          END IF
        END DO
      END IF
      IF (iFound > 0) THEN
        CALL PEST%WritePCFLine(cName, rObsVal(iFound))
        iObsPtr = iFound + 1
      ELSE
        nMissing = nMissing + 1
      END IF
    END DO
    CLOSE(iUnit)
    CALL PEST%Kill()

    CALL DefaultLogger%LogMessage('  '//TRIM(cHydLabel)//': PEST instruction file '//TRIM(Config%cInsFile)// &
         ' ('//TRIM(IntToText(nLines))//' observations)', f_iInfo, cModName)
    IF (nMissing > 0) CALL DefaultLogger%LogMessage('  '//TRIM(cHydLabel)//': '//TRIM(IntToText(nMissing))// &
         ' output lines had no matching observation record; no PCF value written for them', f_iWarn, cModName)
    IF (nLong > 0) CALL DefaultLogger%LogMessage('  '//TRIM(cHydLabel)//': '//TRIM(IntToText(nLong))// &
         ' observation names exceed 20 characters (limit for classic PEST; PEST++ allows longer)', f_iWarn, cModName)

  END SUBROUTINE WritePESTFiles


  ! =====================================================================
  ! ProcessDirect - Model hydrographs -> layer combination -> time
  !   interpolation to the observations, for one hydrograph type
  ! =====================================================================
  SUBROUTINE ProcessDirect(This, iHyd, iStat)
    CLASS(IWFM2OBSType), INTENT(INOUT) :: This
    INTEGER,             INTENT(IN)    :: iHyd
    INTEGER,             INTENT(OUT)   :: iStat

    INTEGER, PARAMETER :: iObsUnit = 106
    CHARACTER(LEN=25), ALLOCATABLE :: cObsIDs(:)
    INTEGER :: iNObsIDs, iErr

    iStat = 0
    ASSOCIATE (Cfg => This%HydConfig(iHyd), Rd => This%HydReader)

      ! Observation IDs
      OPEN(UNIT=iObsUnit, FILE=NativePathName(Cfg%cObsFile), STATUS='OLD', IOSTAT=iErr)
      IF (iErr /= 0) THEN
        CALL DefaultLogger%SetLastMessage('Cannot open observation file: '// &
             TRIM(Cfg%cObsFile), f_iFatal, cModName)
        iStat = -1; RETURN
      END IF
      CALL This%Interp%ReadSMPIDs(Cfg%cObsFile, iObsUnit, cObsIDs, iNObsIDs, iStat)
      CLOSE(iObsUnit)
      IF (iStat /= 0) RETURN
      CALL DefaultLogger%LogMessage('  Loaded '//TRIM(IntToText(iNObsIDs))// &
           ' observation IDs from '//TRIM(Cfg%cObsFile), f_iInfo, cModName)

      ! Model hydrographs of these names (all their layers)
      CALL Rd%ReadHydrographData(iHyd, cObsIDs, iNObsIDs, iStat)
      IF (iStat /= 0) RETURN
      IF (Rd%iNFiltered == 0 .OR. Rd%iNTimes == 0) THEN
        CALL DefaultLogger%LogMessage('  No matching data found, skipping interpolation', &
             f_iWarn, cModName)
        RETURN
      END IF

      ! One series per name, at every model time step
      CALL CombineLayers(This, iHyd, iStat)
      IF (iStat /= 0) RETURN

      ! Time interpolation to the observations
      CALL This%Interp%InterpolateDirect(Cfg%cObsFile, Cfg%cOutFile, Cfg%rThreshold, &
           Rd%cFilteredIDs, Rd%iNFiltered, Rd%rModelData, Rd%iModelDays, Rd%iModelSecs, &
           Rd%iNTimes, iStat)
    END ASSOCIATE

  END SUBROUTINE ProcessDirect


  ! =====================================================================
  ! CombineLayers - Replace the hydrographs read (one per name and layer)
  !   by one series per name:
  !     groundwater, well in the multi-layer well file: sum of w(k) * h(k)
  !       over the layers with a weight w(k) > 0
  !     subsidence: sum over the layers
  !     otherwise: the single hydrograph of that name
  !   When layers were combined, all time steps are also written to
  !   <output>_ml_continuous<ext>.
  ! =====================================================================
  SUBROUTINE CombineLayers(This, iHyd, iStat)
    CLASS(IWFM2OBSType), TARGET, INTENT(INOUT) :: This
    INTEGER,                     INTENT(IN)    :: iHyd
    INTEGER,                     INTENT(OUT)   :: iStat

    TYPE(HydrographReaderType), POINTER :: Rd
    CHARACTER(LEN=25), ALLOCATABLE :: cSorted(:), cNew(:)
    INTEGER,           ALLOCATABLE :: iOrder(:), iFirst(:)
    REAL(8),           ALLOCATABLE :: rNew(:,:)
    INTEGER :: n, nG, g, i, j, k, a, b, iW, iCol, iUnit, iErr, nMissing, iMissUnit, iDot
    LOGICAL :: lCombined, lMissOpen
    CHARACTER(LEN=500) :: cContFile, cMissFile
    CHARACTER(LEN=25)  :: cFirstMissing
    CHARACTER(LEN=20)  :: cWhat

    iStat = 0
    Rd => This%HydReader
    n  =  Rd%iNFiltered

    ! Group the columns by name
    ALLOCATE(cSorted(n), iOrder(n), iFirst(n+1))
    cSorted = Rd%cFilteredIDs(1:n)
    iOrder  = [(i, i=1, n)]
    IF (n > 1) CALL SortStringsIndex(cSorted, iOrder, 1, n)
    nG = 0
    DO i = 1, n
      IF (i == 1) THEN
        nG = 1;  iFirst(1) = 1
      ELSE IF (cSorted(i) /= cSorted(i-1)) THEN
        nG = nG + 1;  iFirst(nG) = i
      END IF
    END DO
    iFirst(nG+1) = n + 1

    ALLOCATE(cNew(nG), rNew(Rd%iNTimes, nG))
    rNew      = 0.0D0
    lCombined = .FALSE.
    nMissing  = 0
    DO g = 1, nG
      a = iFirst(g);  b = iFirst(g+1) - 1
      cNew(g) = cSorted(a)

      ! A layer may appear only once per name
      DO i = a, b
        DO j = a, i-1
          IF (Rd%iFilteredLayers(iOrder(i)) == Rd%iFilteredLayers(iOrder(j))) THEN
            CALL DefaultLogger%SetLastMessage('Hydrograph name '//TRIM(cNew(g))// &
                 ' is used more than once for layer '// &
                 TRIM(IntToText(Rd%iFilteredLayers(iOrder(i)))), f_iFatal, cModName)
            iStat = -1; RETURN
          END IF
        END DO
      END DO

      iW = 0
      IF (iHyd == iGWHEAD .AND. This%lMultiLayer) iW = This%MultiLayer%FindWell(cNew(g))

      IF (iW > 0) THEN
        ! Transmissivity-weighted head
        DO k = 1, This%MultiLayer%iNLayers
          IF (This%MultiLayer%rWeight(k, iW) <= 0.0D0) CYCLE
          iCol = 0
          DO i = a, b
            IF (Rd%iFilteredLayers(iOrder(i)) == k) iCol = iOrder(i)
          END DO
          IF (iCol == 0) THEN
            CALL DefaultLogger%SetLastMessage('Well '//TRIM(cNew(g))//' screens layer '// &
                 TRIM(IntToText(k))//' (weight '//TRIM(RealText(This%MultiLayer%rWeight(k, iW)))// &
                 '), but there is no hydrograph of it in that layer', f_iFatal, cModName)
            iStat = -1; RETURN
          END IF
          rNew(:, g) = rNew(:, g) + This%MultiLayer%rWeight(k, iW) * Rd%rModelData(1:Rd%iNTimes, iCol)
        END DO
        lCombined = .TRUE.
      ELSE IF (iHyd == iSUBSID) THEN
        ! Subsidence of all layers
        DO i = a, b
          rNew(:, g) = rNew(:, g) + Rd%rModelData(1:Rd%iNTimes, iOrder(i))
        END DO
        IF (b > a) lCombined = .TRUE.
      ELSE IF (b == a) THEN
        rNew(:, g) = Rd%rModelData(1:Rd%iNTimes, iOrder(a))
      ELSE IF (iHyd == iGWHEAD) THEN
        ! Several layers but no screen: listed (all of them) in <output>_missing_wells.txt, then fatal
        IF (nMissing == 0) THEN
          iDot = SCAN(This%HydConfig(iHyd)%cOutFile, '.', BACK=.TRUE.)
          IF (iDot > SCAN(This%HydConfig(iHyd)%cOutFile, '/\', BACK=.TRUE.)) THEN
            cMissFile = This%HydConfig(iHyd)%cOutFile(1:iDot-1)//'_missing_wells.txt'
          ELSE
            cMissFile = TRIM(This%HydConfig(iHyd)%cOutFile)//'_missing_wells.txt'
          END IF
          OPEN(NEWUNIT=iMissUnit, FILE=NativePathName(cMissFile), STATUS='REPLACE', IOSTAT=iErr)
          lMissOpen = (iErr == 0)
          IF (lMissOpen) WRITE(iMissUnit, '(A)') 'Name                      Layers with a hydrograph'
          cFirstMissing = cNew(g)
        END IF
        nMissing = nMissing + 1
        IF (lMissOpen) WRITE(iMissUnit, '(A25,1X,*(I0,:,1X))') cNew(g), &
             PACK([(k, k=1, MAXVAL(Rd%iFilteredLayers(iOrder(a:b))))], &
                  [(ANY(Rd%iFilteredLayers(iOrder(a:b)) == k), k=1, MAXVAL(Rd%iFilteredLayers(iOrder(a:b))))])
      ELSE
        CALL DefaultLogger%SetLastMessage('Hydrograph name '//TRIM(cNew(g))//' is used for '// &
             TRIM(IntToText(b-a+1))//' hydrographs', f_iFatal, cModName)
        iStat = -1; RETURN
      END IF
    END DO
    IF (nMissing > 0) THEN
      IF (lMissOpen) CLOSE(iMissUnit)
      CALL DefaultLogger%SetLastMessage(TRIM(IntToText(nMissing))//' wells (first: '//TRIM(cFirstMissing)// &
           ') have hydrographs in several layers but are not in the multi-layer target''s observation '// &
           'well file '//TRIM(This%cObsWellFile)//', so their layers cannot be combined. They are '// &
           'listed in '//TRIM(cMissFile), f_iFatal, cModName)
      iStat = -1; RETURN
    END IF

    ! Replace the per-layer data
    DEALLOCATE(Rd%rModelData, Rd%cFilteredIDs, Rd%iFilteredLayers)
    CALL MOVE_ALLOC(rNew, Rd%rModelData)
    CALL MOVE_ALLOC(cNew, Rd%cFilteredIDs)
    ALLOCATE(Rd%iFilteredLayers(nG))
    Rd%iFilteredLayers = 0
    Rd%iNFiltered      = nG
    IF (.NOT. lCombined) RETURN

    cWhat = 'heads'
    IF (iHyd == iSUBSID) cWhat = 'subsidence'
    CALL DefaultLogger%LogMessage('  Combined '//TRIM(IntToText(n))//' layer hydrographs into '// &
         TRIM(IntToText(nG))//' well '//TRIM(cWhat), f_iInfo, cModName)

    ! Combined series at every time step
    cContFile = SuffixedName(This%HydConfig(iHyd)%cOutFile, '_ml_continuous')
    OPEN(NEWUNIT=iUnit, FILE=NativePathName(cContFile), STATUS='REPLACE', IOSTAT=iErr)
    IF (iErr /= 0) THEN
      CALL DefaultLogger%LogMessage('  Cannot write '//TRIM(cContFile), f_iWarn, cModName)
      RETURN
    END IF
    WRITE(iUnit, '(A25,A12,A12,A11)') 'Name', 'Date', 'Time', ' Simulated'
    DO g = 1, nG
      DO j = 1, Rd%iNTimes
        WRITE(iUnit, '(A25,A10,2X,A8,4X,F11.5)') Rd%cFilteredIDs(g), &
             DateText(This%Interp%iDateSpec, Rd%iModelDays(j)), '00:00:00', Rd%rModelData(j, g)
      END DO
    END DO
    CLOSE(iUnit)
    CALL DefaultLogger%LogMessage('  Wrote '//TRIM(cContFile)//' ('//TRIM(IntToText(nG))// &
         ' wells x '//TRIM(IntToText(Rd%iNTimes))//' time steps)', f_iInfo, cModName)

  END SUBROUTINE CombineLayers


  FUNCTION DateText(iDateSpec, iJulDay) RESULT(cDate)
    USE TimeSeriesUtilities, ONLY: JulianDateToDayMonthYear
    INTEGER, INTENT(IN) :: iDateSpec, iJulDay
    CHARACTER(LEN=10) :: cDate
    INTEGER :: iDay, iMon, iYear, iErr
    CALL JulianDateToDayMonthYear(iJulDay, iDay, iMon, iYear, iErr)
    IF (iDateSpec == 1) THEN
      WRITE(cDate, '(I2.2,A1,I2.2,A1,I4.4)') iDay, '/', iMon, '/', iYear
    ELSE
      WRITE(cDate, '(I2.2,A1,I2.2,A1,I4.4)') iMon, '/', iDay, '/', iYear
    END IF
  END FUNCTION DateText


  FUNCTION RealText(r) RESULT(c)
    REAL(8), INTENT(IN) :: r
    CHARACTER(LEN=20) :: c
    WRITE(c, '(F8.4)') r
    c = ADJUSTL(c)
  END FUNCTION RealText


  ! =====================================================================
  ! Kill - Clean up
  ! =====================================================================
  SUBROUTINE Kill(This)
    CLASS(IWFM2OBSType), INTENT(INOUT) :: This

    CALL This%HeadDiff%Kill()
    CALL This%MultiLayer%Kill()
    CALL This%HydReader%Kill()

  END SUBROUTINE Kill

END MODULE Class_IWFM2OBS
