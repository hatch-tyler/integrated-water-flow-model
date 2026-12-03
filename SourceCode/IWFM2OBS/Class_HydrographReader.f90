!***********************************************************************
!  IWFM2OBS - Class_HydrographReader
!  Model file discovery (simulation main → component files → .out paths)
!  and reading of hydrograph output files into memory.
!
!  Hydrographs are identified as IWFM specifies them, in the groundwater
!  and subsidence main files and in ResultsExtract input files alike:
!    ID  HYDTYP  LAYER  X/NODE  [Y]  NAME
!  NAME is the observation (well) name and LAYER the model layer, so a
!  well printed in several layers has one line per layer with the same
!  name. (A name ending in "%<LAYER>", the former convention, is read as
!  the name without that suffix.)
!
!  Ports the model-file-parsing functionality from the old iwfm2obs
!  (iwfm2obs_2015) into a reusable, modern Fortran module that
!  integrates with the new IWFM2OBS architecture.
!***********************************************************************
MODULE Class_HydrographReader

  USE MessageLogger      , ONLY: MessageLoggerType , &
                                 DefaultLogger     , &
                                 f_iFatal          , &
                                 f_iWarn           , &
                                 f_iInfo
  USE GeneralUtilities   , ONLY: IntToText         , &
                                 NativePathName    , &
                                 UpperCase         , &
                                 EstablishAbsolutePathFileName
  USE TimeSeriesUtilities, ONLY: DayMonthYearToJulianDate      , &
                                 JulianDateToDayMonthYear      , &
                                 TimeStepType                  , &
                                 IncrementTimeStamp
  USE IOInterface        , ONLY: GenericFileType               , &
                                 RealTSDataInFileType          , &
                                 iGetFileType_FromName         , &
                                 f_iHDF                        , &
                                 f_iDSS
  USE IWFM2OBS_Utilities , ONLY: StripAndClean                 , &
                                 SortStringsIndex              , &
                                 BinarySearchStr               , &
                                 ParseDateFromString           , &
                                 ComputeDateJulian

  IMPLICIT NONE

  PRIVATE
  PUBLIC :: HydrographReaderType

  CHARACTER(LEN=30), PARAMETER :: cModName = 'Class_HydrographReader'

  ! Hydrograph type indices (must match Class_IWFM2OBS)
  INTEGER, PARAMETER, PUBLIC :: iHR_SUBSID = 1
  INTEGER, PARAMETER, PUBLIC :: iHR_TILEDR = 2
  INTEGER, PARAMETER, PUBLIC :: iHR_STREAM = 3
  INTEGER, PARAMETER, PUBLIC :: iHR_GWHEAD = 4
  INTEGER, PARAMETER, PUBLIC :: iHR_NUMHYD = 4

  ! =====================================================================
  ! HydFileInfoType - Information about one hydrograph output
  ! =====================================================================
  TYPE :: HydFileInfoType
    INTEGER              :: iNHyd   = 0         ! number of hydrographs
    CHARACTER(LEN=500)   :: cOutFilePath = ' '   ! .out file path
    CHARACTER(LEN=25), ALLOCATABLE :: cHydIDs(:) ! bore IDs from component main
    INTEGER, ALLOCATABLE :: iLayers(:)           ! layer numbers (GW/subsidence; 0 otherwise)
    LOGICAL              :: lActive = .FALSE.
  END TYPE HydFileInfoType

  ! =====================================================================
  ! HydrographReaderType - Model discovery and .out reader
  ! =====================================================================
  TYPE :: HydrographReaderType
    CHARACTER(LEN=500)  :: cSimMainFile = ' '
    CHARACTER(LEN=500)  :: cWorkDir     = ' '
    CHARACTER(LEN=500)  :: cSimDir      = ' '  ! Simulation main file directory
    CHARACTER(LEN=500)  :: cPPBinaryFile = ' '
    CHARACTER(LEN=500)  :: cGWMainFile  = ' '
    CHARACTER(LEN=500)  :: cStreamMainFile = ' '
    CHARACTER(LEN=500)  :: cTileDrainFile = ' '
    CHARACTER(LEN=500)  :: cSubsidenceFile = ' '
    TYPE(HydFileInfoType) :: HydInfo(iHR_NUMHYD)
    ! Simulation time info
    CHARACTER(LEN=10)   :: cTimeUnit  = ' '
    CHARACTER(LEN=16)   :: cBeginDateTime = ' '  ! BDT, e.g. 09/30/1973_24:00
    CHARACTER(LEN=16)   :: cEndDateTime   = ' '  ! EDT
    INTEGER             :: iStartDay  = 0
    INTEGER             :: iStartMon  = 0
    INTEGER             :: iStartYr   = 0
    INTEGER             :: iDateSpec  = 2  ! 1=dd/mm, 2=mm/dd
    LOGICAL             :: lDiscovered = .FALSE.
    ! In-memory model data (populated by ReadDotOutFileDirect)
    REAL(8), ALLOCATABLE    :: rModelData(:,:)   ! (iNTimes, iNFiltered)
    INTEGER, ALLOCATABLE    :: iModelDays(:)     ! Julian days per timestep
    INTEGER, ALLOCATABLE    :: iModelSecs(:)     ! Seconds per timestep
    INTEGER                 :: iNTimes = 0
    CHARACTER(LEN=25), ALLOCATABLE :: cFilteredIDs(:) ! names of stored hydrographs (upper case)
    INTEGER, ALLOCATABLE    :: iFilteredLayers(:) ! their layers (0: not layered / all layers)
    INTEGER                 :: iNFiltered = 0
  CONTAINS
    PROCEDURE, PASS :: DiscoverModelFiles
    PROCEDURE, PASS :: ReadResultsExtractInput
    PROCEDURE, PASS :: ReadHydrographData
    PROCEDURE, PASS :: Kill
  END TYPE HydrographReaderType

CONTAINS

  ! =====================================================================
  ! LineLabel - IWFM input lines may carry a description after " /",
  !   e.g. "    42     / NOUTH". Returns the first word of it, upper case
  !   (blank if the line has no description).
  ! =====================================================================
  FUNCTION LineLabel(cLine) RESULT(cTag)
    CHARACTER(LEN=*), INTENT(IN) :: cLine
    CHARACTER(LEN=30)            :: cTag
    INTEGER :: iPos, iErr

    cTag = ''
    iPos = INDEX(cLine, ' /', BACK=.TRUE.)
    IF (iPos > 0) THEN
      READ(cLine(iPos+2:), *, IOSTAT=iErr) cTag
      IF (iErr /= 0) cTag = ''
      cTag = UpperCase(cTag)
    END IF
  END FUNCTION LineLabel


  ! =====================================================================
  ! LastToken - last blank-delimited word of the data part of a line
  !   (before any " /" description). Hydrograph lines end with the name:
  !   "ID NAME", "ID TYPE NAME", "ID HYDTYP LAYER NODE NAME", ...
  ! =====================================================================
  FUNCTION LastToken(cLine) RESULT(cTok)
    CHARACTER(LEN=*), INTENT(IN) :: cLine
    CHARACTER(LEN=30)            :: cTok
    INTEGER :: iPos, iEnd, iStart

    cTok = ''
    iEnd = LEN_TRIM(cLine)
    iPos = INDEX(cLine, ' /', BACK=.TRUE.)
    IF (iPos > 0) iEnd = LEN_TRIM(cLine(1:iPos))
    IF (iEnd == 0) RETURN
    iStart = SCAN(cLine(1:iEnd), ' '//CHAR(9), BACK=.TRUE.) + 1
    cTok   = cLine(iStart:iEnd)
  END FUNCTION LastToken


  ! =====================================================================
  ! ParseHydSpec - Name and layer from a hydrograph specification line
  !   "ID HYDTYP LAYER X Y NAME" or "ID HYDTYP LAYER NODE NAME"
  !   A trailing "%<LAYER>" on the name is dropped (former convention).
  ! =====================================================================
  SUBROUTINE ParseHydSpec(cLine, i, cDefault, cName, iLayer)
    CHARACTER(LEN=*), INTENT(IN)  :: cLine, cDefault
    INTEGER,          INTENT(IN)  :: i
    CHARACTER(LEN=*), INTENT(OUT) :: cName
    INTEGER,          INTENT(OUT) :: iLayer
    INTEGER          :: iID, iHydTyp, iErr, n
    CHARACTER(LEN=12) :: cSuffix

    READ(cLine, *, IOSTAT=iErr) iID, iHydTyp, iLayer
    IF (iErr /= 0) iLayer = 0
    cName = LastToken(cLine)
    IF (iLayer > 0) THEN
      cSuffix = '%'//IntToText(iLayer)
      n = LEN_TRIM(cName) - LEN_TRIM(cSuffix)
      IF (n > 0) THEN
        IF (cName(n+1:) == cSuffix) cName = cName(1:n)
      END IF
    END IF
    IF (LEN_TRIM(cName) == 0) WRITE(cName, '(A,I0)') TRIM(cDefault), i
  END SUBROUTINE ParseHydSpec


  ! =====================================================================
  ! AdvanceToLabel - read lines until the one labelled cLabel. Files
  !   without labels follow the original layout: the iFallback-th line
  !   read is returned. The number of lines between items differs between
  !   IWFM component versions, so labels are preferred when present.
  ! =====================================================================
  SUBROUTINE AdvanceToLabel(InFile, cLabel, iFallback, cLine, lFound)
    TYPE(GenericFileType)           :: InFile
    CHARACTER(LEN=*), INTENT(IN)    :: cLabel
    INTEGER,          INTENT(IN)    :: iFallback
    CHARACTER(LEN=*), INTENT(OUT)   :: cLine
    LOGICAL,          INTENT(OUT)   :: lFound
    INTEGER           :: i, iStat
    CHARACTER(LEN=30) :: cTag

    lFound = .FALSE.
    DO i = 1, MAX(iFallback,1) + 60
      CALL InFile%ReadData(cLine, iStat)
      IF (iStat == -1) RETURN
      cTag = LineLabel(cLine)
      IF (cTag == cLabel) THEN
        lFound = .TRUE.; RETURN
      END IF
      IF (i == iFallback .AND. cTag == '') THEN
        lFound = .TRUE.; RETURN
      END IF
    END DO
  END SUBROUTINE AdvanceToLabel



  ! =====================================================================
  ! ReadNonComment - Read one non-comment line from a Fortran unit
  !   Skips lines starting with C, c, *, #, or blank lines
  ! =====================================================================
  ! =====================================================================
  ! ExtractFilePath - Read data line from GenericFileType, strip comment,
  !   resolve path. Uses kernel IO throughout.
  ! =====================================================================
  SUBROUTINE ExtractFilePath(InFile, cBaseDir, cPath, iStat)
    TYPE(GenericFileType), INTENT(INOUT) :: InFile
    CHARACTER(LEN=*),     INTENT(IN)    :: cBaseDir
    CHARACTER(LEN=*),     INTENT(OUT)   :: cPath
    INTEGER,              INTENT(OUT)   :: iStat

    CHARACTER(LEN=1000) :: cLine, cClean
    CHARACTER(:), ALLOCATABLE :: cAbsPath

    CALL InFile%ReadData(cLine, iStat)
    IF (iStat /= 0) RETURN
    CALL StripAndClean(cLine, cClean)
    IF (LEN_TRIM(cClean) == 0) THEN
      cPath = ' '
      RETURN
    END IF
    CALL EstablishAbsolutePathFileName(TRIM(cClean), TRIM(cBaseDir), cAbsPath)
    IF (ALLOCATED(cAbsPath)) THEN
      cPath = cAbsPath
    ELSE
      cPath = TRIM(cClean)
    END IF
  END SUBROUTINE ExtractFilePath

  ! =====================================================================
  ! DiscoverModelFiles - Parse simulation main file → component paths
  !
  !   Reads the IWFM simulation main file to extract:
  !     - GW main file path, Stream main file path
  !     - Start date, time unit
  !   Then parses each component main file to find:
  !     - .out hydrograph file paths
  !     - hydrograph IDs (bore names)
  !     - layer numbers (IOUTHL for GW/subsidence)
  !
  !   Adapted from old iwfm2obs.f90 lines 127-502
  ! =====================================================================
  SUBROUTINE DiscoverModelFiles(This, cSimMainFile, cWorkDir, iDateSpec, iStat)
    CLASS(HydrographReaderType), INTENT(INOUT) :: This
    CHARACTER(LEN=*),           INTENT(IN)    :: cSimMainFile
    CHARACTER(LEN=*),           INTENT(IN)    :: cWorkDir
    INTEGER,                    INTENT(IN)    :: iDateSpec
    INTEGER,                    INTENT(OUT)   :: iStat

    TYPE(GenericFileType) :: SimFile
    CHARACTER(LEN=1000) :: cLine, cClean
    CHARACTER(LEN=500)  :: cSimDir, cPath
    CHARACTER(:), ALLOCATABLE :: cAbsPath
    INTEGER :: iErr, i, iPos
    INTEGER :: iNOUTH, iNOUTF, iNOUTR, iNSI, iNOUTS, iNTD
    INTEGER :: iHydType, j, iColID
    CHARACTER(LEN=25) :: cID
    INTEGER :: iNumTokens
    CHARACTER(LEN=30) :: cTokens(10)

    iStat = 0
    This%cSimMainFile = cSimMainFile
    This%cWorkDir     = cWorkDir
    This%iDateSpec    = iDateSpec

    ! Determine directory of simulation main file
    cSimDir = cSimMainFile
    iPos = MAX(SCAN(cSimDir, '/\', BACK=.TRUE.), 0)
    IF (iPos > 0) THEN
      cSimDir = cSimDir(1:iPos)
    ELSE
      cSimDir = cWorkDir
    END IF
    This%cSimDir = cSimDir

    ! ==================================================================
    ! 1. Parse simulation main file (via GenericFileType — auto-skips C/c/* comments)
    ! ==================================================================
    CALL SimFile%New(FileName=cSimMainFile, InputFile=.TRUE., IsTSFile=.FALSE., &
                     Descriptor='simulation main file', iStat=iStat)
    IF (iStat == -1) RETURN

    ! 3 title lines (GenericFileType auto-skips C/c/* comment blocks)
    CALL SimFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) RETURN
    CALL SimFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) RETURN
    CALL SimFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) RETURN

    ! File 1: preprocessor binary output
    CALL SimFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) RETURN
    CALL StripAndClean(cLine, cClean)
    CALL EstablishAbsolutePathFileName(TRIM(cClean), TRIM(cSimDir), cAbsPath)
    This%cPPBinaryFile = cAbsPath

    ! File 2: GW main file
    CALL SimFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) RETURN
    CALL StripAndClean(cLine, cClean)
    CALL EstablishAbsolutePathFileName(TRIM(cClean), TRIM(cSimDir), cAbsPath)
    This%cGWMainFile = cAbsPath

    ! File 3: Stream main file
    CALL SimFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) RETURN
    CALL StripAndClean(cLine, cClean)
    CALL EstablishAbsolutePathFileName(TRIM(cClean), TRIM(cSimDir), cAbsPath)
    This%cStreamMainFile = cAbsPath

    ! Files 4..N, then BDT (start date). The number of file entries differs
    ! between IWFM versions (12 in 2025.0.1747; 13 in 2026.0.1848, which added
    ! the transport main file), so skip entries until the first line whose
    ! first token is a date: take that token's part before '_'.
    iErr = -1
    DO i = 1, 30
      CALL SimFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) RETURN
      CALL StripAndClean(cLine, cClean)
      iPos = INDEX(cClean, ' ')
      IF (iPos > 1) cClean = cClean(1:iPos-1)
      This%cBeginDateTime = cClean
      iPos = SCAN(cClean, '_')
      IF (iPos > 0) cClean = cClean(1:iPos-1)
      CALL ParseDateFromString(cClean, iDateSpec, This%iStartDay, This%iStartMon, &
           This%iStartYr, iErr)
      IF (iErr == 0) EXIT
    END DO
    IF (iErr /= 0) THEN
      CALL DefaultLogger%SetLastMessage('Cannot parse start date from simulation file', &
           f_iFatal, cModName)
      iStat = -1; RETURN
    END IF

    ! Skip 1 line (restart flag), then read time unit
    CALL SimFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) RETURN
    CALL SimFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) RETURN
    CALL StripAndClean(cLine, cClean)
    cClean = UpperCase(cClean)
    IF (cClean(1:4) == '1DAY') THEN
      This%cTimeUnit = '1DAY'
    ELSE IF (cClean(1:5) == '1WEEK') THEN
      This%cTimeUnit = '1WEEK'
    ELSE IF (cClean(1:4) == '1MON') THEN
      This%cTimeUnit = '1MON'
    ELSE IF (cClean(1:5) == '1YEAR') THEN
      This%cTimeUnit = '1YEAR'
    ELSE
      This%cTimeUnit = TRIM(cClean)
    END IF

    ! End date (EDT)
    CALL SimFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) RETURN
    CALL StripAndClean(cLine, cClean)
    This%cEndDateTime = cClean

    CALL SimFile%Kill()

    CALL DefaultLogger%LogMessage('  Simulation file: '//TRIM(cSimMainFile), f_iInfo, cModName)
    CALL DefaultLogger%LogMessage('  GW main file: '//TRIM(This%cGWMainFile), f_iInfo, cModName)
    CALL DefaultLogger%LogMessage('  Stream main file: '//TRIM(This%cStreamMainFile), f_iInfo, cModName)

    ! ==================================================================
    ! 2. Parse GW main file
    ! ==================================================================
    CALL ParseGWMainFile(This, iStat)
    IF (iStat /= 0) RETURN

    ! ==================================================================
    ! 3. Parse Stream main file
    ! ==================================================================
    CALL ParseStreamMainFile(This, iStat)
    IF (iStat /= 0) RETURN

    ! ==================================================================
    ! 4. Parse Tile Drain main file (if found from GW main)
    ! ==================================================================
    IF (LEN_TRIM(This%cTileDrainFile) > 0) THEN
      CALL ParseTileDrainMainFile(This, iStat)
      IF (iStat /= 0) iStat = 0  ! Non-fatal: continue without tile drain
    END IF

    ! ==================================================================
    ! 5. Parse Subsidence main file (if found from GW main)
    ! ==================================================================
    IF (LEN_TRIM(This%cSubsidenceFile) > 0) THEN
      CALL ParseSubsidenceMainFile(This, iStat)
      IF (iStat /= 0) iStat = 0  ! Non-fatal: continue without subsidence
    END IF

    This%lDiscovered = .TRUE.

    ! Report summary
    DO i = 1, iHR_NUMHYD
      IF (This%HydInfo(i)%lActive) THEN
        CALL DefaultLogger%LogMessage('  Discovered '//TRIM(IntToText(This%HydInfo(i)%iNHyd))// &
             ' hydrographs from .out file: '//TRIM(This%HydInfo(i)%cOutFilePath), &
             f_iInfo, cModName)
      END IF
    END DO

  END SUBROUTINE DiscoverModelFiles

  ! =====================================================================
  ! ParseGWMainFile - Extract GW hydrograph info from GW main file
  ! =====================================================================
  SUBROUTINE ParseGWMainFile(This, iStat)
    CLASS(HydrographReaderType), INTENT(INOUT) :: This
    INTEGER,                     INTENT(OUT)   :: iStat

    TYPE(GenericFileType) :: GWFile
    CHARACTER(LEN=1000) :: cLine, cClean
    CHARACTER(LEN=500)  :: cGWDir, cPath
    CHARACTER(:), ALLOCATABLE :: cAbsPath
    INTEGER :: iErr, i, iPos, iNOUTH
    LOGICAL :: lFound

    iStat = 0

    ! Determine GW file directory
    cGWDir = This%cGWMainFile
    iPos = MAX(SCAN(cGWDir, '/\', BACK=.TRUE.), 0)
    IF (iPos > 0) THEN
      cGWDir = cGWDir(1:iPos)
    ELSE
      cGWDir = This%cWorkDir
    END IF

    CALL GWFile%New(FileName=This%cGWMainFile, InputFile=.TRUE., IsTSFile=.FALSE., &
                    Descriptor='GW main file', iStat=iStat)
    IF (iStat == -1) RETURN

    ! Read and discard version line (#4.0) and BC file path
    ! GenericFileType does NOT skip # lines, so we need two reads:
    !   1st returns "#4.0" (version), 2nd returns the BC path — both discarded
    CALL GWFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) THEN; CALL GWFile%Kill(); RETURN; END IF
    CALL GWFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) THEN; CALL GWFile%Kill(); RETURN; END IF

    ! Tile drain main file path. Like every path in IWFM input files it is
    ! relative to the simulation directory, not to the GW main file directory.
    CALL GWFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) THEN; CALL GWFile%Kill(); RETURN; END IF
    CALL StripAndClean(cLine, cClean)
    IF (LEN_TRIM(cClean) > 0) THEN
      CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cClean)), TRIM(This%cSimDir), cAbsPath)
      IF (ALLOCATED(cAbsPath)) THEN
        This%cTileDrainFile = cAbsPath
      ELSE
        This%cTileDrainFile = TRIM(cClean)
      END IF
    END IF

    ! Pumping file (skip)
    CALL GWFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) THEN; CALL GWFile%Kill(); RETURN; END IF

    ! Subsidence file path
    CALL GWFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) THEN; CALL GWFile%Kill(); RETURN; END IF
    CALL StripAndClean(cLine, cClean)
    IF (LEN_TRIM(cClean) > 0) THEN
      CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cClean)), TRIM(This%cSimDir), cAbsPath)
      IF (ALLOCATED(cAbsPath)) THEN
        This%cSubsidenceFile = cAbsPath
      ELSE
        This%cSubsidenceFile = TRIM(cClean)
      END IF
    END IF

    ! Advance to the NOUTH line. The number of lines between SUBSFL and NOUTH
    ! differs between GW main file versions (e.g. the IWFM 2025/2026 sample
    ! models carry an extra IHTPFLAG line), so use the "/ NOUTH" label when
    ! the file has labels. A file without labels keeps the original layout:
    ! NOUTH is the 17th line after SUBSFL.
    CALL AdvanceToLabel(GWFile, 'NOUTH', 17, cLine, lFound)
    IF (.NOT. lFound) THEN
      CALL DefaultLogger%SetLastMessage('Cannot locate NOUTH in GW main file', f_iFatal, cModName)
      CALL GWFile%Kill(); iStat = -1; RETURN
    END IF

    ! Current line is NOUTH
    CALL StripAndClean(cLine, cClean)
    READ(cClean, *, IOSTAT=iErr) iNOUTH
    IF (iErr /= 0 .OR. iNOUTH < 0) THEN
      CALL DefaultLogger%SetLastMessage('Cannot read NOUTH from GW main file', f_iFatal, cModName)
      CALL GWFile%Kill(); iStat = -1; RETURN
    END IF

    ! FACTXY
    CALL GWFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) THEN; CALL GWFile%Kill(); RETURN; END IF

    ! GWHYDOUTFL (hydrograph output file path)
    ! Resolve relative to simulation directory (IWFM CWD), not GW file directory
    CALL GWFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) THEN; CALL GWFile%Kill(); RETURN; END IF
    CALL StripAndClean(cLine, cClean)
    IF (LEN_TRIM(cClean) > 0 .AND. iNOUTH > 0) THEN
      CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cClean)), TRIM(This%cSimDir), cAbsPath)
      IF (ALLOCATED(cAbsPath)) THEN
        cPath = cAbsPath
      ELSE
        cPath = TRIM(cClean)
      END IF
      This%HydInfo(iHR_GWHEAD)%cOutFilePath = cPath
      This%HydInfo(iHR_GWHEAD)%iNHyd = iNOUTH
      This%HydInfo(iHR_GWHEAD)%lActive = .TRUE.
    END IF

    IF (iNOUTH > 0) THEN
      ALLOCATE(This%HydInfo(iHR_GWHEAD)%cHydIDs(iNOUTH), &
               This%HydInfo(iHR_GWHEAD)%iLayers(iNOUTH))

      DO i = 1, iNOUTH
        CALL GWFile%ReadData(cLine, iStat)
        IF (iStat == -1) EXIT
        CALL ParseHydSpec(cLine, i, 'HYD', This%HydInfo(iHR_GWHEAD)%cHydIDs(i), &
                          This%HydInfo(iHR_GWHEAD)%iLayers(i))
      END DO
    END IF

    CALL GWFile%Kill()

    CALL DefaultLogger%LogMessage('  GW: '//TRIM(IntToText(iNOUTH))//' hydrographs, .out='// &
         TRIM(This%HydInfo(iHR_GWHEAD)%cOutFilePath), f_iInfo, cModName)

  END SUBROUTINE ParseGWMainFile

  ! =====================================================================
  ! ParseStreamMainFile - Extract stream hydrograph info
  ! =====================================================================
  SUBROUTINE ParseStreamMainFile(This, iStat)
    CLASS(HydrographReaderType), INTENT(INOUT) :: This
    INTEGER,                     INTENT(OUT)   :: iStat

    TYPE(GenericFileType) :: StrFile
    CHARACTER(LEN=1000) :: cLine, cClean
    CHARACTER(LEN=500) :: cPath
    CHARACTER(:), ALLOCATABLE :: cAbsPath
    INTEGER :: iErr, i, iNOUTR
    LOGICAL :: lFound

    iStat = 0

    IF (LEN_TRIM(This%cStreamMainFile) == 0) RETURN

    CALL StrFile%New(FileName=This%cStreamMainFile, InputFile=.TRUE., IsTSFile=.FALSE., &
                     Descriptor='stream main file', iStat=iStat)
    IF (iStat == -1) THEN
      CALL DefaultLogger%LogMessage('  Stream main file not found: '// &
           TRIM(This%cStreamMainFile), f_iInfo, cModName)
      iStat = 0; RETURN
    END IF

    ! Read and discard version line (#4.2 etc.) - not auto-skipped by GenericFileType
    CALL StrFile%ReadData(cLine, iStat)
    IF (iStat == -1) THEN; CALL StrFile%Kill(); iStat = 0; RETURN; END IF

    ! NOUTR (unlabelled v4.0 layout: 7th data line after the version line)
    CALL AdvanceToLabel(StrFile, 'NOUTR', 7, cLine, lFound)
    IF (.NOT. lFound) THEN; CALL StrFile%Kill(); iStat = 0; RETURN; END IF
    CALL StripAndClean(cLine, cClean)
    READ(cClean, *, IOSTAT=iErr) iNOUTR
    IF (iErr /= 0 .OR. iNOUTR <= 0) THEN
      CALL StrFile%Kill(); RETURN
    END IF

    ! Stream hydrograph output file (unlabelled v4.0 layout: 6th line after NOUTR)
    ! Resolve relative to simulation directory (IWFM CWD)
    CALL AdvanceToLabel(StrFile, 'STHYDOUTFL', 6, cLine, lFound)
    IF (.NOT. lFound) THEN; CALL StrFile%Kill(); iStat = 0; RETURN; END IF
    CALL StripAndClean(cLine, cClean)
    IF (LEN_TRIM(cClean) > 0) THEN
      CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cClean)), TRIM(This%cSimDir), cAbsPath)
      IF (ALLOCATED(cAbsPath)) THEN
        cPath = cAbsPath
      ELSE
        cPath = TRIM(cClean)
      END IF
      This%HydInfo(iHR_STREAM)%cOutFilePath = cPath
      This%HydInfo(iHR_STREAM)%iNHyd = iNOUTR
      This%HydInfo(iHR_STREAM)%lActive = .TRUE.
    END IF

    IF (iNOUTR > 0) THEN
      ALLOCATE(This%HydInfo(iHR_STREAM)%cHydIDs(iNOUTR))
      DO i = 1, iNOUTR
        CALL StrFile%ReadData(cLine, iStat)
        IF (iStat == -1) EXIT
        ! Name is the last word: "ID NAME" (v4.0) or "ID NODE NAME" (later versions)
        This%HydInfo(iHR_STREAM)%cHydIDs(i) = LastToken(cLine)
        IF (LEN_TRIM(This%HydInfo(iHR_STREAM)%cHydIDs(i)) == 0) &
          WRITE(This%HydInfo(iHR_STREAM)%cHydIDs(i), '(A,I0)') 'STR', i
      END DO
    END IF

    CALL StrFile%Kill()
    iStat = 0

  END SUBROUTINE ParseStreamMainFile

  ! =====================================================================
  ! ParseTileDrainMainFile - Extract tile drain hydrograph info
  ! =====================================================================
  SUBROUTINE ParseTileDrainMainFile(This, iStat)
    CLASS(HydrographReaderType), INTENT(INOUT) :: This
    INTEGER,                     INTENT(OUT)   :: iStat

    TYPE(GenericFileType) :: TDFile
    CHARACTER(LEN=1000) :: cLine, cClean
    CHARACTER(LEN=500) :: cPath
    CHARACTER(:), ALLOCATABLE :: cAbsPath
    INTEGER :: iErr, i, iNTD, iNSI, iNOUTTD
    LOGICAL :: lFound

    iStat = 0

    CALL TDFile%New(FileName=This%cTileDrainFile, InputFile=.TRUE., IsTSFile=.FALSE., &
                    Descriptor='tile drain main file', iStat=iStat)
    IF (iStat == -1) THEN; iStat = 0; RETURN; END IF

    ! Read and discard version line (#4.0) - not auto-skipped by GenericFileType
    CALL TDFile%ReadData(cLine, iStat)
    IF (iStat == -1) THEN; CALL TDFile%Kill(); iStat = 0; RETURN; END IF

    ! NTD: number of tile drains (first data line)
    CALL AdvanceToLabel(TDFile, 'NTD', 1, cLine, lFound)
    IF (.NOT. lFound) THEN; CALL TDFile%Kill(); iStat = 0; RETURN; END IF
    CALL StripAndClean(cLine, cClean)
    READ(cClean, *, IOSTAT=iErr) iNTD
    IF (iErr /= 0 .OR. iNTD < 0) THEN; CALL TDFile%Kill(); RETURN; END IF

    ! NSI: number of subsurface irrigation locations (after FACTH, FACTCDC, TUNITDR and NTD rows)
    CALL AdvanceToLabel(TDFile, 'NSI', iNTD+4, cLine, lFound)
    IF (.NOT. lFound) THEN; CALL TDFile%Kill(); iStat = 0; RETURN; END IF
    CALL StripAndClean(cLine, cClean)
    READ(cClean, *, IOSTAT=iErr) iNSI
    IF (iErr /= 0 .OR. iNSI < 0) THEN; CALL TDFile%Kill(); RETURN; END IF

    ! NOUTTD: number of tile drain / subsurface irrigation hydrographs
    ! (after FACTHSI, FACTCDCSI, TUNITSI and NSI rows)
    CALL AdvanceToLabel(TDFile, 'NOUTTD', iNSI+4, cLine, lFound)
    IF (.NOT. lFound) THEN; CALL TDFile%Kill(); iStat = 0; RETURN; END IF
    CALL StripAndClean(cLine, cClean)
    READ(cClean, *, IOSTAT=iErr) iNOUTTD
    IF (iErr /= 0 .OR. iNOUTTD <= 0) THEN; CALL TDFile%Kill(); RETURN; END IF

    ! Hydrograph output file (after FACTVLOU, UNITVLOU)
    ! Resolve relative to simulation directory (IWFM CWD)
    CALL AdvanceToLabel(TDFile, 'TDOUTFL', 3, cLine, lFound)
    IF (.NOT. lFound) THEN; CALL TDFile%Kill(); iStat = 0; RETURN; END IF
    CALL StripAndClean(cLine, cClean)
    IF (LEN_TRIM(cClean) > 0) THEN
      CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cClean)), TRIM(This%cSimDir), cAbsPath)
      IF (ALLOCATED(cAbsPath)) THEN
        cPath = cAbsPath
      ELSE
        cPath = TRIM(cClean)
      END IF
      This%HydInfo(iHR_TILEDR)%cOutFilePath = cPath
      This%HydInfo(iHR_TILEDR)%iNHyd = iNOUTTD
      This%HydInfo(iHR_TILEDR)%lActive = .TRUE.
    END IF

    IF (This%HydInfo(iHR_TILEDR)%lActive) THEN
      ALLOCATE(This%HydInfo(iHR_TILEDR)%cHydIDs(iNOUTTD))
      DO i = 1, iNOUTTD
        CALL TDFile%ReadData(cLine, iStat)
        IF (iStat == -1) EXIT
        ! "ID TYPE NAME": name is the last word
        This%HydInfo(iHR_TILEDR)%cHydIDs(i) = LastToken(cLine)
        IF (LEN_TRIM(This%HydInfo(iHR_TILEDR)%cHydIDs(i)) == 0) &
          WRITE(This%HydInfo(iHR_TILEDR)%cHydIDs(i), '(A,I0)') 'TD', i
      END DO
    END IF

    CALL TDFile%Kill()
    iStat = 0

  END SUBROUTINE ParseTileDrainMainFile

  ! =====================================================================
  ! ParseSubsidenceMainFile - Extract subsidence hydrograph info
  ! =====================================================================
  SUBROUTINE ParseSubsidenceMainFile(This, iStat)
    CLASS(HydrographReaderType), INTENT(INOUT) :: This
    INTEGER,                     INTENT(OUT)   :: iStat

    TYPE(GenericFileType) :: SBFile
    CHARACTER(LEN=1000) :: cLine, cClean
    CHARACTER(LEN=500) :: cPath
    CHARACTER(:), ALLOCATABLE :: cAbsPath
    INTEGER :: iErr, i, iNOUTS, iFallback
    LOGICAL :: lFound

    iStat = 0

    CALL SBFile%New(FileName=This%cSubsidenceFile, InputFile=.TRUE., IsTSFile=.FALSE., &
                    Descriptor='subsidence main file', iStat=iStat)
    IF (iStat == -1) THEN; iStat = 0; RETURN; END IF

    ! Version line (#4.0, #5.0)
    CALL SBFile%ReadData(cLine, iStat)
    IF (iStat == -1) THEN; CALL SBFile%Kill(); iStat = 0; RETURN; END IF

    ! NOUTS. Unlabelled layout: INISUBFL, TPSOUTFL, FNSUBFL, FACTLTOU, UNITLTOU,
    ! [v5.0: interbed discretization DZ], NOUTS
    iFallback = 6
    IF (INDEX(ADJUSTL(cLine), '#5') == 1) iFallback = 7
    CALL AdvanceToLabel(SBFile, 'NOUTS', iFallback, cLine, lFound)
    IF (.NOT. lFound) THEN; CALL SBFile%Kill(); iStat = 0; RETURN; END IF
    CALL StripAndClean(cLine, cClean)
    READ(cClean, *, IOSTAT=iErr) iNOUTS
    IF (iErr /= 0 .OR. iNOUTS <= 0) THEN
      CALL SBFile%Kill(); RETURN
    END IF

    ! FACTXY
    CALL SBFile%ReadData(cLine, iStat)
    IF (iStat == -1) THEN; CALL SBFile%Kill(); iStat = 0; RETURN; END IF

    ! Read subsidence hydrograph output file path
    ! Resolve relative to simulation directory (IWFM CWD)
    CALL SBFile%ReadData(cLine, iStat)
    IF (iStat == -1) THEN; CALL SBFile%Kill(); iStat = 0; RETURN; END IF
    CALL StripAndClean(cLine, cClean)
    IF (LEN_TRIM(cClean) > 0) THEN
      CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cClean)), TRIM(This%cSimDir), cAbsPath)
      IF (ALLOCATED(cAbsPath)) THEN
        cPath = cAbsPath
      ELSE
        cPath = TRIM(cClean)
      END IF
      This%HydInfo(iHR_SUBSID)%cOutFilePath = cPath
      This%HydInfo(iHR_SUBSID)%iNHyd = iNOUTS
      This%HydInfo(iHR_SUBSID)%lActive = .TRUE.
    END IF

    IF (iNOUTS > 0 .AND. This%HydInfo(iHR_SUBSID)%lActive) THEN
      ALLOCATE(This%HydInfo(iHR_SUBSID)%cHydIDs(iNOUTS), &
               This%HydInfo(iHR_SUBSID)%iLayers(iNOUTS))

      DO i = 1, iNOUTS
        CALL SBFile%ReadData(cLine, iStat)
        IF (iStat == -1) EXIT
        CALL ParseHydSpec(cLine, i, 'SUB', This%HydInfo(iHR_SUBSID)%cHydIDs(i), &
                          This%HydInfo(iHR_SUBSID)%iLayers(i))
      END DO
    END IF

    CALL SBFile%Kill()
    iStat = 0

  END SUBROUTINE ParseSubsidenceMainFile

  ! =====================================================================
  ! ReadResultsExtractInput - Take the hydrographs of one type from a
  !   ResultsExtract input file instead of the model's own output:
  !     SIMFILE, DATATYPE, OUTFILE, NHYD, FACTXY, then NHYD lines
  !     "ID HYDTYP LAYER X/NODE [Y] NAME"
  !   (paths relative to the ResultsExtract input file, as it reads them)
  ! =====================================================================
  SUBROUTINE ReadResultsExtractInput(This, iHydType, cREFile, iStat)
    CLASS(HydrographReaderType), INTENT(INOUT) :: This
    INTEGER,                     INTENT(IN)    :: iHydType
    CHARACTER(LEN=*),            INTENT(IN)    :: cREFile
    INTEGER,                     INTENT(OUT)   :: iStat

    TYPE(GenericFileType) :: REFile
    CHARACTER(LEN=1000) :: cLine, cClean, cDir
    CHARACTER(:), ALLOCATABLE :: cAbsPath
    INTEGER :: iErr, i, iNHyd, iPos

    iStat = 0
    cDir = cREFile
    iPos = SCAN(cDir, '/\', BACK=.TRUE.)
    cDir = cDir(1:iPos)

    CALL REFile%New(FileName=cREFile, InputFile=.TRUE., IsTSFile=.FALSE., &
                    Descriptor='ResultsExtract input', iStat=iStat)
    IF (iStat == -1) RETURN
    CALL REFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) GOTO 10     ! SIMFILE
    CALL REFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) GOTO 10     ! DATATYPE
    CALL StripAndClean(cLine, cClean)
    cClean = UpperCase(cClean)
    IF ((iHydType == iHR_GWHEAD .AND. cClean /= 'HEAD') .OR. &
        (iHydType == iHR_SUBSID .AND. cClean(1:10) /= 'SUBSIDENCE') .OR. &
        (iHydType /= iHR_GWHEAD .AND. iHydType /= iHR_SUBSID)) THEN
      CALL DefaultLogger%SetLastMessage('ResultsExtract output of type '//TRIM(cClean)// &
           ' does not fit this hydrograph block: '//TRIM(cREFile), f_iFatal, cModName)
      iStat = -1; GOTO 10
    END IF
    CALL REFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) GOTO 10     ! OUTFILE
    CALL StripAndClean(cLine, cClean)
    CALL EstablishAbsolutePathFileName(TRIM(cClean), TRIM(cDir), cAbsPath)
    CALL REFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) GOTO 10     ! NHYD
    CALL StripAndClean(cLine, cClean)
    READ(cClean, *, IOSTAT=iErr) iNHyd
    IF (iErr /= 0 .OR. iNHyd <= 0) THEN
      CALL DefaultLogger%SetLastMessage('Invalid NHYD in '//TRIM(cREFile), f_iFatal, cModName)
      iStat = -1; GOTO 10
    END IF
    CALL REFile%ReadData(cLine, iStat)  ;  IF (iStat == -1) GOTO 10     ! FACTXY

    ASSOCIATE (Info => This%HydInfo(iHydType))
      IF (ALLOCATED(Info%cHydIDs)) DEALLOCATE(Info%cHydIDs)
      IF (ALLOCATED(Info%iLayers)) DEALLOCATE(Info%iLayers)
      ALLOCATE(Info%cHydIDs(iNHyd), Info%iLayers(iNHyd))
      DO i = 1, iNHyd
        CALL REFile%ReadData(cLine, iStat)
        IF (iStat == -1) EXIT
        CALL ParseHydSpec(cLine, i, 'HYD', Info%cHydIDs(i), Info%iLayers(i))
      END DO
      Info%cOutFilePath = cAbsPath
      Info%iNHyd        = iNHyd
      Info%lActive      = (iStat == 0)
    END ASSOCIATE

10  CALL REFile%Kill()
  END SUBROUTINE ReadResultsExtractInput


  ! =====================================================================
  ! ReadDotOutFileDirect - Read .out file directly into memory
  !   Phase A optimization: only stores columns matching observation IDs.
  !   Eliminates the 2+ GB temp SMP file entirely.
  !
  !   On return, This%rModelData, This%iModelDays, This%iModelSecs,
  !   This%cFilteredIDs, This%iNTimes, This%iNFiltered are populated.
  ! =====================================================================
  SUBROUTINE ReadHydrographData(This, iHydType, cObsIDs, iNObsIDs, iStat)
    CLASS(HydrographReaderType), INTENT(INOUT) :: This
    INTEGER,                     INTENT(IN)    :: iHydType
    CHARACTER(LEN=25),           INTENT(IN)    :: cObsIDs(:)
    INTEGER,                     INTENT(IN)    :: iNObsIDs
    INTEGER,                     INTENT(OUT)   :: iStat

    INTEGER, PARAMETER :: iInUnit = 198
    REAL(8), ALLOCATABLE :: rVal(:)
    INTEGER, ALLOCATABLE :: iColMap(:)
    CHARACTER(LEN=25), ALLOCATABLE :: cObsSorted(:)
    INTEGER, ALLOCATABLE :: iObsOrder(:)
    CHARACTER(LEN=25) :: cID
    CHARACTER(LEN=120) :: cJunk
    CHARACTER(LEN=1000) :: cLine
    INTEGER :: iErr, iNHyd, j, k, iTime, iNTimes, iPos
    INTEGER :: iDay, iMon, iYr, iJulian
    ! HDF5/DSS support
    INTEGER :: iFileType
    TYPE(RealTSDataInFileType) :: HydInFile
    LOGICAL :: lHDF, lFileExists
    CHARACTER(LEN=500) :: cReadPath

    iStat = 0
    This%iNTimes    = 0
    This%iNFiltered = 0

    IF (.NOT. This%HydInfo(iHydType)%lActive) RETURN
    IF (This%HydInfo(iHydType)%iNHyd <= 0) RETURN

    iNHyd = This%HydInfo(iHydType)%iNHyd

    ! Deallocate any previous data
    IF (ALLOCATED(This%rModelData))   DEALLOCATE(This%rModelData)
    IF (ALLOCATED(This%iModelDays))   DEALLOCATE(This%iModelDays)
    IF (ALLOCATED(This%iModelSecs))   DEALLOCATE(This%iModelSecs)
    IF (ALLOCATED(This%cFilteredIDs)) DEALLOCATE(This%cFilteredIDs)
    IF (ALLOCATED(This%iFilteredLayers)) DEALLOCATE(This%iFilteredLayers)

    ! ---- Detect file format from extension ----
    ! Only reads the file IWFM or ResultsExtract actually produced.
    ! Does NOT auto-detect pyiwfm cache files (.hydrograph_cache.hdf).
    cReadPath = This%HydInfo(iHydType)%cOutFilePath
    iFileType = iGetFileType_FromName(cReadPath)
    lHDF = (iFileType == f_iHDF)

    ! Verify file exists
    INQUIRE(FILE=NativePathName(TRIM(cReadPath)), EXIST=lFileExists)
    IF (.NOT. lFileExists) THEN
      CALL DefaultLogger%SetLastMessage('Hydrograph file not found: '//TRIM(cReadPath), &
           f_iFatal, cModName)
      iStat = -1; RETURN
    END IF

    ! ---- Count timesteps ----
    IF (lHDF) THEN
      ! For HDF5: open file via RealTSDataInFileType (1D, nCol=NHyd)
      ! Same Init overload as kernel's PrepHydInFile_ForInquiry
      CALL HydInFile%Init(cReadPath, 'hydrograph data', BlocksToSkip=0, &
           nCol=iNHyd, iStat=iStat)
      IF (iStat == -1) THEN
        CALL DefaultLogger%SetLastMessage('Cannot open HDF5 hydrograph file: '//TRIM(cReadPath)// &
             '. Ensure it was created by IWFM or ResultsExtract (not pyiwfm cache).', &
             f_iFatal, cModName)
        RETURN
      END IF
      IF (HydInFile%iSize /= iNHyd) THEN
        CALL DefaultLogger%SetLastMessage('HDF5 column count ('//TRIM(IntToText(HydInFile%iSize))// &
             ') does not match expected hydrograph count ('//TRIM(IntToText(iNHyd))// &
             ') in file: '//TRIM(cReadPath), f_iFatal, cModName)
        CALL HydInFile%Close()
        iStat = -1; RETURN
      END IF
      iNTimes = 0  ! Will be set during read
    END IF
    IF (.NOT. lHDF) THEN
      ! For text: count data lines (skip *-header lines)
      OPEN(UNIT=iInUnit, FILE=NativePathName(TRIM(cReadPath)), &
           STATUS='OLD', RECL=2000000, IOSTAT=iErr)
      IF (iErr /= 0) THEN
        CALL DefaultLogger%SetLastMessage('Cannot open hydrograph file: '// &
             TRIM(cReadPath), f_iFatal, cModName)
        iStat = -1; RETURN
      END IF

      iNTimes = 0
      DO
        READ(iInUnit, '(A)', IOSTAT=iErr) cLine
        IF (iErr /= 0) EXIT
        cLine = ADJUSTL(cLine)
        IF (LEN_TRIM(cLine) == 0) CYCLE
        IF (cLine(1:1) == '*') CYCLE
        iNTimes = iNTimes + 1
      END DO
      REWIND(iInUnit)
    END IF

    ! ---- Step 1: Build sorted obs ID list for binary search ----
    ALLOCATE(cObsSorted(iNObsIDs), iObsOrder(iNObsIDs), STAT=iErr)
    IF (iErr /= 0) THEN
      CALL DefaultLogger%SetLastMessage('Cannot allocate obs ID sort arrays', f_iFatal, cModName)
      CLOSE(iInUnit)
      iStat = -1; RETURN
    END IF
    DO j = 1, iNObsIDs
      cObsSorted(j) = UpperCase(ADJUSTL(cObsIDs(j)))
      iObsOrder(j) = j
    END DO
    IF (iNObsIDs > 1) CALL SortStringsIndex(cObsSorted, iObsOrder, 1, iNObsIDs)

    ! ---- Step 2: Map model columns to filtered indices ----
    ALLOCATE(iColMap(iNHyd), STAT=iErr)
    IF (iErr /= 0) THEN
      CALL DefaultLogger%SetLastMessage('Cannot allocate column map', f_iFatal, cModName)
      DEALLOCATE(cObsSorted, iObsOrder)
      CLOSE(iInUnit)
      iStat = -1; RETURN
    END IF
    iColMap = 0
    This%iNFiltered = 0
    DO j = 1, iNHyd
      IF (.NOT. ALLOCATED(This%HydInfo(iHydType)%cHydIDs)) EXIT
      cID = UpperCase(ADJUSTL(TRIM(This%HydInfo(iHydType)%cHydIDs(j))))
      k = BinarySearchStr(cObsSorted, iNObsIDs, cID)
      IF (k > 0) THEN
        This%iNFiltered = This%iNFiltered + 1
        iColMap(j) = This%iNFiltered
      END IF
    END DO

    DEALLOCATE(cObsSorted, iObsOrder)

    IF (This%iNFiltered == 0) THEN
      CALL DefaultLogger%LogMessage('  No matching IDs between model and obs for direct read', &
           f_iWarn, cModName)
      DEALLOCATE(iColMap)
      CLOSE(iInUnit)
      RETURN
    END IF

    ! Build filtered ID list
    ALLOCATE(This%cFilteredIDs(This%iNFiltered), This%iFilteredLayers(This%iNFiltered), STAT=iErr)
    This%iFilteredLayers = 0
    DO j = 1, iNHyd
      IF (iColMap(j) > 0) THEN
        This%cFilteredIDs(iColMap(j)) = &
             UpperCase(ADJUSTL(TRIM(This%HydInfo(iHydType)%cHydIDs(j))))
        IF (ALLOCATED(This%HydInfo(iHydType)%iLayers)) &
          This%iFilteredLayers(iColMap(j)) = This%HydInfo(iHydType)%iLayers(j)
      END IF
    END DO

    CALL DefaultLogger%LogMessage('  Matched '//TRIM(IntToText(This%iNFiltered))//' of '// &
         TRIM(IntToText(iNHyd))//' model hydrographs to observation IDs', &
         f_iInfo, cModName)

    This%iNTimes = iNTimes

    ! ---- Step 4: Allocate model data arrays ----
    ALLOCATE(rVal(iNHyd), STAT=iErr)
    IF (iErr /= 0) THEN
      IF (.NOT. lHDF) CLOSE(iInUnit)
      DEALLOCATE(iColMap)
      CALL DefaultLogger%SetLastMessage('Cannot allocate value array for '// &
           TRIM(IntToText(iNHyd))//' hydrographs', f_iFatal, cModName)
      iStat = -1; RETURN
    END IF

    IF (lHDF) THEN
      ! ---- HDF5 reading path ----
      ! Read all timesteps from HDF5 via RealTSDataInFileType (same as kernel inquiry)
      ! First, estimate nTimes from HDF5 metadata — read until EOF
      BLOCK
        USE TimeSeriesUtilities, ONLY: TimeStepType, NPeriods, &
             IncrementTimeStamp, CTimeStep_To_RTimeStep
        TYPE(TimeStepType) :: TSLocal
        INTEGER :: iFileReadError, iMaxTimes, iNTimeSteps

        ! Get time info from the HDF5 file (stored as attributes)
        CALL HydInFile%File%GetTimeStepRelatedData(iNTimeSteps, TSLocal)

        ! Use discovered timestep count or large estimate
        IF (iNTimeSteps > 0) THEN
          iMaxTimes = iNTimeSteps
        ELSE
          iMaxTimes = 100000
        END IF

        ALLOCATE(This%rModelData(iMaxTimes, This%iNFiltered), &
                 This%iModelDays(iMaxTimes), &
                 This%iModelSecs(iMaxTimes), STAT=iErr)
        IF (iErr /= 0) THEN
          CALL HydInFile%Close()
          DEALLOCATE(iColMap, rVal)
          CALL DefaultLogger%SetLastMessage('Cannot allocate HDF5 model data arrays', f_iFatal, cModName)
          iStat = -1; RETURN
        END IF
        This%iModelSecs = 0

        iTime = 0
        DO
          CALL HydInFile%ReadTSData(TSLocal, 'hydrograph data', iFileReadError, iStat)
          IF (iStat == -1) EXIT
          IF (iFileReadError /= 0) EXIT

          iTime = iTime + 1
          IF (iTime > iMaxTimes) EXIT

          ! Get date from HDF5 timestep info
          CALL ParseDateFromString(TSLocal%CurrentDateAndTime(1:10), &
               This%iDateSpec, iDay, iMon, iYr, iErr)
          IF (iErr == 0) THEN
            CALL DayMonthYearToJulianDate(iDay, iMon, iYr, iJulian, iErr)
            This%iModelDays(iTime) = iJulian
          ELSE
            ! Fallback: compute date from timestep index
            CALL ComputeDateJulian(This%cTimeUnit, iTime, This%iStartDay, This%iStartMon, &
                 This%iStartYr, iDay, iMon, iYr, iErr)
            CALL DayMonthYearToJulianDate(iDay, iMon, iYr, iJulian, iErr)
            This%iModelDays(iTime) = iJulian
          END IF

          ! Copy matching columns: HydInFile%rValues(j) is 1D array
          DO j = 1, iNHyd
            IF (iColMap(j) > 0) THEN
              This%rModelData(iTime, iColMap(j)) = HydInFile%rValues(j)
            END IF
          END DO

          ! Advance timestep
          TSLocal%CurrentDateAndTime = IncrementTimeStamp(TSLocal%CurrentDateAndTime, &
                                           TSLocal%DeltaT_InMinutes)
          TSLocal%CurrentTimeStep = TSLocal%CurrentTimeStep + 1
        END DO

        This%iNTimes = iTime
        CALL HydInFile%Close()
      END BLOCK

    ELSE
      ! ---- Text reading path (improved: free-format for robustness) ----
      ALLOCATE(This%rModelData(iNTimes, This%iNFiltered), &
               This%iModelDays(iNTimes), &
               This%iModelSecs(iNTimes), STAT=iErr)
      IF (iErr /= 0) THEN
        CLOSE(iInUnit); DEALLOCATE(iColMap, rVal)
        CALL DefaultLogger%SetLastMessage('Cannot allocate model data ('// &
             TRIM(IntToText(iNTimes))//' x '// &
             TRIM(IntToText(This%iNFiltered))//')', f_iFatal, cModName)
        iStat = -1; RETURN
      END IF
      This%iModelSecs = 0

      ! Skip header lines (*-prefixed)
      DO
        READ(iInUnit, '(A)', IOSTAT=iErr) cLine
        IF (iErr /= 0) EXIT
        cLine = ADJUSTL(cLine)
        IF (cLine(1:1) /= '*') THEN
          BACKSPACE(iInUnit)
          EXIT
        END IF
      END DO

      iTime = 0
      DO
        ! Read: first 21 chars = timestamp (MM/DD/YYYY_HH:MM), rest = values
        rVal = 0.0
        SELECT CASE (iHydType)
        CASE (iHR_GWHEAD)
          READ(iInUnit, '(A21,1X,*(F12.4))', IOSTAT=iErr) cJunk, (rVal(j), j=1,iNHyd)
        CASE (iHR_STREAM)
          READ(iInUnit, '(A21,1X,*(F14.2))', IOSTAT=iErr) cJunk, (rVal(j), j=1,iNHyd)
        CASE DEFAULT
          READ(iInUnit, '(A21,1X,*(F12.2))', IOSTAT=iErr) cJunk, (rVal(j), j=1,iNHyd)
        END SELECT

        IF (iErr /= 0) EXIT
        iTime = iTime + 1
        IF (iTime > iNTimes) EXIT

        ! Parse date directly from the timestamp in the data line
        ! Format: "MM/DD/YYYY_HH:MM     " — extract date before '_'
        cLine = ADJUSTL(TRIM(cJunk))
        iPos = SCAN(cLine, '_')
        IF (iPos > 0) cLine = cLine(1:iPos-1)
        CALL ParseDateFromString(cLine, This%iDateSpec, iDay, iMon, iYr, iErr)
        IF (iErr == 0) THEN
          CALL DayMonthYearToJulianDate(iDay, iMon, iYr, iJulian, iErr)
          This%iModelDays(iTime) = iJulian
        ELSE
          ! Fallback: compute from timestep index (less accurate)
          CALL ComputeDateJulian(This%cTimeUnit, iTime, This%iStartDay, This%iStartMon, &
               This%iStartYr, iDay, iMon, iYr, iErr)
          CALL DayMonthYearToJulianDate(iDay, iMon, iYr, iJulian, iErr)
          This%iModelDays(iTime) = iJulian
        END IF
        This%iModelSecs(iTime) = 0

        ! Copy only matching columns to in-memory array
        DO j = 1, iNHyd
          IF (iColMap(j) > 0) THEN
            This%rModelData(iTime, iColMap(j)) = rVal(j)
          END IF
        END DO
      END DO

      This%iNTimes = iTime
      CLOSE(iInUnit)
    END IF

    DEALLOCATE(rVal, iColMap)

    CALL DefaultLogger%LogMessage('  Direct read: '//TRIM(IntToText(This%iNTimes))// &
         ' timesteps x '//TRIM(IntToText(This%iNFiltered))// &
         ' hydrographs loaded to memory', f_iInfo, cModName)

    ! Log model date range from parsed timestamps
    IF (This%iNTimes > 0) THEN
      BLOCK
        INTEGER :: iD1, iM1, iY1, iD2, iM2, iY2, iE
        CHARACTER(LEN=10) :: cStart, cEnd
        CALL JulianDateToDayMonthYear(This%iModelDays(1), iD1, iM1, iY1, iE)
        CALL JulianDateToDayMonthYear(This%iModelDays(This%iNTimes), iD2, iM2, iY2, iE)
        WRITE(cStart, '(I2.2,A1,I2.2,A1,I4.4)') iM1, '/', iD1, '/', iY1
        WRITE(cEnd,   '(I2.2,A1,I2.2,A1,I4.4)') iM2, '/', iD2, '/', iY2
        CALL DefaultLogger%LogMessage('  Model period: '//cStart//' - '//cEnd, f_iInfo, cModName)
      END BLOCK
    END IF

  END SUBROUTINE ReadHydrographData

  ! =====================================================================
  ! Kill - Deallocate
  ! =====================================================================
  SUBROUTINE Kill(This)
    CLASS(HydrographReaderType), INTENT(INOUT) :: This
    INTEGER :: i

    DO i = 1, iHR_NUMHYD
      IF (ALLOCATED(This%HydInfo(i)%cHydIDs)) DEALLOCATE(This%HydInfo(i)%cHydIDs)
      IF (ALLOCATED(This%HydInfo(i)%iLayers)) DEALLOCATE(This%HydInfo(i)%iLayers)
    END DO
    IF (ALLOCATED(This%rModelData))   DEALLOCATE(This%rModelData)
    IF (ALLOCATED(This%iModelDays))   DEALLOCATE(This%iModelDays)
    IF (ALLOCATED(This%iModelSecs))   DEALLOCATE(This%iModelSecs)
    IF (ALLOCATED(This%cFilteredIDs)) DEALLOCATE(This%cFilteredIDs)
    IF (ALLOCATED(This%iFilteredLayers)) DEALLOCATE(This%iFilteredLayers)
    This%iNTimes    = 0
    This%iNFiltered = 0
    This%lDiscovered = .FALSE.
  END SUBROUTINE Kill

END MODULE Class_HydrographReader
