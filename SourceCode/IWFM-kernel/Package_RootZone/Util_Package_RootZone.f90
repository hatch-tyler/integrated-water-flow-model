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
MODULE Util_Package_RootZone
  USE MessageLogger          , ONLY: MessageLoggerType             , &
                                     DefaultLogger                 , &
                                     MessageArray                  , &
                                     f_iFatal
  USE GeneralUtilities       , ONLY: LowerCase                     , &
                                     UpperCase                     , &
                                     IntToText                     , &
                                     ConvertID_To_Index            , &
                                     CleanSpecialCharacters        , &
                                     EstablishAbsolutePathFileName , &
                                     StripTextUntilCharacter, &
                                   f_cInlineCommentChar
  USE TimeSeriesUtilities    , ONLY: TimeStepType                  , &
                                     IncrementTimeStamp            , &
                                     OPERATOR(.TSGT.)
  USE IOInterface            , ONLY: GenericFileType               , &
                                     f_iTXT
  USE Package_Misc           , ONLY: f_iRootZoneComp
  USE Package_Discretization , ONLY: AppGridType
  USE Class_LandUseDataFile  , ONLY: LandUseDataFileType
  IMPLICIT NONE
  
  
  ! -------------------------------------------------------------
  ! --- PUBLIC ENTITIES
  ! -------------------------------------------------------------
  PRIVATE
  PUBLIC :: WaterSupplyType                      , &
            ReadRealData                         , & 
            ReadPointerData                      , &
            ReadDataLine                         , &
            CountLeadingNumbers                  , &
            CountColumnsOfNextRow                , &
            ReadRootDepthScalingFactors          , &
            CheckNoMoreData                      , &
            ReadAgInitialAbstraction             , &
            f_rDefaultInitialAbstraction         , &
            ReadLandUseAreasForTimePeriod        , &
            ReadLandUseAreasForTimePeriod_All    , &
            InitColumnPointerData_ForElements    , &
            AddStringToStringList                , &
            f_iNoIrigPeriod                      , &
            f_iIrigPeriod                        , &
            f_iPreIrigPeriod                     , &
            f_iDemandFromMoistAtBegin            , &
            f_iDemandFromMoistAtEnd              , &
            f_iIrigPeriodFlags                   , &
            f_iBudgetType_LWU                    , &
            f_iBudgetType_RootZone               , &
            f_iBudgetType_NonPondedCrop_LWU      , &
            f_iBudgetType_NonPondedCrop_RZ       , & 
            f_iBudgetType_PondedCrop_LWU         , &
            f_iBudgetType_PondedCrop_RZ          , & 
            f_cDescription_LWUBudget             , &
            f_cDescription_RootZoneBudget        , &
            f_cDescription_NPCrop_LWUBudget      , &
            f_cDescription_NPCrop_RootZoneBudget , &
            f_cDescription_PCrop_LWUBudget       , &
            f_cDescription_PCrop_RootZoneBudget  , &
            f_iZBudgetType_RootZone              , &
            f_iZBudgetType_LWU                   , &
            f_cDescription_RootZoneZBudget       , &           
            f_cDescription_LWUZBudget      

  
  ! -------------------------------------------------------------
  ! --- SUPPLY RELATED DATA TYPE
  ! -------------------------------------------------------------
  TYPE WaterSupplyType
    REAL(8) :: Diversion_Ag     = 0.0     !Water supply from diversions for ag lands
    REAL(8) :: Diversion_Urb    = 0.0     !Water supply from diversions for urban lands
    REAL(8) :: Pumping_Ag       = 0.0     !Water supply from pumping for ag lands
    REAL(8) :: Pumping_Urb      = 0.0     !Water supply from pumping for urban lands
    REAL(8) :: UpstrmRunoff     = 0.0     !Water supply from runoff/return flow from upstream areas
  END TYPE WaterSupplyType
  
  
  ! -------------------------------------------------------------
  ! --- IRRIGATION PERIOD FLAGS
  ! -------------------------------------------------------------
  INTEGER,PARAMETER :: f_iNoIrigPeriod  = 0  , &
                       f_iIrigPeriod    = 1  , &
                       f_iPreIrigPeriod = 2
  INTEGER,PARAMETER :: f_iIrigPeriodFlags(3) = [f_iNoIrigPeriod , f_iIrigPeriod , f_iPreIrigPeriod]
  
  
  ! -------------------------------------------------------------
  ! --- FLAGS FOR BEGINNING OR ENDING SOIL MOISTURE FOR AG DEMAND CALCULATION
  ! -------------------------------------------------------------
  INTEGER,PARAMETER :: f_iDemandFromMoistAtBegin = 0 , &
                       f_iDemandFromMoistAtEnd   = 1


  ! -------------------------------------------------------------
  ! --- DEFAULT INITIAL ABSTRACTION PARAMETER OF THE SCS CURVE NUMBER METHOD
  ! --- (root zone v4.13 can overwrite it; a negative value given in the input takes the default)
  ! -------------------------------------------------------------
  REAL(8),PARAMETER :: f_rDefaultInitialAbstraction = 0.2d0

                                           
  ! -------------------------------------------------------------
  ! ---FLAGS FOR BUDGET FILES
  ! -------------------------------------------------------------
  INTEGER,PARAMETER           :: f_iBudgetType_LWU                    = f_iRootZoneComp*1000 + 1 , &
                                 f_iBudgetType_RootZone               = f_iRootZoneComp*1000 + 2 , &
                                 f_iBudgetType_NonPondedCrop_LWU      = f_iRootZoneComp*1000 + 3 , &
                                 f_iBudgetType_NonPondedCrop_RZ       = f_iRootZoneComp*1000 + 4 , & 
                                 f_iBudgetType_PondedCrop_LWU         = f_iRootZoneComp*1000 + 5 , &
                                 f_iBudgetType_PondedCrop_RZ          = f_iRootZoneComp*1000 + 6  
  CHARACTER(LEN=25),PARAMETER :: f_cDescription_LWUBudget             = 'Land and water use budget'                          
  CHARACTER(LEN=16),PARAMETER :: f_cDescription_RootZoneBudget        = 'Root zone budget'                                   
  CHARACTER(LEN=50),PARAMETER :: f_cDescription_NPCrop_LWUBudget      = 'Non-ponded-crop specific land and water use budget' 
  CHARACTER(LEN=41),PARAMETER :: f_cDescription_NPCrop_RootZoneBudget = 'Non-ponded-crop specific root zone budget'          
  CHARACTER(LEN=46),PARAMETER :: f_cDescription_PCrop_LWUBudget       = 'Ponded-crop specific land and water use budget'     
  CHARACTER(LEN=37),PARAMETER :: f_cDescription_PCrop_RootZoneBudget  = 'Ponded-crop specific root zone budget'              
  
  
  ! -------------------------------------------------------------
  ! --- FLAGS FOR ZONE BUDGET FILES
  ! -------------------------------------------------------------
  INTEGER,PARAMETER           :: f_iZBudgetType_RootZone        = f_iRootZoneComp*1000 + 1 , &
                                 f_iZBudgetType_LWU             = f_iRootZoneComp*1000 + 2
  CHARACTER(LEN=21),PARAMETER :: f_cDescription_RootZoneZBudget = 'Root zone zone budget'           
  CHARACTER(LEN=30),PARAMETER :: f_cDescription_LWUZBudget      = 'Land and water use zone budget'  

                                           
  ! -------------------------------------------------------------
  ! --- OVERLOADED METHODS
  ! -------------------------------------------------------------
  INTERFACE ReadLandUseAreasForTimePeriod
      MODULE PROCEDURE ReadLandUseAreasForTimePeriod_FileNotOpen
      MODULE PROCEDURE ReadLandUseAreasForTimePeriod_FileOpen
  END INTERFACE 
  
  INTERFACE ReadLandUseAreasForTimePeriod_All
      MODULE PROCEDURE ReadLandUseAreasForTimePeriod_All_FileNotOpen
      MODULE PROCEDURE ReadLandUseAreasForTimePeriod_All_FileOpen
  END INTERFACE 


  ! -------------------------------------------------------------
  ! --- MISC. ENTITIES
  ! -------------------------------------------------------------
  INTEGER,PARAMETER                   :: ModNameLen = 23
  CHARACTER(LEN=ModNameLen),PARAMETER :: ModName    = 'Util_Package_RootZone::'
  
  
  
  
CONTAINS


  ! -------------------------------------------------------------
  ! --- SUBROUTINE TO READ DATA FROM PARAMETER FILE
  ! -------------------------------------------------------------
  SUBROUTINE ReadPointerData(File,cDescription,cFeatures,iRow,iCol,iFeatureIDs,DummyIntArray,iStat,Logger)
    TYPE(GenericFileType)                      :: File
    CHARACTER(LEN=*),INTENT(IN)                :: cDescription,cFeatures
    INTEGER,INTENT(IN)                         :: iRow,iCol,iFeatureIDs(iRow)
    INTEGER,ALLOCATABLE,INTENT(OUT)            :: DummyIntArray(:,:)
    INTEGER,INTENT(OUT)                        :: iStat
    TYPE(MessageLoggerType),OPTIONAL,INTENT(INOUT) :: Logger
      
    !Local variables
    CHARACTER(LEN=ModNameLen+15),PARAMETER :: ThisProcedure = ModName // 'ReadPointerData'
    INTEGER                                :: indxElem,FirstLine(iCol),ErrorCode,IDs(iRow),iIndices(iRow)
      
    !Allocate memory for DummyIntArray
    IF (ALLOCATED(DummyIntArray)) DEALLOCATE(DummyIntArray,STAT=ErrorCode)
    ALLOCATE (DummyIntArray(iRow,iCol))
    
    !Read first line 
    CALL File%ReadData(FirstLine,iStat)  
    IF (iStat .EQ. -1) RETURN
      
    !If Element number in first line is zero, apply the data to all DummyIntArray
    IF (FirstLine(1) .EQ. 0) THEN
        DO indxElem=1,iRow
            DummyIntArray(indxElem,1)  = indxElem
            DummyIntArray(indxElem,2:) = FirstLine(2:)
        END DO
      
    !Otherwise, read data for each element seperately
    ELSE
        DummyIntArray(1,:) = FirstLine
        CALL File%ReadData(DummyIntArray(2:,:),iStat)  
        IF (iStat .EQ. -1) RETURN
        
        !Convert IDs to indices
        IDs = DummyIntArray(:,1)
        CALL ConvertID_To_Index(IDs,iFeatureIDs,iIndices)
        IF (ANY(iIndices.EQ.0)) THEN
            IF (PRESENT(Logger)) THEN
                CALL Logger%SetLastMessage('One or more '//TRIM(cFeatures)//' listed for '//TRIM(LowerCase(cDescription))//' are not in the model!',f_iFatal,ThisProcedure)
            ELSE
                CALL DefaultLogger%SetLastMessage('One or more '//TRIM(cFeatures)//' listed for '//TRIM(LowerCase(cDescription))//' are not in the model!',f_iFatal,ThisProcedure)
            END IF
            iStat = -1
            RETURN
        END IF
        DummyIntArray(:,1) = iIndices
    END IF

  END SUBROUTINE ReadPointerData
    

  ! -------------------------------------------------------------
  ! --- SUBROUTINE TO READ REAL DATA FROM PARAMETER FILE
  ! -------------------------------------------------------------
  SUBROUTINE ReadRealData(File,cDescription,cFeatures,iRow,iCol,iFeatureIDs,DummyRealArray,iStat,Logger)
    TYPE(GenericFileType)                      :: File
    CHARACTER(LEN=*),INTENT(IN)                :: cDescription,cFeatures
    INTEGER,INTENT(IN)                         :: iRow,iCol,iFeatureIDs(iRow)
    REAL(8),ALLOCATABLE,INTENT(OUT)            :: DummyRealArray(:,:)
    INTEGER,INTENT(OUT)                        :: iStat
    TYPE(MessageLoggerType),OPTIONAL,INTENT(INOUT) :: Logger
    
    !Local variables
    CHARACTER(LEN=ModNameLen+12),PARAMETER :: ThisProcedure = ModName // 'ReadRealData'
    INTEGER                                :: indxElem,ErrorCode,IDs(iRow),iIndices(iRow)
    REAL(8)                                :: FirstLine(iCol)
    
    !Allocate memory for DummyRealArray
    IF (ALLOCATED(DummyRealArray)) DEALLOCATE(DummyRealArray,STAT=ErrorCode)
    ALLOCATE (DummyRealArray(iRow,iCol))
    
    !Read first line 
    CALL File%ReadData(FirstLine,iStat)  
    IF (iStat .EQ. -1) RETURN
    
    !If Element number in first line is zero, apply the data to all DummyRealArray
    IF (FirstLine(1) .EQ. 0) THEN
        DO indxElem=1,iRow
            DummyRealArray(indxElem,1)  = indxElem
            DummyRealArray(indxElem,2:) = FirstLine(2:)
        END DO
    
    !Otherwise, read data for each element seperately
    ELSE
        DummyRealArray(1,:) = FirstLine
        CALL File%ReadData(DummyRealArray(2:,:),iStat)  
        IF (iStat .EQ. -1) RETURN
        
        !Convert IDs to indices
        IDs = DummyRealArray(:,1)
        CALL ConvertID_To_Index(IDs,iFeatureIDs,iIndices)
        IF (ANY(iIndices.EQ.0)) THEN
            IF (PRESENT(Logger)) THEN
                CALL Logger%SetLastMessage('One or more '//TRIM(cFeatures)//' listed for '//TRIM(LowerCase(cDescription))//' are not in the model!',f_iFatal,ThisProcedure)
            ELSE
                CALL DefaultLogger%SetLastMessage('One or more '//TRIM(cFeatures)//' listed for '//TRIM(LowerCase(cDescription))//' are not in the model!',f_iFatal,ThisProcedure)
            END IF
            iStat = -1
            RETURN
        END IF
        DummyRealArray(:,1) = iIndices
    END IF

  END SUBROUTINE ReadRealData


  ! -------------------------------------------------------------
  ! --- READ THE NEXT LINE THAT HOLDS DATA FROM A PARAMETER FILE
  ! --- Comment lines and blank lines are skipped and the text after the inline comment character is removed;
  ! --- iLine is the line number of the line returned (or of the end of the file)
  ! -------------------------------------------------------------
  SUBROUTINE ReadDataLine(File,cLine,iLine,lEndOfFile)
    TYPE(GenericFileType)        :: File
    CHARACTER(LEN=*),INTENT(OUT) :: cLine
    INTEGER,INTENT(OUT)          :: iLine
    LOGICAL,INTENT(OUT)          :: lEndOfFile

    !Local variables
    INTEGER :: iStat

    !Initialize
    lEndOfFile = .FALSE.

    DO
        !A failed read of a line of text is the end of the file
        CALL File%ReadData(cLine,iStat)
        IF (iStat .NE. 0) THEN
            lEndOfFile = .TRUE.
            cLine      = ''
            iLine      = File%GetLineNumber()
            RETURN
        END IF
        iLine = File%GetLineNumber() - 1
        cLine = StripTextUntilCharacter(cLine,f_cInlineCommentChar)
        CALL CleanSpecialCharacters(cLine)
        IF (cLine .NE. '') EXIT
    END DO

  END SUBROUTINE ReadDataLine


  ! -------------------------------------------------------------
  ! --- COUNT THE NUMBERS AT THE BEGINNING OF A LINE (UP TO THE FIRST ENTRY THAT IS NOT A NUMBER)
  ! -------------------------------------------------------------
  FUNCTION CountLeadingNumbers(cLine) RESULT(iCount)
    CHARACTER(LEN=*),INTENT(IN) :: cLine
    INTEGER                     :: iCount

    !Local variables
    INTEGER :: iBegin,iEnd,iLen,iErrorCode
    REAL(8) :: rValue

    !Initialize
    iCount = 0
    iBegin = 1
    iLen   = LEN_TRIM(cLine)

    DO
        !Skip separators
        DO WHILE (iBegin .LE. iLen)
            IF (cLine(iBegin:iBegin).NE.' ' .AND. cLine(iBegin:iBegin).NE.',') EXIT
            iBegin = iBegin + 1
        END DO
        IF (iBegin .GT. iLen) EXIT

        !Find the end of the entry
        iEnd = iBegin
        DO WHILE (iEnd .LT. iLen)
            IF (cLine(iEnd+1:iEnd+1).EQ.' ' .OR. cLine(iEnd+1:iEnd+1).EQ.',') EXIT
            iEnd = iEnd + 1
        END DO

        !Is it a number?
        READ (cLine(iBegin:iEnd),*,IOSTAT=iErrorCode) rValue
        IF (iErrorCode .NE. 0) EXIT
        iCount = iCount + 1
        iBegin = iEnd + 1
    END DO

  END FUNCTION CountLeadingNumbers


  ! -------------------------------------------------------------
  ! --- COUNT THE VALUES IN THE NEXT DATA ROW OF A PARAMETER FILE, LEAVING THE FILE AT THAT ROW
  ! -------------------------------------------------------------
  SUBROUTINE CountColumnsOfNextRow(File,cDescription,iNColumns,iLine,iStat,Logger)
    TYPE(GenericFileType)                 :: File
    CHARACTER(LEN=*),INTENT(IN)           :: cDescription
    INTEGER,INTENT(OUT)                   :: iNColumns,iLine,iStat
    TYPE(MessageLoggerType),INTENT(INOUT) :: Logger

    !Local variables
    CHARACTER(LEN=ModNameLen+21),PARAMETER :: ThisProcedure = ModName // 'CountColumnsOfNextRow'
    CHARACTER(LEN=30000)                   :: cLine
    CHARACTER(:),ALLOCATABLE               :: cFileName
    LOGICAL                                :: lEndOfFile

    !Initialize
    iStat     = 0
    iNColumns = 0

    CALL ReadDataLine(File,cLine,iLine,lEndOfFile)
    IF (lEndOfFile) THEN
        CALL File%GetName(cFileName)
        CALL Logger%SetLastMessage('End of file '//TRIM(cFileName)//' reached at line '//TRIM(IntToText(iLine))//' while reading '//TRIM(cDescription)//'!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    iNColumns = CountLeadingNumbers(cLine)
    CALL File%BackspaceFile()

  END SUBROUTINE CountColumnsOfNextRow


  ! -------------------------------------------------------------
  ! --- MAKE SURE THAT NO DATA FOLLOWS THE LAST DATA SET OF A PARAMETER FILE
  ! -------------------------------------------------------------
  SUBROUTINE CheckNoMoreData(File,cLastDataSet,cNote,iStat,Logger)
    TYPE(GenericFileType)                 :: File
    CHARACTER(LEN=*),INTENT(IN)           :: cLastDataSet,cNote
    INTEGER,INTENT(OUT)                   :: iStat
    TYPE(MessageLoggerType),INTENT(INOUT) :: Logger

    !Local variables
    CHARACTER(LEN=ModNameLen+15),PARAMETER :: ThisProcedure = ModName // 'CheckNoMoreData'
    CHARACTER(LEN=30000)                   :: cLine
    CHARACTER(:),ALLOCATABLE               :: cFileName
    INTEGER                                :: iLine
    LOGICAL                                :: lEndOfFile

    !Initialize
    iStat = 0

    CALL ReadDataLine(File,cLine,iLine,lEndOfFile)
    IF (lEndOfFile) RETURN
    CALL File%GetName(cFileName)
    MessageArray(1) = 'Unexpected data at line '//TRIM(IntToText(iLine))//' of file '//TRIM(cFileName)
    MessageArray(2) = 'after the '//TRIM(cLastDataSet)//'!'
    IF (cNote .EQ. '') THEN
        CALL Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
    ELSE
        MessageArray(3) = cNote
        CALL Logger%SetLastMessage(MessageArray(1:3),f_iFatal,ThisProcedure)
    END IF
    iStat = -1

  END SUBROUTINE CheckNoMoreData


  ! -------------------------------------------------------------
  ! --- READ A TABLE OF VALUES FOR ELEMENTS FROM A PARAMETER FILE, ONE ROW PER LINE
  ! --- Either one row with element ID 0 (the values for all elements) or one row for each element;
  ! --- each row must hold the element ID and SIZE(rValues,DIM=1) values (with lPositive, values greater than zero)
  ! -------------------------------------------------------------
  SUBROUTINE ReadElementTable(File,cDescription,iElemIDs,lPositive,rValues,iStat,Logger)
    TYPE(GenericFileType)                 :: File
    CHARACTER(LEN=*),INTENT(IN)           :: cDescription
    INTEGER,INTENT(IN)                    :: iElemIDs(:)
    LOGICAL,INTENT(IN)                    :: lPositive
    REAL(8),INTENT(OUT)                   :: rValues(:,:)   !For each (value,element)
    INTEGER,INTENT(OUT)                   :: iStat
    TYPE(MessageLoggerType),INTENT(INOUT) :: Logger

    !Local variables
    CHARACTER(LEN=ModNameLen+16),PARAMETER :: ThisProcedure = ModName // 'ReadElementTable'
    CHARACTER(LEN=30000)                   :: cLine
    CHARACTER(:),ALLOCATABLE               :: cFileName
    INTEGER                                :: iNElements,iNCols,indxRow,iLine,iNValues,ID,iElem,iErrorCode
    REAL(8)                                :: rRow(SIZE(rValues,DIM=1)+1)
    LOGICAL                                :: lEndOfFile,lProcessed(SIZE(iElemIDs))

    !Initialize
    iStat      = 0
    iNElements = SIZE(iElemIDs)
    iNCols     = SIZE(rValues,DIM=1) + 1
    lProcessed = .FALSE.
    CALL File%GetName(cFileName)

    DO indxRow=1,iNElements
        CALL ReadDataLine(File,cLine,iLine,lEndOfFile)
        IF (lEndOfFile) THEN
            MessageArray(1) = 'The '//TRIM(cDescription)//' in file '//TRIM(cFileName)
            MessageArray(2) = 'are listed for '//TRIM(IntToText(indxRow-1))//' of the '//TRIM(IntToText(iNElements))//' elements (the file ends at line '//TRIM(IntToText(iLine))//')!'
            MessageArray(3) = 'List them for every element, or in one row with element ID 0 for all elements.'
            CALL Logger%SetLastMessage(MessageArray(1:3),f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF

        !The row must hold the element ID and the values
        iNValues = CountLeadingNumbers(cLine)
        IF (iNValues .NE. iNCols) THEN
            MessageArray(1) = 'Line '//TRIM(IntToText(iLine))//' of file '//TRIM(cFileName)
            MessageArray(2) = 'has '//TRIM(IntToText(iNValues))//' values; a row of '//TRIM(cDescription)//' has '//TRIM(IntToText(iNCols))//' (element ID and '//TRIM(IntToText(iNCols-1))//' values)!'
            CALL Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        READ (cLine,*,IOSTAT=iErrorCode) rRow
        IF (iErrorCode .NE. 0) THEN
            CALL Logger%SetLastMessage('Error in reading '//TRIM(cDescription)//' at line '//TRIM(IntToText(iLine))//' of file '//TRIM(cFileName)//'!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        IF (lPositive) THEN
            IF (ANY(rRow(2:) .LE. 0.0)) THEN
                MessageArray(1) = 'The '//TRIM(cDescription)//' at line '//TRIM(IntToText(iLine))//' of file '//TRIM(cFileName)
                MessageArray(2) = 'must be greater than zero!'
                CALL Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF
        END IF

        !Element ID 0 in the first row gives the values for all elements
        ID = INT(rRow(1))
        IF (ID .EQ. 0) THEN
            IF (indxRow .GT. 1) THEN
                MessageArray(1) = 'Element ID 0 (all elements) at line '//TRIM(IntToText(iLine))//' of file '//TRIM(cFileName)
                MessageArray(2) = 'can only be given in the first row of '//TRIM(cDescription)//'!'
                CALL Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF
            DO iElem=1,iNElements
                rValues(:,iElem) = rRow(2:)
            END DO
            EXIT
        END IF
        CALL ConvertID_To_Index(ID,iElemIDs,iElem)
        IF (iElem .EQ. 0) THEN
            MessageArray(1) = 'Element ID '//TRIM(IntToText(ID))//' listed at line '//TRIM(IntToText(iLine))//' of file '//TRIM(cFileName)
            MessageArray(2) = 'for '//TRIM(cDescription)//' is not in the model!'
            CALL Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        IF (lProcessed(iElem)) THEN
            MessageArray(1) = 'The '//TRIM(cDescription)//' at element '//TRIM(IntToText(ID))//' are defined more than once'
            MessageArray(2) = '(line '//TRIM(IntToText(iLine))//' of file '//TRIM(cFileName)//')!'
            CALL Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        lProcessed(iElem) = .TRUE.
        rValues(:,iElem)  = rRow(2:)
    END DO

  END SUBROUTINE ReadElementTable


  ! -------------------------------------------------------------
  ! --- READ THE OPTIONAL ROOT DEPTH SCALING FACTORS OF A ROOT ZONE v4.13 LAND USE FILE (ITS LAST DATA SET)
  ! --- Either one row with element ID 0 (the factors for all elements) or one row for each element;
  ! --- when the data set is not given, lDefined is .FALSE. and all factors are 1.0
  ! -------------------------------------------------------------
  SUBROUTINE ReadRootDepthScalingFactors(File,cLandUse,iElemIDs,rFactors,lDefined,iStat,Logger)
    TYPE(GenericFileType)                 :: File
    CHARACTER(LEN=*),INTENT(IN)           :: cLandUse
    INTEGER,INTENT(IN)                    :: iElemIDs(:)
    REAL(8),INTENT(OUT)                   :: rFactors(:,:)   !For each (land use,element)
    LOGICAL,INTENT(OUT)                   :: lDefined
    INTEGER,INTENT(OUT)                   :: iStat
    TYPE(MessageLoggerType),INTENT(INOUT) :: Logger

    !Local variables
    CHARACTER(LEN=30000) :: cLine
    INTEGER              :: iLine
    LOGICAL              :: lEndOfFile

    !Initialize
    iStat    = 0
    lDefined = .FALSE.
    rFactors = 1.0

    !Return if the data set is not given
    CALL ReadDataLine(File,cLine,iLine,lEndOfFile)
    IF (lEndOfFile) RETURN
    lDefined = .TRUE.
    CALL File%BackspaceFile()

    !Read the factors (scaled root depths must be positive: soil moisture is computed per unit root depth)
    CALL ReadElementTable(File,'root depth scaling factors for '//TRIM(cLandUse),iElemIDs,.TRUE.,rFactors,iStat,Logger)
    IF (iStat .NE. 0) RETURN

    !The scaling factors are the last data set of the file
    CALL CheckNoMoreData(File,'root depth scaling factors for '//TRIM(cLandUse),'',iStat,Logger)

  END SUBROUTINE ReadRootDepthScalingFactors


  ! -------------------------------------------------------------
  ! --- READ THE INITIAL ABSTRACTION DATA SET OF A ROOT ZONE v4.13 AG LAND USE FILE
  ! --- Flag FIA (0: use the default; 1: a table of element ID and one parameter for each crop follows);
  ! --- files written for IWFM 2025.0 have no FIA (the ETo column pointers follow the curve numbers)
  ! -------------------------------------------------------------
  SUBROUTINE ReadAgInitialAbstraction(File,cLandUse,iElemIDs,rInitialAbstraction,iStat,Logger)
    TYPE(GenericFileType)                 :: File
    CHARACTER(LEN=*),INTENT(IN)           :: cLandUse
    INTEGER,INTENT(IN)                    :: iElemIDs(:)
    REAL(8),INTENT(INOUT)                 :: rInitialAbstraction(:,:)  !For each (crop,element); left as is if not given
    INTEGER,INTENT(OUT)                   :: iStat
    TYPE(MessageLoggerType),INTENT(INOUT) :: Logger

    !Local variables
    CHARACTER(LEN=ModNameLen+24),PARAMETER :: ThisProcedure = ModName // 'ReadAgInitialAbstraction'
    CHARACTER(LEN=30000)                   :: cLine
    CHARACTER(:),ALLOCATABLE               :: cFileName
    INTEGER                                :: iNCrops,iNElements,iLine,iNValues,iFlag,iErrorCode
    LOGICAL                                :: lEndOfFile
    REAL(8),ALLOCATABLE                    :: rDummyArray(:,:)

    !Initialize
    iStat      = 0
    iNCrops    = SIZE(rInitialAbstraction,DIM=1)
    iNElements = SIZE(iElemIDs)
    CALL File%GetName(cFileName)

    CALL ReadDataLine(File,cLine,iLine,lEndOfFile)
    IF (lEndOfFile) THEN
        CALL Logger%SetLastMessage('End of file '//TRIM(cFileName)//' reached at line '//TRIM(IntToText(iLine))//' while reading the initial abstraction flag (FIA) for '//TRIM(cLandUse)//'!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    iNValues = CountLeadingNumbers(cLine)

    !No FIA: the line is the first row of the ETo column pointers (element ID and one pointer for each crop)
    IF (iNValues.EQ.iNCrops+1 .AND. iNCrops.GT.0) THEN
        CALL File%BackspaceFile()
        RETURN
    END IF

    !Otherwise the line is FIA
    iFlag      = -1
    iErrorCode = 0
    IF (iNValues .EQ. 1) READ (cLine,*,IOSTAT=iErrorCode) iFlag
    IF (iNValues.NE.1 .OR. iErrorCode.NE.0 .OR. (iFlag.NE.0 .AND. iFlag.NE.1)) THEN
        MessageArray(1) = 'Line '//TRIM(IntToText(iLine))//' of file '//TRIM(cFileName)
        MessageArray(2) = 'must be the flag to read initial abstraction parameters for '//TRIM(cLandUse)//' (FIA; 0 or 1),'
        MessageArray(3) = 'or the first row of ETo column pointers (element ID and '//TRIM(IntToText(iNCrops))//' pointers) if the file has no FIA!'
        CALL Logger%SetLastMessage(MessageArray(1:3),f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    IF (iFlag .EQ. 0) RETURN

    !Read the parameters; a negative value takes the default
    ALLOCATE (rDummyArray(iNCrops,iNElements))
    CALL ReadElementTable(File,'initial abstraction parameters for '//TRIM(cLandUse),iElemIDs,.FALSE.,rDummyArray,iStat,Logger)
    IF (iStat .NE. 0) RETURN
    WHERE (rDummyArray .LT. 0.0) rDummyArray = f_rDefaultInitialAbstraction
    rInitialAbstraction = rDummyArray

  END SUBROUTINE ReadAgInitialAbstraction


  ! -------------------------------------------------------------
  ! --- INSTANTIATE COLUMN POINTER DATA
  ! -------------------------------------------------------------
  SUBROUTINE InitColumnPointerData_ForElements(InputDataFile,cDescription,iNCols,iElemIDs,iColPointers,iStat,Logger)
    TYPE(GenericFileType)                      :: InputDataFile
    CHARACTER(LEN=*),INTENT(IN)                :: cDescription
    INTEGER,INTENT(IN)                         :: iNCols,iElemIDs(:)
    INTEGER,INTENT(OUT)                        :: iColPointers(iNCols,SIZE(iElemIDs)),iStat
    TYPE(MessageLoggerType),OPTIONAL,INTENT(INOUT) :: Logger

    !Local variables
    CHARACTER(LEN=ModNameLen+33)     :: ThisProcedure = ModName // 'InitColumnPointerData_ForElements'
    INTEGER                          :: indxElem,iElem,ID,iNElements
    INTEGER,ALLOCATABLE              :: iDummyIntArray(:,:)
    LOGICAL                          :: lProcessed(SIZE(iElemIDs))
    CHARACTER(LEN=LEN(cDescription)) :: cLowerCaseDescription
    
    !Initialize
    iNElements            = SIZE(iElemIDs)    
    cLowerCaseDescription = LowerCase(cDescription)
    
    CALL ReadPointerData(InputDataFile,cLowerCaseDescription,'elements',iNElements,iNCols+1,iElemIDs,iDummyIntArray,iStat,Logger)  ;  IF (iStat .EQ. -1) RETURN
    lProcessed = .FALSE.
    DO indxElem=1,iNElements
        iElem = iDummyIntArray(indxElem,1)
        IF (lProcessed(iElem)) THEN
            ID                         = iElemIDs(iElem)
            cLowerCaseDescription(1:1) = UpperCase(cLowerCaseDescription(1:1))
            IF (PRESENT(Logger)) THEN
                CALL Logger%SetLastMessage(cLowerCaseDescription//' at element '//TRIM(IntToText(ID))//' are defined more than once!',f_iFatal,ThisProcedure)
            END IF
            iStat = -1
            RETURN
        END IF
        lProcessed(iElem)     = .TRUE.
        iColPointers(:,iElem) = iDummyIntArray(indxElem,2:)
    END DO
    
  END SUBROUTINE InitColumnPointerData_ForElements     

  
  ! -------------------------------------------------------------
  ! --- SUBROUTINE TO ADD A STRING TO AN ARRAY OF STRINGS
  ! -------------------------------------------------------------
  SUBROUTINE AddStringToStringList(cStringToAdd,cStringList)
    CHARACTER(LEN=*),INTENT(IN)  :: cStringToAdd
    CHARACTER(LEN=*),ALLOCATABLE :: cStringList(:)
    
    !Local variables
    INTEGER                                     :: iDim
    CHARACTER(LEN=LEN(cStringList)),ALLOCATABLE :: cTempList(:)
    
    IF (ALLOCATED(cStringList)) THEN
        iDim = SIZE(cStringList)
    ELSE
        iDim = 0
    END IF
    ALLOCATE (cTempList(iDim+1))
    cTempList(1:iDim) = cStringList(1:iDim)
    iDim              = iDim + 1
    cTempList(iDim)   = cStringToAdd
    CALL MOVE_ALLOC(cTempList , cStringList)
    
  END SUBROUTINE AddStringToStringList 
  

  ! -------------------------------------------------------------
  ! --- READ AREAS OF ALL LAND USES (FOR A LANDUSE CATEGORY) AT ALL ELEMENTS FOR A RANGE OF TIME WHEN INPUT FILE IS NOT YET OPENED
  ! --- Note: This method is intended to be called outside of a Simulation run
  ! -------------------------------------------------------------
  SUBROUTINE ReadLandUseAreasForTimePeriod_All_FileNotOpen(cAreaFileName,cWorkingDirectory,cFileDescription,cBeginDate,cEndDate,TimeStep,AppGrid,rLUAreas,iStat)
    CHARACTER(LEN=*),INTENT(IN)   :: cAreaFileName,cWorkingDirectory,cFileDescription,cBeginDate,cEndDate
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    TYPE(AppGridType),INTENT(IN)  :: AppGrid
    REAL(8),INTENT(OUT)           :: rLUAreas(:,:,:)  !For each (element,landuse,time)
    INTEGER,INTENT(OUT)           :: iStat
    
    !Local variables
    INTEGER                   :: indxTime,iElemIDs(AppGrid%NElements),iNLU
    REAL(8)                   :: rElemAreas(AppGrid%NElements)
    TYPE(LandUseDataFileType) :: AreaFile
    TYPE(TimeStepType)        :: TimeStepWork
   
    !Open area file
    iNLU = SIZE(rLUAreas,DIM=2)
    CALL AreaFile%New(cAreaFileName,cWorkingDirectory,TRIM(cFileDescription),AppGrid%NElements,iNLU,.TRUE.,iStat)
    IF (iStat .NE. 0) GOTO 10
    
    !Element IDs and areas
    CALL AppGrid%GetElementIDs(iElemIDs)
    rElemAreas = AppGrid%AppElement%Area
    
    !Read data
    TimeStepWork                    = TimeStep
    TimeStepWork%CurrentDateAndTime = cBeginDate
    indxTime                        = 1
    DO 
        !Exit loop if reached end of period
        IF (TimeStepWork%CurrentDateAndTime .TSGT. cEndDate) EXIT
        
        !Read data
        CALL AreaFile%ReadTSData(TRIM(cFileDescription),TimeStepWork,rElemAreas,iElemIDs,iStat)  ;  IF (iStat .NE. 0) GOTO 10
        
        !Store in return array
        IF (AreaFile%File%iGetFileType() .EQ. f_iTXT) THEN
            rLUAreas(:,:,indxTime) = AreaFile%rValues(:,2:)
        ELSE
            rLUAreas(:,:,indxTime) = AreaFile%rValues
        END IF
        
        !Advance time and index
        indxTime                        = indxTime + 1
        TimeStepWork%CurrentDateAndTime = IncrementTimeStamp(TimeStepWork%CurrentDateAndTime,TimeStep%DELTAT_InMinutes)
    END DO
        
    !Close area file
10  CALL AreaFile%Kill()
    
  END SUBROUTINE ReadLandUseAreasForTimePeriod_All_FileNotOpen

  
  ! -------------------------------------------------------------
  ! --- READ AREAS OF ALL LAND USES (FOR A LANDUSE CATEGORY) AT ALL ELEMENTS FOR A RANGE OF TIME WHEN INPUT FILE IS ALREADY OPENED
  ! --- Note: This method is intended to be called outside of a Simulation run
  ! -------------------------------------------------------------
  SUBROUTINE ReadLandUseAreasForTimePeriod_All_FileOpen(AreaFile,cFileDescription,cBeginDate,cEndDate,TimeStep,AppGrid,rLUAreas,iStat)
    TYPE(LandUseDataFileType),INTENT(INOUT) :: AreaFile
    CHARACTER(LEN=*),INTENT(IN)             :: cFileDescription,cBeginDate,cEndDate
    TYPE(TimeStepType),INTENT(IN)           :: TimeStep
    TYPE(AppGridType),INTENT(IN)            :: AppGrid
    REAL(8),INTENT(OUT)                     :: rLUAreas(:,:,:)  !For each (element,landuse,time)
    INTEGER,INTENT(OUT)                     :: iStat
    
    !Local variables
    INTEGER                   :: indxTime,iElemIDs(AppGrid%NElements),iLine,iStatRestore
    REAL(8)                   :: rElemAreas(AppGrid%NElements)
    TYPE(TimeStepType)        :: TimeStepWork
    TYPE(LandUseDataFileType) :: SavedAreaFile

    !Element IDs and areas
    CALL AppGrid%GetElementIDs(iElemIDs)
    rElemAreas = AppGrid%AppElement%Area

    !Save the state of the file reader (the file may be in use by a simulation)
    SavedAreaFile = AreaFile
    iLine         = AreaFile%File%GetLineNumber()

    !Read data
    TimeStepWork                    = TimeStep
    TimeStepWork%CurrentDateAndTime = cBeginDate
    indxTime                        = 1
    DO
        !Exit loop if reached end of period
        IF (TimeStepWork%CurrentDateAndTime .TSGT. cEndDate) EXIT

        !Read data
        CALL AreaFile%ReadTSData(TRIM(cFileDescription),TimeStepWork,rElemAreas,iElemIDs,iStat)  ;  IF (iStat .NE. 0) GOTO 10

        !Store in return array
        IF (AreaFile%File%iGetFileType() .EQ. f_iTXT) THEN
            rLUAreas(:,:,indxTime) = AreaFile%rValues(:,2:)
        ELSE
            rLUAreas(:,:,indxTime) = AreaFile%rValues
        END IF

        !Advance time and index
        indxTime                        = indxTime + 1
        TimeStepWork%CurrentDateAndTime = IncrementTimeStamp(TimeStepWork%CurrentDateAndTime,TimeStep%DELTAT_InMinutes)
    END DO

    !Put the area file back as it was: the reader's state and position in the file for a text file,
    !the data for a DSS file (which is read by date) after rewinding it
10  IF (AreaFile%File%iGetFileType() .EQ. f_iTXT) THEN
        AreaFile = SavedAreaFile
        CALL AreaFile%File%GoToLine(iLine,iStatRestore)
    ELSE
        CALL AreaFile%File%RewindFile_To_BeginningOfTSData(iStatRestore)
        AreaFile%rValues  = SavedAreaFile%rValues
        AreaFile%lUpdated = SavedAreaFile%lUpdated
    END IF
    IF (iStat .EQ. 0) iStat = iStatRestore

  END SUBROUTINE ReadLandUseAreasForTimePeriod_All_FileOpen

  
  ! -------------------------------------------------------------
  ! --- READ AREAS OF A SPECIFIED LAND USE FOR ALL ELEMENTS FOR A RANGE OF TIME WHEN INPUT FILE IS NOT YET OPENED
  ! --- Note: This method is intended to be called outside of a Simulation run
  ! -------------------------------------------------------------
  SUBROUTINE ReadLandUseAreasForTimePeriod_FileNotOpen(cAreaFileName,cWorkingDirectory,cFileDescription,cBeginDate,cEndDate,TimeStep,AppGrid,iNLU,iLU,rLUAreas,iStat)
    CHARACTER(LEN=*),INTENT(IN)   :: cAreaFileName,cWorkingDirectory,cFileDescription,cBeginDate,cEndDate
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    TYPE(AppGridType),INTENT(IN)  :: AppGrid
    INTEGER,INTENT(IN)            :: iNLU,iLU
    REAL(8),INTENT(OUT)           :: rLUAreas(:,:)  !For each (element,time)
    INTEGER,INTENT(OUT)           :: iStat
    
    !Local variables
    REAL(8) :: rLUAreasAll(SIZE(rLUAreas,DIM=1),iNLU,SIZE(rLUAreas,DIM=2))
   
    !Land use must be one of the file's columns
    IF (iLU.LT.1 .OR. iLU.GT.iNLU) THEN
        CALL DefaultLogger%SetLastMessage('Land use or crop number '//TRIM(IntToText(iLU))//' is not in the '//TRIM(LowerCase(cFileDescription))//', which has '//TRIM(IntToText(iNLU))//' land uses!',f_iFatal,ModName//'ReadLandUseAreasForTimePeriod')
        iStat = -1
        RETURN
    END IF

    !First get all land use areas
    CALL ReadLandUseAreasForTimePeriod_All_FileNotOpen(cAreaFileName,cWorkingDirectory,cFileDescription,cBeginDate,cEndDate,TimeStep,AppGrid,rLUAreasAll,iStat)
    IF (iStat .NE. 0) RETURN
    
    !Then, pick the land use we are interested in
    rLUAreas = rLUAreasAll(:,iLU,:)
    
  END SUBROUTINE ReadLandUseAreasForTimePeriod_FileNotOpen

  
  ! -------------------------------------------------------------
  ! --- READ AREAS OF A SPECIFIED LAND USE FOR ALL ELEMENTS FOR A RANGE OF TIME WHEN INPUT FILE IS ALREADY OPENED
  ! --- Note: This method is intended to be called outside of a Simulation run
  ! -------------------------------------------------------------
  SUBROUTINE ReadLandUseAreasForTimePeriod_FileOpen(AreaFile,cFileDescription,cBeginDate,cEndDate,TimeStep,AppGrid,iLU,rLUAreas,iStat)
    TYPE(LandUseDataFileType),INTENT(INOUT) :: AreaFile
    CHARACTER(LEN=*),INTENT(IN)             :: cFileDescription,cBeginDate,cEndDate
    TYPE(TimeStepType),INTENT(IN)           :: TimeStep
    TYPE(AppGridType),INTENT(IN)            :: AppGrid
    INTEGER,INTENT(IN)                      :: iLU
    REAL(8),INTENT(OUT)                     :: rLUAreas(:,:)  !For each (element,time)
    INTEGER,INTENT(OUT)                     :: iStat
    
    !Local variables
    INTEGER             :: iNLU
    REAL(8),ALLOCATABLE :: rLUAreasAll(:,:,:)  !For each (element,landuse,time)
   
    !Allocate array
    IF (AreaFile%File%iGetFileType() .EQ. f_iTXT) THEN
        iNLU = SIZE(AreaFile%rValues,DIM=2) - 1 !Subtract the time column
    ELSE
        iNLU = SIZE(AreaFile%rValues,DIM=2)
    END IF
    ALLOCATE (rLUAreasAll(SIZE(rLUAreas,DIM=1),iNLU,SIZE(rLUAreas,DIM=2)))
    
    !Land use must be one of the file's columns
    IF (iLU.LT.1 .OR. iLU.GT.iNLU) THEN
        CALL DefaultLogger%SetLastMessage('Land use or crop number '//TRIM(IntToText(iLU))//' is not in the '//TRIM(LowerCase(cFileDescription))//', which has '//TRIM(IntToText(iNLU))//' land uses!',f_iFatal,ModName//'ReadLandUseAreasForTimePeriod')
        iStat = -1
        RETURN
    END IF
    
    !First get all landuse areas
    CALL ReadLandUseAreasForTimePeriod_All_FileOpen(AreaFile,cFileDescription,cBeginDate,cEndDate,TimeStep,AppGrid,rLUAreasAll,iStat)
    IF (iStat .NE. 0) RETURN
    
    !Then, pick the specific landuse
    rLUAreas = rLUAreasAll(:,iLU,:)
        
  END SUBROUTINE ReadLandUseAreasForTimePeriod_FileOpen

  
END MODULE