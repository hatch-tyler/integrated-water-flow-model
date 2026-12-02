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
MODULE Class_NativeRiparianLandUse_v41
  !$ USE OMP_LIB
  USE MessageLogger           , ONLY: MessageLoggerType                    , &
                                      MessageArray                         , &
                                      f_iFatal
  USE GeneralUtilities        , ONLY: StripTextUntilCharacter              , &
                                      IntToText                            , &
                                      UpperCase                            , &
                                      CleanSpecialCharacters               , &
                                      EstablishAbsolutePathFilename        , &
                                      NormalizeArray                       , &
                                      ConvertID_To_Index                   , &
                                      AllocArray                           , &
                                      LocateInList, &
                                   f_cInlineCommentChar
  USE TimeSeriesUtilities     , ONLY: TimeStepType                         
  USE IOInterface             , ONLY: GenericFileType  
  USE Package_Misc            , ONLY: SolverDataType                       , &
                                      f_iFlowDest_GWElement                
  USE Class_BaseRootZone      , ONLY: TrackMoistureDueToSource             
  USE Class_GenericLandUse_v41, ONLY: GenericLandUse_v41_Type              , &
                                      ComputeETFromGW_Max
  USE Class_LandUseDataFile   , ONLY: LandUseDataFileType                  
  USE Package_Discretization  , ONLY: AppGridType                          
  USE Package_PrecipitationET , ONLY: ETType 
  USE Util_Package_RootZone   , ONLY: ReadRealData                         , &
                                      ReadLandUseAreasForTimePeriod        , &
                                      ReadLandUseAreasForTimePeriod_All    
  USE Util_RootZone_v41       , ONLY: RootZoneSoil_v41_Type                , &
                                      f_iLenCropCode
  USE Class_RVETFromStrm      , ONLY: RVETFromStrmType 
  USE Package_UnsatZone       , ONLY: NonPondedLUMoistureRouter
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
  PUBLIC :: NativeRiparianLandUse_v41_Type
  
  
  ! -------------------------------------------------------------
  ! --- STATIC PARAMETERS
  ! -------------------------------------------------------------
  INTEGER,PARAMETER          :: f_iNNative                  = 1 , &
                                f_iNRiparian                = 1 
  CHARACTER(LEN=f_iLenCropCode),PARAMETER :: f_cVegCodes(2)  = ['NV','RV'] 
  
  
  ! -------------------------------------------------------------
  ! --- NATIVE/RIPARIAN LAND DATA TYPE
  ! -------------------------------------------------------------
  TYPE,EXTENDS(GenericLandUse_v41_Type) :: NativeRiparian_v41_Type
  END TYPE NativeRiparian_v41_Type


  ! -------------------------------------------------------------
  ! --- NATIVE/RIPARIAN LAND DATABASE TYPE
  ! -------------------------------------------------------------
  TYPE NativeRiparianLandUse_v41_Type
      TYPE(MessageLoggerType),POINTER           :: Logger                   => NULL()   !Pointer to the message logger
      REAL(8),ALLOCATABLE                       :: rETcCache(:,:)           !ETData%GetValues result per (veg,element) used by Simulate; valid while iETcCacheKey = ETData%iReadCount
      INTEGER                                   :: iETcCacheKey             = -1       !ETData%iReadCount when rETcCache was filled (-1 = empty)
      LOGICAL                                   :: lETcCacheKc              = .FALSE.  !Whether rETcCache includes crop/habitat coefficients
      INTEGER                                   :: iNNative                 = 0        !Number of native veg categories
      INTEGER                                   :: iNRiparian               = 0        !Number of riparian veg categories
      INTEGER                                   :: iNNVRV                   = 0        !Total number of native nad riparian vegetation
      CHARACTER(LEN=f_iLenCropCode),ALLOCATABLE :: cVegCodes(:)
      TYPE(NativeRiparian_v41_Type)             :: NVRV
      TYPE(RVETFromStrmType)                    :: RVETFromStrm
      LOGICAL                                   :: lRVETFromStrm_Simulated  = .FALSE.
      REAL(8),ALLOCATABLE                       :: rRootDepth(:,:)                     !Root depth for each (vegetation,element) combination; native veg first
      REAL(8),ALLOCATABLE                       :: rRegionETPot(:,:)                    !Regional potential ET for each (vegetation,subregion)
      TYPE(LandUseDataFileType)                 :: LandUseDataFile                      !Land use data file
  CONTAINS
      PROCEDURE,PASS   :: New                             
      PROCEDURE,PASS   :: Kill                            
      PROCEDURE,PASS   :: GetRequiredET_AtStrmNodes       
      PROCEDURE,PASS   :: GetRegionalRVETFromStrm         
      PROCEDURE,PASS   :: GetActualET_AtStrmNodes
      PROCEDURE,NOPASS :: GetAreasForTimePeriod_FileNotOpen
      PROCEDURE,PASS   :: GetAreasForTimePeriod_FileOpen
      PROCEDURE,NOPASS :: GetAreasForTimePeriod_All_FileNotOpen
      PROCEDURE,PASS   :: GetAreasForTimePeriod_All_FileOpen
      PROCEDURE,PASS   :: SetAreas                        
      PROCEDURE,PASS   :: SetActualRiparianET_AtStrmNodes 
      PROCEDURE,PASS   :: ReadRestartData
      PROCEDURE,PASS   :: ReadTSData                      
      PROCEDURE,PASS   :: PrintRestartData
      PROCEDURE,PASS   :: IsRVETFromStrmSimulated         
      PROCEDURE,PASS   :: AdvanceAreas                    
      PROCEDURE,PASS   :: AdvanceState                    
      PROCEDURE,PASS   :: SoilMContent_To_Depth           
      PROCEDURE,PASS   :: Simulate                        
      PROCEDURE,PASS   :: ComputeWaterDemand              
      PROCEDURE,PASS   :: ComputeETFromGW_Max => NVRV_ComputeETFromGW_Max
      PROCEDURE,PASS   :: RewindTSInputFilesToTimeStamp 
      GENERIC          :: GetAreasForTimePeriod           => GetAreasForTimePeriod_FileNotOpen     , &
                                                             GetAreasForTimePeriod_FileOpen
      GENERIC          :: GetAreasForTimePeriod_All       => GetAreasForTimePeriod_All_FileNotOpen , &
                                                             GetAreasForTimePeriod_All_FileOpen
  END TYPE NativeRiparianLandUse_v41_Type
  

  ! -------------------------------------------------------------
  ! --- MISC. ENTITIES
  ! -------------------------------------------------------------
  INTEGER,PARAMETER                   :: ModNameLen = 33
  CHARACTER(LEN=ModNameLen),PARAMETER :: ModName    = 'Class_NativeRiparianLandUse_v41::'

  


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
  ! --- NEW NATIVE AND RIPARIAN LAND USE DATA
  ! -------------------------------------------------------------
  SUBROUTINE New(NVRVLand,Logger,lReadNVeg,cFileName,cWorkingDirectory,rFactCN,iNElements,iNSubregions,iElemIDs,lTrackTime,iStat,iStrmNodeIDs,iColHabitatCoeff_NVRV,lIsForInquiry)
    CLASS(NativeRiparianLandUse_v41_Type)          :: NVRVLand
    TYPE(MessageLoggerType),POINTER,INTENT(IN)     :: Logger
    LOGICAL,INTENT(IN)                             :: lReadNVeg
    CHARACTER(LEN=*),INTENT(IN)           :: cFileName,cWorkingDirectory
    REAL(8),INTENT(IN)                    :: rFactCN
    INTEGER,INTENT(IN)                    :: iNElements,iNSubregions,iElemIDs(iNElements)
    LOGICAL,INTENT(IN)                    :: lTrackTime
    INTEGER,INTENT(OUT)                   :: iStat
    INTEGER,OPTIONAL,INTENT(IN)           :: iStrmNodeIDs(:)
    INTEGER,OPTIONAL,ALLOCATABLE          :: iColHabitatCoeff_NVRV(:,:)
    LOGICAL,OPTIONAL,INTENT(IN)           :: lIsForInquiry
    
    !Local variables
    CHARACTER(LEN=ModNameLen+3)               :: ThisProcedure = ModName // 'New'
    CHARACTER                                 :: cALine*1000
    INTEGER                                   :: iErrorCode,iStrmNodes(iNElements),iElem,ID,indxElem,iStrmNodeID,indxVeg,indx,iNCols,       &
                                                 indxStrm,iNNVRV,iNNative,iNRiparian,indxCN_NV_B,indxCN_RV_E,indxET_NV_B,indxET_RV_E,       &
                                                 indxInitialAbstraction_NV_B,indxInitialAbstraction_RV_E,indxETCoeff_NV_B,indxETCoeff_RV_E
    REAL(8)                                   :: rFact
    REAL(8),ALLOCATABLE                       :: rDummyArray(:,:),rDummyArray_T(:,:),rDummyArrayCheck(:)
    LOGICAL                                   :: lProcessed(iNElements),lInitialAbstractionProvided,lForInquiry_Local
    TYPE(GenericFileType)                     :: NVRVFile
    CHARACTER(LEN=f_iLenCropCode),ALLOCATABLE :: cVegCodes(:)
    CHARACTER(:),ALLOCATABLE                  :: cAbsPathFileName

    !Set Logger
    NVRVLand%Logger => Logger

    !Initialzie
    iStat = 0
    lForInquiry_Local = .FALSE.
    IF (PRESENT(lIsForInquiry)) lForInquiry_Local = lIsForInquiry

    !Return if no file name is specified
    IF (cFileName .EQ. '') RETURN

    !Open file
    CALL NVRVFile%New(FileName=ADJUSTL(cFileName),InputFile=.TRUE.,IsTSFile=.FALSE.,iStat=iStat)
    IF (iStat .EQ. -1) RETURN

    !Are we reading the number of vegetation categories?
    IF (lReadNVeg) THEN
        CALL NVRVFile%ReadData(iNNative,iStat)    ;  IF (iStat .NE. 0) RETURN
        CALL NVRVFile%ReadData(iNRiparian,iStat)  ;  IF (iStat .NE. 0) RETURN
        iNNVRV = iNNative + iNRiparian
        !Also read the vegetation codes
        ALLOCATE (cVegCodes(iNNVRV))
        DO indx=1,iNNVRV
            CALL NVRVFile%ReadData(cALine,iStat)  ;  IF (iStat .NE. 0) RETURN
            cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar) 
            CALL CleanSpecialCharacters(cALine)
            cVegCodes(indx) = UpperCase(ADJUSTL(cALine))
            cVegCodes(indx) = ADJUSTR(cVegCodes(indx))
        END DO
    ELSE
        iNNative   = 1
        iNRiparian = 1
        iNNVRV   = iNNative + iNRiparian
    END IF
        
    !Number of native and riparian veg categories
    NVRVLand%iNNative   = iNNative
    NVRVLand%iNRiparian = iNRiparian
    NVRVLand%iNNVRV     = iNNVRV
    
    !Allocate memory
    CALL NVRVLand%NVRV%New(iNNVRV,iNElements,iStat)
    ALLOCATE (NVRVLand%cVegCodes(iNNVRV)                      , &
              NVRVLand%rRootDepth(iNNVRV,iNElements)     , &
              NVRVLand%rRegionETPot(iNNVRV,iNSubregions) , &
              STAT=iErrorCode                                 )
    IF (iErrorCode+iStat .NE. 0) THEN
        CALL NVRVLand%Logger%SetLastMessage('Error in allocating memory for native/riparian vegetation data!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    
    !Initialize arrays
    NVRVLand%rRootDepth   = 0.0
    NVRVLand%rRegionETPot = 0.0
    IF (lReadNVeg) THEN
        NVRVLand%cVegCodes = cVegCodes
    ELSE
        NVRVLand%cVegCodes = f_cVegCodes
    END IF
    
    !Land use data file
    CALL NVRVFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN  
    cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar) 
    CALL CleanSpecialCharacters(cALine)
    CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cAbsPathFileName)
    IF (.NOT. lForInquiry_Local) THEN
        CALL NVRVLand%LandUseDataFile%New(cAbsPathFileName,cWorkingDirectory,'Native and riparian veg. area file',iNElements,iNNVRV,lTrackTime,iStat)
        IF (iStat .EQ. -1) RETURN
    END IF
    
    !Rooting depths
    CALL NVRVFile%ReadData(rFact,iStat)  ;  IF (iStat .EQ. -1) RETURN
    DO indxVeg=1,iNNVRV
        CALL NVRVFile%ReadData(NVRVLand%rRootDepth(indxVeg,1),iStat)    
        IF (iStat .EQ. -1) RETURN    
        NVRVLand%rRootDepth(indxVeg,:) = NVRVLand%rRootDepth(indxVeg,1) * rFact
    END DO
 
    !Read CN, initial abstraction (if provided), ETc/ETo column pointers, habitat coeff pointer (if asked) and ET-contributing stream nodes
    IF (PRESENT(iColHabitatCoeff_NVRV)) THEN
        !BACKWARD COMPATIBILTY: Check if initial abstraction parameter is provided by checking the number of columns available
        ALLOCATE (rDummyArrayCheck(4*iNNVRV+2))
        CALL NVRVFile%ReadData(cALine,iStat)  ;  IF (iStat .NE. 0) RETURN
        cALine = ADJUSTL(StripTextUntilCharacter(cALine,'/')) 
        CALL CleanSpecialCharacters(cALine)
        READ (cALine(1:LEN_TRIM(cALine)),*,IOSTAT=iErrorCode) rDummyArrayCheck
        IF (iErrorCode .EQ. 0) THEN
            lInitialAbstractionProvided = .TRUE.
            iNCols                      = 1 + 4*iNNVRV + 1
            indxCN_NV_B                 = 1 + 1
            indxCN_RV_E                 = 1 + iNNVRV
            indxInitialAbstraction_NV_B = 1 + iNNVRV + 1
            indxInitialAbstraction_RV_E = 1 + 2*iNNVRV
            indxET_NV_B                 = 1 + 2*iNNVRV + 1
            indxET_RV_E                 = 1 + 3*iNNVRV
            indxETCoeff_NV_B            = 1 + 3*iNNVRV + 1
            indxETCoeff_RV_E            = 1 + 4*iNNVRV
            indxStrm                    = 1 + 4*iNNVRV + 1
    ELSE
            lInitialAbstractionProvided = .FALSE.
            iNCols                      = 1 + 3*iNNVRV + 1
            indxCN_NV_B                 = 1 + 1
            indxCN_RV_E                 = 1 + iNNVRV
            indxET_NV_B                 = 1 + iNNVRV + 1
            indxET_RV_E                 = 1 + 2*iNNVRV 
            indxETCoeff_NV_B            = 1 + 2*iNNVRV + 1
            indxETCoeff_RV_E            = 1 + 3*iNNVRV
            indxStrm                    = 1 + 3*iNNVRV + 1
    END IF
        CALL NVRVFile%BackspaceFile()
        !Then, read the actual data
        ALLOCATE (iColHabitatCoeff_NVRV(iNNVRV,iNElements))
        CALL ReadRealData(NVRVFile,'Curve numbers and evapotranspiration column pointers for native and riparian vegetation','elements',iNElements,iNCols,iElemIDs,rDummyArray,iStat)  ;  IF (iStat .EQ. -1) RETURN
    ELSE
        !BACKWARD COMPATIBILTY: Check if initial abstraction parameter is provided by checking the number of columns available
        ALLOCATE (rDummyArrayCheck(3*iNNVRV+2))
        CALL NVRVFile%ReadData(cALine,iStat)  ;  IF (iStat .NE. 0) RETURN
        cALine = ADJUSTL(StripTextUntilCharacter(cALine,'/')) 
        CALL CleanSpecialCharacters(cALine)
        READ (cALine(1:LEN_TRIM(cALine)),*,IOSTAT=iErrorCode) rDummyArrayCheck
        IF (iErrorCode .EQ. 0) THEN
            lInitialAbstractionProvided = .TRUE.
            iNCols                      = 1 + 3*iNNVRV + 1
            indxCN_NV_B                 = 1 + 1
            indxCN_RV_E                 = 1 + iNNVRV
            indxInitialAbstraction_NV_B = 1 + iNNVRV + 1
            indxInitialAbstraction_RV_E = 1 + 2*iNNVRV
            indxET_NV_B                 = 1 + 2*iNNVRV + 1
            indxET_RV_E                 = 1 + 3*iNNVRV
            indxStrm                    = 1 + 3*iNNVRV + 1
        ELSE
            lInitialAbstractionProvided = .FALSE.
            iNCols                      = 1 + 2*iNNVRV + 1
            indxCN_NV_B                 = 1 + 1
            indxCN_RV_E                 = 1 + iNNVRV
            indxET_NV_B                 = 1 + iNNVRV + 1
            indxET_RV_E                 = 1 + 2*iNNVRV
            indxStrm                    = 1 + 2*iNNVRV + 1
        END IF
        CALL NVRVFile%BackspaceFile()
        !Then, read the actual data
        CALL ReadRealData(NVRVFile,'Curve numbers and evapotranspiration column pointers for native and riparian vegetation','elements',iNElements,iNCols,iElemIDs,rDummyArray,iStat)  ;  IF (iStat .EQ. -1) RETURN
    END IF
    ALLOCATE (rDummyArray_T(iNCols,iNElements))
    rDummyArray_T = TRANSPOSE(rDummyArray)
    lProcessed  = .FALSE.
    DO indxElem=1,iNElements
        iElem = INT(rDummyArray(indxElem,1))
        !Make sure data for element is not entered more than once
        IF (lProcessed(iElem)) THEN
            ID = iElemIDs(iElem)
            CALL NVRVLand%Logger%SetLastMessage('Curve numbers and evapotranspiration column pointers for native and riparian vegetation at element '//TRIM(IntToText(ID))//' are defined more than once!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        lProcessed(iElem)                        = .TRUE.
        !Make sure curve numbers are between 0 and 100
        IF (ANY(rDummyArray_T(indxCN_NV_B:indxCN_RV_E,indxElem) .LT. 0.0) .OR. ANY(rDummyArray_T(indxCN_NV_B:indxCN_RV_E,indxElem) .GT. 100.0)) THEN
            ID = iElemIDs(iElem)
            CALL NVRVLand%Logger%SetLastMessage('One or more curve numbers for native and riparian vegetation at element '//TRIM(IntToText(ID))//' are less than 0.0 or greater 100.0!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        NVRVLand%NVRV%SMax(:,iElem)     = (1000.0/rDummyArray_T(indxCN_NV_B:indxCN_RV_E,indxElem)-10.0) * rFactCN
        NVRVLand%NVRV%iColETc(:,iElem)  = INT(rDummyArray_T(indxET_NV_B:indxET_RV_E,indxElem))
        IF (lInitialAbstractionProvided) THEN
            WHERE (rDummyArray_T(indxInitialAbstraction_NV_B:indxInitialAbstraction_RV_E,indxElem) .LT. 0.0) &
                rDummyArray_T(indxInitialAbstraction_NV_B:indxInitialAbstraction_RV_E,indxElem) = 0.2d0
            NVRVLand%NVRV%rInitialAbstraction(:,iElem) = rDummyArray_T(indxInitialAbstraction_NV_B:indxInitialAbstraction_RV_E,indxElem)
        END IF
        IF (PRESENT(iColHabitatCoeff_NVRV)) iColHabitatCoeff_NVRV(:,iElem) = INT(rDummyArray_T(indxETCoeff_NV_B:indxETCoeff_RV_E,indxElem))
        iStrmNodeID                     = INT(rDummyArray_T(indxStrm,indxElem))
        IF (iStrmNodeID .EQ. 0) THEN
            iStrmNodes(iElem) = 0
        ELSE
            IF (PRESENT(iStrmNodeIDs)) THEN 
                CALL ConvertID_To_Index(iStrmNodeID,iStrmNodeIDs,iStrmNodes(iElem))
                IF (iStrmNodes(iElem) .EQ. 0) THEN
                    ID = iElemIDs(iElem)
                    CALL NVRVLand%Logger%SetLastMessage('Stream node '//TRIM(IntToText(iStrmNodeID))//' listed to satisfy unmet riparian vegetation ET at element '//TRIM(IntToText(ID))//' is not in the model!',f_iFatal,ThisProcedure)
                    iStat = -1
                    RETURN
                END IF
            ELSE
                iStrmNodes(iElem) = 0
            END IF
        END IF
    END DO
    
    !Set the element-stream connections for riparian ET
    CALL NVRVLand%RVETFromStrm%New(NVRVLand%Logger,iStrmNodes,NVRVLand%iNRiparian,iStat)
    IF (iStat .EQ. -1) RETURN
    NVRVLand%lRVETFromStrm_Simulated = NVRVLand%RVETFromStrm%IsSimulated()
    
    !Initial conditions  
    CALL ReadRealData(NVRVFile,'initial conditions for native and riparian vegetation','elements',iNElements,iNNVRV+1,iElemIDs,rDummyArray,iStat)  ;  IF (iStat .EQ. -1) RETURN
    DEALLOCATE (rDummyArray_T)
    ALLOCATE (rDummyArray_T(iNNVRV+1,iNELements))
    rDummyArray_T = TRANSPOSE(rDummyArray)
    IF (MINVAL(rDummyArray_T(2:,:)) .LT. 0.0   .OR.  &
        MAXVAL(rDummyArray_T(2:,:)) .GT. 1.0         ) THEN
        MessageArray(1) = 'Some or all initial root zone moisture contents are less than'
        MessageArray(2) = '0.0 or greater than 1.0 for native and riparian vegetation areas!'
        CALL NVRVLand%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)      
        iStat = -1
        RETURN
    END IF
    lProcessed = .FALSE.
    DO indxElem=1,iNElements
        iElem = INT(rDummyArray_T(1,indxElem))
        IF (lProcessed(iElem)) THEN
            ID = iElemIDs(iElem)
            CALL NVRVLand%Logger%SetLastMessage('Initial conditions for native and riparian vegetation at element '//TRIM(IntToText(ID))//' are defined more than once!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        lProcessed(iElem)                                   = .TRUE.
        NVRVLand%NVRV%SoilM_Precip(:,iElem)                 = rDummyArray_T(2:iNNVRV+1,indxElem) 
        NVRVLand%NVRV%SoilM_Precip_P(:,iElem)               = NVRVLand%NVRV%SoilM_Precip(:,iElem)
        NVRVLand%NVRV%SoilM_Precip_P_BeforeUpdate(:,iElem)  = NVRVLand%NVRV%SoilM_Precip(:,iElem)
        NVRVLand%NVRV%SoilM_AW(:,iElem)                     = 0.0
        NVRVLand%NVRV%SoilM_AW_P(:,iElem)                   = 0.0
        NVRVLand%NVRV%SoilM_AW_P_BeforeUpdate(:,iElem)      = 0.0
    END DO
    
    !Optional root depth scaling factors for each (vegetation,element) combination
    ! Check if this data is even available, if not keep the root depths as is
    DEALLOCATE (rDummyArray , STAT=iErrorCode)
    ALLOCATE (rDummyArray(iNElements,iNNVRV+1))
    CALL NVRVFile%ReadData(rDummyArray,iErrorCode)
    IF (iErrorCode .EQ. 0) THEN
        !Process spatial scaling factors
        lProcessed = .FALSE.
        DO indxElem=1,iNElements
            ID    = INT(rDummyArray(indxElem,1))
            iElem = LocateInList(ID,iElemIDs)
            IF (iElem .EQ. 0) THEN
                CALL NVRVLand%Logger%SetLastMessage('Element ID '// TRIM(IntToText(ID)) // ' listed for root depth spatial scaling factors for native & riparian vegetation is not in the model!',f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF
            IF (lProcessed(iElem)) THEN
                CALL NVRVLand%Logger%SetLastMessage('Root depth spatial distribution factors for native & riparian vegetation at element '//TRIM(IntToText(ID))//' are defined more than once!',f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF
            lProcessed(iElem)            = .TRUE.
            NVRVLand%rRootDepth(:,iElem) = NVRVLand%rRootDepth(:,iElem) * rDummyArray(indxElem,2:)
        END DO
    END IF
    
    !Close file
    CALL NVRVFile%Kill()
    
    !Free memory
    DEALLOCATE (rDummyArray , rDummyArray_T , STAT=iErrorCode)

  END SUBROUTINE New
  
  
  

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
  ! --- KILL NATIVE AND RIPARIAN LAND USE DATA
  ! -------------------------------------------------------------
  SUBROUTINE Kill(NVRVLand)
    CLASS(NativeRiparianLandUse_v41_Type) :: NVRVLand

    !Local variables
    INTEGER                              :: iErrorCode
    TYPE(NativeRiparianLandUse_v41_Type) :: Dummy
    
    !Deallocate arrays
    CALL NVRVLand%NVRV%Kill()
    DEALLOCATE (NVRVLand%cVegCodes    , &
                NVRVLand%rRootDepth   , &
                NVRVLand%rRegionETPot , &
                STAT = iErrorCode     )
    
    !Close files
    CALL NVRVLand%LandUseDataFile%Kill()
    
    !Kill the element-to-stream connection
    CALL NVRVLand%RVETFromStrm%Kill()

    DEALLOCATE (NVRVLand%rETcCache , STAT=iErrorCode)

    !Assign default values to components
    SELECT TYPE (NVRVLand)
        TYPE IS (NativeRiparianLandUse_v41_Type)
            NVRVLand = Dummy
    END SELECT

  END SUBROUTINE Kill  
    
  
  
    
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
  ! --- GET ACTUAL RIPARIAN ET AT STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetActualET_AtStrmNodes(NVRVLand,QRVET)
    CLASS(NativeRiparianLandUse_v41_Type),INTENT(IN) :: NVRVLand
    REAL(8),INTENT(OUT)                              :: QRVET(:)

    IF (NVRVLand%lRVETFromStrm_Simulated) THEN
        CALL NVRVLand%RVETFromStrm%GetActualET_AtStrmNodes(QRVET)
    ELSE
        QRVET = 0.0
    END IF

  END SUBROUTINE GetActualET_AtStrmNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET REGIONAL ACTUAL RIPARIAN ET
  ! -------------------------------------------------------------
  SUBROUTINE GetRegionalRVETFromStrm(NVRVLand,AppGrid,RRVETFromStrm)
    CLASS(NativeRiparianLandUse_v41_Type),INTENT(IN) :: NVRVLand
    TYPE(AppGridType),INTENT(IN)                     :: AppGrid
    REAL(8),INTENT(OUT)                              :: RRVETFromStrm(AppGrid%NSubregions+1)
    
    !Local variables
    INTEGER :: NRegions
    
    !Initialize
    NRegions = AppGrid%NSubregions
    
    IF (NVRVLand%lRVETFromStrm_Simulated) THEN
        CALL NVRVLand%RVETFromStrm%GetActualET_AtRegions(AppGrid,RRVETFromStrm(1:NRegions))
        RRVETFromStrm(NRegions+1) = SUM(RRVETFromStrm(1:NRegions))
    ELSE
        RRVETFromStrm = 0.0
    END IF
    
  END SUBROUTINE GetRegionalRVETFromStrm
  
  
  ! -------------------------------------------------------------
  ! --- GET REQUIRED VOLUMETRIC RIPARIAN ET OUTFLOW AT EACH STREAM NODE
  ! -------------------------------------------------------------
  SUBROUTINE GetRequiredET_AtStrmNodes(NVRVLand,RiparianET)
    CLASS(NativeRiparianLandUse_v41_Type),INTENT(IN) :: NVRVLand
    REAL(8),INTENT(OUT)                              :: RiparianET(:)
    
    CALL NVRVLand%RVETFromStrm%GetRequiredET_AtStrmNodes(RiparianET)

  END SUBROUTINE GetRequiredET_AtStrmNodes
  

  ! -------------------------------------------------------------
  ! --- GET NATIVE OR RIPARIAN VEG AREAS AT ALL ELEMENTS FOR A TIME PERIOD
  ! --- Note: This method is not meant to be called during a Simulation
  ! -------------------------------------------------------------
  SUBROUTINE GetAreasForTimePeriod_FileNotOpen(cMainFileName,cWorkingDirectory,cBeginDate,cEndDate,TimeStep,AppGrid,lReadNVeg,iLU,rAreas,iStat)
    CHARACTER(LEN=*),INTENT(IN)   :: cMainFileName,cWorkingDirectory,cBeginDate,cEndDate
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    TYPE(AppGridType),INTENT(IN)  :: AppGrid
    LOGICAL,INTENT(IN)            :: lReadNVeg
    INTEGER,INTENT(IN)            :: iLU          
    REAL(8),INTENT(OUT)           :: rAreas(:,:)  !For each (element,time)
    INTEGER,INTENT(OUT)           :: iStat
    
    !Local variables
    INTEGER                  :: iNNV,iNRV,iNVeg,indx
    CHARACTER                :: cALine*500
    TYPE(GenericFileType)    :: MainFile
    CHARACTER(:),ALLOCATABLE :: cAreaFileName
   
    !Return if no file name is specified
    IF (cMainFileName .EQ. '') THEN
        rAreas = 0.0
        iStat  = 0
        GOTO 10
    END IF
    
    !Open main file
    CALL MainFile%New(FileName=TRIM(cMainFileName),InputFile=.TRUE.,IsTSFile=.FALSE.,iStat=iStat)
    IF (iStat .NE. 0) GOTO 10
    
    !Read number of NV and RV vegitations, if required
    IF (lReadNVeg) THEN
        CALL MainFile%ReadData(iNNV,iStat)  ;  IF (iStat .NE. 0) GOTO 10
        CALL MainFile%ReadData(iNRV,iStat)  ;  IF (iStat .NE. 0) GOTO 10
        iNVeg = iNNV + iNRV
        DO indx=1,iNVeg
            CALL MainFile%ReadData(cALine,iStat)  
            IF (iStat .NE. 0) RETURN
        END DO
    ELSE
        iNVeg = 2
    END IF
    
    !Read area filename
    CALL MainFile%ReadData(cALine,iStat)  
    cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar) 
    CALL CleanSpecialCharacters(cALine)
    CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cAreaFileName)
    
    !Retrieve areas
    CALL ReadLandUseAreasForTimePeriod(cAreaFileName,cWorkingDirectory,'Native and riparian vegetation area file',cBeginDate,cEndDate,TimeStep,AppGrid,iNVeg,iLU,rAreas,iStat)

10  CALL MainFile%Kill()
    
  END SUBROUTINE GetAreasForTimePeriod_FileNotOpen

  
  ! -------------------------------------------------------------
  ! --- GET AREAS OF A SPECIFIED NATIVE OR RIPRAINA VEGETATION AT ALL ELEMENTS FOR A TIME PERIOD WHEN THE AREA FILE IS ALREADY OPEN
  ! --- Note: This method is not meant to be called during a Simulation
  ! -------------------------------------------------------------
  SUBROUTINE GetAreasForTimePeriod_FileOpen(NVRVLand,cBeginDate,cEndDate,TimeStep,AppGrid,iLU,rAreas,iStat)
    CLASS(NativeRiparianLandUse_v41_Type),INTENT(INOUT) :: NVRVLand
    CHARACTER(LEN=*),INTENT(IN)                         :: cBeginDate,cEndDate
    TYPE(TimeStepType),INTENT(IN)                       :: TimeStep
    TYPE(AppGridType),INTENT(IN)                        :: AppGrid
    INTEGER,INTENT(IN)                                  :: iLU
    REAL(8),INTENT(OUT)                                 :: rAreas(:,:)  !For each (element,time)
    INTEGER,INTENT(OUT)                                 :: iStat
    
    !Retrieve areas
    CALL ReadLandUseAreasForTimePeriod(NVRVLand%LandUseDataFile,'Native and riparian vegetation area file',cBeginDate,cEndDate,TimeStep,AppGrid,iLU,rAreas,iStat)
    
  END SUBROUTINE GetAreasForTimePeriod_FileOpen
  

  ! -------------------------------------------------------------
  ! --- GET ALL NATIVE AND RIPARIAN VEG AREAS AT ALL ELEMENTS FOR A TIME PERIOD
  ! --- Note: This method is not meant to be called during a Simulation
  ! -------------------------------------------------------------
  SUBROUTINE GetAreasForTimePeriod_All_FileNotOpen(cMainFileName,cWorkingDirectory,cBeginDate,cEndDate,TimeStep,iNTimes,AppGrid,lReadNVeg,rAreas,iStat)
    CHARACTER(LEN=*),INTENT(IN)     :: cMainFileName,cWorkingDirectory,cBeginDate,cEndDate
    TYPE(TimeStepType),INTENT(IN)   :: TimeStep
    INTEGER,INTENT(IN)              :: iNTimes
    TYPE(AppGridType),INTENT(IN)    :: AppGrid
    LOGICAL,INTENT(IN)              :: lReadNVeg
    REAL(8),ALLOCATABLE,INTENT(OUT) :: rAreas(:,:,:)  !For each (element,landuse,time)
    INTEGER,INTENT(OUT)             :: iStat
    
    !Local variables
    INTEGER                  :: iNNV,iNRV,iNVeg,indx
    CHARACTER                :: cALine*500
    TYPE(GenericFileType)    :: MainFile
    CHARACTER(:),ALLOCATABLE :: cAreaFileName
   
    !Return if no file name is specified
    IF (cMainFileName .EQ. '') THEN
        ALLOCATE(rAreas(0,0,0))
        iStat = 0
        GOTO 10
    END IF
    
    !Open main file
    CALL MainFile%New(FileName=TRIM(cMainFileName),InputFile=.TRUE.,IsTSFile=.FALSE.,iStat=iStat)
    IF (iStat .NE. 0) GOTO 10
    
    !Read number of NV and RV vegitations, if required
    IF (lReadNVeg) THEN
        CALL MainFile%ReadData(iNNV,iStat)  ;  IF (iStat .NE. 0) GOTO 10
        CALL MainFile%ReadData(iNRV,iStat)  ;  IF (iStat .NE. 0) GOTO 10
        iNVeg = iNNV + iNRV
        DO indx=1,iNVeg
            CALL MainFile%ReadData(cALine,iStat)  
            IF (iStat .NE. 0) RETURN
        END DO
    ELSE
        iNVeg = 2
    END IF
    
    !Read area filename
    CALL MainFile%ReadData(cALine,iStat)  
    cALine = StripTextUntilCharacter(cALine,'/') 
    CALL CleanSpecialCharacters(cALine)
    CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cAreaFileName)
    
    !Allocate array
    ALLOCATE (rAreas(AppGrid%NElements,iNVeg,iNTimes))
    
    !Retrieve areas
    CALL ReadLandUseAreasForTimePeriod_All(cAreaFileName,cWorkingDirectory,'Native and riparian vegetation area file',cBeginDate,cEndDate,TimeStep,AppGrid,rAreas,iStat)

10  CALL MainFile%Kill()
    
  END SUBROUTINE GetAreasForTimePeriod_All_FileNotOpen

  
  ! -------------------------------------------------------------
  ! --- GET AREAS OF ALL NATIVE AND RIPARIAN VEGITAION AT ALL ELEMENTS FOR A TIME PERIOD WHEN THE AREA FILE IS ALREADY OPEN
  ! --- Note: This method is not meant to be called during a Simulation
  ! -------------------------------------------------------------
  SUBROUTINE GetAreasForTimePeriod_All_FileOpen(NVRVLand,cBeginDate,cEndDate,TimeStep,iNTimes,AppGrid,rAreas,iStat)
    CLASS(NativeRiparianLandUse_v41_Type),INTENT(INOUT) :: NVRVLand
    CHARACTER(LEN=*),INTENT(IN)                         :: cBeginDate,cEndDate
    TYPE(TimeStepType),INTENT(IN)                       :: TimeStep
    INTEGER,INTENT(IN)                                  :: iNTimes
    TYPE(AppGridType),INTENT(IN)                        :: AppGrid
    REAL(8),ALLOCATABLE,INTENT(OUT)                     :: rAreas(:,:,:)  !For each (element,landuse,time)
    INTEGER,INTENT(OUT)                                 :: iStat
    
    !Allocate array
    ALLOCATE (rAreas(AppGrid%NElements,NVRVLand%iNNVRV,iNTimes))
    
    !Retrieve areas
    CALL ReadLandUseAreasForTimePeriod_All(NVRVLand%LandUseDataFile,'Native and riparian vegetation area file',cBeginDate,cEndDate,TimeStep,AppGrid,rAreas,iStat)
    
  END SUBROUTINE GetAreasForTimePeriod_All_FileOpen
  
  
  
  
! ******************************************************************
! ******************************************************************
! ******************************************************************
! ***
! *** SETTERS
! ***
! ******************************************************************
! ******************************************************************
! ******************************************************************

  ! -------------------------------------------------------------
  ! --- SET ACTUAL RIPARIAN ET
  ! -------------------------------------------------------------
  SUBROUTINE SetActualRiparianET_AtStrmNodes(NVRVLand,RiparianETFrac)
    CLASS(NativeRiparianLandUse_v41_Type) :: NVRVLand
    REAL(8),INTENT(IN)                    :: RiparianETFrac(:)
    
    CALL NVRVLand%RVETFromStrm%SetActualET_AtStrmNodes(RiparianETFrac)
  
  END SUBROUTINE SetActualRiparianET_AtStrmNodes
  
  
  ! -------------------------------------------------------------
  ! --- SET THE LAND USE AREAS
  ! -------------------------------------------------------------
  SUBROUTINE SetAreas(NVRVLand,Area)
    CLASS(NativeRiparianLandUse_v41_Type) :: NVRVLand
    REAL(8),INTENT(IN)                    :: Area(:,:)
   
    NVRVLand%NVRV%Area = Area
    
  END SUBROUTINE SetAreas
  

  
  
! ******************************************************************
! ******************************************************************
! ******************************************************************
! ***
! *** PREDICATES
! ***
! ******************************************************************
! ******************************************************************
! ******************************************************************

  ! -------------------------------------------------------------
  ! --- IS RIPARIAN ET FROM STREAMS SIMULATED?
  ! -------------------------------------------------------------
  FUNCTION IsRVETFromStrmSimulated(NVRVLand) RESULT(lSimulated)
    CLASS(NativeRiparianLandUse_v41_Type),INTENT(IN) :: NVRVLand
    LOGICAL                                          :: lSimulated
    
    lSimulated = NVRVLand%lRVETFromStrm_Simulated
    
  END FUNCTION IsRVETFromStrmSimulated
    
  
  
  
! ******************************************************************
! ******************************************************************
! ******************************************************************
! ***
! *** DATA READERS
! ***
! ******************************************************************
! ******************************************************************
! ******************************************************************

  ! -------------------------------------------------------------
  ! --- READ RESTART DATA
  ! -------------------------------------------------------------
  SUBROUTINE ReadRestartData(NVRVLand,InFile,lConvertMoistToDepth,iStat)
    CLASS(NativeRiparianLandUse_v41_Type) :: NVRVLand
    TYPE(GenericFileType)                 :: InFile
    LOGICAL,INTENT(IN)                    :: lConvertMoistToDepth
    INTEGER,INTENT(OUT)                   :: iStat
    
    !Local variables
    INTEGER :: indx
    
    !Read
    CALL InFile%ReadData(NVRVLand%NVRV%Runoff,iStat)            ;  IF (iStat .EQ. -1) RETURN
    CALL InFile%ReadData(NVRVLand%NVRV%Area_P,iStat)            ;  IF (iStat .EQ. -1) RETURN
    CALL InFile%ReadData(NVRVLand%NVRV%Area,iStat)              ;  IF (iStat .EQ. -1) RETURN
    CALL InFile%ReadData(NVRVLand%NVRV%SoilM_Precip_P,iStat)    ;  IF (iStat .EQ. -1) RETURN
    CALL InFile%ReadData(NVRVLand%NVRV%SoilM_Precip,iStat)      ;  IF (iStat .EQ. -1) RETURN
    CALL InFile%ReadData(NVRVLand%NVRV%SoilM_AW_P,iStat)        ;  IF (iStat .EQ. -1) RETURN
    CALL InFile%ReadData(NVRVLand%NVRV%SoilM_AW,iStat)          ;  IF (iStat .EQ. -1) RETURN
    CALL InFile%ReadData(NVRVLand%NVRV%SoilM_Oth_P,iStat)       ;  IF (iStat .EQ. -1) RETURN
    CALL InFile%ReadData(NVRVLand%NVRV%SoilM_Oth,iStat)         ;  IF (iStat .EQ. -1) RETURN
    
    !Convert moisture contents to depths, if requested
    IF (lConvertMoistToDepth) THEN
        DO indx=1,SIZE(NVRVLand%NVRV%Area,DIM=2)
            NVRVLand%NVRV%SoilM_Precip_P(:,indx) = NVRVLand%NVRV%SoilM_Precip_P(:,indx) * NVRVLand%rRootDepth(:,indx)
            NVRVLand%NVRV%SoilM_AW_P(:,indx)     = NVRVLand%NVRV%SoilM_AW_P(:,indx)     * NVRVLand%rRootDepth(:,indx)    
            NVRVLand%NVRV%SoilM_Oth_P(:,indx)    = NVRVLand%NVRV%SoilM_Oth_P(:,indx)    * NVRVLand%rRootDepth(:,indx)   
            NVRVLand%NVRV%SoilM_Precip(:,indx)   = NVRVLand%NVRV%SoilM_Precip(:,indx)   * NVRVLand%rRootDepth(:,indx)  
            NVRVLand%NVRV%SoilM_AW(:,indx)       = NVRVLand%NVRV%SoilM_AW(:,indx)       * NVRVLand%rRootDepth(:,indx)      
            NVRVLand%NVRV%SoilM_Oth(:,indx)      = NVRVLand%NVRV%SoilM_Oth(:,indx)      * NVRVLand%rRootDepth(:,indx)  
        END DO
    END IF
    
  END SUBROUTINE ReadRestartData
  
  
  ! -------------------------------------------------------------
  ! --- READ TIME SERIES DATA FOR NATIVE AND RIPARIAN VEG
  ! -------------------------------------------------------------
  SUBROUTINE ReadTSData(NVRVLand,TimeStep,AppGrid,iElemIDs,rElemAreas,iStat)
    CLASS(NativeRiparianLandUse_v41_Type) :: NVRVLand
    TYPE(TimeStepType),INTENT(IN)         :: TimeStep
    TYPE(AppGridType),INTENT(IN)          :: AppGrid
    INTEGER,INTENT(IN)                    :: iElemIDs(AppGrid%NElements)
    REAL(8),INTENT(IN)                    :: rElemAreas(AppGrid%NElements)
    INTEGER,INTENT(OUT)                   :: iStat
    
    !Initialize
    iStat = 0

    !Echo progress
    IF (ASSOCIATED(NVRVLand%Logger)) THEN
        CALL NVRVLand%Logger%EchoProgress('Reading time series data for native and riparian vegitation lands')
    ELSE
        CALL NVRVLand%Logger%EchoProgress('Reading time series data for native and riparian vegitation lands')
    END IF
    
    !Land use areas
    CALL NVRVLand%LandUseDataFile%ReadTSData('Native and riparian veg. areas',TimeStep,rElemAreas,iElemIDs,iStat)
    IF (iStat .EQ. -1) RETURN
    IF (NVRVLand%LandUseDataFile%lUpdated) THEN
        NVRVLand%NVRV%Area = NVRVLand%LandUseDataFile%GetAreas(AppGrid%NElements,NVRVLand%iNNVRV)
    END IF
    
  END SUBROUTINE ReadTSData
  
  


! ******************************************************************
! ******************************************************************
! ******************************************************************
! ***
! *** DATA WRITERS
! ***
! ******************************************************************
! ******************************************************************
! ******************************************************************

  ! -------------------------------------------------------------
  ! --- PRINT RESTART DATA
  ! -------------------------------------------------------------
  SUBROUTINE PrintRestartData(NVRVLand,OutFile)
    CLASS(NativeRiparianLandUse_v41_Type),INTENT(IN) :: NVRVLand
    TYPE(GenericFileType)                            :: OutFile
    
    !Local variables
    INTEGER                                                           :: indx,iNElements
    REAL(8),DIMENSION(NVRVLand%iNNVRV,SIZE(NVRVLand%NVRV%Area,DIM=2)) :: SoilM_Precip,SoilM_Precip_P,SoilM_AW,SoilM_AW_P,SoilM_Oth,SoilM_Oth_P
    
    !Initialize
    iNElements = SIZE(NVRVLand%NVRV%Area,DIM=2)
    
    !Convert moisture depths to contents
    DO indx=1,iNElements
        SoilM_Precip_P(:,indx) = NVRVLand%NVRV%SoilM_Precip_P(:,indx) / NVRVLand%rRootDepth(:,indx)
        SoilM_AW_P(:,indx)     = NVRVLand%NVRV%SoilM_AW_P(:,indx)     / NVRVLand%rRootDepth(:,indx)
        SoilM_Oth_P(:,indx)    = NVRVLand%NVRV%SoilM_Oth_P(:,indx)    / NVRVLand%rRootDepth(:,indx)
        SoilM_Precip(:,indx)   = NVRVLand%NVRV%SoilM_Precip(:,indx)   / NVRVLand%rRootDepth(:,indx)
        SoilM_AW(:,indx)       = NVRVLand%NVRV%SoilM_AW(:,indx)       / NVRVLand%rRootDepth(:,indx)
        SoilM_Oth(:,indx)      = NVRVLand%NVRV%SoilM_Oth(:,indx)      / NVRVLand%rRootDepth(:,indx)
    END DO
    
    !Print; print moisture as moisture content
    CALL OutFile%WriteData(NVRVLand%NVRV%Runoff)
    CALL OutFile%WriteData(NVRVLand%NVRV%Area_P)
    CALL OutFile%WriteData(NVRVLand%NVRV%Area)
    CALL OutFile%WriteData(SoilM_Precip_P)
    CALL OutFile%WriteData(SoilM_Precip)
    CALL OutFile%WriteData(SoilM_AW_P)
    CALL OutFile%WriteData(SoilM_AW)
    CALL OutFile%WriteData(SoilM_Oth_P)
    CALL OutFile%WriteData(SoilM_Oth)
    
  END SUBROUTINE PrintRestartData
  
  

  
! ******************************************************************
! ******************************************************************
! ******************************************************************
! ***
! *** SIMULATION OF ROOT ZONE RUNOFF PROCESSES
! ***
! ******************************************************************
! ******************************************************************
! ******************************************************************

  ! -------------------------------------------------------------
  ! --- COMPUTE RIPARIAN ET DEMAND FROM STREAMS
  ! -------------------------------------------------------------
  SUBROUTINE ComputeWaterDemand(NVRVLand,iNElements,iElemIDs,ETData,rDeltaT,rPrecip,rGenericMoisture,SoilsData,SolverData,lLakeElem,iStat,iColCropCoeff_NVRV)
    CLASS(NativeRiparianLandUse_v41_Type)  :: NVRVLand
    INTEGER,INTENT(IN)                     :: iNElements,iElemIDs(iNElements)
    TYPE(ETType),INTENT(IN)                :: ETData
    TYPE(RootZoneSoil_v41_Type),INTENT(IN) :: SoilsData(:)
    REAL(8),INTENT(IN)                     :: rDeltaT,rPrecip(:),rGenericMoisture(:,:)
    TYPE(SolverDataType),INTENT(IN)        :: SolverData
    LOGICAL,INTENT(IN)                     :: lLakeElem(:)
    INTEGER,INTENT(OUT)                    :: iStat
    INTEGER,OPTIONAL,INTENT(IN)            :: iColCropCoeff_NVRV(:,:)
    
    !Local variables
    CHARACTER(LEN=ModNameLen+18),PARAMETER :: ThisProcedure = ModName // 'ComputeWaterDemand'
    INTEGER                                :: indxElem,iKunsatMethod,indxVeg,iNNative,iNNVRV,indxRiparian
    REAL(8)                                :: rETFromStrm_Required(NVRVLand%iNRiparian,iNElements),rWiltingPoint,rFieldCapacity,rTotalPorosity,rHydCond,rLambda,  &
                                              rETc(NVRVLand%iNNVRV),rRootDepth,rPrecipD,rSoilM_P,rGM,rETa,rAchievedConv,rSoilM,rRunoff,  &
                                              rExcess,rPrecipInfilt,rPerc,rETc_effect,rWiltingPointVeg,rFieldCapacityVeg,rTotalPorosityVeg
    
    !Initialize
    iStat    = 0
    iNNative = NVRVLand%iNNative
    iNNVRV   = NVRVLand%iNNVRV
    
    !Return if riparian-et-from-streams are not simulated
    IF (.NOT. NVRVLand%lRVETFromStrm_Simulated) RETURN
    
    !Loop over elements
    !$OMP PARALLEL DEFAULT(PRIVATE) SHARED(iNElements,NVRVLand,rETFromStrm_Required,lLakeElem,SoilsData,ETData,rPrecip,          &
    !$OMP                                  rGenericMoisture,SolverData,iElemIDs,rDeltaT,iStat,iNNative,iNNVRV,iColCropCoeff_NVRV)  
    !$OMP DO SCHEDULE(NONMONOTONIC:DYNAMIC,200)
    DO indxElem=1,iNElements
        !Soil parameters and ETc
        rWiltingPoint  = SoilsData(indxElem)%WiltingPoint  
        rFieldCapacity = SoilsData(indxElem)%FieldCapacity 
        rTotalPorosity = SoilsData(indxElem)%TotalPorosity 
        rHydCond       = SoilsData(indxElem)%HydCond
        rLambda        = SoilsData(indxElem)%Lambda
        iKunsatMethod  = SoilsData(indxElem)%KunsatMethod
        IF (PRESENT(iColCropCoeff_NVRV)) THEN
            rETc       = ETData%GetValues(NVRVLand%NVRV%iColETc(:,indxElem),iColCropCoeff_NVRV(:,indxElem)) * rDeltaT 
        ELSE
            rETc       = ETData%GetValues(NVRVLand%NVRV%iColETc(:,indxElem)) * rDeltaT 
        END IF
        rPrecipD       = rPrecip(indxElem) * rDeltaT
        DO indxVeg=iNNative+1,iNNVRV
            indxRiparian = indxVeg - iNNative
            
            !Cycle if riparian area is zero
            IF (NVRVLand%NVRV%Area(indxVeg,indxElem) .EQ. 0.0) THEN
                rETFromStrm_Required(indxRiparian,indxElem) = 0.0
                CYCLE
            END IF
            
            !Cycle if lake element
            IF (lLakeElem(indxElem)) THEN
                rETFromStrm_Required(indxRiparian,indxElem) = 0.0
                CYCLE
            END IF
            
            !Initialize variables                
            rRootDepth        = NVRVLand%rRootDepth(indxVeg,indxElem)
            rWiltingPointVeg  = rWiltingPoint  * rRootDepth
            rFieldCapacityVeg = rFieldCapacity * rRootDepth
            rTotalPorosityVeg = rTotalPorosity * rRootDepth
            rETc_effect       = rETc(indxVeg) - MIN(rETc(indxVeg) , NVRVLand%NVRV%ETFromGW_Max(indxVeg,indxElem))
            rSoilM_P          = NVRVLand%NVRV%SoilM_Precip_P(indxVeg,indxElem) + NVRVLand%NVRV%SoilM_AW_P(indxVeg,indxElem) + NVRVLand%NVRV%SoilM_Oth_P(indxVeg,indxElem) 
            rGM               = rGenericMoisture(1,indxElem) * rRootDepth * rDeltaT
            
            !Route moisture mainly to compute actual ET
            CALL NonPondedLUMoistureRouter(rPrecipD                               ,  &
                                           NVRVLand%NVRV%rInitialAbstraction(indxVeg,indxElem) ,  &
                                           NVRVLand%NVRV%SMax(indxVeg,indxElem)   ,  &
                                           rSoilM_P                               ,  &
                                           rETc_effect                            ,  & 
                                           rHydCond                               ,  & 
                                           rTotalPorosityVeg                      ,  & 
                                           rFieldCapacityVeg                      ,  & 
                                           rWiltingPointVeg                       ,  &
                                           rLambda                                ,  & 
                                           rGM                                    ,  &
                                           SolverData%Tolerance*rTotalPorosityVeg ,  &
                                           iKunsatMethod                          ,  &
                                           SolverData%IterMax                     ,  &
                                           rSoilM                                 ,  & 
                                           rRunoff                                ,  & 
                                           rPrecipInfilt                          ,  & 
                                           rETa                                   ,  & 
                                           rPerc                                  ,  & 
                                           rExcess                                ,  &
                                           rAchievedConv                          ) 
            
            !Generate error if convergence is not achieved
            IF (rAchievedConv .NE. 0.0) THEN
                MessageArray(1) = 'Convergence error in computing required outflow from streams to meet riparian ET!'
                MessageArray(2) = 'Element              = '//TRIM(IntToText(iElemIDs(indxElem)))
                WRITE (MessageArray(3),'(A,F11.8)') 'Desired convergence  = ',SolverData%Tolerance*rTotalPorosityVeg
                WRITE (MessageArray(4),'(A,F11.8)') 'Achieved convergence = ',ABS(rAchievedConv)
                IF (ASSOCIATED(NVRVLand%Logger)) THEN
                    CALL NVRVLand%Logger%SetLastMessage(MessageArray(1:4),f_iFatal,ThisProcedure)
                ELSE
                    CALL NVRVLand%Logger%SetLastMessage(MessageArray(1:4),f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                CYCLE
            END IF
            
            !Required stream flow to meet ET
            IF (rETa .LT. rETc_effect) THEN
                rETFromStrm_Required(indxRiparian,indxElem) = (rETc_effect-rETa) * NVRVLand%NVRV%Area(indxVeg,indxElem)
            ELSE
                rETFromStrm_Required(indxRiparian,indxElem) = 0.0
            END IF
        END DO
    END DO
    !$OMP END DO
    !$OMP END PARALLEL
    
    !Store the riparian ET demand from streams in persistent array
    CALL NVRVLand%RVETFromStrm%SetRequiredET_AtElements(rETFromStrm_Required)
    
  END SUBROUTINE ComputeWaterDemand
  
  
  ! -------------------------------------------------------------
  ! --- SIMULATE FLOW PROCESSES 
  ! -------------------------------------------------------------
  SUBROUTINE Simulate(NVRVLand,AppGrid,ETData,DeltaT,Precip,GenericMoisture,SoilsData,ElemSupply,ElemsToGW,SolverData,lLakeElem,iStat,iColCropCoeff_NVRV)
    CLASS(NativeRiparianLandUse_v41_Type)  :: NVRVLand
    TYPE(AppGridType),INTENT(IN)           :: AppGrid
    TYPE(ETType),INTENT(IN)                :: ETData
    TYPE(RootZoneSoil_v41_Type),INTENT(IN) :: SoilsData(AppGrid%NElements)
    REAL(8),INTENT(IN)                     :: DeltaT,Precip(:),GenericMoisture(:,:),ElemSupply(:)
    INTEGER,INTENT(IN)                     :: ElemsToGW(:)
    TYPE(SolverDataType),INTENT(IN)        :: SolverData
    LOGICAL,INTENT(IN)                     :: lLakeElem(:)
    INTEGER,INTENT(OUT)                    :: iStat
    INTEGER,OPTIONAL,INTENT(IN)            :: iColCropCoeff_NVRV(:,:)
    
    !Local variables
    CHARACTER(LEN=ModNameLen+8),PARAMETER :: ThisProcedure = ModName // 'Simulate'
    INTEGER                               :: indxElem,iKunsatMethod,iElemID,indxVeg,iNNVRV
    REAL(8)                               :: rAchievedConv,rETc(NVRVLand%iNNVRV),rHydCond,rTotalPorosity,rArea,rETc_effect,    &
                                             rFieldCapacity,rTotalPorosityCrop,rFieldCapacityCrop,rLambda,rRootDepth,rSupply,  &
                                             rWiltingPoint,rExcess,rWiltingPointCrop,rSoilM,rSoilM_P,rGM,rMultip,rInflow,      &
                                             rRatio(2),rPrecipD,rRiparianETStrm(NVRVLand%iNRiparian,AppGrid%NElements),rInfilt(3), &
                                             rSoilM_P_Array(3),rSoilM_Array(3),rETPartition(3)
    LOGICAL                               :: lElemFlowToGW
    
    !Initialize
    iStat  = 0
    iNNVRV = NVRVLand%iNNVRV
  
    !Inform user
    IF (ASSOCIATED(NVRVLand%Logger)) THEN
        CALL NVRVLand%Logger%EchoProgress('Simulating flows at native and riparian vegetation lands')
    ELSE
        CALL NVRVLand%Logger%EchoProgress('Simulating flows at native and riparian vegetation lands')
    END IF
    
    !Riparian ET from streams
    rRiparianETStrm = 0.0
    IF (NVRVLand%lRVETFromStrm_Simulated) CALL NVRVLand%RVETFromStrm%GetActualET_AtElements_ByVeg(rRiparianETStrm)

    !ET values (and crop/habitat coefficients) change only when ETData is re-read for a
    !new time step, but Simulate runs every Newton iteration: refresh the cache only then.
    IF (.NOT. ALLOCATED(NVRVLand%rETcCache)  .OR.  NVRVLand%iETcCacheKey .NE. ETData%iReadCount  .OR.  (NVRVLand%lETcCacheKc .NEQV. PRESENT(iColCropCoeff_NVRV))) THEN
        IF (.NOT. ALLOCATED(NVRVLand%rETcCache)) ALLOCATE (NVRVLand%rETcCache(SIZE(NVRVLand%NVRV%iColETc,DIM=1),AppGrid%NElements))
        DO indxElem=1,AppGrid%NElements
            IF (lLakeElem(indxElem)) CYCLE
            IF (PRESENT(iColCropCoeff_NVRV)) THEN
                NVRVLand%rETcCache(:,indxElem) = ETData%GetValues(NVRVLand%NVRV%iColETc(:,indxElem),iColCropCoeff_NVRV(:,indxElem))
            ELSE
                NVRVLand%rETcCache(:,indxElem) = ETData%GetValues(NVRVLand%NVRV%iColETc(:,indxElem))
            END IF
        END DO
        NVRVLand%iETcCacheKey = ETData%iReadCount
        NVRVLand%lETcCacheKc  = PRESENT(iColCropCoeff_NVRV)
    END IF

    !$OMP PARALLEL DEFAULT(PRIVATE) SHARED(AppGrid,NVRVLand,lLakeElem,ETData,SoilsData,DeltaT,Precip,iStat,GenericMoisture,  &
    !$OMP                                  ElemSupply,ElemsToGW,SolverData,rRiparianETStrm,iNNVRV,iColCropCoeff_NVRV)   
    !$OMP DO SCHEDULE(NONMONOTONIC:DYNAMIC,96)
    DO indxElem=1,AppGrid%NElements
        !Initalize flows
        NVRVLand%NVRV%Runoff(:,indxElem)          = 0.0  
        NVRVLand%NVRV%PrecipInfilt(:,indxElem)    = 0.0     
        NVRVLand%NVRV%ETa(:,indxElem)             = 0.0     
        NVRVLand%NVRV%Perc(:,indxElem)            = 0.0   
        NVRVLand%NVRV%GMExcess(:,indxElem)        = 0.0  
        NVRVLand%NVRV%ETFromGW_Actual(:,indxElem) = 0.0  
        
        !Cycle if it is lake element
        IF (lLakeElem(indxElem)) CYCLE
            
        !Does the surface flow go to groundwater
        IF (LocateInList(indxElem,ElemsToGW) .GT. 0) THEN
            lElemFlowToGW = .TRUE.
        ELSE
            lElemFlowToGW = .FALSE.
        END IF
            
        !Data for simulation
        rWiltingPoint  = SoilsData(indxElem)%WiltingPoint
        rFieldCapacity = SoilsData(indxElem)%FieldCapacity
        rTotalPorosity = SoilsData(indxElem)%TotalPorosity
        rHydCond       = SoilsData(indxElem)%HydCond
        rLambda        = SoilsData(indxElem)%Lambda
        iKunsatMethod  = SoilsData(indxElem)%KunsatMethod
        rETc           = NVRVLand%rETcCache(:,indxElem)   != ETData%GetValues(NVRVLand%NVRV%iColETc(:,indxElem)[,iColCropCoeff_NVRV(:,indxElem)])
        rPrecipD       = Precip(indxElem) * DeltaT

        DO indxVeg=1,iNNVRV
            !Cycle if area is zero
            rArea = NVRVLand%NVRV%Area(indxVeg,indxElem)
            IF (rArea .EQ. 0.0) CYCLE
                       
            !Water supply as runoff from upstream elements 
            rSupply = ElemSupply(indxElem) * DeltaT / rArea
            
            !Initialize
            rRootDepth         = NVRVLand%rRootDepth(indxVeg,indxElem) 
            rTotalPorosityCrop = rTotalPorosity * rRootDepth
            rFieldCapacityCrop = rFieldCapacity * rRootDepth
            rWiltingPointCrop  = rWiltingPoint  * rRootDepth
            rSoilM_P           = NVRVLand%NVRV%SoilM_Precip_P(indxVeg,indxElem) + NVRVLand%NVRV%SoilM_AW_P(indxVeg,indxElem) + NVRVLand%NVRV%SoilM_Oth_P(indxVeg,indxElem)
            rGM                = GenericMoisture(1,indxElem) * rRootDepth * DeltaT
            rInflow            = rSupply + rGM 
            
            !ET from GW
            NVRVLand%NVRV%ETFromGW_Actual(indxVeg,indxElem) = MIN(rETc(indxVeg)*DeltaT , NVRVLand%NVRV%ETFromGW_Max(indxVeg,indxElem))
            rETc_effect                                     = rETc(indxVeg)*DeltaT - NVRVLand%NVRV%ETFromGW_Actual(indxVeg,indxElem)
            
            !Simulate
            CALL NonPondedLUMoistureRouter(rPrecipD                                     ,  &
                                           NVRVLand%NVRV%rInitialAbstraction(indxVeg,indxElem) ,  &
                                           NVRVLand%NVRV%SMax(indxVeg,indxElem)         ,  &
                                           rSoilM_P                                     ,  &
                                           rETc_effect                                  ,  & 
                                           rHydCond                                     ,  & 
                                           rTotalPorosityCrop                           ,  & 
                                           rFieldCapacityCrop                           ,  & 
                                           rWiltingPointCrop                            ,  &
                                           rLambda                                      ,  & 
                                           rInflow                                      ,  &
                                           SolverData%Tolerance*rTotalPorosityCrop      ,  &
                                           iKunsatMethod                                ,  &
                                           SolverData%IterMax                           ,  &
                                           rSoilM                                       ,  & 
                                           NVRVLand%NVRV%Runoff(indxVeg,indxElem)       ,  & 
                                           NVRVLand%NVRV%PrecipInfilt(indxVeg,indxElem) ,  & 
                                           NVRVLand%NVRV%ETa(indxVeg,indxElem)          ,  & 
                                           NVRVLand%NVRV%Perc(indxVeg,indxElem)         ,  & 
                                           rExcess                                      ,  &
                                           rAchievedConv                                ) 
                                         
            !Generate error if convergence is not achieved
            IF (rAchievedConv .NE. 0.0) THEN
                !$OMP CRITICAL (CRIT_NATIVE_CONV)
                iElemID         = AppGrid%AppElement(indxElem)%ID
                MessageArray(1) = 'Convergence error in soil moisture routing for native vegetation!'
                MessageArray(2) = 'Element              = '//TRIM(IntToText(iElemID))
                WRITE (MessageArray(3),'(A,F11.8)') 'Desired convergence  = ',SolverData%Tolerance*rTotalPorosityCrop
                WRITE (MessageArray(4),'(A,F11.8)') 'Achieved convergence = ',ABS(rAchievedConv)
                IF (ASSOCIATED(NVRVLand%Logger)) THEN
                    CALL NVRVLand%Logger%SetLastMessage(MessageArray(1:4),f_iFatal,ThisProcedure)
                ELSE
                    CALL NVRVLand%Logger%SetLastMessage(MessageArray(1:4),f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                !$OMP END CRITICAL (CRIT_NATIVE_CONV)
                CYCLE
            END IF
            
            !Reduce total infiltration based on correction for total porosity
            IF (rExcess .NE. 0.0) THEN
                rRatio = [NVRVLand%NVRV%PrecipInfilt(indxVeg,indxElem) , rGM]
                CALL NormalizeArray(rRatio)
                NVRVLand%NVRV%Runoff(indxVeg,indxElem)       = NVRVLand%NVRV%Runoff(indxVeg,indxElem) + rExcess * rRatio(1)
                NVRVLand%NVRV%GMExcess(indxVeg,indxElem)     = rExcess * rRatio(2)
                NVRVLand%NVRV%PrecipInfilt(indxVeg,indxElem) = rPrecipD - NVRVLand%NVRV%Runoff(indxVeg,indxElem)
            END IF
            
            !Compute moisture from precip and irrigation
            rSoilM_P_Array = [NVRVLand%NVRV%SoilM_Precip_P(indxVeg,indxElem) , NVRVLand%NVRV%SoilM_AW_P(indxVeg,indxElem) , NVRVLand%NVRV%SoilM_Oth_P(indxVeg,indxElem)  ]
            rInfilt        = [NVRVLand%NVRV%PrecipInfilt(indxVeg,indxElem)   , 0d0                                        , rGM-NVRVLand%NVRV%GMExcess(indxVeg,indxElem) ]
            CALL TrackMoistureDueToSource(rSoilM_P_Array                       ,  &
                                          rInfilt                              ,  &
                                          NVRVLand%NVRV%Perc(indxVeg,indxElem) ,  &
                                          NVRVLand%NVRV%ETa(indxVeg,indxElem)  ,  &
                                          0d0                                  ,  &
                                          rSoilM_Array                         ,  &
                                          rETPartition                         )
            NVRVLand%NVRV%SoilM_Precip(indxVeg,indxElem) = rSoilM_Array(1)
            NVRVLand%NVRV%SoilM_AW(indxVeg,indxElem)     = rSoilM_Array(2)
            NVRVLand%NVRV%SoilM_Oth(indxVeg,indxElem)    = rSoilM_Array(3)
            
            !Make sure soil moisture is not less than zero
            IF (ANY(rSoilM_Array.LT.0.0)) THEN
                !$OMP CRITICAL (CRIT_NATIVE_SOILM)
                iElemID         = AppGrid%AppElement(indxElem)%ID
                MessageArray(1) = 'Soil moisture content becomes negative at element '//TRIM(IntToText(iElemID))//' for native vegetation.'
                MessageArray(2) = 'This may be due to a too high convergence criteria set for the iterative solution.'
                MessageArray(3) = 'Try using a smaller value for RZCONV and a higher value for RZITERMX parameters'
                MessageArray(4) = 'in the Root Zone Main Input File.'
                IF (ASSOCIATED(NVRVLand%Logger)) THEN
                    CALL NVRVLand%Logger%SetLastMessage(MessageArray(1:4),f_iFatal,ThisProcedure)
                ELSE
                    CALL NVRVLand%Logger%SetLastMessage(MessageArray(1:4),f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                !$OMP END CRITICAL (CRIT_NATIVE_SOILM)
                CYCLE
            END IF
            
            !Convert depths to volumetric rates
            rMultip                                         = rArea / DeltaT
            NVRVLand%NVRV%Runoff(indxVeg,indxElem)          = NVRVLand%NVRV%Runoff(indxVeg,indxElem)          * rMultip
            NVRVLand%NVRV%PrecipInfilt(indxVeg,indxElem)    = NVRVLand%NVRV%PrecipInfilt(indxVeg,indxElem)    * rMultip
            NVRVLand%NVRV%Perc(indxVeg,indxElem)            = NVRVLand%NVRV%Perc(indxVeg,indxElem)            * rMultip
            NVRVLand%NVRV%ETFromGW_Actual(indxVeg,indxElem) = NVRVLand%NVRV%ETFromGW_Actual(indxVeg,indxElem) * rMultip
            NVRVLand%NVRV%ETa(indxVeg,indxElem)             = NVRVLand%NVRV%ETa(indxVeg,indxElem)             * rMultip + NVRVLand%NVRV%ETFromGW_Actual(indxVeg,indxElem)    !Includes ET from groundwater 
            
            !Add riparian ET from streams to actual ET (each riparian vegetation its own share)
            IF (indxVeg .GT. NVRVLand%iNNative) NVRVLand%NVRV%ETa(indxVeg,indxElem) = NVRVLand%NVRV%ETa(indxVeg,indxElem) + rRiparianETStrm(indxVeg-NVRVLand%iNNative,indxElem)
            
            !If surface flow goes to groundwater, update the runoff processes
            IF (lElemFlowToGW) THEN
                NVRVLand%NVRV%Perc(indxVeg,indxElem)         = NVRVLand%NVRV%Perc(indxVeg,indxElem) + NVRVLand%NVRV%Runoff(indxVeg,indxElem)
                NVRVLand%NVRV%PrecipInfilt(indxVeg,indxElem) = NVRVLand%NVRV%PrecipInfilt(indxVeg,indxElem) + NVRVLand%NVRV%Runoff(indxVeg,indxElem)        !Runoff is assumed to bypass root zone for proper mass balance    
                NVRVLand%NVRV%Runoff(indxVeg,indxElem)       = 0.0
            END IF
        END DO
    END DO
    !$OMP END DO
    !$OMP END PARALLEL
    
  END SUBROUTINE Simulate
  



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
  ! --- COMPUTE MAXIMUM POSSIBLE ET FROM GW
  ! -------------------------------------------------------------
  SUBROUTINE NVRV_ComputeETFromGW_Max(NVRVLand,DepthToGW,Sy,CapillaryRise)
    CLASS(NativeRiparianLandUse_v41_Type) :: NVRVLand
    REAL(8),INTENT(IN)                    :: DepthToGW(:),Sy(:),CapillaryRise(:)
    
    CALL ComputeETFromGW_Max(DepthToGW,Sy,NVRVLand%rRootDepth,CapillaryRise,NVRVLand%NVRV%Area,NVRVLand%NVRV%ETFromGW_Max)
    
  END SUBROUTINE NVRV_ComputeETFromGW_Max
  
  
  ! -------------------------------------------------------------
  ! --- CONVERT SOIL INITIAL MOISTURE CONTENTS TO DEPTHS
  ! ---  Note: Called only once at the beginning of simulation
  ! -------------------------------------------------------------
  SUBROUTINE SoilMContent_To_Depth(NVRVLand,NElements,iElemIDs,TotalPorosity,iStat)
    CLASS(NativeRiparianLandUse_v41_Type) :: NVRVLand
    INTEGER,INTENT(IN)                    :: NElements,iElemIDs(NElements)
    REAL(8),INTENT(IN)                    :: TotalPorosity(:)
    INTEGER,INTENT(OUT)                   :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+21) :: ThisProcedure = ModName // 'SoilMContent_To_Depth'
    INTEGER                      :: indxElem,inNVRV,indxVeg
    REAL(8)                      :: rRootDepth,rTotalPorosity,rDiff
    
    !Initailize
    iStat  = 0
    iNNVRV = NVRVLand%iNNVRV
    
    !Return if native and riparian lands are not simulated
    IF (iNNVRV .EQ. 0) RETURN
    
    !Check if initial conditions are greater than total porosity, if not convert conetnts to depths and equate SoilM_P to SoilM
    DO indxElem=1,NElements
        rTotalPorosity = TotalPorosity(indxElem)
        DO indxVeg=1,iNNVRV       
            rDiff = NVRVLand%NVRV%SoilM_Precip(indxVeg,indxElem) + NVRVLand%NVRV%SoilM_AW(indxVeg,indxElem) + NVRVLand%NVRV%SoilM_Oth(indxVeg,indxElem) - rTotalPorosity
            IF (rDiff .GT. 1D-12) THEN  !Secure against roundoff errors
                CALL NVRVLand%Logger%SetLastMessage('Initial moisture content for native/riparian vegetation at element ' // TRIM(IntToText(iElemIDs(indxElem))) // ' is greater than total porosity!',f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF
            rRootDepth                                   = NVRVLand%rRootDepth(indxVeg,indxElem)
            NVRVLand%NVRV%SoilM_Precip(indxVeg,indxElem) = NVRVLand%NVRV%SoilM_Precip(indxVeg,indxElem) * rRootDepth
            NVRVLand%NVRV%SoilM_AW(indxVeg,indxElem)     = NVRVLand%NVRV%SoilM_AW(indxVeg,indxElem)     * rRootDepth
            NVRVLand%NVRV%SoilM_Oth(indxVeg,indxElem)    = NVRVLand%NVRV%SoilM_Oth(indxVeg,indxElem)    * rRootDepth
        END DO
    END DO 
    
    !Equate beginning-of-timestep values to end-of-timestep values
    NVRVLand%NVRV%SoilM_Precip_P = NVRVLand%NVRV%SoilM_Precip
    NVRVLand%NVRV%SoilM_AW_P     = NVRVLand%NVRV%SoilM_AW
    NVRVLand%NVRV%SoilM_Oth_P    = NVRVLand%NVRV%SoilM_Oth

  END SUBROUTINE SoilMContent_To_Depth
  
  
  ! -------------------------------------------------------------
  ! --- ADVANCE STATE
  ! -------------------------------------------------------------
  SUBROUTINE AdvanceState(NVRVLand,lAdvanceAreas) 
    CLASS(NativeRiparianLandUse_v41_Type) :: NVRVLand
    LOGICAL,INTENT(IN)                    :: lAdvanceAreas
    
    NVRVLand%NVRV%SoilM_Precip_P = NVRVLand%NVRV%SoilM_Precip
    NVRVLand%NVRV%SoilM_AW_P     = NVRVLand%NVRV%SoilM_AW
    NVRVLand%NVRV%SoilM_Oth_P    = NVRVLand%NVRV%SoilM_Oth

    IF (lAdvanceAreas) CALL NVRVLand%AdvanceAreas() 
    
    CALL NVRVLand%RVETFromStrm%AdvanceState()
    
  END SUBROUTINE AdvanceState
  
  
  ! -------------------------------------------------------------
  ! --- ADVANCE AREAS IN TIME
  ! -------------------------------------------------------------
  SUBROUTINE AdvanceAreas(NVRVLand) 
    CLASS(NativeRiparianLandUse_v41_Type) :: NVRVLand
    
    NVRVLand%NVRV%Area_P = NVRVLand%NVRV%Area
    
  END SUBROUTINE AdvanceAreas

  
  ! -------------------------------------------------------------
  ! --- REWIND TIMESERIES INPUT FILES TO A SPECIFIED TIME STAMP
  ! -------------------------------------------------------------
  SUBROUTINE RewindTSInputFilesToTimeStamp(NVRVLand,iElemIDs,rElemAreas,TimeStep,iStat)
    CLASS(NativeRiparianLandUse_v41_Type) :: NVRVLand
    INTEGER,INTENT(IN)                    :: iElemIDs(:)
    REAL(8),INTENT(IN)                    :: rElemAreas(:)
    TYPE(TimeStepType),INTENT(IN)         :: TimeStep 
    INTEGER,INTENT(OUT)                   :: iStat
    
    CALL NVRVLand%LandUseDataFile%File%RewindFile_To_BeginningOfTSData(iStat)  ;  IF (iStat .NE. 0) RETURN
    CALL NVRVLand%LandUseDataFile%ReadTSData('Native and riparian veg. areas',TimeStep,rElemAreas,iElemIDs,iStat)
    
  END SUBROUTINE RewindTSInputFilesToTimeStamp
  
END MODULE