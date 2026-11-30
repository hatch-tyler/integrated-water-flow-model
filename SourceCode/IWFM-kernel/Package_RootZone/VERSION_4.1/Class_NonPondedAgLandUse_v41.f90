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
MODULE Class_NonPondedAgLandUse_v41
  !$ USE OMP_LIB
  USE MessageLogger                 , ONLY: MessageLoggerType                    , &
                                            MessageArray                         , &
                                            f_iFatal                             , &
                                            f_iInfo
  USE GeneralUtilities              , ONLY: StripTextUntilCharacter              , &
                                            CleanSpecialCharacters               , &
                                            EstablishAbsolutePathFileName        , & 
                                            IntToText                            , &
                                            UpperCase                            , &
                                            ShellSort                            , &
                                            NormalizeArray                       , &
                                            AllocArray                           , &  
                                            LocateInList, &
                                   f_cInlineCommentChar
  USE TimeSeriesUtilities           , ONLY: TimeStepType                         , &
                                            IncrementTimeStamp                   , &
                                            OPERATOR(.TSGT.)                     
  USE IOInterface                   , ONLY: GenericFileType                      , &
                                            RealTSDataInFileType                 , &
                                            IntTSDataInFileType                  , &
                                            f_iUNKNOWN                           , &
                                            f_IO_SuccessfulRead
  USE Package_Misc                  , ONLY: SolverDataType                       , &
                                            f_iFlowDest_GWElement                
  USE Package_Budget                , ONLY: BudgetType                           , &
                                            f_iMaxLocationNameLen                   
  USE Class_BaseRootZone            , ONLY: TrackMoistureDueToSource             
  USE Class_GenericLandUse_v41      , ONLY: GenericLandUse_v41_Type              , &
                                            ComputeETFromGW_Max
  USE Class_LandUseDataFile         , ONLY: LandUseDataFileType
  USE Class_RootDepthFracDataFile   , ONLY: RootDepthFracDataFileType    
  USE Package_Discretization        , ONLY: AppGridType
  USE Package_PrecipitationET       , ONLY: ETType
  USE Util_Package_RootZone         , ONLY: WaterSupplyType                      , &
                                            ReadLandUseAreasForTimePeriod        , &
                                            ReadLandUseAreasForTimePeriod_All    , &
                                            ReadRealData                         , &
                                            ReadPointerData                      , &
                                            InitColumnPointerData_ForElements    , &
                                            f_iNoIrigPeriod                      , &
                                            f_iIrigPeriod                        , &
                                            f_iDemandFromMoistAtBegin            , &
                                            f_iDemandFromMoistAtEnd              , &
                                            f_iBudgetType_NonPondedCrop_LWU      , & 
                                            f_iBudgetType_NonPondedCrop_RZ       
  USE Util_RootZone_v41             , ONLY: RootZoneSoil_v41_Type                , &
                                            AgRootZoneBudRawFile_New             , &
                                            AgLWUseBudRawFile_New                , &
                                            f_iNAgLWUseBudColumns                , &
                                            f_iNAgRootZoneBudColumns             
  USE Package_UnsatZone             , ONLY: NonPondedLUMoistureRouter            , &       
                                            NonPondedCropDemand              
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
  PUBLIC :: NonPondedAgLandUse_v41_Type


  ! -------------------------------------------------------------
  ! --- NON PONDED AG LAND DATA TYPE
  ! -------------------------------------------------------------
  TYPE,EXTENDS(GenericLandUse_v41_Type) :: NonPondedAg_v41_Type
    INTEGER,ALLOCATABLE :: iColIrigPeriod(:,:)        !Column number in the irrigation period data file
    INTEGER,ALLOCATABLE :: iColMinSoilM(:,:)          !Column number in the irrigation trigger minimum soil moisture data file
    INTEGER,ALLOCATABLE :: iColTargetSoilM(:,:)       !Column number in the irrigtaion target soil moisture data file
    INTEGER,ALLOCATABLE :: iColReturnFrac(:,:)        !Column number in the return flow fraction data file
    INTEGER,ALLOCATABLE :: iColReuseFrac(:,:)         !Column number in the re-use fraction data file
    INTEGER,ALLOCATABLE :: iColLeachFrac(:,:)         !Column number in the minimum perc fraction data file
    REAL(8),ALLOCATABLE :: MinSoilM(:,:)              !Minimum soil moisture as a fraction of Total Available Water (field capacity - wilting point) to be used for irrigation trigger
    REAL(8),ALLOCATABLE :: ReturnFlow(:,:)            !Return flow
    REAL(8),ALLOCATABLE :: IrigInfilt(:,:)            !Infiltration due to irrigation
    REAL(8),ALLOCATABLE :: Reuse(:,:)                 !Reused return flow 
    REAL(8),ALLOCATABLE :: ETAW(:,:)                  !ET of applied water
    REAL(8),ALLOCATABLE :: ETP(:,:)                   !ET of precipitation
    REAL(8),ALLOCATABLE :: ETOth(:,:)                 !ET of other sources of moisture
    REAL(8),ALLOCATABLE :: DemandRaw(:,:)             !Agricultural water demand before the return flow is included
    REAL(8),ALLOCATABLE :: Demand(:,:)                !Agricultural water demand after the return flow is included 
    REAL(8),ALLOCATABLE :: ElemDemandFrac(:,:)        !Ratio of crop demand to the total demand at the element it is located at
    REAL(8),ALLOCATABLE :: ElemDemandFrac_Ag(:,:)     !Ratio of crop demand to the total "ag" demand at the element it is located at
  END TYPE NonPondedAg_v41_Type
  
  
  ! -------------------------------------------------------------
  ! --- NON PONDED AG LAND DATABASE TYPE
  ! -------------------------------------------------------------
  INTEGER,PARAMETER :: f_iLenCropCode = 2  !Length of crop codes
  TYPE NonPondedAgLandUse_v41_Type
      TYPE(MessageLoggerType),POINTER        :: Logger                      => NULL()                   !Pointer to the message logger
      REAL(8),ALLOCATABLE                    :: rETcCache(:,:)              !ETData%GetValues result per (crop,element) used by Simulate; valid while iETcCacheKey = ETData%iReadCount
      INTEGER                                :: iETcCacheKey = -1           !ETData%iReadCount when rETcCache was filled (-1 = empty)
      LOGICAL                                :: lETcCacheKc  = .FALSE.      !Whether rETcCache includes crop coefficients
      INTEGER                                :: NCrops                      = 0                         !Number of non-ponded crops
      INTEGER                                :: iDemandFromMoist            = f_iDemandFromMoistAtBegin !Moisture that will be used to decide when to compute ag water demand
      TYPE(NonPondedAg_v41_Type)             :: Crops                                                   !Non-ponded ag land data for each (crop,element) combination
      CHARACTER(LEN=f_iLenCropCode),ALLOCATABLE :: CropCodes(:)                                            !Non-ponded crop codes
      INTEGER                                :: NBudgetCrops                = 0                         !Number of non-ponded crops for budget output
      INTEGER,ALLOCATABLE                    :: iBudgetCrops(:)                                         !Indices of non-ponded crops for budget output
      REAL(8),ALLOCATABLE                       :: MaxRootDepth(:)                                         !Maximum root depth at each (crop)
      INTEGER,ALLOCATABLE                    :: iColRootDepthFrac(:)                                    !Column number in the root depth fractions data file for each (crop)
      REAL(8),ALLOCATABLE                    :: RootDepth_P(:)                                          !Rooting depth used for the previous time step for each (crop)
      REAL(8),ALLOCATABLE                    :: RootDepth(:)                                            !Rooting depth used for the current time step for each (crop)
      REAL(8),ALLOCATABLE                       :: rSpatialRootDepthFractions(:,:)                         !Fractions defined at each (crop,element) combination to turn rooting depths into a spatially varying values
      INTEGER,ALLOCATABLE                    :: iColAgDemand(:,:)                                       !Pointer to ag water demand file for each (crop,element) combination
      REAL(8),ALLOCATABLE                    :: RegionETPot(:,:)                                        !Regional potential ET for each (crop,region) combination
      TYPE(RootDepthFracDataFileType)        :: RootDepthFracDataFile                                   !Data file for the fraction of max. rooting depth as time-series data 
      TYPE(LandUseDataFileType)              :: LandUseDataFile                                         !Land use data file
      TYPE(RealTSDataInFileType)             :: MinSoilMFile                                            !Irrigation trigger moisture data file
      TYPE(RealTSDataInFileType)             :: TargetSoilMFile                                         !Target soil moisture during irrigation data file 
      TYPE(RealTSDataInFileType)             :: LeachFracFile                                           !Minimum perc fractions data file
      LOGICAL                                :: lLWUseBudRawFile_Defined    = .FALSE.                   !Flag to see if the land and water use file is defined
      TYPE(BudgetType)                       :: LWUseBudRawFile                                         !Raw land and water use budget output file
      LOGICAL                                :: lRootZoneBudRawFile_Defined = .FALSE.                   !Flag to see if the root zone budget file is defined
      TYPE(BudgetType)                       :: RootZoneBudRawFile                                      !Raw root zone budget output file
  CONTAINS
      PROCEDURE,PASS   :: PrintRestartData
      PROCEDURE,PASS   :: ReadRestartData
      PROCEDURE,PASS   :: New                         
      PROCEDURE,PASS   :: Kill                        
      PROCEDURE,PASS   :: GetNCrops
      PROCEDURE,NOPASS :: GetAreasForTimePeriod_FileNotOpen
      PROCEDURE,PASS   :: GetAreasForTimePeriod_FileOpen
      PROCEDURE,NOPASS :: GetAreasForTimePeriod_All_FileNotOpen
      PROCEDURE,PASS   :: GetAreasForTimePeriod_All_FileOpen
      PROCEDURE,PASS   :: GetMaxAndMinNetReturnFlowFrac
      PROCEDURE,PASS   :: GetBudget_TSData
      PROCEDURE,PASS   :: SetAreas                    
      PROCEDURE,PASS   :: ReadTSData                  
      PROCEDURE,PASS   :: PrintResults                
      PROCEDURE,PASS   :: AdvanceAreas                
      PROCEDURE,PASS   :: SoilMContent_To_Depth       
      PROCEDURE,PASS   :: ComputeWaterDemand          
      PROCEDURE,PASS   :: Simulate                    
      PROCEDURE,PASS   :: ComputeETFromGW_Max => NonPondedAgLandUse_ComputeETFromGW_Max
      PROCEDURE,PASS   :: RewindTSInputFilesToTimeStamp
      GENERIC          :: GetAreasForTimePeriod           => GetAreasForTimePeriod_FileNotOpen       , &
                                                             GetAreasForTimePeriod_FileOpen
      GENERIC          :: GetAreasForTimePeriod_All       => GetAreasForTimePeriod_All_FileNotOpen   , &
                                                             GetAreasForTimePeriod_All_FileOpen
  END TYPE NonPondedAgLandUse_v41_Type
   

  ! -------------------------------------------------------------
  ! --- MISC. ENTITIES
  ! -------------------------------------------------------------
  INTEGER,PARAMETER                   :: ModNameLen = 30
  CHARACTER(LEN=ModNameLen),PARAMETER :: ModName    = 'Class_NonPondedAgLandUse_v41::'
  
  
  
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
  ! --- NEW NON-PONDED AG LAND USE DATA
  ! -------------------------------------------------------------
  SUBROUTINE New(AgLand,Logger,IsForInquiry,cProjectNameForDSS,cFileName,cWorkingDirectory,lReadInitialAbstraction,rFactCN,AppGrid,iElemIDs,TimeStep,iNTimeSteps,cVersion,iStat,pAgLWUseBudRawFile_New,pAgRootZoneBudRawFile_New,iColCropCoeff)
    CLASS(NonPondedAgLandUse_v41_Type)                              :: AgLand
    TYPE(MessageLoggerType),POINTER,INTENT(IN)                      :: Logger
    LOGICAL,INTENT(IN)                                              :: IsForInquiry
    CHARACTER(LEN=*),INTENT(IN)                                     :: cProjectNameForDSS,cFileName,cWorkingDirectory
    LOGICAL,INTENT(IN)                                              :: lReadInitialAbstraction
    REAL(8),INTENT(IN)                                              :: rFactCN
    TYPE(AppGridType),INTENT(IN)                                    :: AppGrid
    TYPE(TimeStepType),INTENT(IN)                                   :: TimeStep
    INTEGER,INTENT(IN)                                              :: iNTimeSteps,iElemIDs(AppGrid%NElements)
    CHARACTER(LEN=*),INTENT(IN)                                     :: cVersion
    INTEGER,INTENT(OUT)                                             :: iStat
    PROCEDURE(AgLWUseBudRawFile_New),OPTIONAL,POINTER,INTENT(IN)    :: pAgLWUseBudRawFile_New
    PROCEDURE(AgRootZoneBudRawFile_New),OPTIONAL,POINTER,INTENT(IN) :: pAgRootZoneBudRawFile_New
    INTEGER,OPTIONAL,ALLOCATABLE                                    :: iColCropCoeff(:,:)              
    
    !Local variables
    CHARACTER(LEN=ModNameLen+3)                      :: ThisProcedure = ModName // 'New'
    CHARACTER                                        :: cALine*1000,cBudgetCropCode*(f_iLenCropCode)
    CHARACTER(LEN=f_iMaxLocationNameLen),ALLOCATABLE :: cRegionNames(:)
    CHARACTER(LEN=f_iMaxLocationNameLen)             :: cSubRegionNames(AppGrid%NSubregions+1)
    TYPE(GenericFileType)                            :: CropDataFile
    REAL(8)                                          :: rFACT,rDummyFactor(1),rSubRegionArea(AppGrid%NSubregions+1)
    REAL(8),ALLOCATABLE                              :: rDummyRealArray(:,:),rRegionAreas(:),rDummyArrayCheck(:)
    INTEGER                                          :: iErrorCode,indxElem,indxCrop,iNCrops,iLen,indxCropP,iNBudgetCrops,iNElements, &
                                                        iNBudgetRegions,iNRegions,indxRegion,iElem,ID,iReadInitialAbstraction
    INTEGER,ALLOCATABLE                              :: iDummyIntArray(:,:)
    LOGICAL                                          :: lCropFound,lTrackTime,lProcessed(AppGrid%NElements)
    CHARACTER(:),ALLOCATABLE                         :: cAbsPathFileName
    
    !Set Logger
    AgLand%Logger => Logger

    !Initialize
    iStat = 0

    !Return if no file name is specified
    IF (cFileName .EQ. '') RETURN

    !Initialize
    iNElements                   = AppGrid%NElements
    iNRegions                    = AppGrid%NSubregions
    lTrackTime                   = TimeStep%TrackTime
    rSubRegionArea(1:iNRegions)  = AppGrid%GetSubregionArea()
    rSubRegionArea(iNRegions+1)  = SUM(rSubRegionArea(1:iNRegions))
    cSubRegionNames              = ''  ;  cSubRegionNames(1:iNRegions) = AppGrid%GetSubregionNames()
    cSubRegionNames(iNRegions+1) = 'ENTIRE MODEL AREA'
    
    !Open file
    CALL CropDataFile%New(FileName=ADJUSTL(cFileName),InputFile=.TRUE.,IsTSFile=.FALSE.,iStat=iStat)
    IF (iStat .EQ. -1) RETURN

    !Number of crops
    CALL CropDataFile%ReadData(iNCrops,iStat)  ;  IF (iStat .EQ. -1) RETURN
    AgLand%NCrops = iNCrops
    
    !Moisture to be used for water demand calculations
    CALL CropDataFile%ReadData(AgLand%iDemandFromMoist,iStat)  ;  IF (iStat .EQ. -1) RETURN
    IF (AgLand%iDemandFromMoist.NE.f_iDemandFromMoistAtBegin  .AND.  &
        AgLand%iDemandFromMoist.NE.f_iDemandFromMoistAtEnd         ) THEN
        MessageArray(1) = 'Flag for soil moisture to be used in the computation of non-ponded '
        MessageArray(2) = 'crop water demand and irrigation timing is not recognized!'
        CALL AgLand%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    
    !Allocate memory
    CALL AgLand%Crops%New(iNCrops,iNElements,iStat)
    ALLOCATE (AgLand%Crops%iColIrigPeriod(iNCrops,iNElements)       , &    
              AgLand%Crops%iColMinSoilM(iNCrops,iNElements)         , &    
              AgLand%Crops%iColTargetSoilM(iNCrops,iNElements)      , &    
              AgLand%Crops%iColReturnFrac(iNCrops,iNElements)       , &    
              AgLand%Crops%iColReuseFrac(iNCrops,iNElements)        , &    
              AgLand%Crops%iColLeachFrac(iNCrops,iNElements)        , &    
              AgLand%Crops%MinSoilM(iNCrops,iNElements)             , &    
              AgLand%Crops%ReturnFlow(iNCrops,iNElements)           , &    
              AgLand%Crops%IrigInfilt(iNCrops,iNElements)           , &    
              AgLand%Crops%Reuse(iNCrops,iNElements)                , &    
              AgLand%Crops%ETAW(iNCrops,iNElements)                 , &    
              AgLand%Crops%ETP(iNCrops,iNElements)                  , &    
              AgLand%Crops%ETOth(iNCrops,iNElements)                , &    
              AgLand%Crops%DemandRaw(iNCrops,iNElements)            , &    
              AgLand%Crops%Demand(iNCrops,iNElements)               , &    
              AgLand%Crops%ElemDemandFrac(iNCrops,iNElements)       , &    
              AgLand%Crops%ElemDemandFrac_Ag(iNCrops,iNElements)    , &
              AgLand%CropCodes(iNCrops)                             , &
              AgLand%MaxRootDepth(iNCrops)                          , &
              AgLand%iColRootDepthFrac(iNCrops)                     , &
              AgLand%RootDepth_P(iNCrops)                           , &
              AgLand%RootDepth(iNCrops)                             , &
              AgLand%rSpatialRootDepthFractions(iNCrops,iNElements) , &
              AgLand%RegionETPot(iNCrops,iNRegions)                 , &
              STAT=iErrorCode                                       )
    IF (iErrorCode+iStat .NE. 0) THEN
        CALL AgLand%Logger%SetLastMessage('Error in allocating memory for non-ponded agricultural data!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    
    !Initialize arrays
    AgLand%Crops%iColIrigPeriod    = 0
    AgLand%Crops%iColMinSoilM      = 0
    AgLand%Crops%iColTargetSoilM   = 1
    AgLand%Crops%iColReturnFrac    = 0
    AgLand%Crops%iColReuseFrac     = 0
    AgLand%Crops%iColLeachFrac     = 1
    AgLand%Crops%MinSoilM          = 0.0
    AgLand%Crops%ReturnFlow        = 0.0
    AgLand%Crops%IrigInfilt        = 0.0
    AgLand%Crops%Reuse             = 0.0
    AgLand%Crops%ETAW              = 0.0
    AgLand%Crops%ETP               = 0.0
    AgLand%Crops%ETOth             = 0.0
    AgLand%Crops%DemandRaw         = 0.0
    AgLand%Crops%Demand            = 0.0
    AgLand%Crops%ElemDemandFrac    = 0.0
    AgLand%Crops%ElemDemandFrac_Ag = 0.0
    AgLand%MaxRootDepth            = 0.0
    AgLand%iColRootDepthFrac       = 0.0
    AgLand%RootDepth_P             = 0.0
    AgLand%RootDepth               = 0.0
    AgLand%RegionETPot             = 0.0
    
    !Read crop codes
    AgLand%CropCodes = ''
    DO indxCrop=1,iNCrops
      CALL CropDataFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN
      cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar) 
      CALL CleanSpecialCharacters(cALine)
      cALine = ADJUSTL(cALine)
      iLen = LEN_TRIM(cALine)
      IF (iLen .EQ. 1) THEN
        AgLand%CropCodes(indxCrop)(2:2) = TRIM(cALine)
      ELSEIF (iLen .EQ. 2) THEN
        AgLand%CropCodes(indxCrop) = TRIM(cAline)
      ELSE
        CALL AgLand%Logger%SetLastMessage('Too many or too few characters for crop code of crop ' // TRIM(IntToText(indxCrop)) // '!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
      END IF
      !Make sure that crop code is not defined twice
      DO indxCropP=1,indxCrop-1
        IF (AgLand%CropCodes(indxCrop) .EQ. AgLand%CropCodes(indxCropP)) THEN
            CALL AgLand%Logger%SetLastMessage('Crop code '//TRIM(AgLand%CropCodes(indxCrop))//' is defined twice!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
      END DO
    END DO
    
    !Land use data file
    CALL CropDataFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN  
    cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar) 
    CALL CleanSpecialCharacters(cALine)
    CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cAbsPathFileName)
    IF (.NOT. IsForInquiry) THEN
        CALL AgLand%LandUseDataFile%New(cAbsPathFileName,cWorkingDirectory,'Non-ponded ag. area file',iNElements,iNCrops,lTrackTime,iStat)
        IF (iStat .EQ. -1) RETURN
    END IF
    
    !Crops for budget output
    CALL CropDataFile%ReadData(iNBudgetCrops,iStat)  ;  IF (iStat .EQ. -1) RETURN
    AgLand%NBudgetCrops = iNBudgetCrops
    IF (iNBudgetCrops .GT. 0) THEN
      !Number of budget regions
      iNBudgetRegions = (AppGrid%NSubregions+1) * iNBudgetCrops
      
      !Allocate memory
      ALLOCATE (AgLand%iBudgetCrops(iNBudgetCrops)   ,  &
                cRegionNames(iNBudgetRegions)        ,  &
                rRegionAreas(iNBudgetRegions)        ,  &
                STAT=iErrorCode                      )
      IF (iErrorCode .NE. 0) THEN
          CALL AgLand%Logger%SetLastMessage('Error in allocating memory for non-ponded crops budget output data!',f_iFatal,ThisProcedure)
          iStat = -1
          RETURN
      END IF
      
      !Find the indices for budget-print-out crops
      DO indxCrop=1,iNBudgetCrops
        CALL CropDataFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN  ;  cBudgetCropCode = ADJUSTL(StripTextUntilCharacter(cALine,f_cInlineCommentChar))  ;  CALL CleanSpecialCharacters(cBudgetCropCode)
        lCropFound = .FALSE.
        DO indxCropP=1,iNCrops
          IF (UpperCase(cBudgetCropCode) .EQ. UpperCase(AgLand%CropCodes(indxCropP))) THEN
            AgLand%iBudgetCrops(indxCrop) = indxCropP
            lCropFound                    = .TRUE.
            EXIT
          END IF
        END DO
        IF (.NOT. lCropFound) THEN
            CALL AgLand%Logger%SetLastMessage(TRIM(cBudgetCropCode)//' for water budget output is not defined as a non-ponded crop!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
      END DO
      
      !Order the crop indicies for budget output
      CALL ShellSort(AgLand%iBudgetCrops)
      
      !Region names and areas
      DO indxCrop=1,iNBudgetCrops
        indxCropP = AgLand%iBudgetCrops(indxCrop)
        DO indxRegion=1,iNRegions+1
          cRegionNames((indxRegion-1)*iNBudgetCrops+indxCrop) = TRIM(cSubRegionNames(indxRegion)) // '_' // TRIM(UpperCase(AgLand%CropCodes(indxCropP)))
          rRegionAreas((indxRegion-1)*iNBudgetCrops+indxCrop) = rSubregionArea(indxRegion)
        END DO
      END DO
      
    END IF
    
    !Land and water use budget
    CALL CropDataFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN  ;  cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar)  ;  CALL CleanSpecialCharacters(cALine)
    IF (iNBudgetCrops .GT. 0) THEN
        IF (cALine .NE. '') THEN
            CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cAbsPathFileName)
            IF (PRESENT(pAgLWUseBudRawFile_New)) THEN
                CALL pAgLWUseBudRawFile_New(IsForInquiry,cProjectNameForDSS,cAbsPathFileName,TimeStep,iNTimeSteps,iNBudgetRegions,rRegionAreas,cRegionNames,'land and water use budget for specific non-ponded crops',cVersion,AgLand%LWUseBudRawFile,iStat,Logger)
            ELSE
                CALL AgLWUseBudRawFile_New(IsForInquiry,cProjectNameForDSS,cAbsPathFileName,TimeStep,iNTimeSteps,iNBudgetRegions,rRegionAreas,cRegionNames,'land and water use budget for specific non-ponded crops',cVersion,AgLand%LWUseBudRawFile,iStat,Logger)
            END IF
            IF (iStat .EQ. -1) RETURN
            AgLand%lLWUseBudRawFile_Defined = .TRUE.
        END IF
    END IF
    
    !Root zone budget
    CALL CropDataFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN  ;  cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar)  ;  CALL CleanSpecialCharacters(cALine)
    IF (iNBudgetCrops .GT. 0) THEN
        IF (cALine .NE. '') THEN
            CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cAbsPathFileName)
            IF (PRESENT(pAgRootZoneBudRawFile_New)) THEN
                CALL pAgRootZoneBudRawFile_New(IsForInquiry,cProjectNameForDSS,cAbsPathFileName,TimeStep,iNTimeSteps,iNBudgetRegions,rRegionAreas,cRegionNames,'root zone budget for specific non-ponded crops',cVersion,AgLand%RootZoneBudRawFile,iStat,Logger)
            ELSE
                CALL AgRootZoneBudRawFile_New(IsForInquiry,cProjectNameForDSS,cAbsPathFileName,TimeStep,iNTimeSteps,iNBudgetRegions,rRegionAreas,cRegionNames,'root zone budget for specific non-ponded crops',cVersion,AgLand%RootZoneBudRawFile,iStat,Logger)
            END IF
            IF (iStat .EQ. -1) RETURN
            AgLand%lRootZoneBudRawFile_Defined = .TRUE.
        END IF
    END IF

    !Rooting depths
    CALL CropDataFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN  ;  cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar)  ;  CALL CleanSpecialCharacters(cALine)
    CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cAbsPathFileName)
    IF (.NOT. IsForInquiry) THEN
        CALL AgLand%RootDepthFracDataFile%New(AgLand%Logger,cAbsPathFileName,cWorkingDirectory,lTrackTime,iStat)  ;  IF (iStat .EQ. -1) RETURN
    END IF
    CALL CropDataFile%ReadData(rFACT,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL AllocArray(rDummyRealArray,iNCrops,3,ThisProcedure,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL CropDataFile%ReadData(rDummyRealArray,iStat)  ;  IF (iStat .EQ. -1) RETURN
    AgLand%MaxRootDepth      = rDummyRealArray(:,2)*rFACT
    AgLand%iColRootDepthFrac = INT(rDummyRealArray(:,3))

    !Make sure there are enough data columns in the root depth fractions data file
    IF (.NOT. IsForInquiry) THEN
        CALL AgLand%RootDepthFracDataFile%CheckColNum('root depth fractions data file',AgLand%iColRootDepthFrac,.TRUE.,iStat)
        IF (iStat .EQ. -1) RETURN
    END IF

    !Curve numbers
    CALL ReadRealData(CropDataFile,'Curve numbers for non-ponded crops','elements',iNElements,iNCrops+1,iElemIDs,rDummyRealArray,iStat)  ;  IF (iStat .EQ. -1) RETURN
    lProcessed = .FALSE.
    DO indxElem=1,iNElements
        iElem = INT(rDummyRealArray(indxElem,1))
        !Make sure data for element is not entered more than once
        IF (lProcessed(iElem)) THEN
            ID = iElemIDs(iElem)
            CALL AgLand%Logger%SetLastMessage('Curve numbers for non-ponded crops at element '//TRIM(IntToText(ID))//' are defined more than once!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        lProcessed(iElem)          = .TRUE.
        !Make sure curve numbers are between 0 and 100
        IF (ANY(rDummyRealArray(indxElem,2:) .LT. 0.0) .OR. ANY(rDummyRealArray(indxElem,2:) .GT. 100.0)) THEN
            ID = iElemIDs(iElem)
            CALL AgLand%Logger%SetLastMessage('One or both curve numbers for non-ponded crops at element '//TRIM(IntToText(ID))//' are less than 0.0 or greater 100.0!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF       
        AgLand%Crops%SMax(:,iElem) = (1000.0/rDummyRealArray(indxElem,2:)-10.0) * rFactCN
    END DO
      
    !Initial abstraction (only read if required; also do a backward compatibility check)
    IF (lReadInitialAbstraction) THEN
        !BACKWARD COMPATIBILITY: Check if the dataset actually exists by reading a line and checking if it is the initial abstraction read flag)
        CALL CropDataFile%ReadData(cALine,iStat)  ; IF (iStat .NE. 0) RETURN
        cALine = StripTextUntilCharacter(cALine,'/')  
        CALL CleanSpecialCharacters(cALine) 
        cALine = ADJUSTL(cALine)
        ALLOCATE (rDummyArrayCheck(1+iNCrops))
        READ (cALine(1:LEN_TRIM(cALine)),*,IOSTAT=iErrorCode) rDummyArrayCheck
        !Initial abstraction dataset is not provided at all (first data should be a single integer flag and above read should fail when initial abstraction data set is provided)
        IF (iErrorCode .EQ. 0) THEN
            CALL CropDataFile%BackspaceFile()
        ELSE
            !Initial abstraction dataset is provided
            READ (cALine,*) iReadInitialAbstraction
            IF (iReadInitialAbstraction .EQ. 1) THEN
                CALL ReadRealData(CropDataFile,'initial abstraction parameters for non-ponded crops','elements',iNElements,iNCrops+1,iElemIDs,rDummyRealArray,iStat)  ;  IF (iStat .EQ. -1) RETURN
    lProcessed = .FALSE.
                DO indxElem=1,iNElements
                    iElem = INT(rDummyRealArray(indxElem,1))
                    IF (lProcessed(iElem)) THEN
                        ID = iElemIDs(iElem)
                        CALL AgLand%Logger%SetLastMessage('Initial abstraction parameters for non-ponded crops at element '//TRIM(IntToText(ID))//' are defined more than once!',f_iFatal,ThisProcedure)
                        iStat = -1
                        RETURN
                    END IF
                    lProcessed(iElem)                         = .TRUE.
                    AgLand%Crops%rInitialAbstraction(:,iElem) = rDummyRealArray(indxElem,2:)
                END DO
            END IF    
        END IF
    END IF
      
    !ETc/ETo pointers
    CALL ReadPointerData(CropDataFile,'evapotranspiration column pointers for non-ponded crops','elements',iNElements,iNCrops+1,iElemIDs,iDummyIntArray,iStat)  ;  IF (iStat .EQ. -1) RETURN
    lProcessed = .FALSE.
    DO indxElem=1,iNElements
        iElem = iDummyIntArray(indxElem,1)
        IF (lProcessed(iElem)) THEN
            ID = iElemIDs(iElem)
            CALL AgLand%Logger%SetLastMessage('Evapotranspration column pointers for non-ponded crops at element '//TRIM(IntToText(ID))//' are defined more than once!',f_iFatal,ThisProcedure)
            iStat = -1
        END IF
        lProcessed(iElem)             = .TRUE.
        AgLand%Crops%iColETc(:,iElem) = iDummyIntArray(indxElem,2:)    
    END DO

    !If requested, read crop coefficient data pointer
    IF (PRESENT(iColCropCoeff)) THEN
        ALLOCATE (iColCropCoeff(iNCrops,iNElements))
        CALL InitColumnPointerData_ForElements(CropDataFile,'crop coefficient column pointers for non-ponded crops',iNCrops,iElemIDs,iColCropCoeff,iStat)
        IF (iStat .NE. 0) RETURN
    END IF
    
    !Agricultural water demand pointers
    ALLOCATE (AgLand%iColAgDemand(iNCrops,iNElements))
    CALL ReadPointerData(CropDataFile,'water supply requirement column pointers for non-ponded crops','elements',iNElements,iNCrops+1,iElemIDs,iDummyIntArray,iStat)  ;  IF (iStat .EQ. -1) RETURN
    lProcessed = .FALSE.
    DO indxElem=1,iNElements
        iElem = iDummyIntArray(indxElem,1)
        IF (lProcessed(iElem)) THEN
            ID = iElemIDs(iElem)
            CALL AgLand%Logger%SetLastMessage('Water supply requirement column pointers for non-ponded crops at element '//TRIM(IntToText(ID))//' are defined more than once!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        lProcessed(iElem)            = .TRUE.
        AgLand%iColAgDemand(:,iElem) = iDummyIntArray(indxElem,2:)
    END DO

    !Irrigation period pointers
    CALL ReadPointerData(CropDataFile,'irrigation period column pointers for non-ponded crops','elements',iNElements,iNCrops+1,iElemIDs,iDummyIntArray,iStat)  ;  IF (iStat .EQ. -1) RETURN
    lProcessed = .FALSE.
    DO indxElem=1,iNElements
        iElem = iDummyIntArray(indxElem,1)
        IF (lProcessed(iElem)) THEN
            ID = iElemIDs(iElem)
            CALL AgLand%Logger%SetLastMessage('Irrigation period column pointers for non-ponded crops at element '//TRIM(IntToText(ID))//' are defined more than once!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        lProcessed(iElem)                    = .TRUE.
        AgLand%Crops%iColIrigPeriod(:,iElem) = iDummyIntArray(indxElem,2:)
    END DO
    IF (MINVAL(AgLand%Crops%iColIrigPeriod) .LT. 1) THEN
        MessageArray(1) = 'Irrigation period column number for non-ponded crops' 
        MessageArray(2) = 'cannot be less than 1!' 
        CALL AgLand%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
       
    !Minimum soil moisture pointers
    CALL CropDataFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN
    cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar) 
    CALL CleanSpecialCharacters(cALine)
    CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cAbsPathFileName)
    IF (.NOT. IsForInquiry) THEN
        CALL AgLand%MinSoilMFile%Init(cAbsPathFileName,cWorkingDirectory,'Irrigation trigger soil moisture data file',lTrackTime,1,.FALSE.,rDummyFactor,iStat=iStat)  ;  IF (iStat .EQ. -1) RETURN
    END IF
    CALL ReadPointerData(CropDataFile,'minimum soil moisture column pointers for non-ponded crops','elements',iNElements,iNCrops+1,iElemIDs,iDummyIntArray,iStat)  ;  IF (iStat .EQ. -1) RETURN
    lProcessed = .FALSE.
    DO indxElem=1,iNElements
        iElem = iDummyIntArray(indxElem,1)
        IF (lProcessed(iElem)) THEN
            ID = iElemIDs(iElem)
            CALL AgLand%Logger%SetLastMessage('Minimum soil moisture column pointers for non-ponded crops at element '//TRIM(IntToText(ID))//' are defined more than once!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        lProcessed(iElem)                  = .TRUE.
        AgLand%Crops%iColMinSoilM(:,iElem) = iDummyIntArray(indxElem,2:) 
    END DO
    IF (.NOT. IsForInquiry) THEN
        IF (MAXVAL(AgLand%Crops%iColMinSoilM) .GT. AgLand%MinSoilMFile%iSize) THEN
            MessageArray(1) = 'Minimum soil moisture column number for a non-ponded crop is larger '
            MessageArray(2) = 'than the available columns in the Minimum Soil Moisture Data File!'
            CALL AgLand%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
    END IF
    IF (MINVAL(AgLand%Crops%iColMinSoilM) .LT. 1) THEN
        MessageArray(1) = 'Minimum soil moisture column number for non-ponded crops'
        MessageArray(2) = 'cannot be less than 1!'
        CALL AgLand%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    
    !Target soil moisture during irrigation pointers
    CALL CropDataFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN
    cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar) 
    CALL CleanSpecialCharacters(cALine)
    IF (cALine .NE. '') THEN
        CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cAbsPathFileName)
        IF (.NOT. IsForInquiry) THEN
            CALL AgLand%TargetSoilMFile%Init(cAbsPathFileName,cWorkingDirectory,'irrigation target soil moisture file',lTrackTime,1,.FALSE.,rDummyFactor,iStat=iStat)  ;  IF (iStat .EQ. -1) RETURN
        END IF
        CALL ReadPointerData(CropDataFile,'irrigation target soil moisture column pointers for non-ponded crops','elements',iNElements,iNCrops+1,iElemIDs,iDummyIntArray,iStat)  ;  IF (iStat .EQ. -1) RETURN
        lProcessed = .FALSE.
        DO indxElem=1,iNElements
            iElem = iDummyIntArray(indxElem,1)
            IF (lProcessed(iElem)) THEN
                ID = iElemIDs(iElem)
                CALL AgLand%Logger%SetLastMessage('Irrigation target soil moisture column pointers for non-ponded crops at element '//TRIM(IntToText(ID))//' are defined more than once!',f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF
            lProcessed(iElem)                     = .TRUE.
            AgLand%Crops%iColTargetSoilM(:,iElem) = iDummyIntArray(indxElem,2:) 
        END DO
    ELSE
        ALLOCATE (AgLand%TargetSoilMFile%rValues(1))
        AgLand%TargetSoilMFile%rValues(1) = 1.0
        AgLand%TargetSoilMFile%iSize      = 1
    END IF 
    IF (.NOT. IsForInquiry) THEN
        IF (MAXVAL(AgLand%Crops%iColTargetSoilM) .GT. AgLand%TargetSoilMFile%iSize) THEN
            MessageArray(1) = 'Irrigation target soil moisture column number for a non-ponded crop is'
            MessageArray(2) = 'larger than the available columns in the target soil moisture file!'
            CALL AgLand%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
    END IF
    IF (MINVAL(AgLand%Crops%iColTargetSoilM) .LT. 1) THEN
        MessageArray(1) = 'Irrigation target soil moisture column number for non-ponded '
        MessageArray(2) = 'crops cannot be less than 1!'
        CALL AgLand%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF

    !Irrigation water return flow fraction pointers
    CALL ReadPointerData(CropDataFile,'return flow factor column pointers for non-ponded crops','elements',iNElements,iNCrops+1,iElemIDs,iDummyIntArray,iStat)  ;  IF (iStat .EQ. -1) RETURN
    lProcessed = .FALSE.
    DO indxElem=1,iNElements
        iElem = iDummyIntArray(indxElem,1)
        IF (lProcessed(iElem)) THEN
            ID = iElemIDs(iElem)
            CALL AgLand%Logger%SetLastMessage('Return flow fraction column pointers for non-ponded crops at element '//TRIM(IntToText(ID))//' are defined more than once!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        lProcessed(iElem)                    = .TRUE.
        AgLand%Crops%iColReturnFrac(:,iElem) = iDummyIntArray(indxElem,2:) 
    END DO
    
    !Irrigation water re-use factor pointers
    CALL ReadPointerData(CropDataFile,'re-use factor column pointers for non-ponded crops','elements',iNElements,iNCrops+1,iElemIDs,iDummyIntArray,iStat)  ;  IF (iStat .EQ. -1) RETURN
    lProcessed = .FALSE.
    DO indxElem=1,iNElements
        iElem = iDummyIntArray(indxElem,1)
        IF (lProcessed(iElem)) THEN
            ID = iElemIDs(iElem)
            CALL AgLand%Logger%SetLastMessage('Re-use flow fraction column pointers for non-ponded crops at element '//TRIM(IntToText(ID))//' are defined more than once!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        lProcessed(iElem)                   = .TRUE.
        AgLand%Crops%iColReuseFrac(:,iElem) = iDummyIntArray(indxElem,2:) 
    END DO
    
    !Minimum perc fractions column pointers
    CALL CropDataFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN
    cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar) 
    CALL CleanSpecialCharacters(cALine)
    IF (cALine .NE. '') THEN
        CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cAbsPathFileName)
        IF (.NOT. IsForInquiry) THEN
            CALL AgLand%LeachFracFile%Init(cAbsPathFileName,cWorkingDirectory,'leaching factors file',lTrackTime,1,.FALSE.,rDummyFactor,iStat=iStat)  ;  IF (iStat .EQ. -1) RETURN
        END IF
        CALL ReadPointerData(CropDataFile,'minimum percolation column pointers for non-ponded crops','elements',iNElements,iNCrops+1,iElemIDs,iDummyIntArray,iStat)  ;  IF (iStat .EQ. -1) RETURN
        lProcessed = .FALSE.
        DO indxElem=1,iNElements
            iElem = iDummyIntArray(indxElem,1)
            IF (lProcessed(iElem)) THEN
                ID = iElemIDs(iElem)
                CALL AgLand%Logger%SetLastMessage('Minimum percolation column pointers for non-ponded crops at element '//TRIM(IntToText(ID))//' are defined more than once!',f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF
            lProcessed(iElem)                   = .TRUE.
            AgLand%Crops%iColLeachFrac(:,iElem) = iDummyIntArray(indxElem,2:) 
        END DO
    ELSE
        ALLOCATE (AgLand%LeachFracFile%rValues(1))
        AgLand%LeachFracFile%rValues(1) = 0.0
        AgLand%LeachFracFile%iSize      = 1
    END IF 
    IF (.NOT. IsForInquiry) THEN
        IF (MAXVAL(AgLand%Crops%iColLeachFrac) .GT. AgLand%LeachFracFile%iSize) THEN
            MessageArray(1) = 'Minimum percolation column number for a non-ponded crop is larger'
            MessageArray(2) = 'than the available columns in the minimum percolation file!'
            CALL AgLand%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
    END IF
    IF (MINVAL(AgLand%Crops%iColLeachFrac) .LT. 1) THEN
        MessageArray(1) = 'Minimum percolation column number for non-ponded crops' 
        MessageArray(2) = 'cannot be less than 1!' 
        CALL AgLand%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    
    !Initial conditions
    CALL ReadRealData(CropDataFile,'initial conditions for non-ponded crops','elements',iNElements,iNCrops+2,iElemIDs,rDummyRealArray,iStat)  ;  IF (iStat .EQ. -1) RETURN
    IF (MINVAL(rDummyRealArray(:,2)) .LT. 0.0   .OR.  &
        MAXVAL(rDummyRealArray(:,2)) .GT. 1.0         ) THEN
        MessageArray(1) = 'Some fractions of initial soil moisture due to precipitation is less '
        MessageArray(2) = 'than 0.0 or greater than 1.0 for non-ponded agricultural crops!'
        CALL AgLand%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)      
        iStat = -1
        RETURN
    END IF 
    IF (MINVAL(rDummyRealArray(:,3:)) .LT. 0.0   .OR.  &
        MAXVAL(rDummyRealArray(:,3:)) .GT. 1.0          ) THEN
        MessageArray(1) = 'Some or all initial root zone moisture contents are less than'
        MessageArray(2) = '0.0 or greater than 1.0 for non-ponded agricultural crops!'
        CALL AgLand%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)      
        iStat = -1
        RETURN
    END IF 
    lProcessed = .FALSE.    
    DO indxElem=1,iNElements
        iElem = INT(rDummyRealArray(indxElem,1))
        IF (lProcessed(iElem)) THEN
            ID = iElemIDs(iElem)
            CALL AgLand%Logger%SetLastMessage('Initial conditions for non-ponded crops at element '//TRIM(IntToText(ID))//' are defined more than once!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        lProcessed(iElem)                  = .TRUE.
        AgLand%Crops%SoilM_Precip(:,iElem) = rDummyRealArray(indxElem,2) * rDummyRealArray(indxElem,3:)
        AgLand%Crops%SoilM_AW(:,iElem)     = rDummyRealArray(indxElem,3:) - AgLand%Crops%SoilM_Precip(:,iElem)
    END DO
    
    !Assign current-timestep moistures to previous-timestep moistures
    AgLand%Crops%SoilM_Precip_P_BeforeUpdate = AgLand%Crops%SoilM_Precip 
    AgLand%Crops%SoilM_Precip_P              = AgLand%Crops%SoilM_Precip 
    AgLand%Crops%SoilM_AW_P_BeforeUpdate     = AgLand%Crops%SoilM_AW
    AgLand%Crops%SoilM_AW_P                  = AgLand%Crops%SoilM_AW
    
    !Optional root depth scaling factors for each (crop,element) combination
    ! Check if this data is even available, if not keep the root depths as is
    DEALLOCATE (rDummyRealArray , STAT=iErrorCode)
    ALLOCATE (rDummyRealArray(iNElements,iNCrops+1))
    CALL CropDataFile%ReadData(rDummyRealArray,iErrorCode)
    IF (iErrorCode .EQ. 0) THEN
        !Process spatial scaling factors
        lProcessed = .FALSE.
        DO indxElem=1,iNElements
            ID    = INT(rDummyRealArray(indxElem,1))
            iElem = LocateInList(ID,iElemIDs)
            IF (iElem .EQ. 0) THEN
                CALL AgLand%Logger%SetLastMessage('Element ID '// TRIM(IntToText(ID)) // ' listed for root depth spatial scaling factors for non-ponded crops is not in the model!',f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF
            IF (lProcessed(iElem)) THEN
                CALL AgLand%Logger%SetLastMessage('Root depth spatial distribution factors for non-ponded crops at element '//TRIM(IntToText(ID))//' are defined more than once!',f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF
            lProcessed(iElem)                          = .TRUE.
            AgLand%rSpatialRootDepthFractions(:,iElem) = rDummyRealArray(indxElem,2:)
        END DO
    ELSE
        AgLand%rSpatialRootDepthFractions = 1.0
    END IF
    
    !Close file
    CALL CropDataFile%Kill()
    
    !Clear memory
    DEALLOCATE (rDummyRealArray , iDummyIntArray , cRegionNames , rRegionAreas , STAT=iErrorCode)
    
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
  ! --- KILL NON-PONDED AG LAND USE DATA
  ! -------------------------------------------------------------
  SUBROUTINE Kill(AgLand)
    CLASS(NonPondedAgLandUse_v41_Type) :: AgLand
    
    !Local variables
    INTEGER :: iErr_ETc
    INTEGER                           :: ErrorCode
    TYPE(NonPondedAgLandUse_v41_Type) :: Dummy
    
    !Deallocate arrays
    CALL AgLand%Crops%Kill()
    DEALLOCATE (AgLand%Crops%iColIrigPeriod     , &    
                AgLand%Crops%iColMinSoilM       , &    
                AgLand%Crops%iColTargetSoilM    , &    
                AgLand%Crops%iColReturnFrac     , &    
                AgLand%Crops%iColReuseFrac      , &    
                AgLand%Crops%iColLeachFrac      , &    
                AgLand%Crops%MinSoilM           , &    
                AgLand%Crops%ReturnFlow         , &    
                AgLand%Crops%IrigInfilt         , &    
                AgLand%Crops%Reuse              , &    
                AgLand%Crops%ETAW               , &    
                AgLand%Crops%ETP                , &    
                AgLand%Crops%ETOth              , &    
                AgLand%Crops%DemandRaw          , &    
                AgLand%Crops%Demand             , &    
                AgLand%Crops%ElemDemandFrac     , &    
                AgLand%Crops%ElemDemandFrac_Ag  , &
                AgLand%CropCodes                , &
                AgLand%iBudgetCrops             , &
                AgLand%MaxRootDepth             , &
                AgLand%iColRootDepthFrac        , &
                AgLand%RootDepth_P              , &
                AgLand%RootDepth                , &
                AgLand%rSpatialRootDepthFractions , &
                AgLand%iColAgDemand             , &
                STAT = ErrorCode                )
    
    !Close files
    CALL AgLand%RootDepthFracDataFile%Kill()
    CALL AgLand%LandUseDataFile%Kill()
    CALL AgLand%MinSoilMFile%Close()
    CALL AgLand%TargetSoilMFile%Close()
    CALL AgLand%LeachFracFile%Close()
    CALL AgLand%LWUseBudRawFile%Kill()
    CALL AgLand%RootZoneBudRawFile%Kill()
    
    DEALLOCATE (AgLand%rETcCache , STAT=iErr_ETc)
    
    !Assign default values to components
    SELECT TYPE (AgLand)
        TYPE IS (NonPondedAgLandUse_v41_Type)
            AgLand = Dummy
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
  ! --- GET BUDGET TIME SERIES DATA FOR A SET OF COLUMNS 
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_TSData(AgLand,iBudgetType,iLocationIndex,iCols,cBeginDate,cEndDate,cInterval,rFactLT,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,inActualOutput,iStat)
    CLASS(NonPondedAgLandUse_v41_Type),TARGET,INTENT(IN) :: AgLand
    INTEGER,INTENT(IN)                                   :: iBudgetType,iLocationIndex,iCols(:)
    CHARACTER(LEN=*),INTENT(IN)                          :: cBeginDate,cEndDate,cInterval
    REAL(8),INTENT(IN)                                   :: rFactLT,rFactAR,rFactVL
    REAL(8),INTENT(OUT)                                  :: rOutputDates(:),rOutputValues(:,:)    !rOutputValues is in (timestep,column) format
    INTEGER,INTENT(OUT)                                  :: iDataTypes(:),inActualOutput,iStat
    
    !Local variables
    INTEGER :: indx
    TYPE(BudgetTYpe),POINTER :: pBudget
    
    !Initialize
    NULLIFY(pBudget)
    
    !Pointer to budget file
    SELECT CASE (iBudgetType)
        CASE (f_iBudgetType_NonPondedCrop_LWU)
            IF (AgLand%lLWUseBudRawFile_Defined) pBudget => AgLand%LWUseBudRawFile
            
        CASE (f_iBudgetType_NonPondedCrop_RZ)
            IF (AgLand%lRootZoneBudRawFile_Defined) pBudget => AgLand%RootZoneBudRawFile
            
    END SELECT
        
    !Return if Budget file is not defined
    IF (.NOT. ASSOCIATED(pBudget)) THEN
        iStat          = 0
        inActualOutput = 0
        iDataTypes     = -1
        rOutputDates   = 0.0
        rOutputValues  = 0.0
        RETURN
    END IF
    
    !Retrieve data
    DO indx=1,SIZE(iCols)
        CALL pBudget%ReadData(iLocationIndex,iCols(indx),cInterval,cBeginDate,cEndDate,1d0,0d0,0d0,rFactLT,rFactAR,rFactVL,iDataTypes(indx),inActualOutput,rOutputDates,rOutputValues(:,indx),iStat)
        IF (iStat .NE. 0) EXIT
    END DO
    
    !Clear memory
    NULLIFY(pBudget)
    
  END SUBROUTINE GetBudget_TSData
  
  
  ! -------------------------------------------------------------
  ! --- GET MIN AND MAX NET RETURN FLOW FRACTIONS THROUGH THE ENTITE SIMULATION PERIOD
  ! -------------------------------------------------------------
  SUBROUTINE GetMaxAndMinNetReturnFlowFrac(AgLand,ReturnFracFile,ReuseFracFile,FirstTimeStep,rMaxFrac,rMinFrac,iStat)
    CLASS(NonPondedAgLandUse_v41_Type),INTENT(IN) :: AgLand
    TYPE(RealTSDataInFileType)                    :: ReturnFracFile,ReuseFracFile
    TYPE(TimeStepType),INTENT(IN)                 :: FirstTimeStep
    REAL(8),INTENT(OUT)                           :: rMaxFrac,rMinFrac
    INTEGER,INTENT(OUT)                           :: iStat
    
    !Local variables
    TYPE(TimeStepType) :: TimeStep
    INTEGER            :: FileReadCode_Return,FileReadCode_Reuse,indxElem,indxCrop
    REAL(8)            :: rRT,rRU
    
    !Initialize
    TimeStep = FirstTimeStep
    rMaxFrac = 0.0
    rMinFrac = 1.0
    
    !Loop through timesteps and read return flow fractions
    DO
        !Read data
        CALL ReturnFracFile%ReadTSData(TimeStep,'Return flow fractions data',FileReadCode_Return,iStat)  ;  IF (iStat .EQ. -1) RETURN
        CALL ReuseFracFile%ReadTSData(TimeStep,'Reuse fractions data',FileReadCode_Reuse,iStat)          ;  IF (iStat .EQ. -1) RETURN
        
        !If new data is read, find min and max
        IF (FileReadCode_Return.EQ.f_IO_SuccessfulRead  .OR.  FileReadCode_Reuse.EQ.f_IO_SuccessfulRead) THEN
            DO indxElem=1,SIZE(AgLand%Crops%SMax,DIM=2)
                DO indxCrop=1,SIZE(AgLand%Crops%SMax,DIM=1)
                    rRT      = ReturnFracFile%rValues(AgLand%Crops%iColReturnFrac(indxCrop,indxElem))
                    rRU      = ReuseFracFile%rValues(AgLand%Crops%iColReuseFrac(indxCrop,indxElem))
                    rMaxFrac = MAX(rMaxFrac , rRT-rRU)
                    rMinFrac = MIN(rMinFrac , rRT-rRU)
                END DO
            END DO
        END IF
        
        !Advance time
        TimeStep%CurrentDateAndTime = IncrementTimeStamp(TimeStep%CurrentDateAndTime,TimeStep%DELTAT_InMinutes)
        
        !Exit if past the simulation end date
        IF (TimeStep%CurrentDateAndTime .TSGT. TimeStep%EndDateAndTime) EXIT

    END DO
      
  END SUBROUTINE GetMaxAndMinNetReturnFlowFrac
  
  
  ! -------------------------------------------------------------
  ! --- GET THE NUMBER OF CROPS
  ! -------------------------------------------------------------
  FUNCTION GetNCrops(AgLand) RESULT(NCrops)
    CLASS(NonPondedAgLandUse_v41_Type),INTENT(IN) :: AgLand
    INTEGER                                       :: NCrops
    
    NCrops = AgLand%NCrops
    
  END FUNCTION GetNCrops
  

  ! -------------------------------------------------------------
  ! --- GET AREAS OF A SPECIFIED CROP FOR AT ALL ELEMENTS FOR A TIME PERIOD WHEN FILE IS NOT OPEN
  ! --- Note: This method is not meant to be called during a Simulation
  ! -------------------------------------------------------------
  SUBROUTINE GetAreasForTimePeriod_FileNotOpen(cMainFileName,cWorkingDirectory,cBeginDate,cEndDate,TimeStep,AppGrid,iCrop,rAreas,iStat)
    CHARACTER(LEN=*),INTENT(IN)   :: cMainFileName,cWorkingDirectory,cBeginDate,cEndDate
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    TYPE(AppGridType),INTENT(IN)  :: AppGrid
    INTEGER,INTENT(IN)            :: iCrop
    REAL(8),INTENT(OUT)           :: rAreas(:,:)  !For each (element,time)
    INTEGER,INTENT(OUT)           :: iStat
    
    !Local variables
    INTEGER                  :: iNCrops,indx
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
    
    !Skip unnecssary data
    CALL MainFile%ReadData(iNCrops,iStat)  ;  IF (iStat .NE. 0) GOTO 10
    DO indx=1,iNCrops+1
        CALL MainFile%ReadData(cALine,iStat)  
        IF (iStat .NE. 0) GOTO 10
    END DO
    
    !Read area filename
    CALL MainFile%ReadData(cALine,iStat)  
    cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar) 
    CALL CleanSpecialCharacters(cALine)
    CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cAreaFileName)
    
    !Retrieve areas
    CALL ReadLandUseAreasForTimePeriod(cAreaFileName,cWorkingDirectory,'Non-ponded ag. area file',cBeginDate,cEndDate,TimeStep,AppGrid,iNCrops,iCrop,rAreas,iStat)

10  CALL MainFile%Kill()
    
  END SUBROUTINE GetAreasForTimePeriod_FileNotOpen
  
  
  ! -------------------------------------------------------------
  ! --- GET AREAS OF A SPECIFIED CROP FOR AT ALL ELEMENTS FOR A TIME PERIOD WHEN THE AREA FILE IS ALREADY OPEN
  ! --- Note: This method is not meant to be called during a Simulation
  ! -------------------------------------------------------------
  SUBROUTINE GetAreasForTimePeriod_FileOpen(AgLand,cBeginDate,cEndDate,TimeStep,AppGrid,iCrop,rAreas,iStat)
    CLASS(NonPondedAgLandUse_v41_Type),INTENT(INOUT) :: AgLand
    CHARACTER(LEN=*),INTENT(IN)                      :: cBeginDate,cEndDate
    TYPE(TimeStepType),INTENT(IN)                    :: TimeStep
    TYPE(AppGridType),INTENT(IN)                     :: AppGrid
    INTEGER,INTENT(IN)                               :: iCrop
    REAL(8),INTENT(OUT)                              :: rAreas(:,:)  !For each (element,time)
    INTEGER,INTENT(OUT)                              :: iStat
    
    !Retrieve areas
    CALL ReadLandUseAreasForTimePeriod(AgLand%LandUseDataFile,'Non-ponded ag. area file',cBeginDate,cEndDate,TimeStep,AppGrid,iCrop,rAreas,iStat)
    
  END SUBROUTINE GetAreasForTimePeriod_FileOpen

  
  ! -------------------------------------------------------------
  ! --- GET AREAS OF ALL CROPA AT ALL ELEMENTS FOR A TIME PERIOD WHEN FILE IS NOT OPEN
  ! --- Note: This method is not meant to be called during a Simulation
  ! -------------------------------------------------------------
  SUBROUTINE GetAreasForTimePeriod_All_FileNotOpen(cMainFileName,cWorkingDirectory,cBeginDate,cEndDate,TimeStep,iNTimes,AppGrid,rAreas,iStat)
    CHARACTER(LEN=*),INTENT(IN)     :: cMainFileName,cWorkingDirectory,cBeginDate,cEndDate
    TYPE(TimeStepType),INTENT(IN)   :: TimeStep
    INTEGER,INTENT(IN)              :: iNTimes
    TYPE(AppGridType),INTENT(IN)    :: AppGrid
    REAL(8),ALLOCATABLE,INTENT(OUT) :: rAreas(:,:,:)  !For each (element,landuse,time)
    INTEGER,INTENT(OUT)             :: iStat
    
    !Local variables
    INTEGER                  :: iNCrops,indx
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
    
    !Skip unnecssary data
    CALL MainFile%ReadData(iNCrops,iStat)  ;  IF (iStat .NE. 0) GOTO 10
    DO indx=1,iNCrops+1
        CALL MainFile%ReadData(cALine,iStat)  
        IF (iStat .NE. 0) GOTO 10
    END DO
    
    !Read area filename
    CALL MainFile%ReadData(cALine,iStat)  
    cALine = StripTextUntilCharacter(cALine,'/') 
    CALL CleanSpecialCharacters(cALine)
    CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cAreaFileName)
    
    !Allocate array
    ALLOCATE (rAreas(AppGrid%NElements,iNCrops,iNTimes))
    
    !Retrieve areas
    CALL ReadLandUseAreasForTimePeriod_All(cAreaFileName,cWorkingDirectory,'Non-ponded ag. area file',cBeginDate,cEndDate,TimeStep,AppGrid,rAreas,iStat)

10  CALL MainFile%Kill()
    
  END SUBROUTINE GetAreasForTimePeriod_All_FileNotOpen
  
  
  ! -------------------------------------------------------------
  ! --- GET AREAS OF ALL CROPS FOR SPECIFIC LANDUSE CATEGORY AT ALL ELEMENTS FOR A TIME PERIOD WHEN THE AREA FILE IS ALREADY OPEN
  ! --- Note: This method is not meant to be called during a Simulation
  ! -------------------------------------------------------------
  SUBROUTINE GetAreasForTimePeriod_All_FileOpen(AgLand,cBeginDate,cEndDate,TimeStep,iNTimes,AppGrid,rAreas,iStat)
    CLASS(NonPondedAgLandUse_v41_Type),INTENT(INOUT) :: AgLand
    CHARACTER(LEN=*),INTENT(IN)                      :: cBeginDate,cEndDate
    TYPE(TimeStepType),INTENT(IN)                    :: TimeStep
    INTEGER,INTENT(IN)                               :: iNTimes
    TYPE(AppGridType),INTENT(IN)                     :: AppGrid
    REAL(8),ALLOCATABLE,INTENT(OUT)                  :: rAreas(:,:,:)  !For each (element,landuse,time)
    INTEGER,INTENT(OUT)                              :: iStat
    
    !Allocate array
    ALLOCATE (rAreas(AppGrid%NElements,AgLand%NCrops,iNTimes))
    
    !Retrieve areas
    CALL ReadLandUseAreasForTimePeriod_All(AgLand%LandUseDataFile,'Non-ponded ag. area file',cBeginDate,cEndDate,TimeStep,AppGrid,rAreas,iStat)
    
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
  ! --- SET THE CROP AREAS
  ! -------------------------------------------------------------
  SUBROUTINE SetAreas(AgLand,Area)
    CLASS(NonPondedAgLandUse_v41_Type) :: AgLand
    REAL(8),INTENT(IN)                 :: Area(:,:)
   
    AgLand%Crops%Area = Area
    
  END SUBROUTINE SetAreas

  
    
  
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
  SUBROUTINE ReadRestartData(NonPondedAg,InFile,lConvertMoistToDepth,iStat)
    CLASS(NonPondedAgLandUse_v41_Type) :: NonPondedAg
    TYPE(GenericFileType)              :: InFile
    LOGICAL,INTENT(IN)                 :: lConvertMoistToDepth
    INTEGER,INTENT(OUT)                :: iStat
    
    !Local variables
    INTEGER :: indx
    REAL(8) :: rElemRootDepths_P(NonPondedAg%NCrops) , &
               rElemRootDepths(NonPondedAg%NCrops)
    
    !Read
    CALL InFile%ReadData(NonPondedAg%RootDepth_P,iStat)           ;  IF (iStat .EQ. -1) RETURN
    CALL InFile%ReadData(NonPondedAg%RootDepth,iStat)             ;  IF (iStat .EQ. -1) RETURN
    CALL InFile%ReadData(NonPondedAg%Crops%Runoff,iStat)          ;  IF (iStat .EQ. -1) RETURN
    CALL InFile%ReadData(NonPondedAg%Crops%ReturnFlow,iStat)      ;  IF (iStat .EQ. -1) RETURN
    CALL InFile%ReadData(NonPondedAg%Crops%Area_P,iStat)          ;  IF (iStat .EQ. -1) RETURN
    CALL InFile%ReadData(NonPondedAg%Crops%Area,iStat)            ;  IF (iStat .EQ. -1) RETURN
    CALL InFile%ReadData(NonPondedAg%Crops%SoilM_Precip_P,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL InFile%ReadData(NonPondedAg%Crops%SoilM_Precip,iStat)    ;  IF (iStat .EQ. -1) RETURN
    CALL InFile%ReadData(NonPondedAg%Crops%SoilM_AW_P,iStat)      ;  IF (iStat .EQ. -1) RETURN
    CALL InFile%ReadData(NonPondedAg%Crops%SoilM_AW,iStat)        ;  IF (iStat .EQ. -1) RETURN
    CALL InFile%ReadData(NonPondedAg%Crops%SoilM_Oth_P,iStat)     ;  IF (iStat .EQ. -1) RETURN
    CALL InFile%ReadData(NonPondedAg%Crops%SoilM_Oth,iStat)       ;  IF (iStat .EQ. -1) RETURN
    
    !Convert moisture contents to depths, if requested
    IF (lConvertMoistToDepth) THEN
        DO indx=1,SIZE(NonPondedAg%Crops%Area,DIM=2)
            rElemRootDepths_P                        = NonPondedAg%RootDepth_P * NonPondedAg%rSpatialRootDepthFractions(:,indx)
            rElemRootDepths                          = NonPondedAg%RootDepth   * NonPondedAg%rSpatialRootDepthFractions(:,indx)
            NonPondedAg%Crops%SoilM_Precip_P(:,indx) = NonPondedAg%Crops%SoilM_Precip_P(:,indx) * rElemRootDepths_P
            NonPondedAg%Crops%SoilM_AW_P(:,indx)     = NonPondedAg%Crops%SoilM_AW_P(:,indx)     * rElemRootDepths_P   
            NonPondedAg%Crops%SoilM_Oth_P(:,indx)    = NonPondedAg%Crops%SoilM_Oth_P(:,indx)    * rElemRootDepths_P  
            NonPondedAg%Crops%SoilM_Precip(:,indx)   = NonPondedAg%Crops%SoilM_Precip(:,indx)   * rElemRootDepths 
            NonPondedAg%Crops%SoilM_AW(:,indx)       = NonPondedAg%Crops%SoilM_AW(:,indx)       * rElemRootDepths   
            NonPondedAg%Crops%SoilM_Oth(:,indx)      = NonPondedAg%Crops%SoilM_Oth(:,indx)      * rElemRootDepths
        END DO
    END IF
    
  END SUBROUTINE ReadRestartData
  
  
  ! -------------------------------------------------------------
  ! --- READ TIME SERIES DATA FOR NON-PONDED AG
  ! -------------------------------------------------------------
  SUBROUTINE ReadTSData(AgLand,TimeStep,AppGrid,IrigPeriodFile,iElemIDs,rElemAreas,WiltingPoint,FieldCapacity,iStat)
    CLASS(NonPondedAgLandUse_v41_Type)   :: AgLand
    TYPE(TimeStepType),INTENT(IN)        :: TimeStep
    TYPE(AppGridType),INTENT(IN)         :: AppGrid
    TYPE(IntTSDataInFileType),INTENT(IN) :: IrigPeriodFile
    INTEGER,INTENT(IN)                   :: iElemIDs(AppGrid%NElements)
    REAL(8),INTENT(IN)                   :: rElemAreas(AppGrid%NElements),WiltingPoint(:),FieldCapacity(:)
    INTEGER,INTENT(OUT)                  :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+10),PARAMETER :: ThisProcedure = ModName // 'ReadTSData'
    INTEGER                                :: indxElem,indxCrop,FileReadCode,NElements,NCrops,iIrigPeriod
    REAL(8)                                :: TargetSoilM,MinSoilM,TAW,rFrac,WP,FC
    LOGICAL                                :: lMinSoilM_Updated,lTargetSoilM_Updated
    
    !Initialize
    iStat = 0
    
    !Echo progress
    IF (ASSOCIATED(AgLand%Logger)) THEN
        CALL AgLand%Logger%EchoProgress('Reading time series data for non-ponded agricultural crops')
    ELSE
        CALL AgLand%Logger%EchoProgress('Reading time series data for non-ponded agricultural crops')
    END IF
    
    !Initialize
    NElements = AppGrid%NElements
    NCrops    = AgLand%NCrops
    
    !Read root depth fractions data first, since a lot of stuff depends on them
    CALL AgLand%RootDepthFracDataFile%ReadTSData(TimeStep,iStat)
    IF (iStat .EQ. -1) RETURN
    IF (AgLand%RootDepthFracDataFile%lUpdated) THEN
        AgLand%RootDepth = AgLand%MaxRootDepth * AgLand%RootDepthFracDataFile%rValues(AgLand%iColRootDepthFrac)
        WHERE (AgLand%RootDepth .EQ. 0.0) AgLand%RootDepth = AgLand%MaxRootDepth
        IF (TimeStep%CurrentTimeStep .EQ. 1) AgLand%RootDepth_P = AgLand%RootDepth
    END IF
    
    !Land use areas
    CALL AgLand%LandUseDataFile%ReadTSData('Non-ponded crop areas',TimeStep,rElemAreas,iElemIDs,iStat)
    IF (iStat .EQ. -1) RETURN
    IF (AgLand%LandUseDataFile%lUpdated) THEN
        AgLand%Crops%Area = AgLand%LandUseDataFile%GetAreas(NElements,NCrops)
    END IF
       
    !Min. soil moisture data as irrigation trigger
    CALL AgLand%MinSoilMFile%ReadTSData(TimeStep,'Minimum soil moisture requirement data',FileReadCode,iStat)  ;  IF (iStat .EQ. -1) RETURN
    lMinSoilM_Updated = AgLand%MinSoilMFile%lUpdated
    IF (lMinSoilM_Updated) THEN
       !$OMP PARALLEL DO DEFAULT(SHARED) PRIVATE(indxElem) SCHEDULE(STATIC,160)
       DO indxElem=1,NElements
            AgLand%Crops%MinSoilM(:,indxElem) = AgLand%MinSoilMFile%rValues(AgLand%Crops%iColMinSoilM(:,indxElem))
        END DO
        !$OMP END PARALLEL DO
    END IF
    
    !Irrigation target soil moisture data
    CALL AgLand%TargetSoilMFile%ReadTSData(TimeStep,'Irrigation target soil moisture data',FileReadCode,iStat)  ;  IF (iStat .EQ. -1) RETURN
    lTargetSoilM_Updated = AgLand%TargetSoilMFile%lUpdated
    
    !Leaching factors
    CALL AgLand%LeachFracFile%ReadTSData(TimeStep,'Leaching factor data',FileReadCode,iStat)  
    IF (iStat .EQ. -1) RETURN
    
    !Make sure that irrigation target soil moisture is not less than minimum soil moisture
    IF (lMinSoilM_Updated .OR. lTargetSoilM_Updated) THEN
        DO indxElem=1,NElements
            IF (iStat .EQ. -1) CYCLE
            TAW = FieldCapacity(indxElem) - WiltingPoint(indxElem)
            WP  = WiltingPoint(indxElem)
            DO indxCrop=1,NCrops
                TargetSoilM = AgLand%TargetSoilMFile%rValues(AgLand%Crops%iColTargetSoilM(indxCrop,indxElem))
                rFrac       = AgLand%MinSoilMFile%rValues(AgLand%Crops%iColMinSoilM(indxCrop,indxElem))
                MinSoilM    = WP + rFrac * TAW
                IF (TargetSoilM .LT. MinSoilM) THEN
                    MessageArray(1) = 'Irrigation target soil moisture for ' // TRIM(AgLand%CropCodes(indxCrop)) // ' is less than minimum '
                    MessageArray(2) = 'soil moisture at element ' // TRIM(IntToText(iElemIDs(indxElem))) // '!'
                    IF (ASSOCIATED(AgLand%Logger)) THEN
                        CALL AgLand%Logger%SetLastMessage(MessageArray(:2),f_iFatal,ThisProcedure)
                    ELSE
                        CALL AgLand%Logger%SetLastMessage(MessageArray(:2),f_iFatal,ThisProcedure)
                    END IF
                    iStat = -1
                    RETURN
                END IF 
            END DO
        END DO
    END IF
    
    !Warn if deficit irrigation
    IF (lMinSoilM_Updated) THEN
        DO indxElem=1,NElements
            WP  = WiltingPoint(indxElem)
            FC  = FieldCapacity(indxElem)
            TAW = FC - WP
            DO indxCrop=1,NCrops
                rFrac = AgLand%Crops%MinSoilM(indxCrop,indxElem)
                IF (WP+rFrac*TAW .LT. 0.5D0*(FC+WP)) THEN
                    MessageArray(1) = 'Deficit irrigation is being simulated for crop ' // TRIM(AgLand%CropCodes(indxCrop)) // ' in element '//TRIM(IntToText(iElemIDs(indxElem)))//'!'
                    WRITE (MessageArray(2),'(A,F6.3)') 'Irrigation trigger minimum moisture       = ' , WP + rFrac*TAW
                    WRITE (MessageArray(3),'(A,F6.3)') 'Moisture at half of Total Available Water = ' , 0.5D0 * (FC+WP)
                    IF (ASSOCIATED(AgLand%Logger)) THEN
                        CALL AgLand%Logger%LogMessage(MessageArray(1:3),f_iInfo,ThisProcedure)
                    ELSE
                        CALL AgLand%Logger%LogMessage(MessageArray(1:3),f_iInfo,ThisProcedure)
                    END IF
                END IF
            END DO
        END DO
    END IF
    
    !Make sure root depth is not zero if it is irrigation period
    IF (IrigPeriodFile%lUpdated) THEN
        DO indxElem=1,NElements
            DO indxCrop=1,NCrops
                iIrigPeriod = IrigPeriodFile%iValues(AgLand%Crops%iColIrigPeriod(indxCrop,indxElem))
                IF (iIrigPeriod .EQ. f_iIrigPeriod) THEN
                    IF (AgLand%RootDepth(indxCrop) .EQ. 0.0) THEN
                        IF (ASSOCIATED(AgLand%Logger)) THEN
                            CALL AgLand%Logger%SetLastMessage('Rooting depth for ' // TRIM(AgLand%CropCodes(indxCrop)) // ' cannot be zero during irrigation period!',f_iFatal,ThisProcedure)
                        ELSE
                            CALL AgLand%Logger%SetLastMessage('Rooting depth for ' // TRIM(AgLand%CropCodes(indxCrop)) // ' cannot be zero during irrigation period!',f_iFatal,ThisProcedure)
                        END IF
                        iStat = -1
                        RETURN
                    END IF
                END IF
            END DO
        END DO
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
  SUBROUTINE PrintRestartData(NonPondedAg,OutFile)
    CLASS(NonPondedAgLandUse_v41_Type),INTENT(IN) :: NonPondedAg
    TYPE(GenericFileType)                         :: OutFile
    
    !Local variables
    INTEGER                                                                  :: indx,iNElements
    REAL(8),DIMENSION(NonPondedAg%NCrops,SIZE(NonPondedAg%Crops%Area,DIM=2)) :: SoilM_Precip,SoilM_Precip_P,SoilM_AW,SoilM_AW_P,SoilM_Oth,SoilM_Oth_P
    REAL(8)                                                                  :: rElemRootDepths_P(NonPondedAg%NCrops),rElemRootDepths(NonPondedAg%NCrops)
    !Initialize
    iNElements = SIZE(NonPondedAg%Crops%Area,DIM=2)
    
    !Convert moisture depths to contents
    DO indx=1,iNElements
        rElemRootDepths_P      = NonPondedAg%RootDepth_P * NonPondedAg%rSpatialRootDepthFractions(:,indx)
        rElemRootDepths        = NonPondedAg%RootDepth   * NonPondedAg%rSpatialRootDepthFractions(:,indx)
        SoilM_Precip_P(:,indx) = NonPondedAg%Crops%SoilM_Precip_P(:,indx) / rElemRootDepths_P
        SoilM_AW_P(:,indx)     = NonPondedAg%Crops%SoilM_AW_P(:,indx)     / rElemRootDepths_P
        SoilM_Oth_P(:,indx)    = NonPondedAg%Crops%SoilM_Oth_P(:,indx)    / rElemRootDepths_P
        SoilM_Precip(:,indx)   = NonPondedAg%Crops%SoilM_Precip(:,indx)   / rElemRootDepths
        SoilM_AW(:,indx)       = NonPondedAg%Crops%SoilM_AW(:,indx)       / rElemRootDepths
        SoilM_Oth(:,indx)      = NonPondedAg%Crops%SoilM_Oth(:,indx)      / rElemRootDepths
    END DO
    
    !Print
    CALL OutFile%WriteData(NonPondedAg%RootDepth_P)
    CALL OutFile%WriteData(NonPondedAg%RootDepth)
    CALL OutFile%WriteData(NonPondedAg%Crops%Runoff)
    CALL OutFile%WriteData(NonPondedAg%Crops%ReturnFlow)
    CALL OutFile%WriteData(NonPondedAg%Crops%Area_P)
    CALL OutFile%WriteData(NonPondedAg%Crops%Area)
    CALL OutFile%WriteData(SoilM_Precip_P)
    CALL OutFile%WriteData(SoilM_Precip)
    CALL OutFile%WriteData(SoilM_AW_P)
    CALL OutFile%WriteData(SoilM_AW)
    CALL OutFile%WriteData(SoilM_Oth_P)
    CALL OutFile%WriteData(SoilM_Oth)
    
  END SUBROUTINE PrintRestartData
  
  
  ! -------------------------------------------------------------
  ! --- GATEWAY PROCEDURE FOR RESULTS PRINTING
  ! -------------------------------------------------------------
  SUBROUTINE PrintResults(NonPondedAg,AppGrid,ElemSupply,ElemPrecip,ElemGenericMoist)
    CLASS(NonPondedAgLandUse_v41_Type) :: NonPondedAg
    TYPE(AppGridType),INTENT(IN)       :: AppGrid
    TYPE(WaterSupplyType),INTENT(IN)   :: ElemSupply(AppGrid%NElements)
    REAL(8),INTENT(IN)                 :: ElemPrecip(AppGrid%NElements),ElemGenericMoist(AppGrid%NElements)
    
    !Local variables
    INTEGER                                                             :: NBudgetCrops,indxLast,indxCrop,indxElem,iCrop
    REAL(8),DIMENSION(AppGrid%NElements)                                :: ElemValues
    REAL(8),DIMENSION(AppGrid%NElements,NonPondedAg%NBudgetCrops)       :: DemandFrac,Area
    REAL(8),DIMENSION((AppGrid%NSubregions+1)*NonPondedAg%NBudgetCrops) :: RPump,RDeli,RRunoff,RLUArea,RGenMoistInflow
    
    !Return if no output is desired
    IF (NonPondedAg%NBudgetCrops .EQ. 0) RETURN
    
    !Initialize
    NBudgetCrops    = NonPondedAg%NBudgetCrops
    indxLast        = NBudgetCrops * AppGrid%NSubregions

    !Compute variables necessary for both land&water use and root zone budget files
    IF (NonPondedAg%lLWUseBudRawFile_Defined .OR. NonPondedAg%lRootZoneBudRawFile_Defined) THEN
        DO indxElem=1,AppGrid%NElements
            DO indxCrop=1,NBudgetCrops 
                DemandFrac(indxElem,indxCrop) = NonPondedAg%Crops%ElemDemandFrac_Ag(NonPondedAg%iBudgetCrops(indxCrop),indxElem)
                Area(indxElem,indxCrop)       = NonPondedAg%Crops%Area(NonPondedAg%iBudgetCrops(indxCrop),indxElem)
            END DO
        END DO
        DO indxCrop=1,NBudgetCrops
            iCrop                                           = NonPondedAg%iBudgetCrops(indxCrop)
            ElemValues                                      = ElemSupply%Pumping_Ag * DemandFrac(:,indxCrop)
            RPump(indxCrop:indxLast:NBudgetCrops)           = AppGrid%AccumElemValuesToSubregions(ElemValues)
            RPump(indxLast+indxCrop)                        = SUM(RPump(indxCrop:indxLast:NBudgetCrops))
            ElemValues                                      = ElemSupply%Diversion_Ag * DemandFrac(:,indxCrop)
            RDeli(indxCrop:indxLast:NBudgetCrops)           = AppGrid%AccumElemValuesToSubregions(ElemValues)
            RDeli(indxLast+indxCrop)                        = SUM(RDeli(indxCrop:indxLast:NBudgetCrops))
            ElemValues                                      = (ElemGenericMoist * NonPondedAg%RootDepth(iCrop) * NonPondedAg%rSpatialRootDepthFractions(iCrop,:) - NonPondedAg%Crops%GMExcess(indxCrop,:)) * Area(:,indxCrop)
            RGenMoistInflow(indxCrop:indxLast:NBudgetCrops) = AppGrid%AccumElemValuesToSubregions(ElemValues)
            RGenMoistInflow(indxLast+indxCrop)              = SUM(RGenMoistInflow(indxCrop:indxLast:NBudgetCrops))
            ElemValues                                      = ElemSupply%UpstrmRunoff * DemandFrac(:,indxCrop)
            RRunoff(indxCrop:indxLast:NBudgetCrops)         = AppGrid%AccumElemValuesToSubregions(ElemValues)
            RRunoff(indxLast+indxCrop)                      = SUM(RRunoff(indxCrop:indxLast:NBudgetCrops))
            RLUArea(indxCrop:indxLast:NBudgetCrops)         = AppGrid%AccumElemValuesToSubregions(Area(:,indxCrop))
            RLUArea(indxLast+indxCrop)                      = SUM(RLUArea(indxCrop:indxLast:NBudgetCrops))
        END DO
    END IF

    IF (NonPondedAg%lLWUseBudRawFile_Defined)    CALL WriteLWUseFlowsToBudRawFile(AppGrid,RLUArea,RPump,RDeli,RRunoff,NonPondedAg)
    IF (NonPondedAg%lRootZoneBudRawFile_Defined) CALL WriteRootZoneFlowsToBudRawFile(AppGrid,RLUArea,RPump,RDeli,RGenMoistInflow,RRunoff,ElemPrecip,Area,NonPondedAg)
    
  END SUBROUTINE PrintResults
  
  
  ! -------------------------------------------------------------
  ! --- PRINT LAND AND WATER USE BUDGET RAW DATA
  ! -------------------------------------------------------------
  SUBROUTINE WriteLWUseFlowsToBudRawFile(AppGrid,RLUArea,RPump,RDeli,RUpstrmElemRunoff,NonPondedAg)
    TYPE(AppGridType),INTENT(IN)      :: AppGrid
    REAL(8),DIMENSION(:),INTENT(IN)   :: RLUArea,RPump,RDeli,RUpstrmElemRunoff
    TYPE(NonPondedAgLandUse_v41_Type) :: NonPondedAg
    
    !Local variables
    INTEGER                                                             :: indxCrop,iBudgetCrops(NonPondedAg%NBudgetCrops),indxLast,NBudgetCrops
    REAL(8),DIMENSION(AppGrid%NElements)                                :: ElemValue
    REAL(8)                                                             :: DummyArray(f_iNAgLWUseBudColumns,(AppGrid%NSubregions+1)*NonPondedAg%NBudgetCrops)
    REAL(8),DIMENSION((AppGrid%NSubregions+1)*NonPondedAg%NBudgetCrops) :: RDemandRaw,RDemand,RDemandShort,RETAW,RETP,RETOth,RETGW

    !Initialize
    NBudgetCrops = NonPondedAg%NBudgetCrops
    iBudgetCrops = NonPondedAg%iBudgetCrops
    indxLast     = NBudgetCrops * AppGrid%NSubregions
    
    !Compute budget terms
    DO indxCrop=1,NBudgetCrops
      ElemValue                                  = NonPondedAg%Crops%DemandRaw(iBudgetCrops(indxCrop),:)
      RDemandRaw(indxCrop:indxLast:NBudgetCrops) = AppGrid%AccumElemValuesToSubregions(ElemValue)
      RDemandRaw(indxLast+indxCrop)              = SUM(RDemandRaw(indxCrop:indxLast:NBudgetCrops))
      ElemValue                                  = NonPondedAg%Crops%Demand(iBudgetCrops(indxCrop),:)
      RDemand(indxCrop:indxLast:NBudgetCrops)    = AppGrid%AccumElemValuesToSubregions(ElemValue)
      RDemand(indxLast+indxCrop)                 = SUM(RDemand(indxCrop:indxLast:NBudgetCrops))
      ElemValue                                  = NonPondedAg%Crops%ETAW(iBudgetCrops(indxCrop),:)
      RETAW(indxCrop:indxLast:NBudgetCrops)      = AppGrid%AccumElemValuesToSubregions(ElemValue)
      RETAW(indxLast+indxCrop)                   = SUM(RETAW(indxCrop:indxLast:NBudgetCrops))
      ElemValue                                  = NonPondedAg%Crops%ETP(iBudgetCrops(indxCrop),:)
      RETP(indxCrop:indxLast:NBudgetCrops)       = AppGrid%AccumElemValuesToSubregions(ElemValue)
      RETP(indxLast+indxCrop)                    = SUM(RETP(indxCrop:indxLast:NBudgetCrops))
      ElemValue                                  = NonPondedAg%Crops%ETFromGW_Actual(iBudgetCrops(indxCrop),:)
      RETGW(indxCrop:indxLast:NBudgetCrops)      = AppGrid%AccumElemValuesToSubregions(ElemValue)
      RETGW(indxLast+indxCrop)                   = SUM(RETGW(indxCrop:indxLast:NBudgetCrops))
      ElemValue                                  = NonPondedAg%Crops%ETOth(iBudgetCrops(indxCrop),:)
      RETOth(indxCrop:indxLast:NBudgetCrops)     = AppGrid%AccumElemValuesToSubregions(ElemValue)
      RETOth(indxLast+indxCrop)                  = SUM(RETOth(indxCrop:indxLast:NBudgetCrops))
    END DO
    RDemandShort = RDemand - RPump - RDeli - RUpstrmElemRunoff
    
    !Store in temporary array
    DummyArray(1,:)  = RLUArea
    DummyArray(2,:)  = RDemandRaw
    DummyArray(3,:)  = RDemand
    DummyArray(4,:)  = RPump
    DummyArray(5,:)  = RDeli
    DummyArray(6,:)  = RUpstrmElemRunoff
    DummyArray(7,:)  = RDemandShort
    DummyArray(8,:)  = RETAW
    DummyArray(9,:)  = RETP
    DummyArray(10,:) = RETGW
    DummyArray(11,:) = RETOth

    !Print out values to binary file
    CALL NonPondedAg%LWUseBudRawFile%WriteData(DummyArray)

  END SUBROUTINE WriteLWUseFlowsToBudRawFile
  
  
  ! -------------------------------------------------------------
  ! --- PRINT ROOT ZONE BUDGET RAW DATA
  ! -------------------------------------------------------------
  SUBROUTINE WriteRootZoneFlowsToBudRawFile(AppGrid,RLUArea,RPump,RDeli,RGenMoistInflow,RUpstrmElemRunoff,ElemPrecip,Area,NonPondedAg)
   TYPE(AppGridType),INTENT(IN)      :: AppGrid
   REAL(8),DIMENSION(:),INTENT(IN)   :: RPump,RDeli,RGenMoistInflow,RUpstrmElemRunoff,RLUArea,ElemPrecip
   TYPE(NonPondedAgLandUse_v41_Type) :: NonPondedAg
   REAL(8),INTENT(IN)                :: Area(AppGrid%NElements,NonPondedAg%NBudgetCrops)
    
    !Local variables
    INTEGER                                                             :: NBudgetCrops,indxCrop,indxLast,iBudgetCrops(NonPondedAg%NBudgetCrops),iCrop
    REAL(8)                                                             :: DummyArray(f_iNAgRootZoneBudColumns,(AppGrid%NSubregions+1)*NonPondedAg%NBudgetCrops) 
    REAL(8),DIMENSION(AppGrid%NElements)                                :: ElemValue
    REAL(8),DIMENSION((AppGrid%NSubregions+1)*NonPondedAg%NBudgetCrops) :: RRunoff,RPrecip,RReuse,RReturn,RSoilMCh,RInfilt,   &
                                                                           RETa,RPerc,Error,RSoilM,RSoilM_P,RGWInflow,RETPot
    
    !Initialize
    NBudgetCrops = NonPondedAg%NBudgetCrops
    iBudgetCrops = NonPondedAg%iBudgetCrops
    indxLast     = NBudgetCrops * AppGrid%NSubregions
    DummyArray   = 0.0
    
    !Compute subregional values
    DO indxCrop=1,NBudgetCrops
      iCrop                                           = iBudgetCrops(indxCrop)
      !Moisture at the beginning of the time step must be corrected for chnages due to acreage changes
      ElemValue                                       = (NonPondedAg%Crops%SoilM_Precip_P(iCrop,:) + NonPondedAg%Crops%SoilM_AW_P(iCrop,:) + NonPondedAg%Crops%SoilM_Oth_P(iCrop,:)) * Area(:,indxCrop) &
                                                       - NonPondedAg%Crops%SoilMCh(iCrop,:)                                                                                                                                               &
                                                       + NonPondedAg%Crops%PercCh(iCrop,:)
      RSoilM_P(indxCrop:indxLast:NBudgetCrops)        = AppGrid%AccumElemValuesToSubregions(ElemValue)
      RSoilM_P(indxLast+indxCrop)                     = SUM(RSoilM_P(indxCrop:indxLast:NBudgetCrops))
      ElemValue                                       = (NonPondedAg%Crops%SoilM_Precip(iCrop,:) + NonPondedAg%Crops%SoilM_AW(iCrop,:) + NonPondedAg%Crops%SoilM_Oth(iCrop,:)) * Area(:,indxCrop)
      RSoilM(indxCrop:indxLast:NBudgetCrops)          = AppGrid%AccumElemValuesToSubregions(ElemValue)
      RSoilM(indxLast+indxCrop)                       = SUM(RSoilM(indxCrop:indxLast:NBudgetCrops))
      ElemValue                                       = ElemPrecip * Area(:,indxCrop)
      RPrecip(indxCrop:indxLast:NBudgetCrops)         = AppGrid%AccumElemValuesToSubregions(ElemValue)
      RPrecip(indxLast+indxCrop)                      = SUM(RPrecip(indxCrop:indxLast:NBudgetCrops))
      ElemValue                                       = NonPondedAg%Crops%Runoff(iCrop,:)
      RRunoff(indxCrop:indxLast:NBudgetCrops)         = AppGrid%AccumElemValuesToSubregions(ElemValue)
      RRunoff(indxLast+indxCrop)                      = SUM(RRunoff(indxCrop:indxLast:NBudgetCrops))
      ElemValue                                       = NonPondedAg%Crops%Reuse(iCrop,:)
      RReuse(indxCrop:indxLast:NBudgetCrops)          = AppGrid%AccumElemValuesToSubregions(ElemValue)
      RReuse(indxLast+indxCrop)                       = SUM(RReuse(indxCrop:indxLast:NBudgetCrops))
      ElemValue                                       = NonPondedAg%Crops%ReturnFlow(iCrop,:)
      RReturn(indxCrop:indxLast:NBudgetCrops)         = AppGrid%AccumElemValuesToSubregions(ElemValue)
      RReturn(indxLast+indxCrop)                      = SUM(RReturn(indxCrop:indxLast:NBudgetCrops))
      ElemValue                                       = NonPondedAg%Crops%SoilMCh(iCrop,:)
      RSoilMCh(indxCrop:indxLast:NBudgetCrops)        = AppGrid%AccumElemValuesToSubregions(ElemValue)
      RSoilMCh(indxLast+indxCrop)                     = SUM(RSoilMCh(indxCrop:indxLast:NBudgetCrops))
      ElemValue                                       = NonPondedAg%Crops%PrecipInfilt(iCrop,:) + NonPondedAg%Crops%IrigInfilt(iCrop,:)
      RInfilt(indxCrop:indxLast:NBudgetCrops)         = AppGrid%AccumElemValuesToSubregions(ElemValue)
      RInfilt(indxLast+indxCrop)                      = SUM(RInfilt(indxCrop:indxLast:NBudgetCrops))
      ElemValue                                       = NonPondedAg%Crops%ETFromGW_Actual(iCrop,:) 
      RGWInflow(indxCrop:indxLast:NBudgetCrops)       = AppGrid%AccumElemValuesToSubregions(ElemValue)
      RGWInflow(indxLast+indxCrop)                    = SUM(RGWInflow(indxCrop:indxLast:NBudgetCrops))
      ElemValue                                       = NonPondedAg%Crops%ETa(iCrop,:)
      RETa(indxCrop:indxLast:NBudgetCrops)            = AppGrid%AccumElemValuesToSubregions(ElemValue)
      RETa(indxLast+indxCrop)                         = SUM(RETa(indxCrop:indxLast:NBudgetCrops))
      ElemValue                                       = NonPondedAg%Crops%Perc(iCrop,:) + NonPondedAg%Crops%PercCh(iCrop,:)
      RPerc(indxCrop:indxLast:NBudgetCrops)           = AppGrid%AccumElemValuesToSubregions(ElemValue)
      RPerc(indxLast+indxCrop)                        = SUM(RPerc(indxCrop:indxLast:NBudgetCrops))
      RETPot(indxCrop:indxLast:NBudgetCrops)          = NonPondedAg%RegionETPot(iCrop,:)
      RETPot(indxLast+indxCrop)                       = SUM(RETPot(indxCrop:indxLast:NBudgetCrops))
    END DO
    Error                                             = RSoilM_P + RSoilMCh + RInfilt + RGWInflow + RGenMoistInflow - RETa - RPerc - RSoilM  
    
    !Store in temporary array
    DummyArray(1,:)  = RLUArea                                         !Agricultural area
    DummyArray(2,:)  = RETPot                                          !Potential ET
    DummyArray(3,:)  = RPrecip                                         !Precipitation on ag lands
    DummyArray(4,:)  = RRunoff                                         !Runoff from ag lands
    DummyArray(5,:)  = RDeli + RPump                                   !Prime applied water on ag lands prior to application of re-use water
    DummyArray(6,:)  = RUpstrmElemRunoff                               !Surface runoff from upstream elements/subregions used on ag lands
    DummyArray(7,:)  = RReuse                                          !Applied recycled water on ag lands 
    DummyArray(8,:)  = RReturn                                         !Return flow from ag lands
    DummyArray(9,:)  = RSoilM_P                                        !Storage at the beginning of the time interval
    DummyArray(10,:) = RSoilMCh                                        !Soil moisture chnage due to expansion/contraction of ag lands
    DummyArray(11,:) = RInfilt                                         !Infiltration on ag lands
    DummyArray(12,:) = RGWInflow                                       !GW inflow to non-ponded ag lands
    DummyArray(13,:) = RGenMoistInflow                                 !Generic moisture inflow to non-ponded ag lands
    DummyArray(14,:) = 0.0                                             !Rice/refuge pond drainage on ag lands
    DummyArray(15,:) = RETa                                            !ET on ag lands
    DummyArray(16,:) = RPerc                                           !Percolation on ag lands
    DummyArray(17,:) = RSoilM                                          !Storage at the end of the time interval
    DummyArray(18,:) = Error                                           !Mass balance error for ag lands

    !Print out values to binary file
    CALL NonPondedAg%RootZoneBudRawFile%WriteData(DummyArray)

  END SUBROUTINE WriteRootZoneFlowsToBudRawFile

  



! ******************************************************************
! ******************************************************************
! ******************************************************************
! ***
! *** DEMAND COMPUTATION AND ROUTING
! ***
! ******************************************************************
! ******************************************************************
! ******************************************************************

  ! -------------------------------------------------------------
  ! --- SIMULATE FLOW PROCESSES AT NON-PONDED AG
  ! -------------------------------------------------------------
  SUBROUTINE Simulate(NonPondedAg,AppGrid,ETData,DeltaT,Precip,GenericMoisture,SoilsData,ElemSupply,ReuseFrac,ReturnFrac,ElemsToGW,SolverData,lLakeElem,iStat,iColCropCoeff)
    CLASS(NonPondedAgLandUse_v41_Type)     :: NonPondedAg
    TYPE(AppGridType),INTENT(IN)           :: AppGrid
    TYPE(ETType),INTENT(IN)                :: ETData
    TYPE(RootZoneSoil_v41_Type),INTENT(IN) :: SoilsData(AppGrid%NElements)
    REAL(8),INTENT(IN)                     :: DeltaT,Precip(:),GenericMoisture(:,:),ElemSupply(:,:),ReuseFrac(:),ReturnFrac(:)
    INTEGER,INTENT(IN)                     :: ElemsToGW(:)
    TYPE(SolverDataType),INTENT(IN)        :: SolverData
    LOGICAL,INTENT(IN)                     :: lLakeElem(:)
    INTEGER,INTENT(OUT)                    :: iStat
    INTEGER,OPTIONAL,INTENT(IN)            :: iColCropCoeff(:,:)
    
    !Local variables
    CHARACTER(LEN=ModNameLen+8),PARAMETER :: ThisProcedure = ModName // 'Simulate'
    INTEGER                               :: indxElem,indxCrop,KunsatMethod,iElemID
    REAL(8)                               :: AchievedConv,Area,ETc(NonPondedAg%NCrops),HydCond,TotalPorosity,fRU, &
                                             FieldCapacity,TotalPorosityCrop,FieldCapacityCrop,RootDepth,Lambda,  &
                                             Supply,WiltingPoint,WiltingPointCrop,rSoilM_P,SoilM,RootDepth_P,fRF, &
                                             RootDepthFrac,Perc_RDAdj,GM,PrecipD,rMultip,GMElem,Excess,Inflow,    &
                                             ratio(3),SoilM_P_Array(3),SoilM_Array(3),ETPartition(3),Infilt(3),   &
                                             ETc_effect,rRunoff,rReturnFlow,rPrecipInfilt,rIrigInfilt,rETa,rETAW, &
                                             rETP,rETOth,rPerc,rReuse,rGMExcess,rETFromGW_Actual,rSoilM_Precip_P, &
                                             rSoilM_AW_P,rSoilM_Oth_P
    
    !Initialize
    iStat = 0
    
    !Inform user
    IF (ASSOCIATED(NonPondedAg%Logger)) THEN
        CALL NonPondedAg%Logger%EchoProgress('Simulating flows at non-ponded agricultural crop lands')
    ELSE
        CALL NonPondedAg%Logger%EchoProgress('Simulating flows at non-ponded agricultural crop lands')
    END IF
    
    !ET values (and crop coefficients) change only when ETData is re-read for a new
    !time step, but Simulate runs every Newton iteration: refresh the cache only then.
    IF (.NOT. ALLOCATED(NonPondedAg%rETcCache)  .OR.  NonPondedAg%iETcCacheKey .NE. ETData%iReadCount  .OR.  (NonPondedAg%lETcCacheKc .NEQV. PRESENT(iColCropCoeff))) THEN
        IF (.NOT. ALLOCATED(NonPondedAg%rETcCache)) ALLOCATE (NonPondedAg%rETcCache(SIZE(NonPondedAg%Crops%iColETc,DIM=1),AppGrid%NElements))
        DO indxElem=1,AppGrid%NElements
            IF (lLakeElem(indxElem)) CYCLE
            IF (PRESENT(iColCropCoeff)) THEN
                NonPondedAg%rETcCache(:,indxElem) = ETData%GetValues(NonPondedAg%Crops%iColETc(:,indxElem),iColCropCoeff(:,indxElem))
            ELSE
                NonPondedAg%rETcCache(:,indxElem) = ETData%GetValues(NonPondedAg%Crops%iColETc(:,indxElem))
            END IF
        END DO
        NonPondedAg%iETcCacheKey = ETData%iReadCount
        NonPondedAg%lETcCacheKc  = PRESENT(iColCropCoeff)
    END IF

    !Simulate
    ASSOCIATE (pCrops => NonPondedAg%Crops)
        !$OMP PARALLEL DEFAULT(PRIVATE) SHARED(AppGrid,lLakeElem,SoilsData,ETData,Precip,GenericMoisture,DeltaT,  &
        !$OMP                                  NonPondedAg,ElemSupply,ReturnFrac,ReuseFrac,ElemsToGW,SolverData,iStat,iColCropCoeff) 
        !$OMP DO SCHEDULE(NONMONOTONIC:DYNAMIC,96)
        DO indxElem=1,AppGrid%NElements
            IF (lLakeElem(indxElem)) CYCLE
            WiltingPoint  = SoilsData(indxElem)%WiltingPoint
            FieldCapacity = SoilsData(indxElem)%FieldCapacity
            TotalPorosity = SoilsData(indxElem)%TotalPorosity
            HydCond       = SoilsData(indxElem)%HydCond
            Lambda        = SoilsData(indxElem)%Lambda
            KunsatMethod  = SoilsData(indxElem)%KunsatMethod
            ETc           = NonPondedAg%rETcCache(:,indxElem)   != ETData%GetValues(pCrops%iColETc(:,indxElem)[,iColCropCoeff(:,indxElem)])
            GMElem        = GenericMoisture(1,indxElem) * DeltaT
            PrecipD       = Precip(indxElem) * DeltaT
            DO indxCrop=1,NonPondedAg%NCrops
                !Cycle if Area is zero
                Area = pCrops%Area(indxCrop,indxElem)
                IF (Area .EQ. 0.0) THEN
                    pCrops%Runoff(indxCrop,indxElem)          = 0.0
                    pCrops%ReturnFlow(indxCrop,indxElem)      = 0.0
                    pCrops%PrecipInfilt(indxCrop,indxElem)    = 0.0                     
                    pCrops%IrigInfilt(indxCrop,indxElem)      = 0.0                          
                    pCrops%ETa(indxCrop,indxElem)             = 0.0
                    pCrops%ETAW(indxCrop,indxElem)            = 0.0
                    pCrops%ETP(indxCrop,indxElem)             = 0.0 
                    pCrops%ETOth(indxCrop,indxElem)           = 0.0
                    pCrops%Perc(indxCrop,indxElem)            = 0.0
                    pCrops%Reuse(indxCrop,indxElem)           = 0.0
                    pCrops%GMExcess(indxCrop,indxElem)        = 0.0
                    pCrops%ETFromGW_Actual(indxCrop,indxElem) = 0.0
                    CYCLE
                END IF
                
                !Initialize
                RootDepth   = NonPondedAg%RootDepth(indxCrop)   * NonPondedAg%rSpatialRootDepthFractions(indxCrop,indxElem)
                RootDepth_P = NonPondedAg%RootDepth_P(indxCrop) * NonPondedAg%rSpatialRootDepthFractions(indxCrop,indxElem)
                IF (RootDepth .GT. RootDepth_P) THEN
                    RootDepthFrac = 1d0
                ELSE
                    RootDepthFrac = RootDepth / RootDepth_P
                END IF
                TotalPorosityCrop = TotalPorosity * RootDepth
                FieldCapacityCrop = FieldCapacity * RootDepth
                WiltingPointCrop  = WiltingPoint  * RootDepth
                GM                = GMElem        * RootDepth
                Supply            = ElemSupply(indxCrop,indxElem)*DeltaT/Area
                rSoilM_Precip_P   = pCrops%SoilM_Precip_P(indxCrop,indxElem)
                rSoilM_AW_P       = pCrops%SoilM_AW_P(indxCrop,indxElem)
                rSoilM_Oth_P      = pCrops%SoilM_Oth_P(indxCrop,indxElem)
                rSoilM_P          = rSoilM_Precip_P + rSoilM_AW_P + rSoilM_Oth_P
                Perc_RDAdj        = rSoilM_P * (1d0 - RootDepthFrac)
                rSoilM_P          = rSoilM_P * RootDepthFrac
                
                !ET from GW
                rETFromGW_Actual = MIN(ETc(indxCrop)*DeltaT , pCrops%ETFromGW_Max(indxCrop,indxElem))
                ETc_effect       = ETc(indxCrop)*DeltaT - rETFromGW_Actual
                
                !Infiltration and return flow due to applied water
                fRF         = ReturnFrac(pCrops%iColReturnFrac(indxCrop,indxElem))
                fRU         = ReuseFrac(pCrops%iColReuseFrac(indxCrop,indxElem))
                rIrigInfilt = MIN(Supply*(1d0-(fRF-fRU)) , Supply)
                rReturnFlow = Supply - rIrigInfilt
                
                !Inflow into root zone
                Inflow = GM + rIrigInfilt
                
                !Simulate
                CALL NonPondedLUMoistureRouter(PrecipD                                ,  &
                                               pCrops%rInitialAbstraction(indxCrop,indxElem) ,  &
                                               pCrops%SMax(indxCrop,indxElem)         ,  &
                                               rSoilM_P                               ,  &
                                               ETc_effect                             ,  & 
                                               HydCond                                ,  & 
                                               TotalPorosityCrop                      ,  & 
                                               FieldCapacityCrop                      ,  &
                                               WiltingPointCrop                       ,  & 
                                               Lambda                                 ,  & 
                                               Inflow                                 ,  &
                                               SolverData%Tolerance*TotalPorosityCrop ,  &
                                               KunsatMethod                           ,  &
                                               SolverData%IterMax                     ,  &
                                               SoilM                                  ,  & 
                                               rRunoff                                ,  & 
                                               rPrecipInfilt                          ,  & 
                                               rETa                                   ,  & 
                                               rPerc                                  ,  & 
                                               Excess                                 ,  &
                                               AchievedConv                           )
                !Generate error if convergence is not achieved
                IF (AchievedConv .NE. 0.0) THEN
                    !$OMP CRITICAL (CRIT_NONPONDED_CONV)
                    iElemID         = AppGrid%AppElement(indxElem)%ID
                    MessageArray(1) = 'Convergence error in soil moisture routing for non-ponded crops!'
                    MessageArray(2) = 'Element              = '//TRIM(IntToText(iElemID))
                    MessageArray(3) = 'Crop type            = '//TRIM(NonPondedAg%CropCodes(indxCrop))
                    WRITE (MessageArray(4),'(A,F11.8)') 'Desired convergence  = ',SolverData%Tolerance*TotalPorosityCrop
                    WRITE (MessageArray(5),'(A,F11.8)') 'Achieved convergence = ',ABS(AchievedConv)
                    IF (ASSOCIATED(NonPondedAg%Logger)) THEN
                        CALL NonPondedAg%Logger%SetLastMessage(MessageArray(1:5),f_iFatal,ThisProcedure)
                    ELSE
                        CALL NonPondedAg%Logger%SetLastMessage(MessageArray(1:5),f_iFatal,ThisProcedure)
                    END IF
                    iStat = -1
                    !$OMP END CRITICAL (CRIT_NONPONDED_CONV)
                    EXIT
                END IF
                
                !Reduce inflows based on correction for total porosity
                rGMExcess = 0.0
                IF (Excess .NE. 0.0) THEN
                    ratio = [rPrecipInfilt , rIrigInfilt , GM]
                    CALL NormalizeArray(ratio)
                    rRunoff       = rRunoff     + Excess * ratio(1) 
                    rReturnFlow   = rReturnFlow + Excess * ratio(2)
                    rGMExcess     = Excess * ratio(3)
                    rPrecipInfilt = PrecipD - rRunoff
                    rIrigInfilt   = Supply  - rReturnFlow
                END IF
                
                !Compute re-use based on return flow
                rReuse = 0.0
                IF (fRF .GT. 0.0) rReuse = rReturnFlow * fRU / fRF
                
                !Compute moisture from precip and irrigation
                SoilM_P_Array = [rSoilM_Precip_P * RootDepthFrac , rSoilM_AW_P * RootDepthFrac , rSoilM_Oth_P * RootDepthFrac]
                Infilt        = [rPrecipInfilt                   , rIrigInfilt                 , GM - rGMExcess              ]
                CALL TrackMoistureDueToSource(SoilM_P_Array , &
                                              Infilt        , &
                                              rPerc         , &
                                              rETa          , &
                                              0d0           , &
                                              SoilM_Array   , &
                                              ETPartition   )
                pCrops%SoilM_Precip(indxCrop,indxElem) = SoilM_Array(1)
                pCrops%SoilM_AW(indxCrop,indxElem)     = SoilM_Array(2)
                pCrops%SoilM_Oth(indxCrop,indxElem)    = SoilM_Array(3)
                rETP                                   = ETPartition(1)
                rETAW                                  = ETPartition(2)
                rETOth                                 = ETPartition(3)
                
                !Make sure soil moisture is not less than zero
                IF (ANY(SoilM_Array.LT.0.0)) THEN
                    !$OMP CRITICAL (CRIT_NONPONDED_SOILM)
                    iElemID         = AppGrid%AppElement(indxElem)%ID
                    MessageArray(1) = 'Soil moisture content becomes negative at element '//TRIM(IntToText(iElemID))//'.'
                    MessageArray(2) = 'This may be due to a too high convergence criteria set for the iterative solution.'
                    MessageArray(3) = 'Try using a smaller value for RZCONV and a higher value for RZITERMX parameters'
                    MessageArray(4) = 'in the Root Zone Main Input File.'
                    IF (ASSOCIATED(NonPondedAg%Logger)) THEN
                        CALL NonPondedAg%Logger%SetLastMessage(MessageArray(1:4),f_iFatal,ThisProcedure)
                    ELSE
                        CALL NonPondedAg%Logger%SetLastMessage(MessageArray(1:4),f_iFatal,ThisProcedure)
                    END IF
                    iStat = -1
                    !$OMP END CRITICAL (CRIT_NONPONDED_SOILM)
                    EXIT
                END IF
                
                !Convert depths to volumetric rates
                rMultip          = Area / DeltaT 
                rRunoff          = rRunoff            * rMultip
                rReturnFlow      = rReturnFlow        * rMultip
                rPrecipInfilt    = rPrecipInfilt      * rMultip
                rIrigInfilt      = rIrigInfilt        * rMultip
                rPerc            = (rPerc+Perc_RDAdj) * rMultip  
                rReuse           = rReuse             * rMultip
                rETAW            = rETAW              * rMultip
                rETP             = rETP               * rMultip
                rETOth           = rETOth             * rMultip
                rETFromGW_Actual = rETFromGW_Actual   * rMultip
                rETa             = rETa               * rMultip + rETFromGW_Actual  !Includes ET from groundwater
                
                !If surface flow goes to groundwater, update the runoff processes
                IF (LocateInList(indxElem,ElemsToGW) .GT. 0) THEN
                    rPerc         = rPerc + rRunoff + rReturnFlow
                    rPrecipInfilt = rPrecipInfilt + rRunoff        !Runoff and 
                    rIrigInfilt   = rIrigInfilt + rReturnFlow      ! return flow are assumed to bypass root zone for proper mass balance       
                    rRunoff       = 0.0
                    rReturnFlow   = 0.0
                END IF
                
                !Store results in persistent arrays
                pCrops%Runoff(indxCrop,indxElem)          = rRunoff
                pCrops%ReturnFlow(indxCrop,indxElem)      = rReturnFlow
                pCrops%PrecipInfilt(indxCrop,indxElem)    = rPrecipInfilt                     
                pCrops%IrigInfilt(indxCrop,indxElem)      = rIrigInfilt                          
                pCrops%ETa(indxCrop,indxElem)             = rETa
                pCrops%ETAW(indxCrop,indxElem)            = rETAW
                pCrops%ETP(indxCrop,indxElem)             = rETP 
                pCrops%ETOth(indxCrop,indxElem)           = rETOth
                pCrops%Perc(indxCrop,indxElem)            = rPerc
                pCrops%Reuse(indxCrop,indxElem)           = rReuse
                pCrops%GMExcess(indxCrop,indxElem)        = rGMExcess
                pCrops%ETFromGW_Actual(indxCrop,indxElem) = rETFromGW_Actual
                
            END DO
        END DO    
        !$OMP END DO
        !$OMP END PARALLEL
    END ASSOCIATE
    
  END SUBROUTINE Simulate
  
  
  ! -------------------------------------------------------------
  ! --- COMPUTE NON-PONDED AG DEMAND
  ! -------------------------------------------------------------
  SUBROUTINE ComputeWaterDemand(NonPondedAg,AppGrid,ETData,DeltaT,Precip,GenericMoisture,SoilsData,SpecifiedDemand,ReuseFrac,ReturnFrac,IrigPeriod,SolverData,lLakeElem,lReadAgWaterDemand,iStat,iColCropCoeff)
    CLASS(NonPondedAgLandUse_v41_Type)     :: NonPondedAg
    TYPE(AppGridType),INTENT(IN)           :: AppGrid
    TYPE(ETType),INTENT(IN)                :: ETData
    TYPE(RootZoneSoil_v41_Type),INTENT(IN) :: SoilsData(AppGrid%NElements)
    REAL(8),INTENT(IN)                     :: DeltaT,Precip(:),GenericMoisture(:,:),SpecifiedDemand(:),ReuseFrac(:),ReturnFrac(:)
    INTEGER,INTENT(IN)                     :: IrigPeriod(:)
    TYPE(SolverDataType),INTENT(IN)        :: SolverData
    LOGICAL,INTENT(IN)                     :: lLakeElem(:),lReadAgWaterDemand
    INTEGER,INTENT(OUT)                    :: iStat
    INTEGER,OPTIONAL,INTENT(IN)            :: iColCropCoeff(:,:)
    
    !Local variables
    CHARACTER(LEN=ModNameLen+18),PARAMETER :: ThisProcedure = ModName // 'ComputeWaterDemand'
    INTEGER                                :: indxElem,indxCrop,KunsatMethod,iElemID
    REAL(8)                                :: Area,ETc(NonPondedAg%NCrops),RootDepth,TotalPorosityCrop,TotalPorosity,  &
                                              FieldCapacity,AchievedConv,HydCond,PrecipDepth,Lambda,SoilM,TargetSoilM, &
                                              WiltingPoint,WiltingPointCrop,FieldCapacityCrop,RootDepth_P,Runoff,ETa,  &
                                              SoilM_P,RootDepthFrac,GMElem,GM,PrecipD,TAW,PrecipInfilt,Perc,Excess,&
                                              ETc_effect
    
    !Initialize
    iStat = 0
        
    !$OMP PARALLEL DEFAULT(PRIVATE) SHARED(AppGrid,lLakeElem,SoilsData,Precip,ETData,GenericMoisture,lReadAgWaterDemand,DeltaT,    &
    !$OMP                                  SolverData,NonPondedAg,SpecifiedDemand,ReuseFrac,ReturnFrac,IrigPeriod,iStat,iColCropCoeff)        
    !$OMP DO SCHEDULE(NONMONOTONIC:DYNAMIC,128)
    DO indxElem=1,AppGrid%NElements
        NonPondedAg%Crops%DemandRaw(:,indxElem) = 0.0
        NonPondedAg%Crops%Demand(:,indxElem)    = 0.0
        IF (lLakeElem(indxElem)) CYCLE
        WiltingPoint  = SoilsData(indxElem)%WiltingPoint
        TotalPorosity = SoilsData(indxElem)%TotalPorosity
        FieldCapacity = SoilsData(indxElem)%FieldCapacity
        TAW           = FieldCapacity - WiltingPoint
        HydCond       = SoilsData(indxElem)%HydCond
        Lambda        = SoilsData(indxElem)%Lambda
        KunsatMethod  = SoilsData(indxElem)%KunsatMethod
        PrecipDepth   = Precip(indxElem)*DeltaT
        IF (PRESENT(iColCropCoeff)) THEN
            ETc       = ETData%GetValues(NonPondedAg%Crops%iColETc(:,indxElem),iColCropCoeff(:,indxElem)) 
        ELSE
            ETc       = ETData%GetValues(NonPondedAg%Crops%iColETc(:,indxElem)) 
        ENDIF
        GMElem        = GenericMoisture(1,indxElem) * DeltaT
        PrecipD       = Precip(indxElem) * DeltaT
        DO indxCrop=1,NonPondedAg%NCrops              
            !Cycle if Area is zero
            Area = NonPondedAg%Crops%Area(indxCrop,indxElem)
            IF (Area .EQ. 0.0) CYCLE
          
            !Cycle if demand is specified 
            IF (lReadAgWaterDemand) THEN
                IF (NonPondedAg%iColAgDemand(indxCrop,indxElem) .GT. 0) THEN
                    NonPondedAg%Crops%DemandRaw(indxCrop,indxElem) = SpecifiedDemand(NonPondedAg%iColAgDemand(indxCrop,indxElem))
                    NonPondedAg%Crops%Demand(indxCrop,indxElem)    = NonPondedAg%Crops%DemandRaw(indxCrop,indxElem)
                    CYCLE
                END IF
            END IF
              
            !Cycle if it is not an irrigation period
            IF (IrigPeriod(NonPondedAg%Crops%iColIrigPeriod(indxCrop,indxElem)) .EQ. f_iNoIrigPeriod) CYCLE
            
            !Initialize variables for crop
            RootDepth   = NonPondedAg%RootDepth(indxCrop)   * NonPondedAg%rSpatialRootDepthFractions(indxCrop,indxElem)
            RootDepth_P = NonPondedAg%RootDepth_P(indxCrop) * NonPondedAg%rSpatialRootDepthFractions(indxCrop,indxElem)
            GM          = GMElem * RootDepth
            ETc_effect  = ETc(indxCrop)*DeltaT - MIN(ETc(indxCrop)*DeltaT , NonPondedAg%Crops%ETFromGW_Max(indxCrop,indxElem))
            IF (RootDepth .GT. RootDepth_P) THEN
                RootDepthFrac = 1d0 
            ELSE
                RootDepthFrac = RootDepth / RootDepth_P
            END IF
            
            !Soil moisture at the beginning time step
            SoilM_P = (NonPondedAg%Crops%SoilM_Precip_P(indxCrop,indxElem) + NonPondedAg%Crops%SoilM_AW_P(indxCrop,indxElem) + NonPondedAg%Crops%SoilM_Oth_P(indxCrop,indxElem)) * RootDepthFrac
        
            !Cycle if no need for demand computation; i.e. moisture is above required minimum
            SELECT CASE (NonPondedAg%iDemandFromMoist)
                CASE (f_iDemandFromMoistAtBegin)
                    IF (SoilM_P  .GE.  (NonPondedAg%Crops%MinSoilM(indxCrop,indxElem)*TAW + WiltingPoint) * RootDepth) CYCLE
                  
                CASE (f_iDemandFromMoistAtEnd)
                    CALL NonPondedLUMoistureRouter(PrecipD                                            ,  &
                                                   NonPondedAg%Crops%rInitialAbstraction(indxCrop,indxElem) ,  &
                                                   NonPondedAg%Crops%SMax(indxCrop,indxElem)          ,  &
                                                   SoilM_P                                            ,  &
                                                   ETc_effect                                         ,  & 
                                                   HydCond                                            ,  & 
                                                   TotalPorosity * RootDepth                          ,  & 
                                                   FieldCapacity *RootDepth                           ,  &
                                                   WiltingPoint * RootDepth                           ,  & 
                                                   Lambda                                             ,  & 
                                                   GM                                                 ,  &
                                                   SolverData%Tolerance * TotalPorosity * RootDepth   ,  &
                                                   KunsatMethod                                       ,  &
                                                   SolverData%IterMax                                 ,  &
                                                   SoilM                                              ,  & 
                                                   Runoff                                             ,  & 
                                                   PrecipInfilt                                       ,  & 
                                                   ETa                                                ,  & 
                                                   Perc                                               ,  & 
                                                   Excess                                             ,  &
                                                   AchievedConv                                       )
                    
                    !Generate error if convergence is not achieved
                    IF (AchievedConv .NE. 0.0) THEN
                        !$OMP CRITICAL (CRIT_NONPONDED_WDCONV)
                        iElemID         = AppGrid%AppElement(indxElem)%ID
                        MessageArray(1) = 'Convergence error in water demand calculations for non-ponded crops!'
                        MessageArray(2) = 'Element              = '//TRIM(IntToText(iElemID))
                        MessageArray(3) = 'Crop type            = '//TRIM(NonPondedAg%CropCodes(indxCrop))
                        WRITE (MessageArray(4),'(A,F11.8)') 'Desired convergence  = ',SolverData%Tolerance*TotalPorosityCrop
                        WRITE (MessageArray(5),'(A,F11.8)') 'Achieved convergence = ',ABS(AchievedConv)
                        IF (ASSOCIATED(NonPondedAg%Logger)) THEN
                            CALL NonPondedAg%Logger%SetLastMessage(MessageArray(1:5),f_iFatal,ThisProcedure)
                        ELSE
                            CALL NonPondedAg%Logger%SetLastMessage(MessageArray(1:5),f_iFatal,ThisProcedure)
                        END IF
                        iStat = -1
                        !$OMP END CRITICAL (CRIT_NONPONDED_WDCONV)
                        EXIT
                    END IF
                    
                    !Check if demand calculation is necessary
                    IF (SoilM  .GE.  (NonPondedAg%Crops%MinSoilM(indxCrop,indxElem)*TAW + WiltingPoint) * RootDepth) CYCLE
                
            END SELECT  
              
            !Initialize
            SoilM             = (NonPondedAg%Crops%SoilM_Precip_P(indxCrop,indxElem) + NonPondedAg%Crops%SoilM_AW_P(indxCrop,indxElem) + NonPondedAg%Crops%SoilM_Oth_P(indxCrop,indxElem)) * RootDepthFrac
            WiltingPointCrop  = WiltingPoint  * RootDepth
            FieldCapacityCrop = FieldCapacity * RootDepth
            TotalPorosityCrop = TotalPorosity * RootDepth
            TargetSoilM       = MIN(FieldCapacityCrop * NonPondedAg%TargetSoilMFile%rValues(NonPondedAg%Crops%iColTargetSoilM(indxCrop,indxElem)) , TotalPorosityCrop)
          
            !Compute demand
            CALL NonPondedCropDemand(PrecipDepth                                                                           ,  &
                                     NonPondedAg%Crops%rInitialAbstraction(indxCrop,indxElem)                              ,  &
                                     NonPondedAg%Crops%SMax(indxCrop,indxElem)                                             ,  &
                                     GM                                                                                    ,  &
                                     ReturnFrac(NonPondedAg%Crops%iColReturnFrac(indxCrop,indxElem))                       ,  &
                                     ReuseFrac(NonPondedAg%Crops%iColReuseFrac(indxCrop,indxElem))                         ,  &
                                     NonPondedAg%LeachFracFile%rValues(NonPondedAg%Crops%iColLeachFrac(indxCrop,indxElem)) ,  &
                                     ETc_effect                                                                            ,  &
                                     HydCond                                                                               ,  &
                                     TotalPorosityCrop                                                                     ,  &
                                     FieldCapacityCrop                                                                     ,  &
                                     WiltingPointCrop                                                                      ,  &      
                                     TargetSoilM                                                                           ,  & 
                                     Lambda                                                                                ,  & 
                                     SoilM                                                                                 ,  &
                                     SolverData%Tolerance*TotalPorosityCrop                                                ,  &
                                     KunsatMethod                                                                          ,  &
                                     SolverData%IterMax                                                                    ,  &
                                     NonPondedAg%Crops%DemandRaw(indxCrop,indxElem)                                        ,  &
                                     NonPondedAg%Crops%Demand(indxCrop,indxElem)                                           ,  &
                                     AchievedConv                                                                          )
                                     
            !Generate error if convergence is not achieved
            IF (AchievedConv .NE. 0.0) THEN
                !$OMP CRITICAL (CRIT_NONPONDED_AGWD)
                iElemID         = AppGrid%AppElement(indxElem)%ID
                MessageArray(1) = 'Convergence error in calculating agricultural water demand '
                MessageArray(2) = 'for crop '//TRIM(NonPondedAg%CropCodes(indxCrop))//' in element '//TRIM(IntToText(iElemID))//'!'
                WRITE (MessageArray(3),'(A,F11.8)') 'Desired convergence  = ',SolverData%Tolerance*TotalPorosityCrop
                WRITE (MessageArray(4),'(A,F11.8)') 'Achieved convergence = ',ABS(AchievedConv)
                IF (ASSOCIATED(NonPondedAg%Logger)) THEN
                    CALL NonPondedAg%Logger%SetLastMessage(MessageArray(1:4),f_iFatal,ThisProcedure)
                ELSE
                    CALL NonPondedAg%Logger%SetLastMessage(MessageArray(1:4),f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                !$OMP END CRITICAL (CRIT_NONPONDED_AGWD)
                EXIT
            END IF
        
            !Convert demand related data to volumetric rate and store in persistent arrays
            NonPondedAg%Crops%DemandRaw(indxCrop,indxElem) = NonPondedAg%Crops%DemandRaw(indxCrop,indxElem)/DeltaT * Area 
            NonPondedAg%Crops%Demand(indxCrop,indxElem)    = NonPondedAg%Crops%Demand(indxCrop,indxElem)/DeltaT * Area      
        END DO
    END DO
    !$OMP END DO
    !$OMP END PARALLEL
      
  END SUBROUTINE ComputeWaterDemand
  
  
  
  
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
  ! --- COMPUTE GW INFLOW INTO ROOT ZONE
  ! -------------------------------------------------------------
  SUBROUTINE NonPondedAgLandUse_ComputeETFromGW_Max(AgLand,DepthToGW,Sy,CapillaryRise)
    CLASS(NonPondedAgLandUse_v41_Type) :: AgLand
    REAL(8),INTENT(IN)                 :: DepthToGW(:),Sy(:),CapillaryRise(:)
    
    !Local variables
    INTEGER :: indxElem
    REAL(8) :: rRootDepth(AgLand%NCrops,SIZE(AgLand%rSpatialRootDepthFractions,DIM=2))
    
    !Initialize
    DO indxElem=1,SIZE(rRootDepth,DIM=2)
        rRootDepth(:,indxElem) = AgLand%RootDepth * AgLand%rSpatialRootDepthFractions(:,indxElem)
    END DO
    
    CALL ComputeETFromGW_Max(DepthToGW,Sy,rRootDepth,CapillaryRise,AgLand%Crops%Area,AgLand%Crops%ETFromGW_Max)
    
  END SUBROUTINE NonPondedAgLandUse_ComputeETFromGW_Max
  
  
  ! -------------------------------------------------------------
  ! --- CONVERT SOIL INITIAL MOISTURE CONTENTS TO DEPTHS
  ! ---  Note: Called only once at the beginning of simulation
  ! -------------------------------------------------------------
  SUBROUTINE SoilMContent_To_Depth(NonPondedAgLand,NElements,iElemIDs,TotalPorosity,iStat)
    CLASS(NonPondedAgLandUse_v41_Type) :: NonPondedAgLand
    INTEGER,INTENT(IN)                 :: NElements,iElemIDs(NElements)
    REAL(8),INTENT(IN)                 :: TotalPorosity(:)
    INTEGER,INTENT(OUT)                :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+21) :: ThisProcedure = ModName // 'SoilMContent_To_Depth'
    INTEGER                      :: indxElem,NCrops,indxCrop
    REAL(8)                      :: RootDepth(NonPondedAgLand%NCrops,NElements),TP,rDiff
    
    !Initialize
    iStat = 0
    
    !Return if non-ponded crops are not modeled
    IF (NonPondedAgLand%NCrops .EQ. 0) RETURN
    
    !Initialize
    NCrops    = NonPondedAgLand%NCrops
    DO indxElem=1,NElements
        RootDepth(:,indxElem) = NonPondedAgLand%RootDepth * NonPondedAgLand%rSpatialRootDepthFractions(:,indxElem)
    END DO
    
    !Check if initial conditions are greater than total porosity, if not convert conetnts to depths and equate SoilM_P to SoilM
    ASSOCIATE (pCrops => NonPondedAgLand%Crops) 
      DO indxElem=1,NElements
        TP = TotalPorosity(indxElem)
                 
        DO indxCrop=1,NCrops
            rDiff = pCrops%SoilM_Precip(indxCrop,indxElem) + pCrops%SoilM_AW(indxCrop,indxElem) + pCrops%SoilM_Oth(indxCrop,indxElem) - TP
            IF (rDiff .GT. 1D-12) THEN !Secure against roundoff errors
                CALL NonPondedAgLand%Logger%SetLastMessage('Initial moisture content for crop ' // TRIM(NonPondedAgLand%CropCodes(indxCrop)) // ' at element ' // TRIM(IntToText(iElemIDs(indxElem))) // ' is greater than total porosity!',f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF
        END DO
        pCrops%SoilM_Precip(:,indxElem)   = pCrops%SoilM_Precip(:,indxElem) * RootDepth(:,indxElem)
        pCrops%SoilM_Precip_P(:,indxElem) = pCrops%SoilM_Precip(:,indxElem)
        pCrops%SoilM_AW(:,indxElem)       = pCrops%SoilM_AW(:,indxElem) * RootDepth(:,indxElem)
        pCrops%SoilM_AW_P(:,indxElem)     = pCrops%SoilM_AW(:,indxElem)
        pCrops%SoilM_Oth(:,indxElem)      = pCrops%SoilM_Oth(:,indxElem) * RootDepth(:,indxElem)
        pCrops%SoilM_Oth_P(:,indxElem)    = pCrops%SoilM_Oth(:,indxElem)
   
      END DO 
    END ASSOCIATE
    
  END SUBROUTINE SoilMContent_To_Depth
  

  ! -------------------------------------------------------------
  ! --- ADVANCE AREAS IN TIME
  ! -------------------------------------------------------------
  SUBROUTINE AdvanceAreas(NonPondedAgLand) 
    CLASS(NonPondedAgLandUse_v41_Type) :: NonPondedAgLand
    
    NonPondedAgLand%Crops%Area_P = NonPondedAgLand%Crops%Area
    
  END SUBROUTINE AdvanceAreas
  
  
  ! -------------------------------------------------------------
  ! --- REWIND TIMESERIES INPUT FILES TO A SPECIFIED TIME STAMP
  ! -------------------------------------------------------------
  SUBROUTINE RewindTSInputFilesToTimeStamp(NonPondedAgLand,iElemIDs,rElemAreas,TimeStep,iStat)
    CLASS(NonPondedAgLandUse_v41_Type) :: NonPondedAgLand
    INTEGER,INTENT(IN)                  :: iElemIDs(:)
    REAL(8),INTENT(IN)                  :: rElemAreas(:)
    TYPE(TimeStepType),INTENT(IN)       :: TimeStep 
    INTEGER,INTENT(OUT)                 :: iStat
    
    !Local variables
    INTEGER :: iFileReadCode
    
    !Rewind files to beginning and read data until specified time stamp
    CALL NonPondedAgLand%RootDepthFracDataFile%File%RewindFile_To_BeginningOfTSData(iStat)       ;  IF (iStat .NE. 0) RETURN
    CALL NonPondedAgLand%RootDepthFracDataFile%ReadTSData(TimeStep,iStat)  ;  IF (iStat .NE. 0) RETURN
    
    CALL NonPondedAgLand%LandUseDataFile%File%RewindFile_To_BeginningOfTSData(iStat)                             ;  IF (iStat .NE. 0) RETURN
    CALL NonPondedAgLand%LandUseDataFile%ReadTSData('Non-ponded crop areas',TimeStep,rElemAreas,iElemIDs,iStat)  ;  IF (iStat .NE. 0) RETURN

    CALL NonPondedAgLand%MinSoilMFile%File%RewindFile_To_BeginningOfTSData(iStat)                                                ;  IF (iStat .NE. 0) RETURN
    CALL NonPondedAgLand%MinSoilMFile%ReadTSData(TimeStep,'Minimum soil moisture requirement data',iFileReadCode,iStat)  ;  IF (iStat .NE. 0) RETURN

    IF (NonPondedAgLand%TargetSoilMFile%File%iGetFileType() .NE. f_iUNKNOWN) THEN
        CALL NonPondedAgLand%TargetSoilMFile%File%RewindFile_To_BeginningOfTSData(iStat)                                              ;  IF (iStat .NE. 0) RETURN
        CALL NonPondedAgLand%TargetSoilMFile%ReadTSData(TimeStep,'Irrigation target soil moisture data',iFileReadCode,iStat)  ;  IF (iStat .NE. 0) RETURN
    END IF
    
    IF (NonPondedAgLand%LeachFracFile%File%iGetFileType() .NE. f_iUNKNOWN) THEN
        CALL NonPondedAgLand%LeachFracFile%File%RewindFile_To_BeginningOfTSData(iStat)                              ;  IF (iStat .NE. 0) RETURN
        CALL NonPondedAgLand%LeachFracFile%ReadTSData(TimeStep,'Leaching factor data',iFileReadCode,iStat)
    END IF
    
  END SUBROUTINE RewindTSInputFilesToTimeStamp

END MODULE