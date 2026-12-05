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
MODULE RootZone_v41
  !$ USE OMP_LIB
  USE IWFM_Kernel_Version             , ONLY: IWFMKernelVersion
  USE MessageLogger                   , ONLY: DefaultLogger , MessageLoggerType                             , &
                                              MessageArray                                  , &
                                              f_iFatal
  USE GeneralUtilities                , ONLY: StripTextUntilCharacter                       , &
                                              IntToText                                     , &
                                              CleanSpecialCharacters                        , &
                                              EstablishAbsolutePathFileName                 , &
                                              GetFileDirectory                              , &
                                              StripFileNameFromPath                         , &
                                              LocateInList                                  , &
                                              NormalizeArray                                , &
                                              ConvertID_To_Index, &
                                   f_cInlineCommentChar
  USE TimeSeriesUtilities             , ONLY: TimeStepType                                  , &
                                              IncrementTimeStamp                            , &
                                              NPeriods                                      , &
                                              TimeStampToJulian                             , &
                                              TimeIntervalConversion                        , &
                                              OPERATOR(.TSGE.)
  USE IOInterface                     , ONLY: GenericFileType                               , &
                                              IntTSDataInFileType                           , &
                                              RealTSDataInFileType                          , &
                                              f_iUNKNOWN                                    , &
                                              f_IO_SuccessfulRead
  USE Package_Misc                    , ONLY: SolverDataType                                , &
                                              f_iFlowDest_Outside                           , &
                                              f_iFlowDest_StrmNode                          , &
                                              f_iFlowDest_Element                           , &
                                              f_iFlowDest_Lake                              , &
                                              f_iFlowDest_Subregion                         , &
                                              f_iFlowDest_GWElement                         , &
                                              f_iSupply_Diversion                           , &
                                              f_iSupply_Pumping                             , &
                                              f_iSupply_UpstrmElemRunoff                    , &
                                              f_iLocationType_Subregion                     , &
                                              f_iAllLocationIDsListed                       , &
                                              f_iLandUse_Ag                                 , &
                                              f_iLandUse_Urb                                , &
                                              f_iLandUse_UrbIn                              , &
                                              f_iLandUse_UrbOut                             , &
                                              f_iLandUse_NVRV                               , &
                                              f_iLandUse_NonPondedAg                        , &
                                              f_iLandUse_PondedAg                           , &
                                              f_iLandUse_Rice                               , &
                                              f_iLandUse_Refuge                                     
  USE Package_Budget                  , ONLY: BudgetType                                    , &
                                              f_iMaxLocationNameLen                         , &   
                                              f_iColumnHeaderLen
  USE Package_ComponentConnectors     , ONLY: SupplyType                                    
  USE Class_GenericLandUse_v41        , ONLY: GenericLandUseType                            , &
                                              ComputeETFromGW_Max  
  USE Util_Package_RootZone           , ONLY: WaterSupplyType                               , &
                                              AddStringToStringList                         , &
                                              f_iBudgetType_LWU                             , &
                                              f_iBudgetType_RootZone                        , &     
                                              f_iBudgetType_NonPondedCrop_LWU               , &
                                              f_iBudgetType_NonPondedCrop_RZ                , & 
                                              f_iBudgetType_PondedCrop_LWU                  , &
                                              f_iBudgetType_PondedCrop_RZ                   , & 
                                              f_cDescription_NPCrop_LWUBudget               , &
                                              f_cDescription_NPCrop_RootZoneBudget          , &
                                              f_cDescription_PCrop_LWUBudget                , &
                                              f_cDescription_PCrop_RootZoneBudget  
  USE Util_RootZone_v41               , ONLY: RootZoneSoil_v41_Type                         , &
                                              LWUseBudRawFile_New                           , &
                                              RootZoneBudRawFile_New                        , &
                                              LUAreaScaleFactorOutFile_New                  , &
                                              f_iLenCropCode                                , &
                                              f_iNLWUseBudColumns                           , &
                                              f_iNRootZoneBudColumns                        , & 
                                              f_iNAgLWUseBudColumns                         , &
                                              f_iNAgRootZoneBudColumns                      , &
                                              f_cLWUseBudgetColumnTitles                    , &
                                              f_cRootZoneBudgetColumnTitles                 
  USE Class_GenericMoistureData       , ONLY: GenericMoistureDataType                       
  USE Class_NonPondedAgLandUse_v41    , ONLY: NonPondedAgLandUse_v41_Type                       
  USE Class_PondedAgLandUse_v41       , ONLY: PondedAgLandUse_v41_Type                     
  USE Class_UrbanLandUse_v41          , ONLY: UrbanLandUse_v41_Type                             
  USE Class_NativeRiparianLandUse_v41 , ONLY: NativeRiparianLandUse_v41_Type                    
  USE Package_Discretization          , ONLY: AppGridType
  USE Package_PrecipitationET         , ONLY: ETType                                        , &
                                              PrecipitationType                             
  USE Package_UnsatZone               , ONLY: f_iKUnsatMethodList                           
  USE Class_BaseRootZone              , ONLY: BaseRootZoneType                              , &
                                              FlagsType                                     , &
                                              ElemSurfaceFlowToDestType                     , &
                                              CompileElemSurfaceFlowToDestinationList       , &
                                              ComputeRegionalETPot                          , &
                                              ElementLU_InterpolateExtrapolate              , &
                                              f_iMeasuredLUDataForSubregion                 , &
                                              f_iMeasuredLUDataForModelDomain 
  USE Package_ZBudget                 , ONLY: ZBudgetType                                   , &
                                              ZoneListType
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
  PUBLIC :: RootZone_v41_Type
  
  
  ! -------------------------------------------------------------
  ! --- ROOT ZONE DATA TYPE
  ! -------------------------------------------------------------
  TYPE,EXTENDS(BaseRootZoneType) :: RootZone_v41_Type
      INTEGER                                 :: NLands                       = 0                       !Total number of land use types
      TYPE(RootZoneSoil_v41_Type),ALLOCATABLE :: ElemSoilsData(:)                                       !Soils data for each element
      REAL(8),ALLOCATABLE                     :: HydCondPonded(:)                                       !Saturated hydraulic conductivity to be used for ponded crops for each (element); overwrites the hydraulic conductivity listed in ElemSoils data
      TYPE(NonPondedAgLandUse_v41_Type)       :: NonPondedAgRootZone                                    !Non-ponded ag database
      TYPE(PondedAgLandUse_v41_Type)          :: PondedAgRootZone                                       !Rice/refuge database
      TYPE(UrbanLandUse_v41_Type)             :: UrbanRootZone                                          !Urban database
      TYPE(NativeRiparianLandUse_v41_Type)    :: NVRVRootZone                                           !Native/riparian database
      TYPE(IntTSDataInFileType)               :: IrigPeriodFile                                         !Irrigation period data file
      TYPE(GenericMoistureDataType)           :: GenericMoistureData                                    !Data to simulate generic moisture inflow (e.g. levee seepage, fog)
      TYPE(RealTSDataInFileType)              :: AgWaterDemandFile                                      !Agricultural water demand data file
      REAL(8)                                 :: AgWaterDemandFactor          = 1.0                     !Factor to convert ag water demand read from file
      REAL(8),ALLOCATABLE                     :: ElemDevelopedArea(:)                                   !Total ag and urban area in each element
      REAL(8),ALLOCATABLE                     :: Ratio_ElemSupplyToRegionSupply_Ag(:)                   !Ratio of element supply for ag to region supply for ag to be used to distribute regional ag water supplies to elements
      REAL(8),ALLOCATABLE                     :: Ratio_ElemSupplyToRegionSupply_Urb(:)                  !Ratio of element supply for urban to region supply for urban to be used to distribute regional urban water supplies to elements
      TYPE(WaterSupplyType),ALLOCATABLE       :: ElemSupply(:)                                          !Total water supply to element
      TYPE(SolverDataType)                    :: SolverData                                             !Data for iterative solution of soil moisture
  CONTAINS
      PROCEDURE,PASS   :: New                                   => RootZone_v41_New
      PROCEDURE,PASS   :: KillRZImplementation                  => RootZone_v41_Kill
      PROCEDURE,PASS   :: IsLandUseUpdated                      => RootZone_v41_IsLandUseUpdated
      PROCEDURE,PASS   :: GetMaxAndMinNetReturnFlowFrac         => RootZone_v41_GetMaxAndMinNetReturnFlowFrac
      PROCEDURE,PASS   :: GetBudget_List_RZImplementation       => RootZone_v41_GetBudget_List
      PROCEDURE,PASS   :: GetBudget_NColumns                    => RootZone_v41_GetBudget_NColumns
      PROCEDURE,PASS   :: GetBudget_ColumnTitles                => RootZone_v41_GetBudget_ColumnTitles
      PROCEDURE,PASS   :: GetBudget_MonthlyFlows_GivenRootZone  => RootZone_v41_GetBudget_MonthlyFlows_GivenRootZone
      PROCEDURE,NOPASS :: GetBudget_MonthlyFlows_GivenFile      => RootZone_v41_GetBudget_MonthlyFlows_GivenFile
      PROCEDURE,PASS   :: GetBudget_AnnualFlows_GivenRootZone   => RootZone_v41_GetBudget_AnnualFlows_GivenRootZone
      PROCEDURE,NOPASS :: GetBudget_AnnualFlows_GivenFile       => RootZone_v41_GetBudget_AnnualFlows_GivenFile
      PROCEDURE,PASS   :: GetBudget_TSData_RZImplementation     => RootZone_v41_GetBudget_TSData
      PROCEDURE,PASS   :: GetZBudget_NColumns                   => RootZone_v41_GetZBudget_NColumns
      PROCEDURE,PASS   :: GetZBudget_ColumnTitles               => RootZone_v41_GetZBudget_ColumnTitles
      PROCEDURE,PASS   :: GetNAgCrops                           => RootZone_v41_GetNAgCrops
      PROCEDURE,PASS   :: GetNDemandLocations                   => RootZone_v41_GetNDemandLocations
      PROCEDURE,PASS   :: GetLandUseCodes                               => RootZone_v41_GetLandUseCodes
      PROCEDURE,PASS   :: GetElementPrecip_ForLUType_AtEachLU           => RootZone_v41_GetElementPrecip_ForLUType_AtEachLU
      PROCEDURE,PASS   :: GetElementRunoff                      => RootZone_v41_GetElementRunoff
      PROCEDURE,PASS   :: GetElementRunoff_ForLUType_AtEachLU           => RootZone_v41_GetElementRunoff_ForLUType_AtEachLU
      PROCEDURE,PASS   :: GetElementAppliedWater                => RootZone_v41_GetElementAppliedWater
      PROCEDURE,PASS   :: GetElementAppliedWater_ForLUType      => RootZone_v41_GetElementAppliedWater_ForLUType
      PROCEDURE,PASS   :: GetElementAppliedWater_ForLUType_AtEachLU     => RootZone_v41_GetElementAppliedWater_ForLUType_AtEachLU
      PROCEDURE,PASS   :: GetElementReturnFlow                  => RootZone_v41_GetElementReturnFlow
      PROCEDURE,PASS   :: GetElementReturnFlow_ForLUType        => RootZone_v41_GetElementReturnFlow_ForLUType
      PROCEDURE,PASS   :: GetElementReturnFlow_ForLUType_AtEachLU       => RootZone_v41_GetElementReturnFlow_ForLUType_AtEachLU
      PROCEDURE,PASS   :: GetElementPrecipInfilt                => RootZone_v41_GetElementPrecipInfilt
      PROCEDURE,PASS   :: GetElementInfilt                      => RootZone_v41_GetElementInfilt
      PROCEDURE,PASS   :: GetElementActualET                    => RootZone_v41_GetElementActualET
      PROCEDURE,PASS   :: GetElementActualET_ForLUType_AtEachLU         => RootZone_v41_GetElementActualET_ForLUType_AtEachLU
      PROCEDURE,PASS   :: GetElementPondDrain                   => RootZone_v41_GetElementPondDrain
      PROCEDURE,PASS   :: GetElementPondDrain_ForLUType         => RootZone_v41_GetElementPondDrain_ForLUType
      PROCEDURE,PASS   :: GetElementPondDrain_ForLUType_AtEachLU        => RootZone_v41_GetElementPondDrain_ForLUType_AtEachLU
      PROCEDURE,PASS   :: GetWaterDemandAll                     => RootZone_v41_GetElementWaterDemand
      PROCEDURE,PASS   :: GetWaterDemandAtLocations             => RootZone_v41_GetWaterDemandAtLocations 
      PROCEDURE,PASS   :: GetWaterSupply                        => RootZone_v41_GetWaterSupply 
      PROCEDURE,NOPASS :: GetLandUseAreasForTimePeriod_FileNotOpen      => RootZone_v41_GetLandUseAreasForTimePeriod_FileNotOpen
      PROCEDURE,PASS   :: GetLandUseAreasForTimePeriod_FileOpen         => RootZone_v41_GetLandUseAreasForTimePeriod_FileOpen
      PROCEDURE,NOPASS :: GetLandUseAreasForTimePeriod_All_FileNotOpen  => RootZone_v41_GetLandUseAreasForTimePeriod_All_FileNotOpen
      PROCEDURE,PASS   :: GetLandUseAreasForTimePeriod_All_FileOpen     => RootZone_v41_GetLandUseAreasForTimePeriod_All_FileOpen
      PROCEDURE,PASS   :: GetElementAgAreas                     => RootZone_v41_GetElementAgAreas
      PROCEDURE,PASS   :: GetElementUrbanAreas                  => RootZone_v41_GetElementUrbanAreas
      PROCEDURE,PASS   :: GetElementNativeVegAreas              => RootZone_v41_GetElementNativeVegAreas
      PROCEDURE,PASS   :: GetElementRiparianVegAreas            => RootZone_v41_GetElementRiparianVegAreas
      PROCEDURE,PASS   :: GetSubregionAgAreas                   => RootZone_v41_GetSubregionAgAreas
      PROCEDURE,PASS   :: GetSubregionUrbanAreas                => RootZone_v41_GetSubregionUrbanAreas
      PROCEDURE,PASS   :: GetSubregionNativeVegAreas            => RootZone_v41_GetSubregionNativeVegAreas
      PROCEDURE,PASS   :: GetSubregionRiparianVegAreas          => RootZone_v41_GetSubregionRiparianVegAreas
      PROCEDURE,PASS   :: GetDemandAgAreas                      => RootZone_v41_GetDemandAgAreas
      PROCEDURE,PASS   :: GetDemandUrbanAreas                   => RootZone_v41_GetDemandUrbanAreas
      PROCEDURE,PASS   :: GetElementSoilMVolume                 => RootZone_v41_GetElementSoilMVolume
      PROCEDURE,PASS   :: GetElementSoilMVolume_ForLUType_AtEachLU      => RootZone_v41_GetElementSoilMVolume_ForLUType_AtEachLU 
      PROCEDURE,PASS   :: GetElementPondStorage_AtEachLU                => RootZone_v41_GetElementPondStorage_AtEachLU 
      PROCEDURE,PASS   :: GetElementPerc                        => RootZone_v41_GetElementPerc
      PROCEDURE,PASS   :: GetElementPerc_ForLUType_AtEachLU             => RootZone_v41_GetElementPerc_ForLUType_AtEachLU
      PROCEDURE,PASS   :: GetPercElement                        => RootZone_v41_GetPercElement
      PROCEDURE,PASS   :: GetFlowsToStreams                     => RootZone_v41_GetFlowsToStreams
      PROCEDURE,PASS   :: GetFlowsToLakes                       => RootZone_v41_GetFlowsToLakes
      PROCEDURE,PASS   :: GetActualETFromGW_AtElems             => RootZone_v41_GetActualETFromGW_AtElems             
      PROCEDURE,PASS   :: GetActualRiparianET_AtStrmNodes       => RootZone_v41_GetActualRiparianET_AtStrmNodes       
      PROCEDURE,PASS   :: GetActualRiparianET_AtElements        => RootZone_v41_GetActualRiparianET_AtElements       
      PROCEDURE,PASS   :: GetRatio_DestSupplyToRegionSupply_Ag  => RootZone_v41_GetRatio_ElemSupplyToRegionSupply_Ag
      PROCEDURE,PASS   :: GetRatio_DestSupplyToRegionSupply_Urb => RootZone_v41_GetRatio_ElemSupplyToRegionSupply_Urb
      PROCEDURE,PASS   :: SetLakeElemFlag                       => RootZone_v41_SetLakeElemFlag
      PROCEDURE,PASS   :: SetSupply                             => RootZone_v41_SetSupplyToElem 
      PROCEDURE,PASS   :: SetActualRiparianET_AtStrmNodes       => RootZone_v41_SetActualRiparianET_AtStrmNodes       
      PROCEDURE,PASS   :: ConvertTimeUnit                       => RootZone_v41_ConvertTimeUnit
      PROCEDURE,PASS   :: ReadTSData                            => RootZone_v41_ReadTSData
      PROCEDURE,PASS   :: ReadRestartData                       => RootZone_v41_ReadRestartData
      PROCEDURE,PASS   :: WriteLWUseFlowsToBudRawFile
      PROCEDURE,PASS   :: AdvanceState                          => RootZone_v41_AdvanceState
      PROCEDURE,PASS   :: ComputeWaterDemand                    => RootZone_v41_ComputeWaterDemand 
      PROCEDURE,PASS   :: ComputeFutureWaterDemand              => RootZone_v41_ComputeFutureWaterDemand 
      PROCEDURE,PASS   :: ComputeETFromGW_Max                   => RootZone_v41_ComputeETFromGW_Max
      PROCEDURE,PASS   :: ZeroSupply                            => RootZone_v41_ZeroSupply
      PROCEDURE,PASS   :: ZeroSurfaceFlows                      => RootZone_v41_ZeroSurfaceFlows
      PROCEDURE,PASS   :: Simulate                              => RootZone_v41_Simulate
      PROCEDURE,PASS   :: RewindTSInputFilesToTimeStamp
      PROCEDURE,PASS   :: RegionalPerc                          => RootZone_v41_RegionalPerc
      PROCEDURE,PASS   :: RegionalReturnFlow_Ag                 => RootZone_v41_RegionalReturnFlow_Ag
      PROCEDURE,PASS   :: RegionalReturnFlow_Urb                => RootZone_v41_RegionalReturnFlow_Urb
      PROCEDURE,PASS   :: PrintResults                          => RootZone_v41_PrintResults
      PROCEDURE,PASS   :: PrintRestartData                      => RootZone_v41_PrintRestartData
      PROCEDURE,PASS   :: ReadRestartMoistDepths                => RootZone_v41_ReadRestartMoistDepths
      PROCEDURE,PASS   :: PrintRestartMoistDepths               => RootZone_v41_PrintRestartMoistDepths
      PROCEDURE,PASS   :: CheckTSDataPointers 
      PROCEDURE,PASS   :: ComputeDemandSupplyRelatedFracs 
      PROCEDURE,PASS   :: RegionalPumping
      PROCEDURE,PASS   :: RegionalETa
      PROCEDURE,PASS   :: RegionalDeliveries
      PROCEDURE,PASS   :: RegionalLUArea
      PROCEDURE,PASS   :: RegionalETPot
      PROCEDURE,PASS   :: RegionalPrecip
      PROCEDURE,PASS   :: RegionalReuse
      PROCEDURE,PASS   :: RegionalSoilMChange
      PROCEDURE,PASS   :: RegionalMoistStorage
      PROCEDURE,PASS   :: RegionalGenericMoistInflow
      PROCEDURE,PASS   :: RegionalGWInflow
      PROCEDURE,PASS   :: RegionalAgRawDemand
      PROCEDURE,PASS   :: RegionalDemand
      PROCEDURE,PASS   :: RegionalETAW
      PROCEDURE,PASS   :: RegionalETP
      PROCEDURE,PASS   :: RegionalETOth
      PROCEDURE,PASS   :: RegionalETGW
  END TYPE RootZone_v41_Type


  ! -------------------------------------------------------------
  ! --- MISC. ENTITIES
  ! -------------------------------------------------------------
  INTEGER,PARAMETER                   :: ModNameLen = 14
  CHARACTER(LEN=ModNameLen),PARAMETER :: ModName    = 'RootZone_v41::'


CONTAINS


! ******************************************************************
! ******************************************************************
! ******************************************************************
! ***
! *** CONSTRUCTORS
! ***
! ******************************************************************
! ******************************************************************
! ******************************************************************

  ! -------------------------------------------------------------
  ! --- NEW ROOT ZONE DATA
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_New(RootZone,IsForInquiry,cProjectNameForDSS,cFileName,cCropCoeffFileName,cWorkingDirectory,AppGrid,TimeStep,NTIME,ET,Precip,iStat,iStrmNodeIDs,iLakeIDs)
    CLASS(RootZone_v41_Type)           :: RootZone
    LOGICAL,INTENT(IN)                 :: IsForInquiry
    CHARACTER(LEN=*),INTENT(IN)        :: cProjectNameForDSS,cFileName,cWorkingDirectory
    CHARACTER(LEN=*),INTENT(IN)        :: cCropCoeffFileName   !Not used in this version
    TYPE(AppGridType),INTENT(IN)       :: AppGrid
    TYPE(TimeStepType),INTENT(IN)      :: TimeStep
    INTEGER,INTENT(IN)                 :: NTIME
    TYPE(ETType),INTENT(IN)            :: ET
    TYPE(PrecipitationType),INTENT(IN) :: Precip
    INTEGER,INTENT(OUT)                :: iStat
    INTEGER,OPTIONAL,INTENT(IN)        :: iStrmNodeIDs(:),iLakeIDs(:) 
    
    !Local variables
    CHARACTER(LEN=ModNameLen+16)                :: ThisProcedure = ModName // 'RootZone_v41_New'
    CHARACTER(LEN=1000)                         :: cALine,cNonPondedCropFile,cRiceRefugeFile,cUrbanDataFile,cNVRVFile,cAgWaterDemandFile,cGenericMoistureFile
    CHARACTER                                   :: cVersionFull*250
    REAL(8)                                     :: rFACTK,rFACTCN,RegionArea(AppGrid%NSubregions+1),rDummyFactor(1),rFACTEXDTH,rDummy(14)
    INTEGER                                     :: iNElements,iNRegion,iErrorCode,indxElem,iColGenericMoisture(AppGrid%NElements),iFlagETFromGW,          &
                                                   iSurfaceFlowDest(AppGrid%NElements),iSurfaceFlowDestType(AppGrid%NElements),inDataCols,                &
                                                   iElemIDs(AppGrid%NElements),iElemID,iElem,iFeatureIndex,iSubregionIDs(AppGrid%NSubregions)
    TYPE(GenericFileType)                       :: RootZoneParamFile
    LOGICAL                                     :: lTrackTime,lProcessed(AppGrid%NElements),lLUAreaScaleOutFileDefined
    CHARACTER(LEN=f_iMaxLocationNameLen)        :: cRegionNames(AppGrid%NSubregions+1)
    REAL(8),ALLOCATABLE                         :: rDummyRealArray(:,:)
    TYPE(ElemSurfaceFlowToDestType),ALLOCATABLE :: ElemFlowToOutside(:),ElemFlowToGW(:)
    CHARACTER(:),ALLOCATABLE                    :: cAbsPathFileName
    CHARACTER(LEN=20),ALLOCATABLE               :: cEntryLines(:)
    
    !Initialize
    iStat = 0

    !Return if no filename is given
    IF (cFileName .EQ. '') RETURN

    !Print progress
    CALL RootZone%Logger%EchoProgress('Instantiating root zone')

    !Initialize
    cVersionFull             = 'v4.1-' // TRIM(IWFMKernelVersion%GetVersion())
    iNElements               = AppGrid%NElements
    iNRegion                 = AppGrid%NSubregions
    iElemIDs                 = AppGrid%AppElement%ID
    iSubregionIDs            = AppGrid%AppSubregion%ID
    lTrackTime               = TimeStep%TrackTime
    RegionArea(1:iNRegion)   = AppGrid%GetSubregionAreaForAll()
    RegionArea(iNRegion+1)   = SUM(RegionArea(1:iNRegion))
    cRegionNames             = ''  ;  cRegionNames(1:iNRegion) = AppGrid%GetSubregionNames()
    cRegionNames(iNRegion+1) = 'ENTIRE MODEL AREA'
    
    !Allocate memory
    ALLOCATE (RootZone%ElemSoilsData(iNElements)                      , &
              RootZone%HydCondPonded(iNElements)                      , &
              RootZone%ElemPrecipData(iNElements)                     , &
              RootZone%ElemSupply(iNElements)                         , &
              RootZone%ElemDevelopedArea(iNElements)                  , &
              RootZone%Ratio_ElemSupplyToRegionSupply_Ag(iNElements)  , &
              RootZone%Ratio_ElemSupplyToRegionSupply_Urb(iNElements) , &
              RootZone%RSoilM_P(iNRegion+1,3)                         , &  !Includes ponded storage; 2nd Dim: 1 = Ag; 2 = Urban; 3 = Native & Riparian Veg
              RootZone%RSoilM(iNRegion+1,3)                           , &  !Includes ponded storage; 2nd Dim: 1 = Ag; 2 = Urban; 3 = Native & Riparian Veg
              RootZone%Flags%lLakeElems(iNElements)                   , &
              STAT=iErrorCode                                         )
    IF (iErrorCode .NE. 0) THEN
        CALL RootZone%Logger%SetLastMessage('Error in allocating memory for root zone soils data!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF

    !Initialize lake element flag
    RootZone%Flags%lLakeElems = .FALSE.
    
    !Open file
    CALL RootZoneParamFile%New(FileName=cFileName,InputFile=.TRUE.,IsTSFile=.FALSE.,iStat=iStat)
    IF (iStat .EQ. -1) RETURN
    
    !Read away the first version number line to avoid any errors
    CALL RootZoneParamFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN

    !BACKWARD COMPATIBILITY: Check the number of input lines to see if Land Use Area Scaling Output File is defined
    CALL RootZoneParamFile%ReadData(cEntryLines,iStat)  ;  IF (iStat .NE. 0) RETURN
    IF (SIZE(cEntryLines) .EQ. 17) THEN
        lLUAreaScaleOutFileDefined = .TRUE.
    ELSE
        lLUAreaScaleOutFileDefined = .FALSE.
    END IF
    CALL RootZoneParamFile%BackspaceFile(SIZE(cEntryLines))

    !Read solution scheme controls
    CALL RootZoneParamFile%ReadData(RootZone%SolverData%Tolerance,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL RootZoneParamFile%ReadData(RootZone%SolverData%IterMax,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL RootZoneParamFile%ReadData(rFACTCN,iStat)  ;  IF (iStat .EQ. -1) RETURN
    
    !Read flag to see if ET from groundwater will be simulated
    CALL RootZoneParamFile%ReadData(iFlagETFromGW,iStat)  ;  IF (iStat .EQ. -1) RETURN
    SELECT CASE (iFlagETFromGW)
        CASE (0)
            RootZone%Flags%lComputeETFromGW = .FALSE.
        CASE (1)
            RootZone%Flags%lComputeETFromGW = .TRUE.
        CASE DEFAULT
            CALL RootZone%Logger%SetLastMessage('Flag to simulate root water uptake from groundwater is not recognized!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
    END SELECT

    !Initialize related files
    !-------------------------
    
    !Non-ponded crops data file
    CALL RootZoneParamFile%ReadData(cNonPondedCropFile,iStat)  ;  IF (iStat .EQ. -1) RETURN 
    cNonPondedCropFile = StripTextUntilCharacter(cNonPondedCropFile,f_cInlineCommentChar) 
    CALL CleanSpecialCharacters(cNonPondedCropFile)
    CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cNonPondedCropFile)),cWorkingDirectory,cAbsPathFileName)
    CALL RootZone%NonPondedAgRootZone%New(RootZone%Logger,IsForInquiry,cProjectNameForDSS,cAbsPathFileName,cWorkingDirectory,.FALSE.,rFactCN,AppGrid,iElemIDs,TimeStep,NTIME,TRIM(cVersionFull),iStat)
    IF (iStat .EQ. -1) RETURN

    !Rice/refuge data file
    CALL RootZoneParamFile%ReadData(cRiceRefugeFile,iStat)  ;  IF (iStat .EQ. -1) RETURN
    cRiceRefugeFile = StripTextUntilCharacter(cRiceRefugeFile,f_cInlineCommentChar)
    CALL CleanSpecialCharacters(cRiceRefugeFile)
    CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cRiceRefugeFile)),cWorkingDirectory,cAbsPathFileName)
    CALL RootZone%PondedAgRootZone%New(RootZone%Logger,IsForInquiry,.FALSE.,cProjectNameForDSS,cAbsPathFileName,cWorkingDirectory,.FALSE.,rFactCN,AppGrid,iElemIDs,TimeStep,NTIME,TRIM(cVersionFull),iStat)
    IF (iStat .EQ. -1) RETURN

    !Urban data file
    CALL RootZoneParamFile%ReadData(cUrbanDataFile,iStat)  ;  IF (iStat .EQ. -1) RETURN
    cUrbanDataFile = StripTextUntilCharacter(cUrbanDataFile,f_cInlineCommentChar)
    CALL CleanSpecialCharacters(cUrbanDataFile)
    CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cUrbanDataFile)),cWorkingDirectory,cAbsPathFileName)
    CALL RootZone%UrbanRootZone%New(RootZone%Logger,cAbsPathFileName,cWorkingDirectory,rFactCN,iNElements,iNRegion,iElemIDs,lTrackTime,iStat,lIsForInquiry=IsForInquiry)
    IF (iStat .EQ. -1) RETURN

    !Native/riparian veg. data file
    CALL RootZoneParamFile%ReadData(cNVRVFile,iStat)  ;  IF (iStat .EQ. -1) RETURN
    cNVRVFile = StripTextUntilCharacter(cNVRVFile,f_cInlineCommentChar)
    CALL CleanSpecialCharacters(cNVRVFile)
    CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cNVRVFile)),cWorkingDirectory,cAbsPathFileName)
    CALL RootZone%NVRVRootZone%New(RootZone%Logger,.FALSE.,cAbsPathFileName,cWorkingDirectory,rFactCN,iNElements,iNRegion,iElemIDs,lTrackTime,iStat,iStrmNodeIDs,lIsForInquiry=IsForInquiry)
    IF (iStat .EQ. -1) RETURN
    
    !Check if at least one type of land use is specified
    IF ( cNonPondedCropFile .EQ. ''   .AND.   &
         cRiceRefugeFile    .EQ. ''   .AND.   &
         cUrbanDataFile     .EQ. ''   .AND.   &
         cNVRVFile          .EQ. ''           )  THEN
      MessageArray(1) = 'At least one type of land use and related data should '
      MessageArray(2) = 'be specified for the simulation of root zone processes!' 
      CALL RootZone%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
      iStat = -1
      RETURN
    END IF
    
    !Define the component simulation flags
    ASSOCIATE (pFlags => RootZone%Flags)
      IF (RootZone%NonPondedAgRootZone%NCrops .GT. 0)  pFlags%lNonPondedAg_Defined = .TRUE.
      IF (cRiceRefugeFile .NE. '')                     pFlags%lPondedAg_Defined    = .TRUE.
      IF (cUrbanDataFile .NE. '')                      pFlags%lUrban_Defined       = .TRUE.
      IF (cNVRVFile .NE. '')                           pFlags%lNVRV_Defined        = .TRUE.
    END ASSOCIATE
    
    !Total number of land uses
    RootZone%NLands = 0
    IF (RootZone%Flags%lNonPondedAg_Defined) RootZone%NLands = RootZone%NonPondedAgRootZone%NCrops 
    IF (RootZone%Flags%lPondedAg_Defined)    RootZone%NLands = RootZone%NLands + RootZone%PondedAgRootZone%iNCrops  
    IF (RootZone%Flags%lUrban_Defined)       RootZone%NLands = RootZone%NLands + 1
    IF (RootZone%Flags%lNVRV_Defined)        RootZone%NLands = RootZone%NLands + RootZone%NVRVRootZone%iNNVRV 
    
    !Return flow data file
    CALL RootZoneParamFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN  
    cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar) 
    CALL CleanSpecialCharacters(cALine)
    IF (cALine .EQ. '') THEN
        IF (RootZone%Flags%lNonpondedAg_Defined  .OR.  RootZone%Flags%lPondedAg_Defined  .OR.  RootZone%Flags%lUrban_Defined) THEN
            CALL RootZone%Logger%SetLastMessage('Missing return flow fractions data file!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
    ELSE
        CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cAbsPathFileName)
        CALL RootZone%ReturnFracFile%Init(cAbsPathFileName,cWorkingDirectory,'Return flow fractions data file',lTrackTime,1,.FALSE.,rDummyFactor,iStat=iStat)  
        IF (iStat .EQ. -1) RETURN
    END IF
    
    !Re-use data file
    CALL RootZoneParamFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN  
    cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar) 
    CALL CleanSpecialCharacters(cALine)
    IF (cALine .EQ. '') THEN
        IF (RootZone%Flags%lNonpondedAg_Defined  .OR.  RootZone%Flags%lPondedAg_Defined  .OR.  RootZone%Flags%lUrban_Defined) THEN
            CALL RootZone%Logger%SetLastMessage('Missing irrigation water re-use factors data file!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
    ELSE
        CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cAbsPathFileName)
        CALL RootZone%ReuseFracFile%Init(cAbsPathFileName,cWorkingDirectory,'Irrigation water re-use factors file',lTrackTime,1,.FALSE.,rDummyFactor,iStat=iStat)  
        IF (iStat .EQ. -1) RETURN
    END IF
    
    !Irrigation period data file
    CALL RootZoneParamFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN
    cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar) 
    CALL CleanSpecialCharacters(cALine)
    IF (cALine .EQ. '') THEN
        IF (RootZone%Flags%lNonpondedAg_Defined  .OR.  RootZone%Flags%lPondedAg_Defined) THEN
            CALL RootZone%Logger%SetLastMessage('Missing irrigation period data file!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
    ELSE
        CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cAbsPathFileName)
        CALL RootZone%IrigPeriodFile%Init(cAbsPathFileName,cWorkingDirectory,'Irrigation period data file',lTrackTime,1,iStat=iStat)  
        IF (iStat .EQ. -1) RETURN
    END IF
    
    !Generic moisture data file
    CALL RootZoneParamFile%ReadData(cGenericMoistureFile,iStat)  ;  IF (iStat .EQ. -1) RETURN  
    cGenericMoistureFile = StripTextUntilCharacter(cGenericMoistureFile,f_cInlineCommentChar) 
    CALL CleanSpecialCharacters(cGenericMoistureFile)
    IF (cGenericMoistureFile .NE. '') THEN
        CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cGenericMoistureFile)),cWorkingDirectory,cAbsPathFileName)
        cGenericMoistureFile = cGenericMoistureFile
        RootZone%Flags%lGenericMoistureFile_Defined = .TRUE.
    END IF
    
    !Agricultural water demand file
    CALL RootZoneParamFile%ReadData(cAgWaterDemandFile,iStat)  ;  IF (iStat .EQ. -1) RETURN  
    cAgWaterDemandFile = StripTextUntilCharacter(cAgWaterDemandFile,f_cInlineCommentChar) 
    CALL CleanSpecialCharacters(cAgWaterDemandFile)
    IF (cAgWaterDemandFile .NE. '') THEN
        CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cAgWaterDemandFile)),cWorkingDirectory,cAbsPathFileName)
        CALL RootZone%AgWaterDemandFile%Init(cAbsPathFileName,cWorkingDirectory,'Agricultural water supply requirement file',lTrackTime,1,.TRUE.,rDummyFactor,[.TRUE.],iStat=iStat)  ;  IF (iStat .EQ. -1) RETURN
        RootZone%AgWaterDemandFactor = rDummyFactor(1)
    END IF  

    !Land and water use budget binary output file
    CALL RootZoneParamFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN  
    cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar) 
    CALL CleanSpecialCharacters(cALine)
    IF (cALine .NE. '') THEN
        CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cAbsPathFileName)
        CALL LWUseBudRawFile_New(IsForInquiry,cProjectNameForDSS,cAbsPathFileName,TimeStep,NTIME,iNRegion+1,RegionArea,cRegionNames,'land and water use budget',TRIM(cVersionFull),RootZone%LWUseBudRawFile,iStat,RootZone%Logger)
        IF (iStat .EQ. -1) RETURN
        RootZone%Flags%LWUseBudRawFile_Defined = .TRUE.      
    END IF

    !Root zone budget binary output file
    CALL RootZoneParamFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN  
    cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar) 
    CALL CleanSpecialCharacters(cALine)
    IF (cALine .NE. '') THEN
        CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cAbsPathFileName)
        CALL RootZoneBudRawFile_New(IsForInquiry,cProjectNameForDSS,cAbsPathFileName,TimeStep,NTIME,iNRegion+1,RegionArea,cRegionNames,'root zone budget',TRIM(cVersionFull),RootZone%RootZoneBudRawFile,iStat,RootZone%Logger)
        IF (iStat .EQ. -1) RETURN
        RootZone%Flags%RootZoneBudRawFile_Defined = .TRUE.
    END IF
       
    !Land use area scaling factor output file
    IF (lLUAreaScaleOutFileDefined) THEN
        CALL RootZoneParamFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN  
        cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar) 
        CALL CleanSpecialCharacters(cALine)
        IF (cALine .NE. '') THEN
            CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cAbsPathFileName)
            CALL LUAreaScaleFactorOutFile_New(IsForInquiry,cAbsPathFileName,iElemIDs,RootZone%LUAreaScaleFactorOutFile,iStat,RootZone%Logger)
            IF (iStat .EQ. -1) RETURN
        END IF
    END IF
       
    !End-of-simulation moisture results output
    CALL RootZoneParamFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN  
    cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar) 
    CALL CleanSpecialCharacters(cALine)
    IF (cALine .NE. '') THEN
        CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cAbsPathFileName)
        IF (IsForInquiry) THEN
            CALL RootZone%FinalMoistureOutFile%New(FileName=cAbsPathFileName,InputFile=.TRUE.,IsTSFile=.FALSE.,iStat=iStat)
        ELSE
            CALL RootZone%FinalMoistureOutFile%New(FileName=cAbsPathFileName,InputFile=.FALSE.,IsTSFile=.FALSE.,iStat=iStat)
        END IF
        IF (iStat .EQ. -1) RETURN
        RootZone%Flags%FinalMoistureOutFile_Defined = .TRUE.
    END IF
 
    !Read soil parameters
    CALL RootZoneParamFile%ReadData(rFACTK,iStat)      ;  IF (iStat .EQ. -1) RETURN
    CALL RootZoneParamFile%ReadData(rFACTEXDTH,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL RootZoneParamFile%ReadData(cALine,iStat)      ;  IF (iStat .EQ. -1) RETURN
    CALL CleanSpecialCharacters(cALine)
    RootZone%VarTimeUnit = ADJUSTL(StripTextUntilCharacter(cALine,f_cInlineCommentChar))

    !Backward compatibility: Check if the user entered KPonded values at all
    CALL RootZoneParamFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL CleanSpecialCharacters(cALine)  ;  cALine = ADJUSTL(StripTextUntilCharacter(cALine,f_cInlineCommentChar)) 
    READ (cALine,*,IOSTAT=iErrorCode) rDummy
    IF (iErrorCode .EQ. 0) THEN
        ALLOCATE (rDummyRealArray(iNElements,14))
        inDataCols = 14
    ELSE
        ALLOCATE (rDummyRealArray(iNElements,13))
        inDataCols = 13
    END IF
    CALL RootZoneParamFile%BackspaceFile()

    CALL RootZoneParamFile%ReadData(rDummyRealArray,iStat)  ;  IF (iStat .EQ. -1) RETURN
    ASSOCIATE (pSoilsData  => RootZone%ElemSoilsData  , &
               pPrecipData => RootZone%ElemPrecipData )
        lProcessed = .FALSE.
        DO indxElem=1,iNElements
            iElemID = INT(rDummyRealArray(indxElem,1))
            
            !Check if element is in the model
            CALL ConvertID_To_Index(iElemID,iElemIDs,iElem)
            IF (iElem .EQ. 0) THEN
                CALL RootZone%Logger%SetLastMessage('Element '//TRIM(IntToText(iElemID))//' listed for root zone parameter definitions is not in the model!',f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF
            
            !Check if it was defined before
            IF (lProcessed(iElem)) THEN
                CALL RootZone%Logger%SetLastMessage('Element '//TRIM(IntToText(iElemID))//' is listed more than once for root zone parameter definitions!',f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF
            
            !Process data
            lProcessed(iElem)               = .TRUE.
            pSoilsData(iElem)%WiltingPoint  =     rDummyRealArray(indxElem,2)      
            pSoilsData(iElem)%FieldCapacity =     rDummyRealArray(indxElem,3)
            pSoilsData(iElem)%TotalPorosity =     rDummyRealArray(indxElem,4)
            pSoilsData(iElem)%Lambda        =     rDummyRealArray(indxElem,5)
            pSoilsData(iElem)%HydCond       =     rDummyRealArray(indxElem,6) * rFACTK * TimeStep%DeltaT
            pSoilsData(iElem)%KunsatMethod  = INT(rDummyRealArray(indxElem,7))
            pSoilsData(iElem)%CapillaryRise =     rDummyRealArray(indxElem,8) * rFACTEXDTH
            pPrecipData(iElem)%iColPrecip   = INT(rDummyRealArray(indxElem,9))
            pPrecipData(iElem)%PrecipFactor =     rDummyRealArray(indxElem,10)
            iColGenericMoisture(iElem)      = INT(rDummyRealArray(indxElem,11))
            iSurfaceFlowDestType(iElem)     = INT(rDummyRealArray(indxElem,12))
            iSurfaceFlowDest(iElem)         = INT(rDummyRealArray(indxElem,13))
            IF (inDataCols .EQ. 13) THEN
                RootZone%HydCondPonded(iElem) = pSoilsData(iElem)%HydCond
            ELSE
                IF (rDummyRealArray(indxElem,14) .EQ. -1.0) THEN
                    RootZone%HydCondPonded(iElem) = pSoilsData(iElem)%HydCond
                ELSE
                    RootZone%HydCondPonded(iElem) = rDummyRealArray(indxElem,14) * rFACTK * TimeStep%DeltaT
                END IF
            END IF
            
            !Check for destination errors
            ASSOCIATE (pDestType => iSurfaceFlowDestType(iElem))
                !Make sure that destination types are recognized
                IF (pDestType .NE. f_iFlowDest_Outside    .AND.   &
                    pDestType .NE. f_iFlowDest_StrmNode   .AND.   &
                    pDestType .NE. f_iFlowDest_Lake       .AND.   &
                    pDestType .NE. f_iFlowDest_GWElement       )  THEN
                    CALL RootZone%Logger%SetLastMessage('Surface flow destination type for element ' // TRIM(IntToText(iElemID)) // ' is not recognized!',f_iFatal,ThisProcedure)
                    iStat = -1
                    RETURN
                END IF
                    
                !Make sure destination locations are modeled
                SELECT CASE (pDestType)
                    CASE (f_iFlowDest_StrmNode)
                        IF (PRESENT(iStrmNodeIDs)) THEN
                            CALL ConvertID_To_Index(iSurfaceFlowDest(iElem),iStrmNodeIDs,iFeatureIndex)
                            IF (iFeatureIndex .EQ. 0) THEN
                                CALL RootZone%Logger%SetLastMessage('Surface flow from element '//TRIM(IntToText(iElemID))//' flows into a stream node ('//TRIM(IntToText(iSurfaceFlowDest(iElem)))//') that is not in the model!',f_iFatal,ThisProcedure)
                                iStat = -1
                                RETURN
                            END IF
                        ELSE
                            iFeatureIndex = iSurfaceFlowDest(iElem)
                        END IF
                        iSurfaceFlowDest(iElem) = iFeatureIndex
                        
                    CASE (f_iFlowDest_Element)
                        CALL ConvertID_To_Index(iSurfaceFlowDest(iElem),iElemIDs,iFeatureIndex)
                        IF (iFeatureIndex .EQ. 0) THEN
                            CALL RootZone%Logger%SetLastMessage('Surface flow from element '//TRIM(IntToText(iElemID))//' goes to an element ('//TRIM(IntToText(iSurfaceFlowDest(iElem)))//') that is not in the model!',f_iFatal,ThisProcedure)
                            iStat = -1
                            RETURN
                        END IF
                        iSurfaceFlowDest(iElem) = iFeatureIndex
                        
                    CASE (f_iFlowDest_Lake)
                        IF (PRESENT(iLakeIDs)) THEN
                            CALL ConvertID_To_Index(iSurfaceFlowDest(iElem),iLakeIDs,iFeatureIndex)
                            IF (iFeatureIndex .EQ. 0) THEN
                                CALL RootZone%Logger%SetLastMessage('Surface flow from element '//TRIM(IntToText(iElemID))//' flows into a lake ('//TRIM(IntToText(iSurfaceFlowDest(iElem)))//') that is not in the model!',f_iFatal,ThisProcedure)
                                iStat = -1
                                RETURN
                            END IF
                            iSurfaceFlowDest(iElem) = iFeatureIndex
                        END IF
                        
                    CASE (f_iFlowDest_Subregion)
                        CALL ConvertID_To_Index(iSurfaceFlowDest(iElem),iSubregionIDs,iFeatureIndex)
                        IF (iFeatureIndex .EQ. 0) THEN
                            CALL RootZone%Logger%SetLastMessage('Surface flow from element '//TRIM(IntToText(iElemID))//' goes to a subregion ('//TRIM(IntToText(iSurfaceFlowDest(iElem)))//') that is not in the model!',f_iFatal,ThisProcedure)
                            iStat = -1
                            RETURN
                        END IF
                        iSurfaceFlowDest(iElem) = iFeatureIndex
                   
                    CASE (f_iFlowDest_GWElement)
                        iSurfaceFlowDest(iElem) = iElem
                        
                    CASE (f_iFlowDest_Outside)
                        iSurfaceFlowDest(iElem) = 0                        
                END SELECT
            END ASSOCIATE

            !Make sure hydraulic conductivity is greater than zero
            IF (pSoilsData(iElem)%HydCond .LT. 0.0) THEN
                CALL RootZone%Logger%SetLastMessage('Root zone hydraulic conductivity at element '//TRIM(IntToText(iElemID))//' is less than zero!',f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF
            IF (RootZone%HydCondPonded(iElem) .LT. 0.0) THEN
                CALL RootZone%Logger%SetLastMessage('Root zone hydraulic conductivity for ponded crops at element '//TRIM(IntToText(iElemID))//' is less than zero!',f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF
            
            !Method to compute Kunsat must be recognized
            IF (LocateInList(pSoilsData(iElem)%KunsatMethod,f_iKunsatMethodList) .LT. 1) THEN
                CALL RootZone%Logger%SetLastMessage('Method to compute unsaturated hydraulic conductivity at element '//TRIM(IntToText(iElemID))//' is not recognized!',f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF

            !Wilting point should be less than field capacity
            IF (pSoilsData(iElem)%WiltingPoint .GE. pSoilsData(iElem)%FieldCapacity) THEN
                CALL RootZone%Logger%SetLastMessage('At element ' // TRIM(IntToText(iElemID)) // ' wilting point is greater than or equal to field capacity!',f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF
        
            !Field capacity should be less than or equal to total porosity
            IF (pSoilsData(iElem)%FieldCapacity .GT. pSoilsData(iElem)%TotalPorosity) THEN
                CALL RootZone%Logger%SetLastMessage('At element ' // TRIM(IntToText(iElemID)) // ' field capacity is greater than total porosity!',f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF
        END DO

        !Instantiate generic moisture data
        CALL RootZone%GenericMoistureData%New(cGenericMoistureFile,cWorkingDirectory,1,iNElements,iColGenericMoisture,lTrackTime,iStat)
        IF (iStat .EQ. -1) RETURN
        
        !Compile element-flow-to-outside connection list
        CALL CompileElemSurfaceFlowToDestinationList(f_iFlowDest_Outside,iSurfaceFlowDest,iSurfaceFlowDestType,ElemFlowToOutside,iStat)  ;  IF (iStat .EQ. -1) RETURN
        ALLOCATE (RootZone%ElemFlowToOutside(SIZE(ElemFlowToOutside)))
        RootZone%ElemFlowToOutside = ElemFlowToOutside%iElement
        
        !Compile element-flow-to-stream-node connection list
        CALL CompileElemSurfaceFlowToDestinationList(f_iFlowDest_StrmNode,iSurfaceFlowDest,iSurfaceFlowDestType,RootZone%ElemFlowToStreams,iStat)  
        IF (iStat .EQ. -1) RETURN
        
        !Compile element-flow-to-lake connection list
        CALL CompileElemSurfaceFlowToDestinationList(f_iFlowDest_Lake,iSurfaceFlowDest,iSurfaceFlowDestType,RootZone%ElemFlowToLakes,iStat)  
        IF (iStat .EQ. -1) RETURN
        
        !Compile element-flow-to-subregion connection list
        CALL CompileElemSurfaceFlowToDestinationList(f_iFlowDest_Subregion,iSurfaceFlowDest,iSurfaceFlowDestType,RootZone%ElemFlowToSubregions,iStat)  
        IF (iStat .EQ. -1) RETURN
        
        !Compile element-flow-to-groundwater connection list
        CALL CompileElemSurfaceFlowToDestinationList(f_iFlowDest_GWElement,iSurfaceFlowDest,iSurfaceFlowDestType,ElemFlowToGW,iStat)  ;  IF (iStat .EQ. -1) RETURN
        ALLOCATE (RootZone%ElemFlowToGW(SIZE(ElemFlowToGW)))
        RootZone%ElemFlowToGW = ElemFlowToGW%iElement
        
        !Compile element-flow-to-another-element connection list
        CALL CompileElemSurfaceFlowToDestinationList(f_iFlowDest_Element,iSurfaceFlowDest,iSurfaceFlowDestType,RootZone%ElemFlowToElements,iStat)  
        IF (iStat .EQ. -1) RETURN

    END ASSOCIATE
    
    !Flag to see if ag water demand will be read or not, check for inconsistencies as well
    IF (RootZone%NonPondedAgRootZone%NCrops.GT.0  .OR.  cRiceRefugeFile.NE.'') THEN
        !Check with non-ponded crops
        IF (ALLOCATED(RootZone%NonPondedAgRootZone%iColAgDemand)) THEN
            IF (ANY(RootZone%NonPondedAgRootZone%iColAgDemand.GT.0)) RootZone%Flags%lReadNonPondedAgWaterDemand = .TRUE.
        END IF
        
        !Then, check with ponded crops
        IF (ALLOCATED(RootZone%PondedAgRootZone%Crops%iColAgDemand)) THEN
            IF (ANY(RootZone%PondedAgRootZone%Crops%iColAgDemand.GT.0)) RootZone%Flags%lReadPondedAgWaterDemand = .TRUE.
        END IF
        
        !Are pointers defined without a defined ag water demand file?
        IF (cAgWaterDemandFile .EQ. '' ) THEN
            IF (RootZone%Flags%lReadNonPondedAgWaterDemand  .OR. RootZone%Flags%lReadPondedAgWaterDemand) THEN 
                CALL RootZone%Logger%SetLastMessage('Data columns from agricultural water supply requirement file is referenced but this file is not specified!',f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF
        END IF
    END IF
    
    !Check if time series data column pointers are referring to existing data columns
    CALL CheckTSDataPointers(RootZone,iElemIDs,Precip,ET,iStat)
    IF (iStat .EQ. -1) RETURN
    
    !Close file
    CALL RootZoneParamFile%Kill()
    
    !Clear memory
    DEALLOCATE (ElemFlowToOutside , ElemFlowToGW , rDummyRealArray , STAT=iErrorCode)

  END SUBROUTINE RootZone_v41_New
  
  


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
  ! --- KILL ROOT ZONE OBJECT
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_Kill(RootZone)
    CLASS(RootZone_v41_Type) :: RootZone
    
    !Local variables
    INTEGER              :: ErrorCode
    TYPE(SolverDataType) :: DummySolverData
    
    !Deallocate arrays
    DEALLOCATE (RootZone%ElemSoilsData                      , &
                RootZone%HydCondPonded                      , &
                RootZone%ElemDevelopedArea                  , &
                RootZone%Ratio_ElemSupplyToRegionSupply_Ag  , &
                RootZone%Ratio_ElemSupplyToRegionSupply_Urb , &
                RootZone%ElemSupply                         , &
                STAT = ErrorCode                            )
    
    !Kill components
    CALL RootZone%NonPondedAgRootZone%Kill()
    CALL RootZone%PondedAgRootZone%Kill()
    CALL RootZone%UrbanRootZone%Kill()
    CALL RootZone%NVRVRootZone%Kill()
    CALL RootZone%GenericMoistureData%Kill()
    
    !Close files
    CALL RootZone%IrigPeriodFile%Close()
    CALL RootZone%AgWaterDemandFile%Close()
    CALL RootZone%LUAreaScaleFactorOutFile%Kill()
    
    !Default other components
    RootZone%NLands              = 0
    RootZone%AgWaterDemandFactor = 1.0
    RootZone%SolverData          = DummySolverData
    
  END SUBROUTINE RootZone_v41_Kill
  
  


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
  ! --- IS LAND USE UPDATED
  ! -------------------------------------------------------------
  FUNCTION RootZone_v41_IsLandUseUpdated(RootZone) RESULT(lUpdated)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    LOGICAL                             :: lUpdated
    
    lUpdated = RootZone%NonPondedAgRootZone%LandUseDataFile%lUpdated       .OR.  &
               RootZone%PondedAgRootZone%LandUseDataFile%lUpdated          .OR.  &
               RootZone%UrbanRootZone%LandUseDataFile%lUpdated             .OR.  &
               RootZone%NVRVRootZone%LandUseDataFile%lUpdated
    
  END FUNCTION RootZone_v41_IsLandUseUpdated
  
  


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
  ! --- GET BUDGET LIST
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetBudget_List(RootZone,iBudgetTypeList,iBudgetLocationTypeList,cBudgetDescriptions,cBudgetFiles)
    CLASS(RootZone_v41_Type),INTENT(IN)      :: RootZone
    INTEGER,ALLOCATABLE,INTENT(OUT)          :: iBudgetTypeList(:),iBudgetLocationTypeList(:)          
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cBudgetDescriptions(:),cBudgetFiles(:)
    
    !Local variables
    INTEGER                  :: iCount,iErrorCode,iTypeList(4),iLocationList(4)
    CHARACTER(LEN=500)       :: cFiles(4)
    CHARACTER(LEN=100)       :: cDescription(4)
    
    !Initialize
    iCount = 0
    DEALLOCATE (iBudgetTypeList , iBudgetLocationTypeList , cBudgetDescriptions , cBudgetFiles , STAT=iErrorCode)
         
    !!Non-ponded ag land and water use budget (ignore for now)
    !IF (RootZone%NonPondedAgRootZone%lLWUseBudRawFile_Defined) THEN
    !    CALL RootZone%NonPondedAgRootZone%LWUseBudRawFile%GetFileName(cFileName)
    !    cFiles(iCount+1)        = cFileName
    !    iTypeList(iCount+1)     = f_iBudgetType_NonPondedCrop_LWU
    !    iLocationList(iCount+1) = f_iLocationType_Subregion
    !    cDescription(iCount+1)  = f_cDescription_NPCrop_LWUBudget
    !    iCount                  = iCount + 1 
    !END IF
    !
    !!Non-ponded ag root zone budget (ignore for now)
    !IF (RootZone%NonPondedAgRootZone%lRootZoneBudRawFile_Defined) THEN
    !    CALL RootZone%NonPondedAgRootZone%RootZoneBudRawFile%GetFileName(cFileName)
    !    cFiles(iCount+1)        = cFileName
    !    iTypeList(iCount+1)     = f_iBudgetType_NonPondedCrop_RZ
    !    iLocationList(iCount+1) = f_iLocationType_Subregion
    !    cDescription(iCount+1)  = f_cDescription_NPCrop_RootZoneBudget
    !    iCount                  = iCount + 1 
    !END IF
    !
    !!Ponded ag land and water use budget (ignore for now)
    !IF (RootZone%PondedAgRootZone%lLWUseBudRawFile_Defined) THEN
    !    CALL RootZone%PondedAgRootZone%LWUseBudRawFile%GetFileName(cFileName)
    !    cFiles(iCount+1)        = cFileName
    !    iTypeList(iCount+1)     = f_iBudgetType_PondedCrop_LWU
    !    iLocationList(iCount+1) = f_iLocationType_Subregion
    !    cDescription(iCount+1)  = f_cDescription_PCrop_LWUBudget
    !    iCount                  = iCount + 1 
    !END IF
    !
    !!Ponded ag root zone budget (ignore for now)
    !IF (RootZone%PondedAgRootZone%lRootZoneBudRawFile_Defined) THEN
    !    CALL RootZone%PondedAgRootZone%RootZoneBudRawFile%GetFileName(cFileName)
    !    cFiles(iCount+1)        = cFileName
    !    iTypeList(iCount+1)     = f_iBudgetType_PondedCrop_RZ
    !    iLocationList(iCount+1) = f_iLocationType_Subregion
    !    cDescription(iCount+1)  = f_cDescription_PCrop_RootZoneBudget
    !    iCount                  = iCount + 1 
    !END IF
    
    !Copy info to return arguments
    ALLOCATE (iBudgetTypeList(iCount) , iBudgetLocationTypeList(iCount) , cBudgetDescriptions(iCount) , cBudgetFiles(iCount))
    iBudgetTypeList         = iTypeList(1:iCount)
    iBudgetLocationTypeList = iLocationList(1:iCount)
    cBudgetDescriptions     = cDescription(1:iCount)
    cBudgetFiles            = cFiles(1:iCount)

  END SUBROUTINE RootZone_v41_GetBudget_List
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF BUDGET FILE COLUMNS (EXCLUDING TIme COLUMN)
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetBudget_NColumns(RootZone,iBudgetType,iLocationIndex,iNCols,iStat)
    CLASS(RootZone_v41_Type),TARGET,INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                         :: iBudgetType,iLocationIndex
    INTEGER,INTENT(OUT)                        :: iNCols,iStat
    
    !LOcal variables
    TYPE(BudgetType),POINTER :: pBudget
    
    !Initialize
    iNCols  =  0
    iStat   =  0
    pBudget => NULL()
    
    SELECT CASE (iBudgetType)
        CASE (f_iBudgetType_LWU)
            IF (RootZone%Flags%LWUseBudRawFile_Defined) pBudget => RootZone%LWUseBudRawFile
            
        CASE (f_iBudgetType_RootZone)
            IF (RootZone%Flags%RootZoneBudRawFile_Defined) pBudget => RootZone%RootZoneBudRawFile
            
        CASE (f_iBudgetType_NonPondedCrop_LWU)  
            IF (RootZone%NonPondedAgRootZone%lLWUseBudRawFile_Defined) pBudget => RootZone%NonPondedAgRootZone%LWUseBudRawFile
            
        CASE (f_iBudgetType_PondedCrop_LWU)
            IF (RootZone%PondedAgRootZone%lLWUseBudRawFile_Defined) pBudget => RootZone%PondedAgRootZone%LWUseBudRawFile

        CASE (f_iBudgetType_NonPondedCrop_RZ) 
            IF (RootZone%NonPondedAgRootZone%lRootZoneBudRawFile_Defined) pBudget => RootZone%NonPondedAgRootZone%RootZoneBudRawFile
            
        CASE (f_iBudgetType_PondedCrop_RZ)
            IF (RootZone%PondedAgRootZone%lRootZoneBudRawFile_Defined) pBudget => RootZone%PondedAgRootZone%RootZoneBudRawFile
    END SELECT
        
    !Get the number of columns (includes Time column)
    IF (ASSOCIATED(pBudget)) THEN
        CALL pBudget%GetNDataColumns(iLocationIndex,iNCols,iStat) 
        !Exclude Time column
        iNCols = iNCols - 1
    END IF
    
    !Clear memory
    NULLIFY (pBudget)
        
  END SUBROUTINE RootZone_v41_GetBudget_NColumns
     
     
  ! -------------------------------------------------------------
  ! --- GET BUDGET COLUMN TITLES (EXCLUDING Time COLUMN)
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetBudget_ColumnTitles(RootZone,iBudgetType,iLocationIndex,cUnitLT,cUnitAR,cUnitVL,cColTitles,iStat)
    CLASS(RootZone_v41_Type),TARGET,INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                         :: iBudgetType,iLocationIndex
    CHARACTER(LEN=*),INTENT(IN)                :: cUnitLT,cUnitAR,cUnitVL
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT)   :: cColTitles(:)
    INTEGER,INTENT(OUT)                        :: iStat
    
    !Local variables
    INTEGER                                       :: iNCols,iErrorCode
    TYPE(BudgetType),POINTER                      :: pBudget
    CHARACTER(LEN=f_iColumnHeaderLen),ALLOCATABLE :: cColTitles_Local(:)
    
    !Initailize
    iStat   =  0
    pBudget => NULL()
    
    SELECT CASE (iBudgetType)
        CASE (f_iBudgetType_LWU)
            IF (RootZone%Flags%LWUseBudRawFile_Defined) pBudget => RootZone%LWUseBudRawFile 
            
        CASE (f_iBudgetType_RootZone)
            IF (RootZone%Flags%RootZoneBudRawFile_Defined) pBudget => RootZone%RootZoneBudRawFile
            
        CASE (f_iBudgetType_NonPondedCrop_LWU)  
            IF (RootZone%NonPondedAgRootZone%lLWUseBudRawFile_Defined) pBudget => RootZone%NonPondedAgRootZone%LWUseBudRawFile
            
        CASE (f_iBudgetType_PondedCrop_LWU)
            IF (RootZone%PondedAgRootZone%lLWUseBudRawFile_Defined) pBudget => RootZone%PondedAgRootZone%LWUseBudRawFile

        CASE (f_iBudgetType_NonPondedCrop_RZ) 
            IF (RootZone%NonPondedAgRootZone%lRootZoneBudRawFile_Defined) pBudget => RootZone%NonPondedAgRootZone%RootZoneBudRawFile
            
        CASE (f_iBudgetType_PondedCrop_RZ)
            IF (RootZone%PondedAgRootZone%lRootZoneBudRawFile_Defined) pBudget => RootZone%PondedAgRootZone%RootZoneBudRawFile
    
    END SELECT
        
    !Return if no Budget file
    IF (.NOT. ASSOCIATED(pBudget)) THEN
        ALLOCATE (cColTitles(0))
        RETURN
    END IF
    
    !Number of columns (includes Time column)
    CALL pBudget%GetNDataColumns(iLocationIndex,iNCols,iStat)
    IF (iStat .NE. 0) RETURN
    
    !Get column titles (includes Time column)
    ALLOCATE (cColTitles_Local(iNCols))
    cColTitles_Local = pBudget%GetFullColumnHeaders(iLocationIndex,iNCols)
    
    !Insert units
    CALL pBudget%ModifyFullColumnHeaders(cUnitLT,cUnitAR,cUnitVL,cColTitles_Local)
    
    !Remove Time column
    iNCols = iNCols - 1
    ALLOCATE (cColTitles(iNCols))
    cColTitles = ADJUSTL(cColTitles_Local(2:))
    
    !Clear memory
    DEALLOCATE (cColTitles_Local , STAT=iErrorCode)
    NULLIFY(pBudget)
               
  END SUBROUTINE RootZone_v41_GetBudget_ColumnTitles
     
     
  ! -------------------------------------------------------------
  ! --- GET MONTHLY BUDGET FLOWS FROM RootZone OBJECT
  ! --- (Assumes cBeginDate and cEndDate are adjusted properly)
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetBudget_MonthlyFlows_GivenRootZone(RootZone,iBudgetType,iLUType,iSubregionIndex,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat)
    CLASS(RootZone_v41_Type),TARGET,INTENT(IN) :: RootZone
    CHARACTER(LEN=*),INTENT(IN)                :: cBeginDate,cEndDate
    INTEGER,INTENT(IN)                         :: iBudgetType,iLUType,iSubregionIndex
    REAL(8),INTENT(IN)                         :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)            :: rFlows(:,:)  !In (column,month) format
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT)   :: cFlowNames(:)
    INTEGER,INTENT(OUT)                        :: iStat
    
    !Local variables
    TYPE(BudgetType),POINTER :: pBudget
    
    !Initailize
    iStat   =  0
    pBudget => NULL()
    
    !Select the Budget file
    SELECT CASE (iBudgetType)
        CASE (f_iBudgetType_LWU)
            IF (RootZone%Flags%LWUseBudRawFile_Defined) pBudget => RootZone%LWUseBudRawFile
        CASE (f_iBudgetType_RootZone)
            IF (RootZone%Flags%RootZoneBudRawFile_Defined) pBudget => RootZone%RootZoneBudRawFile
    END SELECT
        
    !Return if there is no budget file
    IF (.NOT.ASSOCIATED(pBudget)) THEN
        ALLOCATE (rFlows(0,0) , cFlowNames(0))
        RETURN
    END IF
  
    !Get the values
    CALL RootZone_v41_GetBudget_MonthlyFlows_GivenFile(pBudget,iBudgetType,iLUType,iSubregionIndex,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat,RootZone%Logger) 
    
  END SUBROUTINE RootZone_v41_GetBudget_MonthlyFlows_GivenRootZone

  
  ! -------------------------------------------------------------
  ! --- GET MONTHLY BUDGET FLOWS FROM A DEFINED BUDGET FILE
  ! --- (Assumes cBeginDate and cEndDate are adjusted properly)
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetBudget_MonthlyFlows_GivenFile(Budget,iBudgetType,iLUType,iSubregionIndex,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat,Logger)
    TYPE(BudgetType),INTENT(IN)                        :: Budget      !Assumes Budget file is already open
    CHARACTER(LEN=*),INTENT(IN)                        :: cBeginDate,cEndDate
    INTEGER,INTENT(IN)                                 :: iBudgetType,iLUType,iSubregionIndex
    REAL(8),INTENT(IN)                                 :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)                    :: rFlows(:,:)  !In (column,month) format
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT)           :: cFlowNames(:)
    INTEGER,INTENT(OUT)                                :: iStat
    TYPE(MessageLoggerType),OPTIONAL,INTENT(INOUT) :: Logger
    
    !Local variables
    CHARACTER(LEN=ModNameLen+45) :: ThisProcedure = ModName // 'RootZone_v41_GetBudget_MonthlyFlows_GivenFile'
    INTEGER,TARGET               :: iDimActual,iNTimeSteps,                             &
                                    iReadCols_LWU_Ag(5) = [3,4,5,6,7],                  &
                                    iReadCols_LWU_Urb(5) = [13,14,15,16,17],            &
                                    iReadCols_RZ_Ag(9) = [9,10,11,12,13,14,15,16,17],   &
                                    iReadCols_RZ_Urb(8) = [27,28,29,30,31,32,33,34],    &
                                    iReadCols_RZ_NVRV(9) = [41,42,43,44,45,46,47,48,49]
    REAL(8),ALLOCATABLE          :: rValues(:,:)
    INTEGER,POINTER              :: piReadCols(:)
    
    !Number of time steps
    iNTimeSteps = Budget%GetNTimeSteps()

    !Land&Water Use Budget
    IF (iBudgetType .EQ. f_iBudgetType_LWU) THEN
        !Allocate arrays
        ALLOCATE (rValues(6,iNTimeSteps) , cFlowNames(5))  !Adding 1 to the first dimension for Time column; it will be removed later
        
        !Flow names
        cFlowNames     = ''
        cFlowNames(1)  = 'Supply Requirement'      
        cFlowNames(2)  = 'Pumping'                 
        cFlowNames(3)  = 'Deliveries'              
        cFlowNames(4)  = 'Inflow as Surface Runoff'
        cFlowNames(5)  = 'Shortage'

        !Columns to read based on land use type
        SELECT CASE (iLUType)
            CASE (f_iLandUse_Ag)
                piReadCols => iReadCols_LWU_Ag
            CASE (f_iLandUse_Urb)
                piReadCols => iReadCols_LWU_Urb
            CASE (f_iLandUse_NonPondedAg)
                IF (PRESENT(Logger)) THEN
                    CALL Logger%SetLastMessage('Non-ponded-crop-specific Land & Water Use Budget cannot be retrived from the specified budget file!',f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                RETURN
            CASE (f_iLandUse_Rice)
                IF (PRESENT(Logger)) THEN
                    CALL Logger%SetLastMessage('Land & Water Use Budget for rice cannot be retrived from the specified budget file!',f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                RETURN
            CASE (f_iLandUse_Refuge)
                IF (PRESENT(Logger)) THEN
                    CALL Logger%SetLastMessage('Land & Water Use Budget for refuges cannot be retrived from the specified budget file!',f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                RETURN
            CASE (f_iLandUse_NVRV)
                IF (PRESENT(Logger)) THEN
                    CALL Logger%SetLastMessage('Land & Water Use Budget does not exist for native and riparian vegetation!',f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                RETURN
            CASE DEFAULT
                IF (PRESENT(Logger)) THEN
                    CALL Logger%SetLastMessage('Land & Water Use Budget is not available for the selected land use type!',f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                RETURN
        END SELECT

        !Read data
        CALL Budget%ReadData(iSubregionIndex,piReadCols,'1MON',cBeginDate,cEndDate,0d0,0d0,0d0,1d0,1d0,rFactVL,iDimActual,rValues,iStat)
        IF (iStat .NE. 0) RETURN
        
        !Store values in return argument
        ALLOCATE (rFlows(5,iDimActual))
        rFlows(1,:)  = -rValues(2,1:iDimActual)       !Supply Requirement              
        rFlows(2,:)  = rValues(3,1:iDimActual)        !Pumping                          
        rFlows(3,:)  = rValues(4,1:iDimActual)        !Deliveries                       
        rFlows(4,:)  = rValues(5,1:iDimActual)        !Inflow as Surface Runoff         
        rFlows(5,:)  = rValues(6,1:iDimActual)        !Shortage                         

    !Root Zone Budget 
    ELSEIF (iBudgetType .EQ. f_iBudgetType_RootZone) THEN
        !Columns to read based on land use type
        SELECT CASE (iLUType)
            CASE (f_iLandUse_Ag)
                piReadCols => iReadCols_RZ_Ag
                !Allocate arrays
                ALLOCATE (rValues(10,iNTimeSteps) , cFlowNames(8))  !Adding 1 to the first dimension for Time column; it will be removed later
                !Flow names
                cFlowNames     = ''
                cFlowNames(1)  = 'Change in Storage'              
                cFlowNames(2)  = 'Net Gain from Land Expansion'   
                cFlowNames(3)  = 'Infiltration' 
                cFlowNames(4)  = 'GW Inflow'
                cFlowNames(5)  = 'Other Inflow'                   
                cFlowNames(6)  = 'Pond Drain'                     
                cFlowNames(7)  = 'Actual ET'                      
                cFlowNames(8)  = 'Percolation'                    
                !Read data
                CALL Budget%ReadData(iSubregionIndex,piReadCols,'1MON',cBeginDate,cEndDate,0d0,0d0,0d0,1d0,1d0,rFactVL,iDimActual,rValues,iStat)
                IF (iStat .NE. 0) RETURN
                !Store values in return argument
                ALLOCATE (rFlows(8,iDimActual))
                rFlows(1,:)  = rValues(2,1:iDimActual) - rValues(10,1:iDimActual)      !Change in Storage              
                rFlows(2,:)  = rValues(3,1:iDimActual)                                 !Net Gain from Land Expansion          
                rFlows(3,:)  = rValues(4,1:iDimActual)                                 !Infiltration 
                rFlows(4,:)  = rValues(5,1:iDimActual)                                 !GW Inflow                          
                rFlows(5,:)  = rValues(6,1:iDimActual)                                 !Other Inflow                          
                rFlows(6,:)  = -rValues(7,1:iDimActual)                                !Pond Drain                    
                rFlows(7,:)  = -rValues(8,1:iDimActual)                                !Actual ET                     
                rFlows(8,:)  = -rValues(9,1:iDimActual)                                !Percolation                   

            CASE (f_iLandUse_Urb)      
                piReadCols => iReadCols_RZ_Urb
                !Allocate arrays
                ALLOCATE (rValues(9,iNTimeSteps) , cFlowNames(7))  !Adding 1 to the first dimension for Time column; it will be removed later
                !Flow names
                cFlowNames     = ''
                cFlowNames(1)  = 'Change in Storage'              
                cFlowNames(2)  = 'Net Gain from Land Expansion'   
                cFlowNames(3)  = 'Infiltration'                   
                cFlowNames(4)  = 'GW Inflow'
                cFlowNames(5)  = 'Other Inflow'                   
                cFlowNames(6)  = 'Actual ET'                      
                cFlowNames(7)  = 'Percolation'                    
                !Read data
                CALL Budget%ReadData(iSubregionIndex,piReadCols,'1MON',cBeginDate,cEndDate,0d0,0d0,0d0,1d0,1d0,rFactVL,iDimActual,rValues,iStat)
                IF (iStat .NE. 0) RETURN
                !Store values in return argument
                ALLOCATE (rFlows(7,iDimActual))
                rFlows(1,:)  = rValues(2,1:iDimActual) - rValues(9,1:iDimActual)       !Change in Storage              
                rFlows(2,:)  = rValues(3,1:iDimActual)                                 !Net Gain from Land Expansion          
                rFlows(3,:)  = rValues(4,1:iDimActual)                                 !Infiltration                          
                rFlows(4,:)  = rValues(5,1:iDimActual)                                 !GW Inflow                          
                rFlows(5,:)  = rValues(6,1:iDimActual)                                 !Other Inflow                          
                rFlows(6,:)  = -rValues(7,1:iDimActual)                                !Actual ET                     
                rFlows(7,:)  = -rValues(8,1:iDimActual)                                !Percolation                   

            CASE (f_iLandUse_NVRV)
                piReadCols => iReadCols_RZ_NVRV
                !Allocate arrays
                ALLOCATE (rValues(10,iNTimeSteps) , cFlowNames(8))  !Adding 1 to the first dimension for Time column; it will be removed later
                !Flow names
                cFlowNames     = ''
                cFlowNames(1)  = 'Change in Storage'              
                cFlowNames(2)  = 'Net Gain from Land Expansion'   
                cFlowNames(3)  = 'Infiltration'                   
                cFlowNames(4)  = 'GW Inflow'                   
                cFlowNames(5)  = 'Other Inflow'                   
                cFlowNames(6)  = 'Stream Inflow for ET'                   
                cFlowNames(7)  = 'Actual ET'                      
                cFlowNames(8)  = 'Percolation'                    
                !Read data
                CALL Budget%ReadData(iSubregionIndex,piReadCols,'1MON',cBeginDate,cEndDate,0d0,0d0,0d0,1d0,1d0,rFactVL,iDimActual,rValues,iStat)
                IF (iStat .NE. 0) RETURN
                !Store values in return argument
                ALLOCATE (rFlows(8,iDimActual))
                rFlows(1,:)  = rValues(2,1:iDimActual) - rValues(10,1:iDimActual)      !Change in Storage              
                rFlows(2,:)  = rValues(3,1:iDimActual)                                 !Net Gain from Land Expansion          
                rFlows(3,:)  = rValues(4,1:iDimActual)                                 !Infiltration                          
                rFlows(4,:)  = rValues(5,1:iDimActual)                                 !GW Inflow                          
                rFlows(5,:)  = rValues(6,1:iDimActual)                                 !Other Inflow                          
                rFlows(6,:)  = rValues(7,1:iDimActual)                                 !Stream Inflow for ET                          
                rFlows(7,:)  = -rValues(8,1:iDimActual)                                !Actual ET                     
                rFlows(8,:)  = -rValues(9,1:iDimActual)                                !Percolation                   

            CASE (f_iLandUse_NonPondedAg)
                IF (PRESENT(Logger)) THEN
                    CALL Logger%SetLastMessage('Non-ponded-crop-specific Root Zone Budget cannot be retrived from the specified budget file!',f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                RETURN
            CASE (f_iLandUse_Rice)
                IF (PRESENT(Logger)) THEN
                    CALL Logger%SetLastMessage('Root Zone Budget for rice cannot be retrived from the specified budget file!',f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                RETURN
            CASE (f_iLandUse_Refuge)
                IF (PRESENT(Logger)) THEN
                    CALL Logger%SetLastMessage('Root Zone Budget for refuges cannot be retrived from the specified budget file!',f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                RETURN
            CASE DEFAULT
                IF (PRESENT(Logger)) THEN
                    CALL Logger%SetLastMessage('Root Zone Budget is not available for the selected land use type!',f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                RETURN
        END SELECT

    END IF

  END SUBROUTINE RootZone_v41_GetBudget_MonthlyFlows_GivenFile

  
  ! -------------------------------------------------------------
  ! --- GET Annual BUDGET FLOWS FROM RootZone OBJECT
  ! --- (Assumes cBeginDate and cEndDate are adjusted properly)
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetBudget_AnnualFlows_GivenRootZone(RootZone,iBudgetType,iLUType,iSubregionIndex,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat)
    CLASS(RootZone_v41_Type),TARGET,INTENT(IN) :: RootZone
    CHARACTER(LEN=*),INTENT(IN)                :: cBeginDate,cEndDate
    INTEGER,INTENT(IN)                         :: iBudgetType,iLUType,iSubregionIndex
    REAL(8),INTENT(IN)                         :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)            :: rFlows(:,:)  !In (column,month) format
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT)   :: cFlowNames(:)
    INTEGER,INTENT(OUT)                        :: iStat
    
    !Local variables
    TYPE(BudgetType),POINTER :: pBudget
    
    !Initailize
    iStat   =  0
    pBudget => NULL()
    
    !Select the Budget file
    SELECT CASE (iBudgetType)
        CASE (f_iBudgetType_LWU)
            IF (RootZone%Flags%LWUseBudRawFile_Defined) pBudget => RootZone%LWUseBudRawFile
        CASE (f_iBudgetType_RootZone)
            IF (RootZone%Flags%RootZoneBudRawFile_Defined) pBudget => RootZone%RootZoneBudRawFile
    END SELECT
        
    !Return if there is no budget file
    IF (.NOT.ASSOCIATED(pBudget)) THEN
        ALLOCATE (rFlows(0,0) , cFlowNames(0))
        RETURN
    END IF
  
    !Get the values
    CALL RootZone_v41_GetBudget_AnnualFlows_GivenFile(pBudget,iBudgetType,iLUType,iSubregionIndex,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat,RootZone%Logger) 
    
  END SUBROUTINE RootZone_v41_GetBudget_AnnualFlows_GivenRootZone

  
  ! -------------------------------------------------------------
  ! --- GET ANNUAL BUDGET FLOWS FROM A DEFINED BUDGET FILE
  ! --- (Assumes cBeginDate and cEndDate are adjusted properly)
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetBudget_AnnualFlows_GivenFile(Budget,iBudgetType,iLUType,iSubregionIndex,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat,Logger)
    TYPE(BudgetType),INTENT(IN)                        :: Budget      !Assumes Budget file is already open
    CHARACTER(LEN=*),INTENT(IN)                        :: cBeginDate,cEndDate
    INTEGER,INTENT(IN)                                 :: iBudgetType,iLUType,iSubregionIndex
    REAL(8),INTENT(IN)                                 :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)                    :: rFlows(:,:)  !In (column,month) format
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT)           :: cFlowNames(:)
    INTEGER,INTENT(OUT)                                :: iStat
    TYPE(MessageLoggerType),OPTIONAL,INTENT(INOUT) :: Logger
    
    !Local variables
    CHARACTER(LEN=ModNameLen+44) :: ThisProcedure = ModName // 'RootZone_v41_GetBudget_AnnualFlows_GivenFile'
    INTEGER,TARGET               :: iDimActual,iNTimeSteps,                             &
                                    iReadCols_LWU_Ag(5) = [3,4,5,6,7],                  &
                                    iReadCols_LWU_Urb(5) = [13,14,15,16,17],            &
                                    iReadCols_RZ_Ag(9) = [9,10,11,12,13,14,15,16,17],   &
                                    iReadCols_RZ_Urb(8) = [27,28,29,30,31,32,33,34],    &
                                    iReadCols_RZ_NVRV(9) = [41,42,43,44,45,46,47,48,49]
    REAL(8),ALLOCATABLE          :: rValues(:,:)
    INTEGER,POINTER              :: piReadCols(:)
    
    !Number of time steps
    iNTimeSteps = Budget%GetNTimeSteps()

    !Land&Water Use Budget
    IF (iBudgetType .EQ. f_iBudgetType_LWU) THEN
        !Allocate arrays
        ALLOCATE (rValues(6,iNTimeSteps) , cFlowNames(5))  !Adding 1 to the first dimension for Time column; it will be removed later
        
        !Flow names
        cFlowNames     = ''
        cFlowNames(1)  = 'Supply Requirement'      
        cFlowNames(2)  = 'Pumping'                 
        cFlowNames(3)  = 'Deliveries'              
        cFlowNames(4)  = 'Inflow as Surface Runoff'
        cFlowNames(5)  = 'Shortage'

        !Columns to read based on land use type
        SELECT CASE (iLUType)
            CASE (f_iLandUse_Ag)
                piReadCols => iReadCols_LWU_Ag
            CASE (f_iLandUse_Urb)
                piReadCols => iReadCols_LWU_Urb
            CASE (f_iLandUse_NonPondedAg)
                IF (PRESENT(Logger)) THEN
                    CALL Logger%SetLastMessage('Non-ponded-crop-specific Land & Water Use Budget cannot be retrived from the specified budget file!',f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                RETURN
            CASE (f_iLandUse_Rice)
                IF (PRESENT(Logger)) THEN
                    CALL Logger%SetLastMessage('Land & Water Use Budget for rice cannot be retrived from the specified budget file!',f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                RETURN
            CASE (f_iLandUse_Refuge)
                IF (PRESENT(Logger)) THEN
                    CALL Logger%SetLastMessage('Land & Water Use Budget for refuges cannot be retrived from the specified budget file!',f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                RETURN
            CASE (f_iLandUse_NVRV)
                IF (PRESENT(Logger)) THEN
                    CALL Logger%SetLastMessage('Land & Water Use Budget does not exist for native and riparian vegetation!',f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                RETURN
            CASE DEFAULT
                IF (PRESENT(Logger)) THEN
                    CALL Logger%SetLastMessage('Land & Water Use Budget is not available for the selected land use type!',f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                RETURN
        END SELECT

        !Read data
        CALL Budget%ReadData(iSubregionIndex,piReadCols,'1YEAR',cBeginDate,cEndDate,0d0,0d0,0d0,1d0,1d0,rFactVL,iDimActual,rValues,iStat)
        IF (iStat .NE. 0) RETURN
        
        !Store values in return argument
        ALLOCATE (rFlows(5,iDimActual))
        rFlows(1,:)  = -rValues(2,1:iDimActual)       !Supply Requirement              
        rFlows(2,:)  = rValues(3,1:iDimActual)        !Pumping                          
        rFlows(3,:)  = rValues(4,1:iDimActual)        !Deliveries                       
        rFlows(4,:)  = rValues(5,1:iDimActual)        !Inflow as Surface Runoff         
        rFlows(5,:)  = rValues(6,1:iDimActual)        !Shortage                         

    !Root Zone Budget 
    ELSEIF (iBudgetType .EQ. f_iBudgetType_RootZone) THEN
        !Columns to read based on land use type
        SELECT CASE (iLUType)
            CASE (f_iLandUse_Ag)
                piReadCols => iReadCols_RZ_Ag
                !Allocate arrays
                ALLOCATE (rValues(10,iNTimeSteps) , cFlowNames(8))  !Adding 1 to the first dimension for Time column; it will be removed later
                !Flow names
                cFlowNames     = ''
                cFlowNames(1)  = 'Change in Storage'              
                cFlowNames(2)  = 'Net Gain from Land Expansion'   
                cFlowNames(3)  = 'Infiltration' 
                cFlowNames(4)  = 'GW Inflow'
                cFlowNames(5)  = 'Other Inflow'                   
                cFlowNames(6)  = 'Pond Drain'                     
                cFlowNames(7)  = 'Actual ET'                      
                cFlowNames(8)  = 'Percolation'                    
                !Read data
                CALL Budget%ReadData(iSubregionIndex,piReadCols,'1YEAR',cBeginDate,cEndDate,0d0,0d0,0d0,1d0,1d0,rFactVL,iDimActual,rValues,iStat)
                IF (iStat .NE. 0) RETURN
                !Store values in return argument
                ALLOCATE (rFlows(8,iDimActual))
                rFlows(1,:)  = rValues(2,1:iDimActual) - rValues(10,1:iDimActual)      !Change in Storage              
                rFlows(2,:)  = rValues(3,1:iDimActual)                                 !Net Gain from Land Expansion          
                rFlows(3,:)  = rValues(4,1:iDimActual)                                 !Infiltration 
                rFlows(4,:)  = rValues(5,1:iDimActual)                                 !GW Inflow                          
                rFlows(5,:)  = rValues(6,1:iDimActual)                                 !Other Inflow                          
                rFlows(6,:)  = -rValues(7,1:iDimActual)                                !Pond Drain                    
                rFlows(7,:)  = -rValues(8,1:iDimActual)                                !Actual ET                     
                rFlows(8,:)  = -rValues(9,1:iDimActual)                                !Percolation                   

            CASE (f_iLandUse_Urb)      
                piReadCols => iReadCols_RZ_Urb
                !Allocate arrays
                ALLOCATE (rValues(9,iNTimeSteps) , cFlowNames(7))  !Adding 1 to the first dimension for Time column; it will be removed later
                !Flow names
                cFlowNames     = ''
                cFlowNames(1)  = 'Change in Storage'              
                cFlowNames(2)  = 'Net Gain from Land Expansion'   
                cFlowNames(3)  = 'Infiltration'                   
                cFlowNames(4)  = 'GW Inflow'
                cFlowNames(5)  = 'Other Inflow'                   
                cFlowNames(6)  = 'Actual ET'                      
                cFlowNames(7)  = 'Percolation'                    
                !Read data
                CALL Budget%ReadData(iSubregionIndex,piReadCols,'1YEAR',cBeginDate,cEndDate,0d0,0d0,0d0,1d0,1d0,rFactVL,iDimActual,rValues,iStat)
                IF (iStat .NE. 0) RETURN
                !Store values in return argument
                ALLOCATE (rFlows(7,iDimActual))
                rFlows(1,:)  = rValues(2,1:iDimActual) - rValues(9,1:iDimActual)       !Change in Storage              
                rFlows(2,:)  = rValues(3,1:iDimActual)                                 !Net Gain from Land Expansion          
                rFlows(3,:)  = rValues(4,1:iDimActual)                                 !Infiltration                          
                rFlows(4,:)  = rValues(5,1:iDimActual)                                 !GW Inflow                          
                rFlows(5,:)  = rValues(6,1:iDimActual)                                 !Other Inflow                          
                rFlows(6,:)  = -rValues(7,1:iDimActual)                                !Actual ET                     
                rFlows(7,:)  = -rValues(8,1:iDimActual)                                !Percolation                   

            CASE (f_iLandUse_NVRV)
                piReadCols => iReadCols_RZ_NVRV
                !Allocate arrays
                ALLOCATE (rValues(10,iNTimeSteps) , cFlowNames(8))  !Adding 1 to the first dimension for Time column; it will be removed later
                !Flow names
                cFlowNames     = ''
                cFlowNames(1)  = 'Change in Storage'              
                cFlowNames(2)  = 'Net Gain from Land Expansion'   
                cFlowNames(3)  = 'Infiltration'                   
                cFlowNames(4)  = 'GW Inflow'                   
                cFlowNames(5)  = 'Other Inflow'                   
                cFlowNames(6)  = 'Stream Inflow for ET'                   
                cFlowNames(7)  = 'Actual ET'                      
                cFlowNames(8)  = 'Percolation'                    
                !Read data
                CALL Budget%ReadData(iSubregionIndex,piReadCols,'1YEAR',cBeginDate,cEndDate,0d0,0d0,0d0,1d0,1d0,rFactVL,iDimActual,rValues,iStat)
                IF (iStat .NE. 0) RETURN
                !Store values in return argument
                ALLOCATE (rFlows(8,iDimActual))
                rFlows(1,:)  = rValues(2,1:iDimActual) - rValues(10,1:iDimActual)      !Change in Storage              
                rFlows(2,:)  = rValues(3,1:iDimActual)                                 !Net Gain from Land Expansion          
                rFlows(3,:)  = rValues(4,1:iDimActual)                                 !Infiltration                          
                rFlows(4,:)  = rValues(5,1:iDimActual)                                 !GW Inflow                          
                rFlows(5,:)  = rValues(6,1:iDimActual)                                 !Other Inflow                          
                rFlows(6,:)  = rValues(7,1:iDimActual)                                 !Stream Inflow for ET                          
                rFlows(7,:)  = -rValues(8,1:iDimActual)                                !Actual ET                     
                rFlows(8,:)  = -rValues(9,1:iDimActual)                                !Percolation                   

            CASE (f_iLandUse_NonPondedAg)
                IF (PRESENT(Logger)) THEN
                    CALL Logger%SetLastMessage('Non-ponded-crop-specific Root Zone Budget cannot be retrived from the specified budget file!',f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                RETURN
            CASE (f_iLandUse_Rice)
                IF (PRESENT(Logger)) THEN
                    CALL Logger%SetLastMessage('Root Zone Budget for rice cannot be retrived from the specified budget file!',f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                RETURN
            CASE (f_iLandUse_Refuge)
                IF (PRESENT(Logger)) THEN
                    CALL Logger%SetLastMessage('Root Zone Budget for refuges cannot be retrived from the specified budget file!',f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                RETURN
            CASE DEFAULT
                IF (PRESENT(Logger)) THEN
                    CALL Logger%SetLastMessage('Root Zone Budget is not available for the selected land use type!',f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                RETURN
        END SELECT

    END IF
        
  END SUBROUTINE RootZone_v41_GetBudget_AnnualFlows_GivenFile

  
  ! -------------------------------------------------------------
  ! --- GET BUDGET TIME SERIES DATA FOR A SET OF COLUMNS 
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetBudget_TSData(RootZone,iBudgetType,iSubregionIndex,iCols,cBeginDate,cEndDate,cInterval,rFactLT,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,inActualOutput,iStat)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: iBudgetType,iSubregionIndex,iCols(:)
    CHARACTER(LEN=*),INTENT(IN)         :: cBeginDate,cEndDate,cInterval
    REAL(8),INTENT(IN)                  :: rFactLT,rFactAR,rFactVL
    REAL(8),INTENT(OUT)                 :: rOutputDates(:),rOutputValues(:,:)    !rOutputValues is in (timestep,column) format
    INTEGER,INTENT(OUT)                 :: iDataTypes(:),inActualOutput,iStat
    
    SELECT CASE (iBudgetType)
        CASE (f_iBudgetType_NonPondedCrop_LWU , f_iBudgetType_NonPondedCrop_RZ)
            CALL RootZone%NonPondedAgRootZone%GetBudget_TSData(iBudgetType,iSubregionIndex,iCols,cBeginDate,cEndDate,cInterval,rFactLT,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,inActualOutput,iStat)
            
        CASE (f_iBudgetType_PondedCrop_LWU , f_iBudgetType_PondedCrop_RZ)
            CALL RootZone%PondedAgRootZone%GetBudget_TSData(iBudgetType,iSubregionIndex,iCols,cBeginDate,cEndDate,cInterval,rFactLT,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,inActualOutput,iStat)
            
    END SELECT
    
  END SUBROUTINE RootZone_v41_GetBudget_TSData
  
  
  ! -------------------------------------------------------------
  ! --- GET MAX AND MIN NET RETURN FLOW FRACTIONS FOR THE ENTIRE SIMULATION PERIOD
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetMaxAndMinNetReturnFlowFrac(RootZone,FirstTimeStep,rMaxFrac,rMinFrac,iStat)
    CLASS(RootZone_v41_Type)      :: RootZone
    TYPE(TimeStepType),INTENT(IN) :: FirstTimeStep
    REAL(8),INTENT(OUT)           :: rMaxFrac,rMinFrac
    INTEGER,INTENT(OUT)           :: iStat
    
    !Local variables
    REAL(8)                  :: rDummyFactor(1),rMaxFracUrb,rMinFracUrb
    CHARACTER(:),ALLOCATABLE :: cReturnFracFileName,cWorkDirReturn,cReuseFracFileName,cWorkDirReuse
    
    !Initialize
    rMaxFrac = 1.0
    rMinFrac = 0.0
    
    !Filenames and working directories
    CALL RootZone%ReturnFracFile%GetFileName(cReturnFracFileName)
    CALL GetFileDirectory(cReturnFracFileName,cWorkDirReturn)
    CALL RootZone%ReuseFracFile%GetFileName(cReuseFracFileName)
    CALL GetFileDirectory(cReuseFracFileName,cWorkDirReuse)
    
    !Get the min and max return flow fractions from non-ponded ag component
    IF (RootZone%Flags%lNonPondedAg_Defined) &
        CALL RootZone%NonPondedAgRootZone%GetMaxAndMinNetReturnFlowFrac(RootZone%ReturnFracFile,RootZone%ReuseFracFile,FirstTimeStep,rMaxFrac,rMinFrac,iStat)
    
    !Close/open return and reuse fraction files to initialize them
    CALL RootZone%ReturnFracFile%Close()
    CALL RootZone%ReturnFracFile%Init(cReturnFracFileName,cWorkDirReturn,'Return flow fractions data file',FirstTimeStep%TrackTime,1,.FALSE.,rDummyFactor,iStat=iStat)  
    CALL RootZone%ReuseFracFile%Close()
    CALL RootZone%ReuseFracFile%Init(cReuseFracFileName,cWorkDirReuse,'Irrigation water re-use factors file',FirstTimeStep%TrackTime,1,.FALSE.,rDummyFactor,iStat=iStat)  
    
    !Get the min and max return flow fractions from urban component
    IF (RootZone%Flags%lUrban_Defined) THEN
        CALL RootZone%UrbanRootZone%GetMaxAndMinNetReturnFlowFrac(RootZone%ReturnFracFile,RootZone%ReuseFracFile,FirstTimeStep,rMaxFracUrb,rMinFracUrb,iStat)
        IF (RootZone%Flags%lNonPondedAg_Defined) THEN
            rMaxFrac = MAX(rMaxFrac , rMaxFracUrb)
            rMinFrac = MIN(rMinFrac , rMinFracUrb)
        END IF
    END IF
    
    !Close/open return and reuse fraction files to initialize them
    CALL RootZone%ReturnFracFile%Close()
    CALL RootZone%ReturnFracFile%Init(cReturnFracFileName,cWorkDirReturn,'Return flow fractions data file',FirstTimeStep%TrackTime,1,.FALSE.,rDummyFactor,iStat=iStat)  
    CALL RootZone%ReuseFracFile%Close()
    CALL RootZone%ReuseFracFile%Init(cReuseFracFileName,cWorkDirReuse,'Irrigation water re-use factors file',FirstTimeStep%TrackTime,1,.FALSE.,rDummyFactor,iStat=iStat)  
    
  END SUBROUTINE RootZone_v41_GetMaxAndMinNetReturnFlowFrac
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF COLUMNS FOR A ZONE BUDGET
  ! -------------------------------------------------------------
  FUNCTION RootZone_v41_GetZBudget_NColumns(RootZone,iZBudgetType) RESULT(iNCols)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: iZBudgetType
    INTEGER                             :: iNCols
    
    iNCols = 0
    
  END FUNCTION RootZone_v41_GetZBudget_NColumns
     
     
  ! -------------------------------------------------------------
  ! --- GET COLUMN TITLES FOR A ZONE BUDGET
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetZBudget_ColumnTitles(RootZone,iZBudgetType,cUnitAR,cUnitVL,cColTitles,iStat)
    CLASS(RootZone_v41_Type),INTENT(IN)      :: RootZone
    INTEGER,INTENT(IN)                       :: iZBudgetType
    CHARACTER(LEN=*),INTENT(IN)              :: cUnitAR,cUnitVL
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cColTitles(:)
    INTEGER,INTENT(OUT)                      :: iStat
    
    iStat = 0    
    ALLOCATE(cColTitles(0))
        
  END SUBROUTINE RootZone_v41_GetZBudget_ColumnTitles
     
     
  ! -------------------------------------------------------------
  ! --- GET RATIO OF ELEMENT SUPPLIES TO REGIONAL SUPLLIES FOR AG 
  ! -------------------------------------------------------------
  PURE SUBROUTINE RootZone_v41_GetRatio_ElemSupplyToRegionSupply_Ag(RootZone,Ratio)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    REAL(8),INTENT(OUT)                 :: Ratio(:)
    
    Ratio = RootZone%Ratio_ElemSupplyToRegionSupply_Ag
    
  END SUBROUTINE RootZone_v41_GetRatio_ElemSupplyToRegionSupply_Ag
  
  
  ! -------------------------------------------------------------
  ! --- GET RATIO OF ELEMENT SUPPLIES TO REGIONAL SUPPLIES FOR URBAN 
  ! -------------------------------------------------------------
  PURE SUBROUTINE RootZone_v41_GetRatio_ElemSupplyToRegionSupply_Urb(RootZone,Ratio)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    REAL(8),INTENT(OUT)                 :: Ratio(:)
    
    Ratio = RootZone%Ratio_ElemSupplyToRegionSupply_Urb
    
  END SUBROUTINE RootZone_v41_GetRatio_ElemSupplyToRegionSupply_Urb
  
  
  ! -------------------------------------------------------------
  ! --- GET ACTUAL RIPARIAN ET TAKEN OUT OF EACH STREAM NODE 
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetActualRiparianET_AtStrmNodes(RootZone,QRVET)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    REAL(8),INTENT(OUT)                 :: QRVET(:)
    
    IF (RootZone%Flags%lNVRV_Defined) THEN
        CALL RootZone%NVRVRootZone%GetActualET_AtStrmNodes(QRVET)
    ELSE
        QRVET = 0.0
    END IF
    
  END SUBROUTINE RootZone_v41_GetActualRiparianET_AtStrmNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET ACTUAL RIPARIAN ET ACCUMULATED TO EACH ELEMENT 
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetActualRiparianET_AtElements(RootZone,RVETAtElems)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    REAL(8),INTENT(OUT)                 :: RVETAtElems(:)
    
    IF (RootZone%Flags%lNVRV_Defined) THEN
        IF (RootZone%NVRVRootZone%lRVETFromStrm_Simulated) THEN
            CALL RootZone%NVRVRootZone%RVETFromStrm%GetActualET_AtElements(RVETAtElems)
        ELSE
            RVETAtElems = 0.0
        END IF
    ELSE
        RVETAtElems = 0.0
    END IF
    
  END SUBROUTINE RootZone_v41_GetActualRiparianET_AtElements
  
  
  ! -------------------------------------------------------------
  ! --- GET ACTUAL ET FROM GW AT EACH ELEMENT 
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetActualETFromGW_AtElems(RootZone,NElements,ETFromGW_Actual)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: NElements
    REAL(8),INTENT(OUT)                 :: ETFromGW_Actual(NElements)
    
    !Local variables
    INTEGER :: indxElem
    
    !Initialize
    ETFromGW_Actual = 0.0
    
    !Return if ET from GW is not simulated
    IF (.NOT. RootZone%Flags%lComputeETFromGW) RETURN
    
    !From non-ponded ag
    IF (RootZone%Flags%lNonPondedAg_Defined) THEN
        DO indxElem=1,NElements
            ETFromGW_Actual(indxElem) = SUM(RootZone%NonPondedAgRootZone%Crops%ETFromGW_Actual(:,indxElem))
        END DO
    END IF
    
    !From ponded ag
    IF (RootZone%Flags%lPondedAg_Defined) THEN
        DO indxElem=1,NElements
            ETFromGW_Actual(indxElem) = ETFromGW_Actual(indxElem) + SUM(RootZone%PondedAgRootZone%Crops%ETFromGW_Actual(:,indxElem))
        END DO
    END IF

    !From urban lands
    IF (RootZone%Flags%lUrban_Defined) THEN
        DO indxElem=1,NElements
            ETFromGW_Actual(indxElem) = ETFromGW_Actual(indxElem) + RootZone%UrbanRootZone%UrbData%ETFromGW_Actual(indxElem,1)
        END DO
    END IF

    !From native and riparian vegetation lands
    IF (RootZone%Flags%lNVRV_Defined) THEN
        DO indxElem=1,NElements
            ETFromGW_Actual(indxElem) = ETFromGW_Actual(indxElem) + SUM(RootZone%NVRVRootZone%NVRV%ETFromGW_Actual(:,indxElem))
        END DO
    END IF
    
  END SUBROUTINE RootZone_v41_GetActualETFromGW_AtElems
  
  
  ! -------------------------------------------------------------
  ! --- GET TOTAL AG OR URBAN SUPPLIES TO ELEMENTS 
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetWaterSupply(RootZone,AppGrid,iSupplyFor,rSupply)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    INTEGER,INTENT(IN)                  :: iSupplyFor
    REAL(8)                             :: rSupply(:)
    
    !Local variables
    REAL(8) :: NonPondedAgSupply(RootZone%NonPondedAgRootZone%NCrops,AppGrid%NElements), &
               PondedAgSupply(RootZone%PondedAgRootZone%iNCrops,AppGrid%NElements)     , &
               UrbSupply(1,AppGrid%NElements)
    
    !Ag supply
    IF (iSupplyFor .EQ. f_iLandUse_Ag) THEN
        !Supply as pumping and diversions
        rSupply = RootZone%ElemSupply%Diversion_Ag + RootZone%ElemSupply%Pumping_Ag
        
        !Compute non-ponded ag supplies in terms of runoff from upstream elements
        IF (RootZone%Flags%lNonPondedAg_Defined) THEN
          CALL ComputeUpstrmElemRunoffToLandUse(AppGrid,RootZone%ElemSupply%UpstrmRunoff,RootZone,f_iLandUse_NonPondedAg,NonPondedAgSupply)
          rSupply = rSupply + SUM(NonPondedAgSupply , DIM=1)
        END IF
        
        !Compute ponded ag supplies in terms of runoff from upstream elements
        IF (RootZone%Flags%lPondedAg_Defined) THEN
          CALL ComputeUpstrmElemRunoffToLandUse(AppGrid,RootZone%ElemSupply%UpstrmRunoff,RootZone,f_iLandUse_PondedAg,PondedAgSupply)
          rSupply = rSupply + SUM(PondedAgSupply , DIM=1)
        END IF
    
    
    !Urban supply
    ELSE
        !Supply as pumping and diversions
        rSupply = RootZone%ElemSupply%Diversion_Urb + RootZone%ElemSupply%Pumping_Urb
        
        !Compute urban supplies in terms of runoff from upstream elements
        IF (RootZone%Flags%lUrban_Defined) THEN
          CALL ComputeUpstrmElemRunoffToLandUse(AppGrid,RootZone%ElemSupply%UpstrmRunoff,RootZone,f_iLandUse_Urb,UrbSupply)
          rSupply = rSupply + UrbSupply(1,:)
        END IF
    END IF
    
  END SUBROUTINE RootZone_v41_GetWaterSupply
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF DEMAND CALCULATION LOCATIONS
  ! -------------------------------------------------------------
  PURE FUNCTION RootZone_v41_GetNDemandLocations(RootZone) RESULT(NLocations)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER                             :: NLocations
    
    NLocations = SIZE(RootZone%ElemSupply)
    
  END FUNCTION RootZone_v41_GetNDemandLocations
  
  
  ! -------------------------------------------------------------
  ! --- GET LAND USE CODES FOR A GIVEN LAND USE TYPE
  ! -------------------------------------------------------------
  PURE SUBROUTINE RootZone_v41_GetLandUseCodes(RootZone,iLUType,cCodes)
    CLASS(RootZone_v41_Type),INTENT(IN)        :: RootZone
    INTEGER,INTENT(IN)                         :: iLUType 
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(INOUT) :: cCodes(:)
    
    SELECT CASE (iLUType)
        CASE (f_iLandUse_NonPondedAg)
            IF (RootZone%Flags%lNonPondedAg_Defined) THEN
                ALLOCATE (cCodes(RootZone%NonPondedAgRootZone%NCrops))
                cCodes = ''
                cCodes = RootZone%NonPondedAgRootZone%CropCodes
            ELSE
                ALLOCATE (cCodes(0))
            END IF
        
        CASE (f_iLandUse_PondedAg)
            IF (RootZone%Flags%lPondedAg_Defined) THEN
                ALLOCATE (cCodes(RootZone%PondedAgRootZone%iNCrops))
                cCodes = ''
                cCodes = RootZone%PondedAgRootZone%cCropCodes
            ELSE
                ALLOCATE (cCodes(0))
            END IF
            
        CASE (f_iLandUse_Urb)
            IF (RootZone%Flags%lUrban_Defined) THEN
                ALLOCATE (cCodes(1))
                cCodes = 'UR'
            ELSE
                ALLOCATE (cCodes(0))
            END IF
            
        CASE (f_iLandUse_NVRV)
            IF (RootZone%Flags%lNVRV_Defined) THEN
                ALLOCATE (cCodes(RootZone%NVRVRootZone%iNNVRV))
                cCodes = ''
                cCodes = RootZone%NVRVRootZone%cVegCodes
            ELSE
                ALLOCATE (cCodes(0))
            END IF
            
        CASE DEFAULT
            ALLOCATE (cCodes(0))
            
    END SELECT
    
  END SUBROUTINE RootZone_v41_GetLandUseCodes
  
  
  ! -------------------------------------------------------------
  ! --- GET PRECIPITATION AT ALL ELEMENTS FOR A SPECIFIED LAND USE TYPE AT EACH LAND USE
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementPrecip_ForLUType_AtEachLU(RootZone,iLUType,rPrecip)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: iLUType
    REAL(8),INTENT(OUT)                 :: rPrecip(:,:)

    !Local variables
    INTEGER :: indxElem
    
    SELECT CASE (iLUType)
        CASE (f_iLandUse_NonPondedAg)
            IF (RootZone%Flags%lPondedAg_Defined) THEN
                DO indxElem=1,SIZE(RootZone%ElemPrecipData)
                    rPrecip(:,indxElem) = RootZone%ElemPrecipData(indxElem)%Precip * RootZone%NonPondedAgRootZone%Crops%Area(:,indxElem)
                END DO
            ELSE
                rPrecip = 0.0
            END IF
            
        CASE (f_iLandUse_PondedAg)
            IF (RootZone%Flags%lPondedAg_Defined) THEN
                DO indxElem=1,SIZE(RootZone%ElemPrecipData)
                    rPrecip(:,indxElem) = RootZone%ElemPrecipData(indxElem)%Precip * RootZone%PondedAgRootZone%Crops%Area(:,indxElem)
                END DO
            ELSE
                rPrecip = 0.0
            END IF

        CASE (f_iLandUse_Urb)
            IF (RootZone%Flags%lUrban_Defined) THEN
                rPrecip(1,:) = RootZone%ElemPrecipData%Precip * RootZone%UrbanRootZone%UrbData%Area(:,1) 
            ELSE
                rPrecip = 0.0
            END IF
            
        CASE (f_iLandUse_NVRV)
            IF (RootZone%Flags%lNVRV_Defined) THEN
                DO indxElem=1,SIZE(RootZone%ElemPrecipData)
                    rPrecip(:,indxElem) = RootZone%ElemPrecipData(indxElem)%Precip * RootZone%NVRVRootZone%NVRV%Area(:,indxElem) 
                END DO
            ELSE
                rPrecip = 0.0
            END IF
            
        CASE DEFAULT
            rPrecip = 0.0
            
    END SELECT
        
  END SUBROUTINE RootZone_v41_GetElementPrecip_ForLUType_AtEachLU
  
    
  ! -------------------------------------------------------------
  ! --- GET RUNOFF AT ALL ELEMENTS
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementRunoff(RootZone,iElemRegions,rRunoff)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: iElemRegions(:)  !Not used in this version
    REAL(8),INTENT(OUT)                 :: rRunoff(:)

    !Non-ponded ag
    IF (RootZone%Flags%lNonPondedAg_Defined) THEN
        rRunoff = SUM(RootZone%NonPondedAgRootZone%Crops%Runoff , DIM=1) 
    ELSE
        rRunoff = 0.0
    END IF

    !Ponded ag
    IF (RootZone%Flags%lPondedAg_Defined) rRunoff = rRunoff + SUM(RootZone%PondedAgRootZone%Crops%Runoff , DIM=1) 
    
    !Urban
    IF (RootZone%Flags%lUrban_Defined) rRunoff = rRunoff + RootZone%UrbanRootZone%UrbData%Runoff(:,1) 

    !Native and riparian vegetation areas
    IF (RootZone%Flags%lNVRV_Defined) rRunoff = rRunoff + SUM(RootZone%NVRVRootZone%NVRV%Runoff , DIM=1) 
    
  END SUBROUTINE RootZone_v41_GetElementRunoff
  
  
  ! -------------------------------------------------------------
  ! --- GET RAINFALL RUNOFF AT ALL ELEMENTS FOR A SPECIFIED LAND USE TYPE AT EACH LAND USE
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementRunoff_ForLUType_AtEachLU(RootZone,iLUType,rRunoff)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: iLUType
    REAL(8),INTENT(OUT)                 :: rRunoff(:,:)

    SELECT CASE (iLUType)
        CASE (f_iLandUse_NonPondedAg)
            IF (RootZone%Flags%lPondedAg_Defined) THEN
                rRunoff = RootZone%NonPondedAgRootZone%Crops%Runoff
            ELSE
                rRunoff = 0.0
            END IF
            
        CASE (f_iLandUse_PondedAg)
            IF (RootZone%Flags%lPondedAg_Defined) THEN
                rRunoff = RootZone%PondedAgRootZone%Crops%Runoff 
            ELSE
                rRunoff = 0.0
            END IF

        CASE (f_iLandUse_Urb)
            IF (RootZone%Flags%lUrban_Defined) THEN
                rRunoff(1,:) = RootZone%UrbanRootZone%UrbData%Runoff(:,1) 
            ELSE
                rRunoff = 0.0
            END IF
            
        CASE (f_iLandUse_NVRV)
            IF (RootZone%Flags%lNVRV_Defined) THEN
                rRunoff = RootZone%NVRVRootZone%NVRV%Runoff
            ELSE
                rRunoff = 0.0
            END IF
            
        CASE DEFAULT
            rRunoff = 0.0
            
    END SELECT
        
  END SUBROUTINE RootZone_v41_GetElementRunoff_ForLUType_AtEachLU
  
    
  ! -------------------------------------------------------------
  ! --- GET APPLIED WATER AT ALL ELEMENTS
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementAppliedWater(RootZone,iElemRegions,rAW)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: iElemRegions(:)  !Not used in this version
    REAL(8),INTENT(OUT)                 :: rAW(:)

    rAW = RootZone%ElemSupply%Diversion_Ag   &
        + RootZone%ElemSupply%Diversion_Urb  &
        + RootZone%ElemSupply%Pumping_Ag     &
        + RootZone%ElemSupply%Pumping_Urb

  END SUBROUTINE RootZone_v41_GetElementAppliedWater
    
  
  ! -------------------------------------------------------------
  ! --- GET APPLIED WATER AT ALL ELEMENTS FOR A SPECIFIED LAND USE TYPE
  ! -------------------------------------------------------------
  RECURSIVE SUBROUTINE RootZone_v41_GetElementAppliedWater_ForLUType(RootZone,iLUType,rAW)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: iLUType
    REAL(8),INTENT(OUT)                 :: rAW(:)
    
    !Local variables
    INTEGER :: iNRice
    REAL(8) :: rAW_Work(SIZE(rAW)),rDemandFrac(SIZE(rAW))

    SELECT CASE (iLUType)
        CASE (f_iLandUse_Ag)
            rAW = RootZone%ElemSupply%Diversion_Ag   &
                + RootZone%ElemSupply%Pumping_Ag     
            
        CASE (f_iLandUse_NonPondedAg)
            IF (RootZone%Flags%lNonPondedAg_Defined) THEN
                rDemandFrac = SUM(RootZone%NonPondedAgRootZone%Crops%ElemDemandFrac_Ag , DIM=1)     !Ratio of non-ponded crop demand to the total ag demand in the element
                rAW         = (RootZone%ElemSupply%Pumping_Ag + RootZone%ElemSupply%Diversion_Ag) * rDemandFrac
            ELSE
                rAW = 0.0
            END IF
            
        CASE (f_iLandUse_PondedAg)
            CALL RootZone%GetElementAppliedWater_ForLUType(f_iLandUse_Rice,rAW_Work)
            CALL RootZone%GetElementAppliedWater_ForLUType(f_iLandUse_Refuge,rAW)
            rAW = rAW + rAW_Work
            
        CASE (f_iLandUse_Rice)
            IF (RootZone%Flags%lPondedAg_Defined) THEN
                iNRice      = RootZone%PondedAgRootZone%iNRice
                rDemandFrac = SUM(RootZone%PondedAgRootZone%Crops%ElemDemandFrac_Ag(1:iNRice,:), DIM=1)          !Ratio of rice demand to the total ag demand in the element
                rAW         = (RootZone%ElemSupply%Pumping_Ag + RootZone%ElemSupply%Diversion_Ag) * rDemandFrac
            ELSE
                rAW = 0.0
            END IF
            
        CASE (f_iLandUse_Refuge)
            IF (RootZone%Flags%lPondedAg_Defined) THEN
                iNRice      = RootZone%PondedAgRootZone%iNRice
                rDemandFrac = SUM(RootZone%PondedAgRootZone%Crops%ElemDemandFrac_Ag(iNRice+1:,:), DIM=1)          !Ratio of rice demand to the total ag demand in the element
                rAW         = (RootZone%ElemSupply%Pumping_Ag + RootZone%ElemSupply%Diversion_Ag) * rDemandFrac
            ELSE
                rAW = 0.0
            END IF
            
        CASE (f_iLandUse_Urb)
            rAW = RootZone%ElemSupply%Diversion_Urb  &
                + RootZone%ElemSupply%Pumping_Urb
            
        CASE (f_iLandUse_UrbIn)
            IF (RootZone%Flags%lUrban_Defined) THEN
                rAW_Work = RootZone%ElemSupply%Diversion_Urb + RootZone%ElemSupply%Pumping_Urb
                CALL RootZone%UrbanRootZone%GetElementAppliedWater(rAW_Work,f_iLandUse_UrbIn,rAW)
            ELSE
                rAW = 0.0
            END IF
            
        CASE (f_iLandUse_UrbOut)
            IF (RootZone%Flags%lUrban_Defined) THEN
                rAW_Work = RootZone%ElemSupply%Diversion_Urb + RootZone%ElemSupply%Pumping_Urb
                CALL RootZone%UrbanRootZone%GetElementAppliedWater(rAW_Work,f_iLandUse_UrbOut,rAW)
            ELSE
                rAW = 0.0
            END IF
            
        CASE DEFAULT
            rAW = 0.0
    END SELECT

  END SUBROUTINE RootZone_v41_GetElementAppliedWater_ForLUType

  
  ! -------------------------------------------------------------
  ! --- GET APPLIED WATER AT ALL ELEMENTS FOR A SPECIFIED LAND USE TYPE AT EACH LU
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementAppliedWater_ForLUType_AtEachLU(RootZone,iLUType,rAW)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: iLUType
    REAL(8),INTENT(OUT)                 :: rAW(:,:)
    
    !Local variables
    INTEGER :: indxElem

    SELECT CASE (iLUType)
        CASE (f_iLandUse_NonPondedAg)
            IF (RootZone%Flags%lNonPondedAg_Defined) THEN
                DO indxElem=1,SIZE(rAW,DIM=2)
                    rAW(:,indxElem) = (RootZone%ElemSupply(indxElem)%Pumping_Ag + RootZone%ElemSupply(indxElem)%Diversion_Ag) * RootZone%NonPondedAgRootZone%Crops%ElemDemandFrac_Ag(:,indxElem)
                END DO
            ELSE
                rAW = 0.0
            END IF
            
        CASE (f_iLandUse_PondedAg)
            IF (RootZone%Flags%lPondedAg_Defined) THEN
                DO indxElem=1,SIZE(rAW,DIM=2)
                    rAW(:,indxElem) = (RootZone%ElemSupply(indxElem)%Pumping_Ag + RootZone%ElemSupply(indxElem)%Diversion_Ag) * RootZone%PondedAgRootZone%Crops%ElemDemandFrac_Ag(:,indxElem)
                END DO
            ELSE
                rAW = 0.0
            END IF
            
        CASE (f_iLandUse_Urb)
            rAW(1,:) = RootZone%ElemSupply%Diversion_Urb  &
                     + RootZone%ElemSupply%Pumping_Urb
            
        CASE DEFAULT
            rAW = 0.0
    END SELECT

  END SUBROUTINE RootZone_v41_GetElementAppliedWater_ForLUType_AtEachLU

  
  ! -------------------------------------------------------------
  ! --- GET RETURN FLOW AT ALL ELEMENTS
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementReturnFlow(RootZone,iElemRegions,rReturn)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: iElemRegions(:)  !Not used in this version
    REAL(8),INTENT(OUT)                 :: rReturn(:)

    !Non-ponded ag
    IF (RootZone%Flags%lNonPondedAg_Defined) THEN
        rReturn = SUM(RootZone%NonPondedAgRootZone%Crops%ReturnFlow , DIM=1) 
    ELSE
        rReturn = 0.0
    END IF

    !Ponded ag
    IF (RootZone%Flags%lPondedAg_Defined) rReturn = rReturn + SUM(RootZone%PondedAgRootZone%Crops%ReturnFlow , DIM=1) 
    
    !Urban
    IF (RootZone%Flags%lUrban_Defined) rReturn = rReturn + RootZone%UrbanRootZone%UrbData%ReturnFlowIn(:,1) + RootZone%UrbanRootZone%UrbData%ReturnFlowOut(:,1)

  END SUBROUTINE RootZone_v41_GetElementReturnFlow
  
  
  ! -------------------------------------------------------------
  ! --- GET RETURN FLOW AT ALL ELEMENTS FOR A SPECIFIED LAND USE TYPE
  ! -------------------------------------------------------------
  RECURSIVE SUBROUTINE RootZone_v41_GetElementReturnFlow_ForLUType(RootZone,iLUType,rReturn)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: iLUType
    REAL(8),INTENT(OUT)                 :: rReturn(:)

    !Local variables
    INTEGER :: iNRice 
    REAL(8) :: rReturn_Work(SIZE(rReturn))
    
    SELECT CASE (iLUType)
        CASE (f_iLandUse_Ag)
            CALL RootZone%GetElementReturnFlow_ForLUType(f_iLandUse_NonPondedAg,rReturn_Work)
            CALL RootZone%GetElementReturnFlow_ForLUType(f_iLandUse_PondedAg,rReturn)
            rReturn = rReturn + rReturn_Work
            
        CASE (f_iLandUse_NonPondedAg)
            IF (RootZone%Flags%lNonPondedAg_Defined) THEN
                rReturn = SUM(RootZone%NonPondedAgRootZone%Crops%ReturnFlow , DIM=1) 
            ELSE
                rReturn = 0.0
            END IF
            
        CASE (f_iLandUse_PondedAg)
            IF (RootZone%Flags%lPondedAg_Defined) THEN
                rReturn = SUM(RootZone%PondedAgRootZone%Crops%ReturnFlow , DIM=1) 
            ELSE
                rReturn = 0.0
            END IF

        CASE (f_iLandUse_Rice)
            IF (RootZone%Flags%lPondedAg_Defined) THEN
                iNRice  = RootZone%PondedAgRootZone%iNRice
                rReturn = SUM(RootZone%PondedAgRootZone%Crops%ReturnFlow(1:iNRice,:) , DIM=1) 
            ELSE
                rReturn = 0.0
            END IF
    
        CASE (f_iLandUse_Refuge)
            IF (RootZone%Flags%lPondedAg_Defined) THEN
                iNRice  = RootZone%PondedAgRootZone%iNRice
                rReturn = SUM(RootZone%PondedAgRootZone%Crops%ReturnFlow(iNRice+1:,:) , DIM=1) 
            ELSE
                rReturn = 0.0
            END IF
    
        CASE (f_iLandUse_Urb)
            IF (RootZone%Flags%lUrban_Defined) THEN
                rReturn = RootZone%UrbanRootZone%UrbData%ReturnFlowIn(:,1)   &
                        + RootZone%UrbanRootZone%UrbData%ReturnFlowOut(:,1)
            ELSE
                rReturn = 0.0
            END IF
            
        CASE (f_iLandUse_UrbIn)
            IF (RootZone%Flags%lUrban_Defined) THEN
                rReturn = RootZone%UrbanRootZone%UrbData%ReturnFlowIn(:,1) 
            ELSE
                rReturn = 0.0
            END IF
    
        CASE (f_iLandUse_UrbOut)
            IF (RootZone%Flags%lUrban_Defined) THEN
                rReturn = RootZone%UrbanRootZone%UrbData%ReturnFlowOut(:,1)
            ELSE
                rReturn = 0.0
            END IF
    
        CASE DEFAULT
            rReturn = 0.0
            
    END SELECT
        
  END SUBROUTINE RootZone_v41_GetElementReturnFlow_ForLUType
  
  
  ! -------------------------------------------------------------
  ! --- GET RETURN FLOW AT ALL ELEMENTS FOR A SPECIFIED LAND USE TYPE AT EACH LAND USE
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementReturnFlow_ForLUType_AtEachLU(RootZone,iLUType,rReturn)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: iLUType
    REAL(8),INTENT(OUT)                 :: rReturn(:,:)

    SELECT CASE (iLUType)
        CASE (f_iLandUse_NonPondedAg)
            IF (RootZone%Flags%lNonPondedAg_Defined) THEN
                rReturn = RootZone%NonPondedAgRootZone%Crops%ReturnFlow  
            ELSE
                rReturn = 0.0
            END IF
            
        CASE (f_iLandUse_PondedAg)
            IF (RootZone%Flags%lPondedAg_Defined) THEN
                rReturn = RootZone%PondedAgRootZone%Crops%ReturnFlow  
            ELSE
                rReturn = 0.0
            END IF

        CASE (f_iLandUse_Urb)
            IF (RootZone%Flags%lUrban_Defined) THEN
                rReturn(1,:) = RootZone%UrbanRootZone%UrbData%ReturnFlowIn(:,1)   &
                             + RootZone%UrbanRootZone%UrbData%ReturnFlowOut(:,1)
            ELSE
                rReturn = 0.0
            END IF
            
        CASE DEFAULT
            rReturn = 0.0
            
    END SELECT
        
  END SUBROUTINE RootZone_v41_GetElementReturnFlow_ForLUType_AtEachLU
  
  
  ! -------------------------------------------------------------
  ! --- GET PRECIP INFILTRATION AT ALL ELEMENTS
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementPrecipInfilt(RootZone,ElemRegion,PrecipInfilt)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: ElemRegion(:)   !Not used in this version
    REAL(8)                             :: PrecipInfilt(:)
    
    !From non-ponded ag
    IF (RootZone%Flags%lNonPondedAg_Defined) THEN
        PrecipInfilt = SUM(RootZone%NonPondedAgRootZone%Crops%PrecipInfilt * RootZone%NonPondedAgRootZone%Crops%Area, DIM=1)
    ELSE
        PrecipInfilt = 0.0
    END IF
    
    !From ponded ag
    IF (RootZone%Flags%lPondedAg_Defined) &
        PrecipInfilt = PrecipInfilt + SUM(RootZone%PondedAgRootZone%Crops%PrecipInfilt * RootZone%PondedAgRootZone%Crops%Area, DIM=1)
    
    !From urban
    IF (RootZone%Flags%lUrban_Defined) &
        PrecipInfilt = PrecipInfilt + RootZone%UrbanRootZone%UrbData%PrecipInfilt(:,1) * RootZone%UrbanRootZone%UrbData%Area(:,1) * RootZone%UrbanRootZone%UrbData%PerviousFrac(:,1)
    
    !From native and riparian veg
    IF (RootZone%Flags%lNVRV_Defined) &
        PrecipInfilt = PrecipInfilt + SUM(RootZone%NVRVRootZone%NVRV%PrecipInfilt * RootZone%NVRVRootZone%NVRV%Area, DIM=1)
    
  END SUBROUTINE RootZone_v41_GetElementPrecipInfilt
  
  
  ! -------------------------------------------------------------
  ! --- GET INFILTRATION DUE TO PRECIP AND APPLIED WATER AT ALL ELEMENTS
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementInfilt(RootZone,iElemRegion,rInfilt)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: iElemRegion(:)    !Not used in this version
    REAL(8),INTENT(OUT)                 :: rInfilt(:)
    
    !From non-ponded ag
    IF (RootZone%Flags%lNonPondedAg_Defined) THEN
        rInfilt = SUM( RootZone%NonPondedAgRootZone%Crops%PrecipInfilt + RootZone%NonPondedAgRootZone%Crops%IrigInfilt , DIM=1 )
    ELSE
        rInfilt = 0.0
    END IF
    
    !From ponded ag
    IF (RootZone%Flags%lPondedAg_Defined) &
        rInfilt = rInfilt + SUM( RootZone%PondedAgRootZone%Crops%PrecipInfilt + RootZone%PondedAgRootZone%Crops%IrigInfilt , DIM=1)
    
    !From urban
    IF (RootZone%Flags%lUrban_Defined) &
        rInfilt = rInfilt + RootZone%UrbanRootZone%UrbData%PrecipInfilt(:,1) + RootZone%UrbanRootZone%UrbData%IrigInfilt(:,1)
    
    !From native and riparian veg
    IF (RootZone%Flags%lNVRV_Defined) &
        rInfilt = rInfilt + SUM(RootZone%NVRVRootZone%NVRV%PrecipInfilt , DIM=1)   
    
  END SUBROUTINE RootZone_v41_GetElementInfilt
  
  
  ! -------------------------------------------------------------
  ! --- GET ACTUAL ET AT ALL ELEMENTS
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementActualET(RootZone,ElemRegion,ET)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: ElemRegion(:)   !Not used in this version
    REAL(8)                             :: ET(:)
    
    !From non-ponded ag
    IF (RootZone%Flags%lNonPondedAg_Defined) THEN
        ET = SUM(RootZone%NonPondedAgRootZone%Crops%ETa , DIM=1)
    ELSE
        ET = 0.0
    END IF
    
    !From ponded ag
    IF (RootZone%Flags%lPondedAg_Defined) &
        ET = ET + SUM(RootZone%PondedAgRootZone%Crops%ETa , DIM=1)
    
    !From urban
    IF (RootZone%Flags%lUrban_Defined) &
        ET = ET + RootZone%UrbanRootZone%UrbData%ETa(:,1) 
    
    !From native and riparian veg
    IF (RootZone%Flags%lNVRV_Defined) &
        ET = ET + SUM(RootZone%NVRVRootZone%NVRV%ETa, DIM=1)
    
  END SUBROUTINE RootZone_v41_GetElementActualET
  
  
  ! -------------------------------------------------------------
  ! --- GET ACTUAL ET AT ALL ELEMENTS FOR A SPECIFIED LAND USE TYPE AT EACH LAND USE
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementActualET_ForLUType_AtEachLU(RootZone,iLUType,rET)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: iLUType
    REAL(8),INTENT(OUT)                 :: rET(:,:)
    
    SELECT CASE (iLUType)
        CASE (f_iLandUse_NonPondedAg)
            IF (RootZone%Flags%lNonPondedAg_Defined) THEN
                rET = RootZone%NonPondedAgRootZone%Crops%ETa
            ELSE
                rET = 0.0
            END IF
            
        CASE (f_iLandUse_PondedAg)
            IF (RootZone%Flags%lPondedAg_Defined) THEN
                rET = RootZone%PondedAgRootZone%Crops%ETa 
            ELSE
                rET = 0.0
            END IF

        CASE (f_iLandUse_Urb)
            IF (RootZone%Flags%lUrban_Defined) THEN
                rET(1,:) = RootZone%UrbanRootZone%UrbData%ETa(:,1) 
            ELSE
                rET = 0.0
            END IF
            
        CASE (f_iLandUse_NVRV)
            IF (RootZone%Flags%lNVRV_Defined) THEN
                rET = RootZone%NVRVRootZone%NVRV%ETa
            ELSE
                rET = 0.0
            END IF
     END SELECT
            
  END SUBROUTINE RootZone_v41_GetElementActualET_ForLUType_AtEachLU
  
  
  ! -------------------------------------------------------------
  ! --- GET POND DRAIN AT ALL ELEMENTS
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementPondDrain(RootZone,rDrain)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    REAL(8),INTENT(OUT)                 :: rDrain(:)

    IF (RootZone%Flags%lPondedAg_Defined) THEN
        rDrain = SUM(RootZone%PondedAgRootZone%Crops%Drain , DIM=1) 
    ELSE
        rDrain = 0.0
    END IF
    
  END SUBROUTINE RootZone_v41_GetElementPondDrain
  
  
  ! -------------------------------------------------------------
  ! --- GET POND DRAIN AT ALL ELEMENTS FOR A SPECIFIED LAND USE TYPE
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementPondDrain_ForLUType(RootZone,iLUType,rDrain)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: iLUType
    REAL(8),INTENT(OUT)                 :: rDrain(:)

    !Local variables
    INTEGER :: iNRice
    
    !Return if ponded crops are not simulated
    IF (.NOT. RootZone%Flags%lPondedAg_Defined) THEN
        rDrain = 0.0
        RETURN
    END IF
    
    !Proceed according to land use type
    SELECT CASE(iLUType)
        CASE (f_iLandUse_PondedAg)
            rDrain = SUM(RootZone%PondedAgRootZone%Crops%Drain , DIM=1) 
            
        CASE (f_iLandUse_Rice)  
            iNRice = RootZone%PondedAgRootZone%iNRice
            rDrain = SUM(RootZone%PondedAgRootZone%Crops%Drain(1:iNRice,:) , DIM=1)
            
        CASE (f_iLandUse_Refuge)    
            iNRice = RootZone%PondedAgRootZone%iNRice
            rDrain = SUM(RootZone%PondedAgRootZone%Crops%Drain(iNRice+1:,:) , DIM=1)
            
        CASE DEFAULT 
            rDrain = 0.0
    END SELECT
    
  END SUBROUTINE RootZone_v41_GetElementPondDrain_ForLUType
  
  
  ! -------------------------------------------------------------
  ! --- GET POND DRAIN AT ALL ELEMENTS FOR A SPECIFIED LAND USE TYPE AT EACH LAND USE
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementPondDrain_ForLUType_AtEachLU(RootZone,iLUType,rDrain)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: iLUType
    REAL(8),INTENT(OUT)                 :: rDrain(:,:)

    !Return if ponded crops are not simulated
    IF (.NOT. RootZone%Flags%lPondedAg_Defined) THEN
        rDrain = 0.0
        RETURN
    END IF
    
    !Proceed according to land use type
    SELECT CASE(iLUType)
        CASE (f_iLandUse_PondedAg)
            rDrain = RootZone%PondedAgRootZone%Crops%Drain
            
        CASE DEFAULT 
            rDrain = 0.0
    END SELECT
    
  END SUBROUTINE RootZone_v41_GetElementPondDrain_ForLUType_AtEachLU
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF AG CROPS
  ! -------------------------------------------------------------
  PURE FUNCTION RootZone_v41_GetNAgCrops(RootZone) RESULT(NAgCrops)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER                             :: NAgCrops
    
    NAgCrops = RootZone%NonPondedAgRootZone%NCrops + RootZone%PondedAgRootZone%iNCrops
    
  END FUNCTION RootZone_v41_GetNAgCrops
  
  
  ! -------------------------------------------------------------
  ! --- GET ELEMENTAL WATER DEMAND
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementWaterDemand(RootZone,iDemandFor,rDemand)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: iDemandFor
    REAL(8)                             :: rDemand(:)
    
    IF (iDemandFor .EQ. f_iLandUse_Ag) THEN
        IF (ASSOCIATED(RootZone%Logger)) THEN
            CALL RootZone%Logger%EchoProgress('Retrieving elemental agricultural water demand')
        ELSE
            CALL RootZone%Logger%EchoProgress('Retrieving elemental agricultural water demand')
        END IF
        rDemand = 0.0
        IF (RootZone%Flags%lNonPondedAg_Defined) rDemand = SUM(RootZone%NonPondedAgRootZone%Crops%Demand , DIM=1)
        IF (RootZone%Flags%lPondedAg_Defined)    rDemand = rDemand + SUM(RootZone%PondedAgRootZone%Crops%Demand , DIM=1)
    ELSE
        IF (ASSOCIATED(RootZone%Logger)) THEN
            CALL RootZone%Logger%EchoProgress('Retrieving elemental urban water demand')
        ELSE
            CALL RootZone%Logger%EchoProgress('Retrieving elemental urban water demand')
        END IF
        IF (RootZone%Flags%lUrban_Defined) THEN
            rDemand = RootZone%UrbanRootZone%UrbData%Demand(:,1)
        ELSE
            rDemand = 0.0
        END IF
    END IF
    
  END SUBROUTINE RootZone_v41_GetElementWaterDemand
  
  
  ! -------------------------------------------------------------
  ! --- GET WATER DEMAND AT SPECIFIED LOCATIONS
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetWaterDemandAtLocations(RootZone,AppGrid,iLocationTypeID,iLocationIDList,iDemandFor,rDemand,iStat)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    INTEGER,INTENT(IN)                  :: iLocationTypeID,iLocationIDList(:),iDemandFor
    REAL(8)                             :: rDemand(:)
    INTEGER,INTENT(OUT)                 :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+38),PARAMETER :: ThisProcedure = ModName // 'RootZone_v41_GetWaterDemandAtLocations'
    INTEGER                                :: indxElem,indxRegion,iElem,iRegion,iLocationList(SIZE(iLocationIDList))
    
    !Initialize
    iStat = 0
    
    !Ag water demand
    IF (iDemandFor .EQ. f_iLandUse_Ag) THEN
        !Inform user
        IF (ASSOCIATED(RootZone%Logger)) THEN
            CALL RootZone%Logger%EchoProgress('Retrieving agricultural water demand at specified locations...')
        ELSE
            CALL RootZone%Logger%EchoProgress('Retrieving agricultural water demand at specified locations...')
        END IF
        !Initialize
        rDemand = 0.0
        !Make sure location type is element or subregion, if so compile information
        SELECT CASE (iLocationTypeID)
            CASE (f_iFlowDest_Element)
                CALL ConvertID_To_Index(iLocationIDList,AppGrid%AppElement%ID,iLocationList)
                IF (ANY(iLocationList .EQ. 0)) THEN
                    CALL RootZone%Logger%SetLastMessage('One or more elements listed to retrieve water demand are not in the model!',f_iFatal,ThisProcedure)
                    iStat = -1
                    RETURN
                END IF
                DO indxElem=1,SIZE(iLocationList)
                    iElem = iLocationList(indxElem)
                    IF (RootZone%Flags%lNonPondedAg_Defined) rDemand(indxElem) = rDemand(indxElem) + SUM(RootZone%NonPondedAgRootZone%Crops%Demand(:,iElem) , DIM=1)
                    IF (RootZone%Flags%lPondedAg_Defined)    rDemand(indxElem) = rDemand(indxElem) + SUM(RootZone%PondedAgRootZone%Crops%Demand(:,iElem) , DIM=1)
                END DO
            CASE (f_iFlowDest_Subregion)
                CALL ConvertID_To_Index(iLocationIDList,AppGrid%AppSubregion%ID,iLocationList)
                IF (ANY(iLocationList .EQ. 0)) THEN
                    CALL RootZone%Logger%SetLastMessage('One or more subregions listed to retrieve water demand are not in the model!',f_iFatal,ThisProcedure)
                    iStat = -1
                    RETURN
                END IF
                DO indxRegion=1,SIZE(iLocationList)
                    iRegion = iLocationList(indxRegion)
                    DO indxElem=1,AppGrid%AppSubregion(iRegion)%NRegionElements
                        iElem = AppGrid%AppSubregion(iRegion)%RegionElements(indxElem)
                        IF (RootZone%Flags%lNonPondedAg_Defined) rDemand(indxRegion) = rDemand(indxRegion) + SUM(RootZone%NonPondedAgRootZone%Crops%Demand(:,iElem) , DIM=1)
                        IF (RootZone%Flags%lPondedAg_Defined)    rDemand(indxRegion) = rDemand(indxRegion) + SUM(RootZone%PondedAgRootZone%Crops%Demand(:,iElem) , DIM=1)
                    END DO
                END DO
            CASE DEFAULT
                IF (ASSOCIATED(RootZone%Logger)) THEN
                    CALL RootZone%Logger%SetLastMessage('Agricultural water demand cannot be retrieved at the specified location type.',f_iFatal,ThisProcedure)
                ELSE
                    CALL RootZone%Logger%SetLastMessage('Agricultural water demand cannot be retrieved at the specified location type.',f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                RETURN
        END SELECT
    
    !Urban water demand
    ELSE
        !Inform user
        IF (ASSOCIATED(RootZone%Logger)) THEN
            CALL RootZone%Logger%EchoProgress('Retrieving urban water demand at specified locations...')
        ELSE
            CALL RootZone%Logger%EchoProgress('Retrieving urban water demand at specified locations...')
        END IF
        !Return if no urban area is simulated
        IF (.NOT. RootZone%Flags%lUrban_Defined) THEN
            rDemand = 0.0
            RETURN
        END IF
        !Make sure location type is element or subregion, if so compile information
        SELECT CASE (iLocationTypeID)
            CASE (f_iFlowDest_Element)
                CALL ConvertID_To_Index(iLocationIDList,AppGrid%AppElement%ID,iLocationList) 
                IF (ANY(iLocationList .EQ. 0)) THEN
                    CALL RootZone%Logger%SetLastMessage('One or more elements listed to retrieve water demand are not in the model!',f_iFatal,ThisProcedure)
                    iStat = -1
                    RETURN
                END IF
                rDemand = RootZone%UrbanRootZone%UrbData%Demand(iLocationList,1)
            CASE (f_iFlowDest_Subregion)
                rDemand = 0.0
                CALL ConvertID_To_Index(iLocationIDList,AppGrid%AppSubregion%ID,iLocationList)
                IF (ANY(iLocationList .EQ. 0)) THEN
                    CALL RootZone%Logger%SetLastMessage('One or more subregions listed to retrieve water demand are not in the model!',f_iFatal,ThisProcedure)
                    iStat = -1
                    RETURN
                END IF
                DO indxRegion=1,SIZE(iLocationList)
                    iRegion             = iLocationList(indxRegion)
                    rDemand(indxRegion) = SUM(RootZone%UrbanRootZone%UrbData%Demand(AppGrid%AppSubregion(iRegion)%RegionElements,1))
                END DO
            CASE DEFAULT
                IF (ASSOCIATED(RootZone%Logger)) THEN
                    CALL RootZone%Logger%SetLastMessage('Urban water demand cannot be retrieved at the specified location type.',f_iFatal,ThisProcedure)
                ELSE
                    CALL RootZone%Logger%SetLastMessage('Urban water demand cannot be retrieved at the specified location type.',f_iFatal,ThisProcedure)
                END IF
                iStat = -1
                RETURN
        END SELECT
    END IF
    
  END SUBROUTINE RootZone_v41_GetWaterDemandAtLocations
  
  
  ! -------------------------------------------------------------
  ! --- GET AREAS OF A LAND USE AT ALL ELEMENTS FOR A TIME PERIOD WHEN FILE IS NOT OPEN
  ! --- Note: This method is not meant to be called during a Simulation
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetLandUseAreasForTimePeriod_FileNotOpen(cRootZoneMainFileName,cWorkingDirectory,cBeginDate,cEndDate,TimeStep,AppGrid,iLUType,iLU,rLUAreas,iStat,Logger)
    CHARACTER(LEN=*),INTENT(IN)   :: cRootZoneMainFileName,cWorkingDirectory,cBeginDate,cEndDate
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    TYPE(AppGridType),INTENT(IN)  :: AppGrid
    INTEGER,INTENT(IN)            :: iLUType,iLU
    REAL(8),INTENT(OUT)           :: rLUAreas(:,:)  !For each (element,time); the array must be pre-dimensioned properly
    INTEGER,INTENT(OUT)           :: iStat
    TYPE(MessageLoggerType),OPTIONAL,INTENT(INOUT) :: Logger
    
    !Local variables
    CHARACTER(LEN=ModNameLen+53)         :: ThisProcedure = ModName // 'RootZone_v41_GetLandUseAreasForTimePeriod_FileNotOpen'
    TYPE(GenericFileType)                :: RootZoneMainFile
    INTEGER                              :: indx
    CHARACTER                            :: cALine*500
    CHARACTER(:),ALLOCATABLE             :: cNPCropFileName,cPondedCropFileName,cUrbanFileName,cNVRVFileName
    TYPE(NonPondedAgLandUse_v41_Type)    :: DummyNonPondedAg
    TYPE(PondedAgLandUse_v41_Type)       :: DummyPondedAg
    TYPE(UrbanLandUse_v41_Type)          :: DummyUrban
    TYPE(NativeRiparianLandUse_v41_Type) :: DummyNVRV
    
    !Open main root zone file
    CALL RootZoneMainFile%New(FileName=cRootZoneMainFileName,InputFile=.TRUE.,IsTSFile=.FALSE.,iStat=iStat)  ;  IF (iStat .NE. 0) RETURN
    
    !Read the version number and skip 4 lines of input data (total of 5 lines)
    DO indx=1,5
        CALL RootZoneMainFile%ReadData(cALine,iStat)  
        IF (iStat .NE. 0) GOTO 10
    END DO
    
    !Read the non-ponded ag main file name
    CALL RootZoneMainFile%ReadData(cALine,iStat)  ;  IF (iStat .NE. 0) GOTO 10 
    cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar) 
    CALL CleanSpecialCharacters(cALine)
    CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cNPCropFileName)
    
    !Read the ponded ag main file name
    CALL RootZoneMainFile%ReadData(cALine,iStat)  ;  IF (iStat .NE. 0) GOTO 10 
    cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar) 
    CALL CleanSpecialCharacters(cALine)
    CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cPondedCropFileName)

    !Read the urban main file name
    CALL RootZoneMainFile%ReadData(cALine,iStat)  ;  IF (iStat .NE. 0) GOTO 10 
    cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar) 
    CALL CleanSpecialCharacters(cALine)
    CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cUrbanFileName)
    
    !Read the NVRV main file name
    CALL RootZoneMainFile%ReadData(cALine,iStat)  ;  IF (iStat .NE. 0) GOTO 10 
    cALine = StripTextUntilCharacter(cALine,f_cInlineCommentChar) 
    CALL CleanSpecialCharacters(cALine)
    CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cNVRVFileName)

    !Based on desired land use type, call the appropriate function
    SELECT CASE (iLUType)
        CASE (f_iLandUse_NonPondedAg)
            CALL DummyNonPondedAg%GetAreasForTimePeriod(cNPCropFileName,cWorkingDirectory,cBeginDate,cEndDate,TimeStep,AppGrid,iLU,rLUAreas,iStat)
            
        CASE (f_iLandUse_PondedAg)
            CALL DummyPondedAg%GetAreasForTimePeriod(cPondedCropFileName,cWorkingDirectory,cBeginDate,cEndDate,TimeStep,AppGrid,iLU,.FALSE.,rLUAreas,iStat)
            
        CASE (f_iLandUse_Urb)
            CALL DummyUrban%GetAreasForTimePeriod(cUrbanFileName,cWorkingDirectory,cBeginDate,cEndDate,TimeStep,AppGrid,rLUAreas,iStat) 
            
        CASE (f_iLandUse_NVRV)
            CALL DummyNVRV%GetAreasForTimePeriod(cNVRVFileName,cWorkingDirectory,cBeginDate,cEndDate,TimeStep,AppGrid,.FALSE.,iLU,rLUAreas,iStat)            
            
        CASE DEFAULT
            MessageArray(1) = 'Land use type for which element areas are being retrieved is not recognized!'
            MessageArray(2) = 'Land use type identifier must be one of the flags that describe non-ponded ag, ponded ag, urban or native&riparian vegetation.'
            IF (PRESENT(Logger)) THEN
                CALL Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
            END IF
            iStat = -1
    END SELECT

    !Close main file
10  CALL RootZoneMainFile%Kill() 

  END SUBROUTINE RootZone_v41_GetLandUseAreasForTimePeriod_FileNotOpen
  
  
  ! -------------------------------------------------------------
  ! --- GET AREAS OF A LAND USE FOR AT ALL ELEMENTS FOR A TIME PERIOD WHEN AREA FILE IS ALREADY OPEN
  ! --- Note: This method is not meant to be called during a Simulation
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetLandUseAreasForTimePeriod_FileOpen(RootZone,cBeginDate,cEndDate,TimeStep,AppGrid,iLUType,iLU,rLUAreas,iStat)
    CLASS(RootZone_v41_Type),INTENT(INOUT) :: RootZone
    CHARACTER(LEN=*),INTENT(IN)            :: cBeginDate,cEndDate
    TYPE(TimeStepType),INTENT(IN)          :: TimeStep 
    TYPE(AppGridType),INTENT(IN)           :: AppGrid
    INTEGER,INTENT(IN)                     :: iLUType,iLU
    REAL(8),INTENT(OUT)                    :: rLUAreas(:,:)  !For each (element,time); the array must be pre-dimensioned properly
    INTEGER,INTENT(OUT)                    :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+50) :: ThisProcedure = ModName // 'RootZone_v41_GetLandUseAreasForTimePeriod_FileOpen'
    
    !Initialize
    iStat = 0
    
    !Based on desired land use type, call the appropriate function
    SELECT CASE (iLUType)
        CASE (f_iLandUse_NonPondedAg)
            IF (RootZone%Flags%lNonPondedAg_Defined) THEN
                CALL RootZone%NonPondedAgRootZone%GetAreasForTimePeriod(cBeginDate,cEndDate,TimeStep,AppGrid,iLU,rLUAreas,iStat)
            ELSE
                rLUAreas = 0.0
            END IF
            
        CASE (f_iLandUse_PondedAg)
            IF (RootZone%Flags%lPondedAg_Defined) THEN
                CALL RootZone%PondedAgRootZone%GetAreasForTimePeriod(cBeginDate,cEndDate,TimeStep,AppGrid,iLU,rLUAreas,iStat)
            ELSE
                rLUAreas = 0.0
            END IF
            
        CASE (f_iLandUse_Urb)
            IF (RootZone%Flags%lUrban_Defined) THEN
                CALL RootZone%UrbanRootZone%GetAreasForTimePeriod(cBeginDate,cEndDate,TimeStep,AppGrid,rLUAreas,iStat) 
            ELSE
                rLUAreas = 0.0
            END IF
            
        CASE (f_iLandUse_NVRV)
            IF (RootZone%Flags%lNVRV_Defined) THEN
                CALL RootZone%NVRVRootZone%GetAreasForTimePeriod(cBeginDate,cEndDate,TimeStep,AppGrid,iLU,rLUAreas,iStat)            
            ELSE
                rLUAreas = 0.0
            END IF
            
        CASE DEFAULT
            MessageArray(1) = 'Land use type for which element areas are being retrieved is not recognized!'
            MessageArray(2) = 'Land use type identifier must be one of the flags that describe non-ponded ag, ponded ag, urban or native&riparian vegetation.'
            IF (ASSOCIATED(RootZone%Logger)) THEN
                CALL RootZone%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
            ELSE
                CALL DefaultLogger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
            END IF
            iStat = -1
    END SELECT

  END SUBROUTINE RootZone_v41_GetLandUseAreasForTimePeriod_FileOpen  
  
  
  ! -------------------------------------------------------------
  ! --- GET AREAS OF ALL LANDUSES FOR A LANDUSE CATEGORY AT ALL ELEMENTS FOR A TIME PERIOD WHEN FILE IS NOT OPEN
  ! --- Note: This method is not meant to be called during a Simulation
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetLandUseAreasForTimePeriod_All_FileNotOpen(cRootZoneMainFileName,cWorkingDirectory,cBeginDate,cEndDate,TimeStep,AppGrid,iLUType,rLUAreas,iStat)
    CHARACTER(LEN=*),INTENT(IN)       :: cRootZoneMainFileName,cWorkingDirectory,cBeginDate,cEndDate
    TYPE(TimeStepType),INTENT(IN)     :: TimeStep 
    TYPE(AppGridType),INTENT(IN)      :: AppGrid
    INTEGER,INTENT(IN)                :: iLUType
    REAL(8),ALLOCATABLE,INTENT(INOUT) :: rLUAreas(:,:,:)  !For each (element,landuse,time)
    INTEGER,INTENT(OUT)               :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+57)         :: ThisProcedure = ModName // 'RootZone_v41_GetLandUseAreasForTimePeriod_All_FileNotOpen'
    TYPE(GenericFileType)                :: RootZoneMainFile
    INTEGER                              :: indx,iNTimes,iErrorCode
    CHARACTER                            :: cALine*500
    CHARACTER(:),ALLOCATABLE             :: cNPCropFileName,cPondedCropFileName,cUrbanFileName,cNVRVFileName
    TYPE(NonPondedAgLandUse_v41_Type)    :: DummyNonPondedAg
    TYPE(PondedAgLandUse_v41_Type)       :: DummyPondedAg
    TYPE(UrbanLandUse_v41_Type)          :: DummyUrban
    TYPE(NativeRiparianLandUse_v41_Type) :: DummyNVRV
    
    !Open main root zone file
    CALL RootZoneMainFile%New(FileName=cRootZoneMainFileName,InputFile=.TRUE.,IsTSFile=.FALSE.,iStat=iStat)  ;  IF (iStat .NE. 0) RETURN
    
    !Read the version number and skip 4 lines of input data (total of 5 lines)
    DO indx=1,5
        CALL RootZoneMainFile%ReadData(cALine,iStat)  
        IF (iStat .NE. 0) GOTO 10
    END DO
    
    !Read the non-ponded ag main file name
    CALL RootZoneMainFile%ReadData(cALine,iStat)  ;  IF (iStat .NE. 0) GOTO 10 
    cALine = StripTextUntilCharacter(cALine,'/') 
    CALL CleanSpecialCharacters(cALine)
    CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cNPCropFileName)
    
    !Read the ponded ag main file name
    CALL RootZoneMainFile%ReadData(cALine,iStat)  ;  IF (iStat .NE. 0) GOTO 10 
    cALine = StripTextUntilCharacter(cALine,'/') 
    CALL CleanSpecialCharacters(cALine)
    CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cPondedCropFileName)

    !Read the urban main file name
    CALL RootZoneMainFile%ReadData(cALine,iStat)  ;  IF (iStat .NE. 0) GOTO 10 
    cALine = StripTextUntilCharacter(cALine,'/') 
    CALL CleanSpecialCharacters(cALine)
    CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cUrbanFileName)
    
    !Read the NVRV main file name
    CALL RootZoneMainFile%ReadData(cALine,iStat)  ;  IF (iStat .NE. 0) GOTO 10 
    cALine = StripTextUntilCharacter(cALine,'/') 
    CALL CleanSpecialCharacters(cALine)
    CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(cALine)),cWorkingDirectory,cNVRVFileName)

    !How many timesteps between the begin and end times?
    iNTimes = NPeriods(TimeStep%DeltaT_InMinutes,cBeginDate,cEndDate) + 1
    
    !Deallocate array
    DEALLOCATE (rLUAreas , STAT=iErrorCode)
    
    !Based on desired land use type, call the appropriate function
    SELECT CASE (iLUType)
        CASE (f_iLandUse_NonPondedAg)
            CALL DummyNonPondedAg%GetAreasForTimePeriod_All(cNPCropFileName,cWorkingDirectory,cBeginDate,cEndDate,TimeStep,iNTimes,AppGrid,rLUAreas,iStat)
            
        CASE (f_iLandUse_PondedAg)
            CALL DummyPondedAg%GetAreasForTimePeriod_All(cPondedCropFileName,cWorkingDirectory,cBeginDate,cEndDate,TimeStep,iNTimes,AppGrid,.FALSE.,rLUAreas,iStat)
            
        CASE (f_iLandUse_Urb)
            ALLOCATE(rLUAreas(AppGrid%NElements,1,iNTimes))
            CALL DummyUrban%GetAreasForTimePeriod(cUrbanFileName,cWorkingDirectory,cBeginDate,cEndDate,TimeStep,AppGrid,rLUAreas(:,1,:),iStat) 
            
        CASE (f_iLandUse_NVRV)
            CALL DummyNVRV%GetAreasForTimePeriod_All(cNVRVFileName,cWorkingDirectory,cBeginDate,cEndDate,TimeStep,iNTimes,AppGrid,.FALSE.,rLUAreas,iStat)            
            
        CASE DEFAULT
            MessageArray(1) = 'Land use type for which element areas are being retrieved is not recognized!'
            MessageArray(2) = 'Land use type identifier must be one of the flags that describe non-ponded ag, ponded ag, urban or native&riparian vegetation.'
            CALL DefaultLogger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
            iStat = -1
    END SELECT

    !Close main file
10  CALL RootZoneMainFile%Kill() 

  END SUBROUTINE RootZone_v41_GetLandUseAreasForTimePeriod_All_FileNotOpen
  
  
  ! -------------------------------------------------------------
  ! --- GET AREAS OF ALL LANDUSES FOR A LANDUSE CATEGORY AT ALL ELEMENTS FOR A TIME PERIOD WHEN AREA FILE IS ALREADY OPEN
  ! --- Note: This method is not meant to be called during a Simulation
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetLandUseAreasForTimePeriod_All_FileOpen(RootZone,cBeginDate,cEndDate,TimeStep,AppGrid,iLUType,rLUAreas,iStat)
    CLASS(RootZone_v41_Type),INTENT(INOUT) :: RootZone
    CHARACTER(LEN=*),INTENT(IN)            :: cBeginDate,cEndDate
    TYPE(TimeStepType),INTENT(IN)          :: TimeStep 
    TYPE(AppGridType),INTENT(IN)           :: AppGrid
    INTEGER,INTENT(IN)                     :: iLUType
    REAL(8),ALLOCATABLE,INTENT(INOUT)      :: rLUAreas(:,:,:)  !For each (element,landuse,time); the array must be pre-dimensioned properly
    INTEGER,INTENT(OUT)                    :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+54) :: ThisProcedure = ModName // 'RootZone_v41_GetLandUseAreasForTimePeriod_All_FileOpen'
    INTEGER                      :: iNTimes,iErrorCode
    
    !Initialize
    iStat = 0
    
    !How many timesteps between the begin and end times?
    iNTimes = NPeriods(TimeStep%DeltaT_InMinutes,cBeginDate,cEndDate) + 1
    
    !Deallocate array
    DEALLOCATE (rLUAreas , STAT=iErrorCode)
    
    !Based on desired land use type, call the appropriate function
    SELECT CASE (iLUType)
        CASE (f_iLandUse_NonPondedAg)
            IF (RootZone%Flags%lNonPondedAg_Defined) THEN
                CALL RootZone%NonPondedAgRootZone%GetAreasForTimePeriod_All(cBeginDate,cEndDate,TimeStep,iNTimes,AppGrid,rLUAreas,iStat)
            ELSE
                ALLOCATE(rLUAreas(0,0,0))
            END IF
            
        CASE (f_iLandUse_PondedAg)
            IF (RootZone%Flags%lPondedAg_Defined) THEN
                CALL RootZone%PondedAgRootZone%GetAreasForTimePeriod_All(cBeginDate,cEndDate,TimeStep,iNTimes,AppGrid,rLUAreas,iStat)
            ELSE
                ALLOCATE(rLUAreas(0,0,0))
            END IF
            
        CASE (f_iLandUse_Urb)
            IF (RootZone%Flags%lUrban_Defined) THEN
                ALLOCATE (rLUAreas(AppGrid%NElements,1,iNTimes))
                CALL RootZone%UrbanRootZone%GetAreasForTimePeriod(cBeginDate,cEndDate,TimeStep,AppGrid,rLUAreas(:,1,:),iStat) 
            ELSE
                ALLOCATE(rLUAreas(0,0,0))
            END IF
            
        CASE (f_iLandUse_NVRV)
            IF (RootZone%Flags%lNVRV_Defined) THEN
                CALL RootZone%NVRVRootZone%GetAreasForTimePeriod_All(cBeginDate,cEndDate,TimeStep,iNTimes,AppGrid,rLUAreas,iStat)            
            ELSE
                ALLOCATE(rLUAreas(0,0,0))
            END IF
            
        CASE DEFAULT
            MessageArray(1) = 'Land use type for which element areas are being retrieved is not recognized!'
            MessageArray(2) = 'Land use type identifier must be one of the flags that describe non-ponded ag, ponded ag, urban or native&riparian vegetation.'
            IF (ASSOCIATED(RootZone%Logger)) THEN
                CALL RootZone%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
            ELSE
                CALL DefaultLogger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
            END IF
            iStat = -1
    END SELECT

  END SUBROUTINE RootZone_v41_GetLandUseAreasForTimePeriod_All_FileOpen  
  
  
  ! -------------------------------------------------------------
  ! --- GET TOTAL OF PONDED AND NON-PONDED AG AREAS AT EACH ELEMENT
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementAgAreas(RootZone,Areas)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    REAL(8),INTENT(OUT)                 :: Areas(:)
    
    !Non-ponded ag
    IF (RootZone%Flags%lNonPondedAg_Defined) THEN
        Areas = SUM(RootZone%NonPondedAgRootZone%Crops%Area , DIM=1)
    ELSE
        Areas = 0.0
    END IF
    
    !Ponded ag
    IF (RootZone%Flags%lPondedAg_Defined) Areas = Areas + SUM(RootZone%PondedAgRootZone%Crops%Area , DIM=1)

  END SUBROUTINE RootZone_v41_GetElementAgAreas
  
  
  ! -------------------------------------------------------------
  ! --- GET ELEMENTAL URBAN AREAS
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementUrbanAreas(RootZone,Areas)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    REAL(8),INTENT(OUT)                 :: Areas(:)
        
    !Urban areas
    IF (RootZone%Flags%lUrban_Defined) THEN
        Areas = RootZone%UrbanRootZone%UrbData%Area(:,1)
    ELSE
        Areas = 0.0
    END IF

  END SUBROUTINE RootZone_v41_GetElementUrbanAreas
  
  
  ! -------------------------------------------------------------
  ! --- GET ELEMENTAL NATIVE VEGETATION AREAS
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementNativeVegAreas(RootZone,Areas)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    REAL(8),INTENT(OUT)                 :: Areas(:)
        
    IF (RootZone%Flags%lNVRV_Defined) THEN
        Areas = SUM(RootZone%NVRVRootZone%NVRV%Area(1:RootZone%NVRVRootZone%iNNative,:) , DIM=1)
    ELSE
        Areas = 0.0
    END IF

  END SUBROUTINE RootZone_v41_GetElementNativeVegAreas
  
  
  ! -------------------------------------------------------------
  ! --- GET ELEMENTAL RIPARIAN VEGETATION AREAS
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementRiparianVegAreas(RootZone,Areas)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    REAL(8),INTENT(OUT)                 :: Areas(:)
        
    IF (RootZone%Flags%lNVRV_Defined) THEN
        Areas = SUM(RootZone%NVRVRootZone%NVRV%Area(RootZone%NVRVRootZone%iNNative+1:,:) , DIM=1)
    ELSE
        Areas = 0.0
    END IF

  END SUBROUTINE RootZone_v41_GetElementRiparianVegAreas
  
  
  ! -------------------------------------------------------------
  ! --- GET TOTAL OF PONDED AND NON-PONDED AG AREAS AT EACH SUBREGION
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetSubregionAgAreas(RootZone,AppGrid,Areas)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    REAL(8),INTENT(OUT)                 :: Areas(:)
    
    Areas = RegionalLUArea(RootZone,AppGrid,f_iLandUse_Ag)

  END SUBROUTINE RootZone_v41_GetSubregionAgAreas
  
  
  ! -------------------------------------------------------------
  ! --- GET SUBREGIONAL URBAN AREAS
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetSubregionUrbanAreas(RootZone,AppGrid,Areas)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    REAL(8),INTENT(OUT)                 :: Areas(:)
        
    Areas = RegionalLUArea(RootZone,AppGrid,f_iLandUse_Urb)

  END SUBROUTINE RootZone_v41_GetSubregionUrbanAreas
  
  
  ! -------------------------------------------------------------
  ! --- GET SUBREGIONAL NATIVE VEGETATION AREAS
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetSubregionNativeVegAreas(RootZone,AppGrid,Areas)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    REAL(8),INTENT(OUT)                 :: Areas(:)
    
    !Local variables
    REAL(8) :: rElemAreas(AppGrid%NElements)
    
    IF (.NOT. RootZone%Flags%lNVRV_Defined) THEN
        Areas = 0.0
        RETURN
    ELSE
        rElemAreas                   = SUM(RootZone%NVRVRootZone%NVRV%Area(1:RootZone%NVRVRootZone%iNNative,:) , DIM=1)
        Areas(1:AppGrid%NSubregions) = AppGrid%AccumElemValuesToSubregions(rElemAreas)
        Areas(AppGrid%NSubregions+1) = SUM(Areas(1:AppGrid%NSubregions))
    END IF
    
  END SUBROUTINE RootZone_v41_GetSubregionNativeVegAreas
  
  
  ! -------------------------------------------------------------
  ! --- GET SUBREGIONAL NATIVE VEGETATION AREAS
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetSubregionRiparianVegAreas(RootZone,AppGrid,Areas)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    REAL(8),INTENT(OUT)                 :: Areas(:)

    !Local variables
    REAL(8) :: rElemAreas(AppGrid%NElements)
    
    IF (.NOT. RootZone%Flags%lNVRV_Defined) THEN
        Areas = 0.0
        RETURN
    ELSE
        rElemAreas                   = SUM(RootZone%NVRVRootZone%NVRV%Area(RootZone%NVRVRootZone%iNNative+1:,:) , DIM=1)
        Areas(1:AppGrid%NSubregions) = AppGrid%AccumElemValuesToSubregions(rElemAreas)
        Areas(AppGrid%NSubregions+1) = SUM(Areas(1:AppGrid%NSubregions))
    END IF
    
  END SUBROUTINE RootZone_v41_GetSubregionRiparianVegAreas
  
  
  ! -------------------------------------------------------------
  ! --- GET TOTAL OF PONDED AND NON-PONDED AG AREAS AT DEMAND LOCATION (ELEMENT)
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetDemandAgAreas(RootZone,Areas)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    REAL(8),ALLOCATABLE                 :: Areas(:)
    
    !Initialize
    IF (.NOT. ALLOCATED(Areas)) ALLOCATE(Areas(SIZE(RootZone%ElemSoilsData)))
    
    !Non-ponded ag
    IF (RootZone%Flags%lNonPondedAg_Defined) THEN
        Areas = SUM(RootZone%NonPondedAgRootZone%Crops%Area , DIM=1)
    ELSE
        Areas = 0.0
    END IF
    
    !Ponded ag
    IF (RootZone%Flags%lPondedAg_Defined) Areas = Areas + SUM(RootZone%PondedAgRootZone%Crops%Area , DIM=1)

  END SUBROUTINE RootZone_v41_GetDemandAgAreas
  
  
  ! -------------------------------------------------------------
  ! --- GET URBAN AREAS DEMAND LOCATION (ELEMENT)
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetDemandUrbanAreas(RootZone,Areas)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    REAL(8),ALLOCATABLE                 :: Areas(:)
    
    !Initialize
    IF (.NOT. ALLOCATED(Areas)) ALLOCATE(Areas(SIZE(RootZone%ElemSoilsData)))
    
    !Urban areas
    IF (RootZone%Flags%lUrban_Defined) THEN
        Areas = RootZone%UrbanRootZone%UrbData%Area(:,1)
    ELSE
        Areas = 0.0
    END IF

  END SUBROUTINE RootZone_v41_GetDemandUrbanAreas
  
  
  ! -------------------------------------------------------------
  ! ---GET ELEMENTAL VOLUMETRIC SOIL MOISTURE
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementSoilMVolume(RootZone,AppGrid,lBeginSoilM,SoilM)
    CLASS(RootZone_v41_Type),TARGET,INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)               :: AppGrid 
    LOGICAL,INTENT(IN)                         :: lBeginSoilM
    REAL(8),INTENT(OUT)                        :: SoilM(:)
    
    !Local variables
    REAL(8),POINTER :: pSoilM_Precip(:,:),pSoilM_AW(:,:),pSoilM_Oth(:,:)
    
    !Soil moisture from non-ponded lands
    IF (RootZone%Flags%lNonPondedAg_Defined) THEN
        IF (lBeginSoilM) THEN
            pSoilM_Precip => RootZone%NonPondedAgRootZone%Crops%SoilM_Precip_P
            pSoilM_AW     => RootZone%NonPondedAgRootZone%Crops%SoilM_AW_P
            pSoilM_Oth    => RootZone%NonPondedAgRootZone%Crops%SoilM_Oth_P
        ELSE
            pSoilM_Precip => RootZone%NonPondedAgRootZone%Crops%SoilM_Precip
            pSoilM_AW     => RootZone%NonPondedAgRootZone%Crops%SoilM_AW
            pSoilM_Oth    => RootZone%NonPondedAgRootZone%Crops%SoilM_Oth
        END IF
        SoilM = SUM( (pSoilM_Precip + pSoilM_AW + pSoilM_Oth) * RootZone%NonPondedAgRootZone%Crops%Area , DIM=1 )
    ELSE
        SoilM = 0.0
    END IF
    
    !Soil moisture from ponded crops
    IF (RootZone%Flags%lPondedAg_Defined) THEN
        IF (lBeginSoilM) THEN
            pSoilM_Precip => RootZone%PondedAgRootZone%Crops%SoilM_Precip_P
            pSoilM_AW     => RootZone%PondedAgRootZone%Crops%SoilM_AW_P
            pSoilM_Oth    => RootZone%PondedAgRootZone%Crops%SoilM_Oth_P
        ELSE
            pSoilM_Precip => RootZone%PondedAgRootZone%Crops%SoilM_Precip
            pSoilM_AW     => RootZone%PondedAgRootZone%Crops%SoilM_AW
            pSoilM_Oth    => RootZone%PondedAgRootZone%Crops%SoilM_Oth
        END IF
        SoilM = SoilM + SUM( (pSoilM_Precip + pSoilM_AW + pSoilM_Oth) * RootZone%PondedAgRootZone%Crops%Area , DIM=1 )
    END IF
    
    !Soil moisture from urban lands
    IF (RootZone%Flags%lUrban_Defined) THEN
        IF (lBeginSoilM) THEN
            pSoilM_Precip => RootZone%UrbanRootZone%UrbData%SoilM_Precip_P
            pSoilM_AW     => RootZone%UrbanRootZone%UrbData%SoilM_AW_P
            pSoilM_Oth    => RootZone%UrbanRootZone%UrbData%SoilM_Oth_P
        ELSE
            pSoilM_Precip => RootZone%UrbanRootZone%UrbData%SoilM_Precip
            pSoilM_AW     => RootZone%UrbanRootZone%UrbData%SoilM_AW
            pSoilM_Oth    => RootZone%UrbanRootZone%UrbData%SoilM_Oth
        END IF
        SoilM = SoilM + ((pSoilM_Precip(:,1) + pSoilM_AW(:,1) + pSoilM_Oth(:,1)) * RootZone%UrbanRootZone%UrbData%Area(:,1) * RootZone%UrbanRootZone%UrbData%PerviousFrac(:,1))
    END IF

    !Soil moisture from native and riparian veg
    IF (RootZone%Flags%lNVRV_Defined) THEN
        IF (lBeginSoilM) THEN
            pSoilM_Precip => RootZone%NVRVRootZone%NVRV%SoilM_Precip_P
            pSoilM_AW     => RootZone%NVRVRootZone%NVRV%SoilM_AW_P
            pSoilM_Oth    => RootZone%NVRVRootZone%NVRV%SoilM_Oth_P
        ELSE
            pSoilM_Precip => RootZone%NVRVRootZone%NVRV%SoilM_Precip
            pSoilM_AW     => RootZone%NVRVRootZone%NVRV%SoilM_AW
            pSoilM_Oth    => RootZone%NVRVRootZone%NVRV%SoilM_Oth
        END IF
        SoilM = SoilM + SUM( (pSoilM_Precip + pSoilM_AW + pSoilM_Oth) * RootZone%NVRVRootZone%NVRV%Area , DIM=1 )
    END IF

  END SUBROUTINE RootZone_v41_GetElementSoilMVolume
  
  
  ! -------------------------------------------------------------
  ! ---GET ELEMENTAL VOLUMETRIC SOIL MOISTURE FOR A SPECIFIED LAND USE TYPE AT EACH LAND USE
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementSoilMVolume_ForLUType_AtEachLU(RootZone,iLUType,lBeginSoilM,rSoilM)
    CLASS(RootZone_v41_Type),TARGET,INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                         :: iLUType
    LOGICAL,INTENT(IN)                         :: lBeginSoilM
    REAL(8),INTENT(OUT)                        :: rSoilM(:,:)
    
    !Local variables
    REAL(8),POINTER :: pSoilM_Precip(:,:),pSoilM_AW(:,:),pSoilM_Oth(:,:)
    
    SELECT CASE (iLUType)
        !Non-ponded ag
        CASE (f_iLandUse_NonPondedAg)
            IF (RootZone%Flags%lNonPondedAg_Defined) THEN
                IF (lBeginSoilM) THEN
                    pSoilM_Precip => RootZone%NonPondedAgRootZone%Crops%SoilM_Precip_P
                    pSoilM_AW     => RootZone%NonPondedAgRootZone%Crops%SoilM_AW_P
                    pSoilM_Oth    => RootZone%NonPondedAgRootZone%Crops%SoilM_Oth_P
                ELSE
                    pSoilM_Precip => RootZone%NonPondedAgRootZone%Crops%SoilM_Precip
                    pSoilM_AW     => RootZone%NonPondedAgRootZone%Crops%SoilM_AW
                    pSoilM_Oth    => RootZone%NonPondedAgRootZone%Crops%SoilM_Oth
                END IF
                rSoilM =  (pSoilM_Precip + pSoilM_AW + pSoilM_Oth) * RootZone%NonPondedAgRootZone%Crops%Area
            ELSE
                rSoilM = 0.0
            END IF

        !Ponded ag    
        CASE (f_iLandUse_PondedAg)
            IF (RootZone%Flags%lPondedAg_Defined) THEN
                IF (lBeginSoilM) THEN
                    pSoilM_Precip => RootZone%PondedAgRootZone%Crops%SoilM_Precip_P
                    pSoilM_AW     => RootZone%PondedAgRootZone%Crops%SoilM_AW_P
                    pSoilM_Oth    => RootZone%PondedAgRootZone%Crops%SoilM_Oth_P
                ELSE
                    pSoilM_Precip => RootZone%PondedAgRootZone%Crops%SoilM_Precip
                    pSoilM_AW     => RootZone%PondedAgRootZone%Crops%SoilM_AW
                    pSoilM_Oth    => RootZone%PondedAgRootZone%Crops%SoilM_Oth
                END IF
                rSoilM = (pSoilM_Precip + pSoilM_AW + pSoilM_Oth) * RootZone%PondedAgRootZone%Crops%Area 
            ELSE
                rSoilM = 0.0
            END IF

        !Urban
        CASE (f_iLandUse_Urb)
            IF (RootZone%Flags%lUrban_Defined) THEN
                IF (lBeginSoilM) THEN
                    pSoilM_Precip => RootZone%UrbanRootZone%UrbData%SoilM_Precip_P
                    pSoilM_AW     => RootZone%UrbanRootZone%UrbData%SoilM_AW_P
                    pSoilM_Oth    => RootZone%UrbanRootZone%UrbData%SoilM_Oth_P
                ELSE
                    pSoilM_Precip => RootZone%UrbanRootZone%UrbData%SoilM_Precip
                    pSoilM_AW     => RootZone%UrbanRootZone%UrbData%SoilM_AW
                    pSoilM_Oth    => RootZone%UrbanRootZone%UrbData%SoilM_Oth
                END IF
                rSoilM(1,:) = (pSoilM_Precip(:,1) + pSoilM_AW(:,1) + pSoilM_Oth(:,1)) * RootZone%UrbanRootZone%UrbData%Area(:,1) * RootZone%UrbanRootZone%UrbData%PerviousFrac(:,1)
            ELSE
                rSoilM = 0.0
            END IF
            
        !Native and riparian vegetation    
        CASE (f_iLandUse_NVRV)
            IF (RootZone%Flags%lNVRV_Defined) THEN
                !Native veg
                IF (lBeginSoilM) THEN
                    pSoilM_Precip => RootZone%NVRVRootZone%NVRV%SoilM_Precip_P
                    pSoilM_AW     => RootZone%NVRVRootZone%NVRV%SoilM_AW_P
                    pSoilM_Oth    => RootZone%NVRVRootZone%NVRV%SoilM_Oth_P
                ELSE
                    pSoilM_Precip => RootZone%NVRVRootZone%NVRV%SoilM_Precip
                    pSoilM_AW     => RootZone%NVRVRootZone%NVRV%SoilM_AW
                    pSoilM_Oth    => RootZone%NVRVRootZone%NVRV%SoilM_Oth
                END IF
                rSoilM = (pSoilM_Precip + pSoilM_AW + pSoilM_Oth) * RootZone%NVRVRootZone%NVRV%Area
            ELSE
                rSoilM = 0.0
            END IF

        CASE DEFAULT
            rSoilM = 0.0
            
    END SELECT 
    
  END SUBROUTINE RootZone_v41_GetElementSoilMVolume_ForLUType_AtEachLU
  
  
  ! -------------------------------------------------------------
  ! ---GET ELEMENTAL POND STORAGE AT EACH PONDED CROP
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementPondStorage_AtEachLU(RootZone,lBeginStor,rStor)
    CLASS(RootZone_v41_Type),TARGET,INTENT(IN) :: RootZone
    LOGICAL,INTENT(IN)                         :: lBeginStor
    REAL(8),INTENT(OUT)                        :: rStor(:,:)
    
    IF (RootZone%Flags%lPondedAg_Defined) THEN
        IF (lBeginStor) THEN
            rStor = RootZone%PondedAgRootZone%Crops%rPondStor_P
        ELSE
            rStor = RootZone%PondedAgRootZone%Crops%PondDepth * RootZone%PondedAgRootZone%Crops%Area
        END IF
    ELSE
        rStor = 0.0
    END IF
    
  END SUBROUTINE RootZone_v41_GetElementPondStorage_AtEachLU
  
  
  ! -------------------------------------------------------------
  ! --- GET PERCOLATION AT ALL ELEMENTS
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementPerc(RootZone,iElemRegions,rPerc)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: iElemRegions(:)  !Not used in this version
    REAL(8),INTENT(OUT)                 :: rPerc(:)

    !Non-ponded ag
    IF (RootZone%Flags%lNonPondedAg_Defined) THEN
        rPerc = SUM(RootZone%NonPondedAgRootZone%Crops%Perc , DIM=1) + SUM(RootZone%NonPondedAgRootZone%Crops%PercCh , DIM=1)
    ELSE
        rPerc = 0.0
    END IF

    !Ponded ag
    IF (RootZone%Flags%lPondedAg_Defined) rPerc = rPerc + SUM(RootZone%PondedAgRootZone%Crops%Perc , DIM=1) + SUM(RootZone%PondedAgRootZone%Crops%PercCh , DIM=1)
    
    !Urban
    IF (RootZone%Flags%lUrban_Defined) rPerc = rPerc + RootZone%UrbanRootZone%UrbData%Perc(:,1) + RootZone%UrbanRootZone%UrbData%PercCh(:,1)

    !Native and riparian vegetation areas
    IF (RootZone%Flags%lNVRV_Defined) rPerc = rPerc + SUM(RootZone%NVRVRootZone%NVRV%Perc , DIM=1) + SUM(RootZone%NVRVRootZone%NVRV%PercCh , DIM=1)
    
  END SUBROUTINE RootZone_v41_GetElementPerc
  
  
  ! -------------------------------------------------------------
  ! --- GET PERCOLATION AT ALL ELEMENTS FOR A SPECIFIED LAND USE TYPE AT EACH LAND USE
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetElementPerc_ForLUType_AtEachLU(RootZone,iLUType,rPerc)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: iLUType
    REAL(8),INTENT(OUT)                 :: rPerc(:,:)

    SELECT CASE (iLUType)
        CASE (f_iLandUse_NonPondedAg)
            IF (RootZone%Flags%lPondedAg_Defined) THEN
                rPerc = RootZone%NonPondedAgRootZone%Crops%Perc + RootZone%NonPondedAgRootZone%Crops%PercCh
            ELSE
                rPerc = 0.0
            END IF
            
        CASE (f_iLandUse_PondedAg)
            IF (RootZone%Flags%lPondedAg_Defined) THEN
                rPerc = RootZone%PondedAgRootZone%Crops%Perc + RootZone%PondedAgRootZone%Crops%PercCh 
            ELSE
                rPerc = 0.0
            END IF

        CASE (f_iLandUse_Urb)
            IF (RootZone%Flags%lUrban_Defined) THEN
                rPerc(1,:) = RootZone%UrbanRootZone%UrbData%Perc(:,1) + RootZone%UrbanRootZone%UrbData%PercCh(:,1)
            ELSE
                rPerc = 0.0
            END IF
            
        CASE (f_iLandUse_NVRV)
            IF (RootZone%Flags%lNVRV_Defined) THEN
                rPerc = RootZone%NVRVRootZone%NVRV%Perc + RootZone%NVRVRootZone%NVRV%PercCh 
            ELSE
                rPerc = 0.0
            END IF

        CASE DEFAULT
            rPerc = 0.0
            
    END SELECT
    
  END SUBROUTINE RootZone_v41_GetElementPerc_ForLUType_AtEachLU
  
  
  ! -------------------------------------------------------------
  ! --- GET PERCOLATION AT AN INDIVIDUAL ELEMENT
  ! -------------------------------------------------------------
  FUNCTION RootZone_v41_GetPercElement(RootZone,iElem,AppGrid) RESULT(Perc)
    CLASS(RootZone_v41_Type),INTENT(IN)   :: RootZone
    INTEGER,INTENT(IN)                    :: iElem
    TYPE(AppGridType),OPTIONAL,INTENT(IN) :: AppGrid   !NOt used in this version of root zone component
    REAL(8)                               :: Perc
    
    !Initialize
    Perc = 0.0
    
    !Non-ponded ag
    IF (RootZone%Flags%lNonPondedAg_Defined) Perc = SUM(RootZone%NonPondedAgRootZone%Crops%Perc(:,iElem)) + SUM(RootZone%NonPondedAgRootZone%Crops%PercCh(:,iElem))

    !Ponded ag
    IF (RootZone%Flags%lPondedAg_Defined) Perc = Perc + SUM(RootZone%PondedAgRootZone%Crops%Perc(:,iElem)) + SUM(RootZone%PondedAgRootZone%Crops%PercCh(:,iElem))
    
    !Urban
    IF (RootZone%Flags%lUrban_Defined) Perc = Perc + RootZone%UrbanRootZone%UrbData%Perc(iElem,1) + RootZone%UrbanRootZone%UrbData%PercCh(iElem,1)

    !Native and riparian vegetation areas
    IF (RootZone%Flags%lNVRV_Defined) Perc = Perc + SUM(RootZone%NVRVRootZone%NVRV%Perc(:,iElem) , DIM=1) + SUM(RootZone%NVRVRootZone%NVRV%PercCh(:,iElem) , DIM=1) 
    
  END FUNCTION RootZone_v41_GetPercElement
  
  
  ! -------------------------------------------------------------
  ! --- GET DIRECT RUNOFF AND RETURN FLOW TO STREAMS
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetFlowsToStreams(RootZone,AppGrid,DirectRunoff,ReturnFlow,PondDrain,RiparianET)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid                                    !Not used in this version
    REAL(8),INTENT(OUT)                 :: DirectRunoff(:),ReturnFlow(:),PondDrain(:)
    REAL(8),INTENT(INOUT)               :: RiparianET(:)                 
    
    !Local variables
    INTEGER :: indx,iStrmNode,iElem
    LOGICAL :: lNonPondedAg_Defined,lPondedAg_Defined,lUrban_Defined,lNVRV_Defined
    
    !Initialize
    DirectRunoff         = 0.0
    ReturnFlow           = 0.0
    PondDrain            = 0.0
    lNonPondedAg_Defined = RootZone%Flags%lNonPondedAg_Defined
    lPondedAg_Defined    = RootZone%Flags%lPondedAg_Defined
    lUrban_Defined       = RootZone%Flags%lUrban_Defined
    lNVRV_Defined        = RootZone%Flags%lNVRV_Defined
    
    !Flows into streams
    ASSOCIATE (pFlowData    => RootZone%ElemFlowToStreams         , &
               pCrops       => RootZone%NonPondedAgRootZone%Crops , &
               pPondedCrops => RootZone%PondedAgRootZone%Crops    , &
               pUrban       => RootZone%UrbanRootZone%UrbData     , &
               pNVRV          => RootZone%NVRVRootZone%NVRV       )
        DO indx=1,SIZE(pFlowData)
            !Element ID
            iElem = pFlowData(indx)%iElement
              
            !Destination stream node
            iStrmNode = pFlowData(indx)%iDest
            
            !Flows from non-ponded ag lands
            IF (lNonPondedAg_Defined) THEN
                DirectRunoff(iStrmNode) = DirectRunoff(iStrmNode) + SUM(pCrops%Runoff(:,iElem))
                ReturnFlow(iStrmNode)   = ReturnFlow(iStrmNode)   + SUM(pCrops%ReturnFlow(:,iElem))
            END IF
            
            !Flows from ponded lands
            IF (lPondedAg_Defined) THEN
                DirectRunoff(iStrmNode) = DirectRunoff(iStrmNode) + SUM(pPondedCrops%Runoff(:,iElem))
                ReturnFlow(iStrmNode)   = ReturnFlow(iStrmNode)   + SUM(pPondedCrops%ReturnFlow(:,iElem))
                PondDrain(iStrmNode)    = PondDrain(iStrmNode)    + SUM(pPondedCrops%Drain(:,iElem))
            END IF
            
            !Flows from urban lands
            IF (lUrban_Defined) THEN
                DirectRunoff(iStrmNode) = DirectRunoff(iStrmNode) + pUrban%Runoff(iElem,1)
                ReturnFlow(iStrmNode)   = ReturnFlow(iStrmNode)   + pUrban%ReturnFlowIn(iElem,1) + pUrban%ReturnFlowOut(iElem,1)
            END IF
            
            !Flows from native/riparian veg
            IF (lNVRV_Defined) &
                DirectRunoff(iStrmNode) = DirectRunoff(iStrmNode) + SUM(pNVRV%Runoff(:,iElem))         
        END DO
    END ASSOCIATE
    
    !Flows out of streams
    IF (lNVRV_Defined) THEN
        IF (RootZone%NVRVRootZone%IsRVETFromStrmSimulated()) THEN
            CALL RootZone%NVRVRootZone%GetRequiredET_AtStrmNodes(RiparianET)
        END IF
    END IF
    
  END SUBROUTINE RootZone_v41_GetFlowsToStreams
    
  
  ! -------------------------------------------------------------
  ! --- GET DIRECT RUNOFF AND RETURN FLOW TO LAKES
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_GetFlowsToLakes(RootZone,AppGrid,DirectRunoff,ReturnFlow,PondDrain)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid                                     !Not used in this version
    REAL(8),INTENT(OUT)                 :: DirectRunoff(:),ReturnFlow(:),PondDrain(:)
    
    !Local variables
    INTEGER :: indx,iLake,iElem
    LOGICAL :: lNonPondedAg_Defined,lPondedAg_Defined,lUrban_Defined,lNVRV_Defined
    
    !Initialize
    DirectRunoff         = 0.0
    ReturnFlow           = 0.0
    PondDrain            = 0.0
    lNonPondedAg_Defined = RootZone%Flags%lNonPondedAg_Defined
    lPondedAg_Defined    = RootZone%Flags%lPondedAg_Defined
    lUrban_Defined       = RootZone%Flags%lUrban_Defined
    lNVRV_Defined        = RootZone%Flags%lNVRV_Defined
    
    !Flows into lakes
    ASSOCIATE (pFlowData    => RootZone%ElemFlowToLakes           , &
               pCrops       => RootZone%NonPondedAgRootZone%Crops , &
               pPondedCrops => RootZone%PondedAgRootZone%Crops    , &
               pUrban       => RootZone%UrbanRootZone%UrbData     , &
               pNVRV        => RootZone%NVRVRootZone%NVRV         )
        DO indx=1,SIZE(pFlowData)
            !Element ID
            iElem = pFlowData(indx)%iElement
            
            !Destination lake ID
            iLake = pFlowData(indx)%iDest
            
            !Flows from non-ponded ag lands
            IF (lNonPondedAg_Defined) THEN
                DirectRunoff(iLake) = DirectRunoff(iLake) + SUM(pCrops%Runoff(:,iElem))
                ReturnFlow(iLake)   = ReturnFlow(iLake)   + SUM(pCrops%ReturnFlow(:,iElem))
            END IF
            
            !Flows from ponded lands
            IF (lPondedAg_Defined) THEN
                DirectRunoff(iLake) = DirectRunoff(iLake) + SUM(pPondedCrops%Runoff(:,iElem))
                ReturnFlow(iLake)   = ReturnFlow(iLake)   + SUM(pPondedCrops%ReturnFlow(:,iElem))
                PondDrain(iLake)    = PondDrain(iLake)    + SUM(pPondedCrops%Drain(:,iElem))
            END IF
            
            !Flows from urban lands
            IF (lUrban_Defined) THEN
                DirectRunoff(iLake) = DirectRunoff(iLake) + pUrban%Runoff(iElem,1)
                ReturnFlow(iLake)   = ReturnFlow(iLake)   + pUrban%ReturnFlowIn(iElem,1) + pUrban%ReturnFlowOut(iElem,1)
            END IF
            
            !Flows from native/riparian veg
            IF (lNVRV_Defined) &
                DirectRunoff(iLake) = DirectRunoff(iLake) + SUM(pNVRV%Runoff(:,iElem))     
        END DO
    END ASSOCIATE
    
  END SUBROUTINE RootZone_v41_GetFlowsToLakes

  
  
  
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
  SUBROUTINE RootZone_v41_SetActualRiparianET_AtStrmNodes(RootZone,RiparianETFrac)
    CLASS(RootZone_v41_Type) :: RootZone
    REAL(8),INTENT(IN)       :: RiparianETFrac(:)
    
    IF (RootZone%Flags%lNVRV_Defined) CALL RootZone%NVRVRootZone%SetActualRiparianET_AtStrmNodes(RiparianETFrac)
    
  END SUBROUTINE RootZone_v41_SetActualRiparianET_AtStrmNodes
  
  
  ! -------------------------------------------------------------
  ! --- SET SUPPLY TO ELEMENTS
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_SetSupplyToElem(RootZone,rSupply,iSupplyType,iSupplyFor)
    CLASS(RootZone_v41_Type) :: RootZone
    REAL(8),INTENT(IN)       :: rSupply(:)
    INTEGER,INTENT(IN)       :: iSupplyType,iSupplyFor

    !Inform user
    IF (ASSOCIATED(RootZone%Logger)) THEN
        CALL RootZone%Logger%EchoProgress('Setting supply to elements ... ',lAdvance=.FALSE.)
    ELSE
        CALL RootZone%Logger%EchoProgress('Setting supply to elements ... ',lAdvance=.FALSE.)
    END IF

    !Set supply
    SELECT CASE(iSupplyType)
        CASE (f_iSupply_Diversion)
            IF (iSupplyFor .EQ. f_iLandUse_Ag) THEN
                RootZone%ElemSupply%Diversion_Ag = rSupply
            ELSE
                RootZone%ElemSupply%Diversion_Urb = rSupply
            END IF
        
        CASE (f_iSupply_Pumping)
            IF (iSupplyFor .EQ. f_iLandUse_Ag) THEN
                RootZone%ElemSupply%Pumping_Ag = rSupply
            ELSE
                RootZone%ElemSupply%Pumping_Urb = rSupply
            END IF
            
        CASE (f_iSupply_UpstrmElemRunoff)
            RootZone%ElemSupply%UpstrmRunoff = rSupply

    END SELECT
      
    IF (ASSOCIATED(RootZone%Logger)) THEN
        CALL RootZone%Logger%EchoProgress('DONE')
    ELSE
        CALL RootZone%Logger%EchoProgress('DONE')
    END IF

  END SUBROUTINE RootZone_v41_SetSupplyToElem
  
  
  ! -------------------------------------------------------------
  ! --- SET THE LAKE ELEMENT FLAG
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_SetLakeElemFlag(RootZone,iLakeElem)
    CLASS(RootZone_v41_Type) :: RootZone
    INTEGER,INTENT(IN)       :: iLakeElem(:)
    
    RootZone%Flags%lLakeElems(iLakeElem) = .TRUE.
    
    IF (RootZone%Flags%lNonPondedAg_Defined) THEN
      RootZone%NonPondedAgRootZone%Crops%SoilM_Precip(:,iLakeElem)   = 0.0
      RootZone%NonPondedAgRootZone%Crops%SoilM_AW(:,iLakeElem)       = 0.0
      RootZone%NonPondedAgRootZone%Crops%SoilM_Precip_P(:,iLakeElem) = 0.0
      RootZone%NonPondedAgRootZone%Crops%SoilM_AW_P(:,iLakeElem)     = 0.0
    END IF
    IF (RootZone%Flags%lPondedAg_Defined) THEN
      RootZone%PondedAgRootZone%Crops%SoilM_Precip(:,iLakeElem)   = 0.0
      RootZone%PondedAgRootZone%Crops%SoilM_AW(:,iLakeElem)       = 0.0
      RootZone%PondedAgRootZone%Crops%SoilM_Precip_P(:,iLakeElem) = 0.0
      RootZone%PondedAgRootZone%Crops%SoilM_AW_P(:,iLakeElem)     = 0.0
    END IF
    IF (RootZone%Flags%lUrban_Defined) THEN
      RootZone%UrbanRootZone%UrbData%SoilM_Precip(iLakeElem,1)   = 0.0
      RootZone%UrbanRootZone%UrbData%SoilM_AW(iLakeElem,1)       = 0.0
      RootZone%UrbanRootZone%UrbData%SoilM_Precip_P(iLakeElem,1) = 0.0
      RootZone%UrbanRootZone%UrbData%SoilM_AW_P(iLakeElem,1)     = 0.0
    END IF
    IF (RootZone%Flags%lNVRV_Defined) THEN
      RootZone%NVRVRootZone%NVRV%SoilM_Precip(:,iLakeElem)     = 0.0
      RootZone%NVRVRootZone%NVRV%SoilM_AW(:,iLakeElem)         = 0.0
      RootZone%NVRVRootZone%NVRV%SoilM_Precip_P(:,iLakeElem)   = 0.0
      RootZone%NVRVRootZone%NVRV%SoilM_AW_P(:,iLakeElem)       = 0.0
    END IF
    
    RootZone%ElemPrecipData(iLakeElem)%PrecipFactor = 0.0
    
  END SUBROUTINE RootZone_v41_SetLakeElemFlag

  
  
  
  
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
  SUBROUTINE RootZone_v41_ReadRestartData(RootZone,InFile,lConvertMoistToDepth,iStat)
    CLASS(RootZone_v41_Type) :: RootZone
    TYPE(GenericFileType)    :: InFile
    LOGICAL,INTENT(IN)       :: lConvertMoistToDepth
    INTEGER,INTENT(OUT)      :: iStat
    
    CALL InFile%ReadData(RootZone%RSoilM_P,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL InFile%ReadData(RootZone%RSoilM,iStat)    ;  IF (iStat .EQ. -1) RETURN
    
    IF (RootZone%Flags%lNonPondedAg_Defined) THEN
        CALL RootZone%NonPondedAgRootZone%ReadRestartData(InFile,lConvertMoistToDepth,iStat)  
        IF (iStat .EQ. -1) RETURN  
    END IF
    
    IF (RootZone%Flags%lPondedAg_Defined) THEN
        CALL RootZone%PondedAgRootZone%ReadRestartData(InFile,lConvertMoistToDepth,iStat)  
        IF (iStat .EQ. -1) RETURN
    END IF
    
    IF (RootZone%Flags%lUrban_Defined) THEN
        CALL RootZone%UrbanRootZone%ReadRestartData(InFile,lConvertMoistToDepth,iStat)  
        IF (iStat .EQ. -1) RETURN
    END IF
    
    IF (RootZone%Flags%lNVRV_Defined) CALL RootZone%NVRVRootZone%ReadRestartData(InFile,lConvertMoistToDepth,iStat)

  END SUBROUTINE RootZone_v41_ReadRestartData


  ! -------------------------------------------------------------
  ! --- READ SOIL MOISTURE DEPTHS FROM THE RESTART FILE
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_ReadRestartMoistDepths(RootZone,InFile,iStat)
    CLASS(RootZone_v41_Type) :: RootZone
    TYPE(GenericFileType)    :: InFile
    INTEGER,INTENT(OUT)      :: iStat

    iStat = 0

    IF (RootZone%Flags%lNonPondedAg_Defined) THEN
        CALL RootZone%NonPondedAgRootZone%Crops%ReadRestartMoistDepths(InFile,iStat)
        IF (iStat .EQ. -1) RETURN
    END IF

    IF (RootZone%Flags%lPondedAg_Defined) THEN
        CALL RootZone%PondedAgRootZone%Crops%ReadRestartMoistDepths(InFile,iStat)
        IF (iStat .EQ. -1) RETURN
    END IF

    IF (RootZone%Flags%lUrban_Defined) THEN
        CALL RootZone%UrbanRootZone%UrbData%ReadRestartMoistDepths(InFile,iStat)
        IF (iStat .EQ. -1) RETURN
    END IF

    IF (RootZone%Flags%lNVRV_Defined) CALL RootZone%NVRVRootZone%NVRV%ReadRestartMoistDepths(InFile,iStat)

  END SUBROUTINE RootZone_v41_ReadRestartMoistDepths
  
  
  ! -------------------------------------------------------------
  ! --- READ ROOT ZONE RELATED TIME SERIES DATA
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_ReadTSData(RootZone,AppGrid,TimeStep,Precip,ETData,iStat,RegionLUAreas,iColCropCoeff_NonPondedAg,iColCropCoeff_PondedAg,iColCropCoeff_Urban,iColCropCoeff_NVRV)
    CLASS(RootZone_v41_Type)           :: RootZone
    TYPE(AppGridType),INTENT(IN)       :: AppGrid
    TYPE(TimeStepType),INTENT(IN)      :: TimeStep
    TYPE(PrecipitationType),INTENT(IN) :: Precip
    TYPE(ETType),INTENT(IN)            :: ETData
    INTEGER,INTENT(OUT)                :: iStat
    REAL(8),OPTIONAL,INTENT(IN)        :: RegionLUAreas(:,:)  !In (region, land use) format
    INTEGER,OPTIONAL,INTENT(IN)        :: iColCropCoeff_NonPondedAg(:,:),iColCropCoeff_PondedAg(:,:),iColCropCoeff_Urban(:),iColCropCoeff_NVRV(:,:)
    
    !Local variables
    CHARACTER(LEN=ModNameLen+23)              :: ThisProcedure = ModName // 'RootZone_v41_ReadTSData'
    INTEGER                                   :: indxElem,indxLU,NElements,NLandUse,indxForNV,iElemIDs(AppGrid%NElements),iNNative, &
                                                 iStatArray(8)
    REAL(8)                                   :: rCurrentDateAndTimeJulian,t1(AppGrid%NElements),rElemAreas(AppGrid%NElements)
    LOGICAL                                   :: lReturnFracUpdated,lReuseFracUpdated,lAgWaterDemandUpdated,lIrigPeriodUpdated
    CHARACTER(LEN=f_iLenCropCode),ALLOCATABLE :: cLUCodes(:)
    REAL(8),ALLOCATABLE                       :: ElemObsAreas1(:,:),ExIntAreas(:,:)
    
    !Initialize
    iStat      = 0
    iStatArray = 0
    NElements  = AppGrid%NElements
    iElemIDs   = AppGrid%AppElement%ID
    rElemAreas = AppGrid%AppElement%Area
    
    !Read return flow fractions
    CALL ReadReturnFlowFractions(RootZone%Logger,TimeStep,RootZone%ReturnFracFile,lReturnFracUpdated,iStatArray(5))

    !Read re-use fractions
    CALL ReadReuseFractions(RootZone%Logger,TimeStep,RootZone%ReuseFracFile,lReuseFracUpdated,iStatArray(6))

    !Read irrigation period data
    CALL ReadIrigPeriodData(TimeStep,RootZone%IrigPeriodFile,lIrigPeriodUpdated,iStatArray(7))

    !Read generic moisture data
    IF (RootZone%Flags%lGenericMoistureFile_Defined) THEN
        CALL RootZone%GenericMoistureData%ReadTSData(TimeStep,iStatArray(8))
    END IF

    !Non-ponded crops related data
    IF (RootZone%Flags%lNonPondedAg_Defined) THEN
        CALL RootZone%NonPondedAgRootZone%ReadTSData(TimeStep,AppGrid,RootZone%IrigPeriodFile,iElemIDS,rElemAreas,RootZone%ElemSoilsData%WiltingPoint,RootZone%ElemSoilsData%FieldCapacity,iStatArray(1))
    END IF

    !Ponded ag related data
    IF (RootZone%Flags%lPondedAg_Defined) THEN
        CALL RootZone%PondedAgRootZone%ReadTSData(TimeStep,AppGrid,ETData,RootZone%IrigPeriodFile%iValues,iElemIDS,rElemAreas,iStatArray(2),iColCropCoeff_PondedAg)
    END IF

    !Urban lands related data
    IF (RootZone%Flags%lUrban_Defined) THEN
        CALL RootZone%UrbanRootZone%ReadTSData(TimeStep,AppGrid,iElemIDS,rElemAreas,iStatArray(3))
    END IF

    !Native and riparian veg data
    IF (RootZone%Flags%lNVRV_Defined) THEN
        CALL RootZone%NVRVRootZone%ReadTSData(TimeStep,AppGrid,iElemIDS,rElemAreas,iStatArray(4))
    END IF
    
    !Check for error
    IF (SUM(iStatArray) .NE. 0) THEN
        iStat = -1
        RETURN
    END IF

    !If subregional land-use areas are defined, update cell-level land-use areas
    IF (PRESENT(RegionLUAreas)) THEN
        !Allocate memory
        ALLOCATE (cLUCodes(SIZE(RegionLUAreas,DIM=2)) , ElemObsAreas1(SIZE(RegionLUAreas,DIM=2),NElements) , ExIntAreas(SIZE(RegionLUAreas,DIM=2),NElements))
        
        !Compile land use codes and cell-level land use areas
        NLandUse = 0
        IF (RootZone%Flags%lNonPondedAg_Defined) THEN
            NLandUse                    = RootZone%NonPondedAgRootZone%NCrops
            cLUCodes(1:NLandUse)        = RootZone%NonPondedAgRootZone%CropCodes
            ElemObsAreas1(1:NLandUse,:) = RootZone%NonPondedAgRootZone%Crops%Area
        END IF
        IF (RootZone%Flags%lPondedAg_Defined) THEN
            cLUCodes(NLandUse+1:NLandUse+RootZone%PondedAgRootZone%iNCrops)        = RootZone%PondedAgRootZone%cCropCodes
            ElemObsAreas1(NLandUse+1:NLandUse+RootZone%PondedAgRootZone%iNCrops,:) = RootZone%PondedAgRootZone%Crops%Area
            NLandUse                                                               = NLandUse + RootZone%PondedAgRootZone%iNCrops
        END IF
        IF (RootZone%Flags%lUrban_Defined) THEN
            cLUCodes(NLandUse+1)        = 'UR'
            ElemObsAreas1(NLandUse+1,:) = RootZone%UrbanRootZone%UrbData%Area(:,1)
            NLandUse                    = NLandUse + 1
        END IF
        IF (RootZone%Flags%lNVRV_Defined) THEN
            iNNative                                      = RootZone%NVRVRootZone%iNNative
            cLUCodes(NLandUse+1:)                         = RootZone%NVRVRootZone%cVegCodes
            ElemObsAreas1(NLandUse+1:NLandUse+iNNative,:) = RootZone%NVRVRootZone%NVRV%Area(1:iNNative,:)
            ElemObsAreas1(NLandUse+iNNative+1:,:)         = RootZone%NVRVRootZone%NVRV%Area(iNNative+1:,:)
        END IF
        
        !Index for native veg
        indxForNV = NLandUse + 1
        
        !Julian time for current date and time and interplotaion times for all elements
        rCurrentDateAndTimeJulian = TimeStampToJulian(TimeStep%CurrentDateAndTime)
        t1                        = rCurrentDateAndTimeJulian
                
        !Calculate cell level land use areas
        CALL ElementLU_InterpolateExtrapolate(AppGrid,cLUCodes,f_iMeasuredLUDataForSubregion,indxForNV,RootZone%Flags%lLakeElems,rCurrentDateAndTimeJulian,t1,t1,RegionLUAreas,ElemObsAreas1,ElemObsAreas1,ExIntAreas,iStat,RootZone%Logger)
        IF (iStat .EQ. -1) RETURN
        
        !Update cell level land use areas
        NLandUse = 0
        IF (RootZone%Flags%lNonPondedAg_Defined) THEN
            NLandUse                                = RootZone%NonPondedAgRootZone%NCrops
            RootZone%NonPondedAgRootZone%Crops%Area = ExIntAreas(1:NLandUse,:) 
        END IF
        IF (RootZone%Flags%lPondedAg_Defined) THEN
            RootZone%PondedAgRootZone%Crops%Area = ExIntAreas(NLandUse+1:NLandUse+RootZone%PondedAgRootZone%iNCrops,:) 
            NLandUse                             = NLandUse + RootZone%PondedAgRootZone%iNCrops
        END IF
        IF (RootZone%Flags%lUrban_Defined) THEN
            RootZone%UrbanRootZone%UrbData%Area(:,1) = ExIntAreas(NLandUse+1,:) 
            NLandUse                                 = NLandUse + 1
        END IF
        IF (RootZone%Flags%lNVRV_Defined) THEN
            RootZone%NVRVRootZone%NVRV%Area = ExIntAreas(NLandUse+1:,:)
        END IF
    END IF

    !Process land use areas
    CALL ProcessLandUseAreas(AppGrid,TimeStep,RootZone,iStat)
    IF (iStat .EQ. -1) RETURN
    
    !Update urban element demend fractions w.r.t urban area
    CALL RootZone%UrbanRootZone%ComputeWaterDemand()
                
    !Agricultural water demand data
    IF (RootZone%Flags%lReadNonPondedAgWaterDemand .OR. RootZone%Flags%lReadPondedAgWaterDemand) THEN
        CALL ReadAgWaterDemand(TimeStep,RootZone%AgWaterDemandFile,lAgWaterDemandUpdated,iStat)  ;  IF (iStat .EQ. -1) RETURN
        IF (lAgWaterDemandUpdated) RootZone%AgWaterDemandFile%rValues = RootZone%AgWaterDemandFile%rValues * RootZone%AgWaterDemandFactor
    END IF
    
    !Compute precipitation over each element
    IF (Precip%IsUpdated()) RootZone%ElemPrecipData%Precip = Precip%GetValues(RootZone%ElemPrecipData%iColPrecip) * RootZone%ElemPrecipData%PrecipFactor

    !Compute regional potential ET for each land use, if needed
    IF (ETData%IsUpdated()) THEN
        IF (RootZone%Flags%lNonPondedAg_Defined) CALL ComputeRegionalETPot(AppGrid,ETData,RootZone%NonPondedAgRootZone%Crops%iColETc,RootZone%NonPondedAgRootZone%Crops%Area,RootZone%NonPondedAgRootZone%RegionETPot,iColCropCoeff=iColCropCoeff_NonPondedAg)
        IF (RootZone%Flags%lPondedAg_Defined)    CALL ComputeRegionalETPot(AppGrid,ETData,RootZone%PondedAgRootZone%Crops%iColETc,RootZone%PondedAgRootZone%Crops%Area,RootZone%PondedAgRootZone%rRegionETPot,iColCropCoeff=iColCropCoeff_PondedAg)
        IF (RootZone%Flags%lUrban_Defined)       CALL ComputeRegionalETPot(AppGrid,ETData,RootZone%UrbanRootZone%UrbData%iColETc(:,1),RootZone%UrbanRootZone%UrbData%Area(:,1),RootZone%UrbanRootZone%RegionETPot,iColCropCoeff=iColCropCoeff_Urban)
        IF (RootZone%Flags%lNVRV_Defined)        CALL ComputeRegionalETPot(AppGrid,ETData,RootZone%NVRVRootZone%NVRV%iColETc,RootZone%NVRVRootZone%NVRV%Area,RootZone%NVRVRootZone%rRegionETPot,iColCropCoeff=iColCropCoeff_NVRV)
    END IF
    
    !Make sure that re-use fraction is not larger than return flow factor
    IF (lReturnFracUpdated .OR. lReuseFracUpdated) THEN
        ASSOCIATE (pReturnFrac  => RootZone%ReturnFracFile%rValues                  , &
                   pReuseFrac   => RootZone%ReuseFracFile%rValues                   , &
                   pCrops       => RootZone%NonPondedAgRootZone%Crops               , &
                   pCropCodes   => RootZone%NonPondedAgRootZone%CropCodes           , &
                   pUrban       => RootZone%UrbanRootZone%UrbData                   ) 
        
            !Non-ponded ag
            IF (RootZone%Flags%lNonPondedAg_Defined) THEN
                DO indxElem=1,NElements
                    DO indxLU=1,RootZone%NonPondedAgRootZone%NCrops
                        IF (pReturnFrac(pCrops%iColReturnFrac(indxLU,indxElem)) .LT. pReuseFrac(pCrops%iColReuseFrac(indxLU,indxElem))) THEN
                            MessageArray(1) = 'Agricultural re-use fraction for crop ' //TRIM(pCropCodes(indxLU))//' at element '//TRIM(IntToText(iElemIDs(indxElem)))//' is greater than return flow fraction!'
                            WRITE (MessageArray(2),'(A,F5.3)') 'Re-use fraction      = ',pReuseFrac(pCrops%iColReuseFrac(indxLU,indxElem))
                            WRITE (MessageArray(3),'(A,F5.3)') 'Return flow fraction = ',pReturnFrac(pCrops%iColReturnFrac(indxLU,indxElem))
                            IF (ASSOCIATED(RootZone%Logger)) THEN
                                CALL RootZone%Logger%SetLastMessage(MessageArray(1:3),f_iFatal,ThisProcedure)
                            ELSE
                                CALL RootZone%Logger%SetLastMessage(MessageArray(1:3),f_iFatal,ThisProcedure)
                            END IF
                            iStat = -1
                            RETURN
                        END IF
                    END DO
                END DO
            END IF

            !Urban lands
            IF (RootZone%Flags%lUrban_Defined) THEN
                DO indxElem=1,NElements
                    IF (pReturnFrac(pUrban%iColReturnFrac(indxElem,1)) .LT. pReuseFrac(pUrban%iColReuseFrac(indxElem,1))) THEN
                        MessageArray(1) = 'Urban re-use fraction at element '//TRIM(IntToText(iElemIDs(indxElem)))//' is greater than return flow fraction!'
                        WRITE (MessageArray(2),'(A,F5.3)') 'Re-use fraction      = ',pReuseFrac(pUrban%iColReuseFrac(indxElem,1))
                        WRITE (MessageArray(3),'(A,F5.3)') 'Return flow fraction = ',pReturnFrac(pUrban%iColReturnFrac(indxElem,1))
                        IF (ASSOCIATED(RootZone%Logger)) THEN
                            CALL RootZone%Logger%SetLastMessage(MessageArray(1:3),f_iFatal,ThisProcedure)
                        ELSE
                            CALL RootZone%Logger%SetLastMessage(MessageArray(1:3),f_iFatal,ThisProcedure)
                        END IF
                        iStat = -1
                        RETURN
                    END IF
                END DO
            END IF
        END ASSOCIATE
    END IF

    !Make sure that urban demand is zero when urban area is zero
    IF (RootZone%Flags%lUrban_Defined) THEN
        IF (RootZone%UrbanRootZone%LandUseDataFile%lUpdated        .OR.  &
            RootZone%UrbanRootZone%PopulationFile%lUpdated         .OR.  &
            RootZone%UrbanRootZone%PerCapitaWaterUseFile%lUpdated        ) THEN
            DO indxElem=1,NElements
                IF (RootZone%UrbanRootZone%UrbData%Area(indxElem,1) .EQ. 0.0) THEN
                    IF (RootZone%UrbanRootZone%UrbData%Demand(indxElem,1) .GT. 0.0) THEN
                        MessageArray(1) = 'Urban water demand at element '//TRIM(IntToText(iElemIDs(indxElem)))//' is greater'
                        MessageArray(2) = 'than zero when urban area is zero.'
                        MessageArray(3) = '(This may be due to the element being specified as a lake element)'
                        IF (ASSOCIATED(RootZone%Logger)) THEN
                            CALL RootZone%Logger%SetLastMessage(MessageArray(1:3),f_iFatal,ThisProcedure)
                        ELSE
                            CALL RootZone%Logger%SetLastMessage(MessageArray(1:3),f_iFatal,ThisProcedure)
                        END IF
                        iStat = -1
                        RETURN
                    END IF
                END IF
            END DO
        END IF
    END IF
    
    !Don't go beyond this point if it is not the first time step
    IF (TimeStep%CurrentTimeStep .GT. 1) RETURN
    
    !Computations for first time step only
    !Zero out initial soil moisture where area is zero
    ASSOCIATE (pNPCrops => RootZone%NonPondedAgRootZone%Crops , &
               pPCrops  => RootZone%PondedAgRootZone%Crops    , &
               pUrban   => RootZone%UrbanRootZone%UrbData     , &
               pNVRV    => RootZone%NVRVRootZone%NVRV         )
        DO indxElem=1,NElements
            !Non-ponded crops
            IF (RootZone%Flags%lNonPondedAg_Defined) THEN
                DO indxLU=1,RootZone%NonPondedAgRootZone%NCrops
                    IF (pNPCrops%Area(indxLU,indxElem) .EQ. 0.0) THEN
                        pNPCrops%SoilM_Precip_P(indxLU,indxElem) = 0.0
                        pNPCrops%SoilM_AW_P(indxLU,indxElem)     = 0.0
                        pNPCrops%SoilM_Precip(indxLU,indxElem)   = 0.0
                        pNPCrops%SoilM_AW(indxLU,indxElem)       = 0.0
                    END IF  
                END DO
            END IF
            !Ponded crops
            IF (RootZone%Flags%lPondedAg_Defined) THEN
                DO indxLU=1,RootZone%PondedAgRootZone%iNCrops
                    IF (pPCrops%Area(indxLU,indxElem) .EQ. 0.0) THEN
                        pPCrops%SoilM_Precip_P(indxLU,indxElem) = 0.0
                        pPCrops%SoilM_AW_P(indxLU,indxElem)     = 0.0
                        pPCrops%SoilM_Precip(indxLU,indxElem)   = 0.0
                        pPCrops%SoilM_AW(indxLU,indxElem)       = 0.0
                    END IF  
                END DO
            END IF  
            !Urban lands
            IF (RootZone%Flags%lUrban_Defined) THEN
                IF (pUrban%Area(indxElem,1) .EQ. 0.0) THEN
                    pUrban%SoilM_Precip_P(indxElem,1) = 0.0
                    pUrban%SoilM_AW_P(indxElem,1)     = 0.0
                    pUrban%SoilM_Precip(indxElem,1)   = 0.0
                    pUrban%SoilM_AW(indxElem,1)       = 0.0
                END IF
            END IF  
            !Native and riparian vegetation
            IF (RootZone%Flags%lNVRV_Defined) THEN
                DO indxLU=1,RootZone%NVRVRootZone%iNNVRV
                    IF (pNVRV%Area(indxLU,indxElem) .EQ. 0.0) THEN
                        pNVRV%SoilM_Precip_P(indxLU,indxElem) = 0.0
                        pNVRV%SoilM_Precip(indxLU,indxElem)   = 0.0
                    END IF  
                END DO   
            END IF   
        END DO
    END ASSOCIATE
    
    !Convert initial soil mositure contents to depths
    IF (.NOT. RootZone%Flags%lMoistureContentToDepth) THEN
        CALL RootZone%NonPondedAgRootZone%SoilMContent_To_Depth(NElements,iElemIDs,RootZone%ElemSoilsData%TotalPorosity,iStat)  ;  IF (iStat .EQ. -1) RETURN
        CALL RootZone%PondedAgRootZone%SoilMContent_To_Depth(NElements,RootZone%ElemSoilsData%TotalPorosity)
        CALL RootZone%UrbanRootZone%SoilMContent_To_Depth(NElements,iElemIDs,RootZone%ElemSoilsData%TotalPorosity,iStat)        ;  IF (iStat .EQ. -1) RETURN
        CALL RootZone%NVRVRootZone%SoilMContent_To_Depth(NElements,iElemIDs,RootZone%ElemSoilsData%TotalPorosity,iStat)         ;  IF (iStat .EQ. -1) RETURN
        RootZone%Flags%lMoistureContentToDepth = .TRUE.
    END IF
    
    !Make sure that soil moisture at the end of previous timestep is saved, in case it is updated due to chnage in land use area
    !(only the land uses the model has: the arrays of the others are not allocated)
    IF (RootZone%Flags%lNonPondedAg_Defined) THEN
        RootZone%NonPondedAgRootZone%Crops%SoilM_Precip_P_BeforeUpdate = RootZone%NonPondedAgRootZone%Crops%SoilM_Precip_P
        RootZone%NonPondedAgRootZone%Crops%SoilM_AW_P_BeforeUpdate     = RootZone%NonPondedAgRootZone%Crops%SoilM_AW_P
        RootZone%NonPondedAgRootZone%Crops%SoilM_Oth_P_BeforeUpdate    = RootZone%NonPondedAgRootZone%Crops%SoilM_Oth_P
    END IF
    IF (RootZone%Flags%lPondedAg_Defined) THEN
        RootZone%PondedAgRootZone%Crops%SoilM_Precip_P_BeforeUpdate    = RootZone%PondedAgRootZone%Crops%SoilM_Precip_P
        RootZone%PondedAgRootZone%Crops%SoilM_AW_P_BeforeUpdate        = RootZone%PondedAgRootZone%Crops%SoilM_AW_P
        RootZone%PondedAgRootZone%Crops%SoilM_Oth_P_BeforeUpdate       = RootZone%PondedAgRootZone%Crops%SoilM_Oth_P
    END IF
    IF (RootZone%Flags%lUrban_Defined) THEN
        RootZone%UrbanRootZone%UrbData%SoilM_Precip_P_BeforeUpdate     = RootZone%UrbanRootZone%UrbData%SoilM_Precip_P
        RootZone%UrbanRootZone%UrbData%SoilM_AW_P_BeforeUpdate         = RootZone%UrbanRootZone%UrbData%SoilM_AW_P
        RootZone%UrbanRootZone%UrbData%SoilM_Oth_P_BeforeUpdate        = RootZone%UrbanRootZone%UrbData%SoilM_Oth_P
    END IF
    IF (RootZone%Flags%lNVRV_Defined) THEN
        RootZone%NVRVRootZone%NVRV%SoilM_Precip_P_BeforeUpdate         = RootZone%NVRVRootZone%NVRV%SoilM_Precip_P
        RootZone%NVRVRootZone%NVRV%SoilM_AW_P_BeforeUpdate             = RootZone%NVRVRootZone%NVRV%SoilM_AW_P
        RootZone%NVRVRootZone%NVRV%SoilM_Oth_P_BeforeUpdate            = RootZone%NVRVRootZone%NVRV%SoilM_Oth_P
    END IF
    
    !Initial regional moisture (includes pond storage) and pond storage
    RootZone%RSoilM_P = RegionalMoistStorage(RootZone,AppGrid)
    CALL RootZone%PondedAgRootZone%ComputeRegionalPondStorage(AppGrid,lAssignToPreviousTime=.TRUE.)
    CALL RootZone%PondedAgRootZone%ComputeRegionalPondStorage_ForBudgetCrops(AppGrid,lAssignToPreviousTime=.TRUE.)

  END SUBROUTINE RootZone_v41_ReadTSData
  
  
  ! -------------------------------------------------------------
  ! --- READ RETURN FLOW FRACTION DATA
  ! -------------------------------------------------------------
  SUBROUTINE ReadReturnFlowFractions(Logger,TimeStep,ReturnFracFile,lReturnFracUpdated,iStat)
    TYPE(MessageLoggerType),TARGET,INTENT(INOUT) :: Logger
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    TYPE(RealTSDataInFileType)    :: ReturnFracFile
    LOGICAL,INTENT(OUT)           :: lReturnFracUpdated
    INTEGER,INTENT(OUT)           :: iStat

    !Local variables
    INTEGER :: FileReadCode

    !Inform user about progress
    CALL Logger%EchoProgress('Reading return flow fractions time series data')

    !Read data
    CALL ReturnFracFile%ReadTSData(TimeStep,'Return flow fractions data',FileReadCode,iStat)

    IF (FileReadCode .EQ. f_IO_SuccessfulRead) THEN
        lReturnFracUpdated = .TRUE.
    ELSE
        lReturnFracUpdated = .FALSE.
    END IF

  END SUBROUTINE ReadReturnFlowFractions
  
  
  ! -------------------------------------------------------------
  ! --- READ RE-USE FRACTION DATA
  ! -------------------------------------------------------------
  SUBROUTINE ReadReuseFractions(Logger,TimeStep,ReuseFracFile,lReuseFracUpdated,iStat)
    TYPE(MessageLoggerType),TARGET,INTENT(INOUT) :: Logger
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    TYPE(RealTSDataInFileType)    :: ReuseFracFile
    LOGICAL,INTENT(OUT)           :: lReuseFracUpdated
    INTEGER,INTENT(OUT)           :: iStat

    !Local variables
    INTEGER :: FileReadCode

    !Inform user about progress
    CALL Logger%EchoProgress('Reading re-use fractions time series data')

    !Read data
    CALL ReuseFracFile%ReadTSData(TimeStep,'Applied water re-use fractions data',FileReadCode,iStat)

    lReuseFracUpdated = .FALSE.
    IF (FileReadCode .EQ. f_IO_SuccessfulRead) THEN
        lReuseFracUpdated = .TRUE.
    ELSE
        lReuseFracUpdated = .FALSE.
    END IF
    
  END SUBROUTINE ReadReuseFractions
  
  
  ! -------------------------------------------------------------
  ! --- READ AG WATER DEMAND DATA
  ! -------------------------------------------------------------
  SUBROUTINE ReadAgWaterDemand(TimeStep,AgWaterDemandFile,lAgWaterDemandUpdated,iStat)
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    TYPE(RealTSDataInFileType)    :: AgWaterDemandFile
    LOGICAL,INTENT(OUT)           :: lAgWaterDemandUpdated
    INTEGER,INTENT(OUT)           :: iStat
    
    !Local variables
    INTEGER :: FileReadCode

    !Read data
    CALL AgWaterDemandFile%ReadTSData(TimeStep,'Agricultural water supply requirements data',FileReadCode,iStat)

    IF (FileReadCode .EQ. f_IO_SuccessfulRead) THEN
        lAgWaterDemandUpdated = .TRUE.
    ELSE
        lAgWaterDemandUpdated = .FALSE.
    END IF

  END SUBROUTINE ReadAgWaterDemand
  
  
  ! -------------------------------------------------------------
  ! --- READ IRRIGATION PERIOD DATA
  ! -------------------------------------------------------------
  SUBROUTINE ReadIrigPeriodData(TimeStep,IrigPeriodDataFile,lIrigPeriodUpdated,iStat)
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    TYPE(IntTSDataInFileType)     :: IrigPeriodDataFile
    LOGICAL,INTENT(OUT)           :: lIrigPeriodUpdated
    INTEGER,INTENT(OUT)           :: iStat
    
    !Local variables
    INTEGER :: FileReadCode

    !Read data
    CALL IrigPeriodDataFile%ReadTSData(TimeStep,'Irrigation periods data',FileReadCode,iStat)

    IF (FileReadCode .EQ. f_IO_SuccessfulRead) THEN
        lIrigPeriodUpdated = .TRUE.
    ELSE
        lIrigPeriodUpdated = .FALSE.
    END IF 

  END SUBROUTINE ReadIrigPeriodData

  
  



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
  SUBROUTINE RootZone_v41_PrintRestartData(RootZone,OutFile)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(GenericFileType)               :: OutFile
    
    CALL OutFile%WriteData(RootZone%RSoilM_P)
    CALL OutFile%WriteData(RootZone%RSoilM)
    
    IF (RootZone%Flags%lNonPondedAg_Defined) CALL RootZone%NonPondedAgRootZone%PrintRestartData(OutFile)
    IF (RootZone%Flags%lPondedAg_Defined) CALL RootZone%PondedAgRootZone%PrintRestartData(OutFile)
    IF (RootZone%Flags%lUrban_Defined) CALL RootZone%UrbanRootZone%PrintRestartData(OutFile)
    IF (RootZone%Flags%lNVRV_Defined)  CALL RootZone%NVRVRootZone%PrintRestartData(OutFile)

  END SUBROUTINE RootZone_v41_PrintRestartData


  ! -------------------------------------------------------------
  ! --- PRINT SOIL MOISTURE DEPTHS TO THE RESTART FILE
  ! --- (the restart data store contents; see GenericLandUseType)
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_PrintRestartMoistDepths(RootZone,OutFile)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(GenericFileType)               :: OutFile

    IF (RootZone%Flags%lNonPondedAg_Defined) CALL RootZone%NonPondedAgRootZone%Crops%PrintRestartMoistDepths(OutFile)
    IF (RootZone%Flags%lPondedAg_Defined) CALL RootZone%PondedAgRootZone%Crops%PrintRestartMoistDepths(OutFile)
    IF (RootZone%Flags%lUrban_Defined) CALL RootZone%UrbanRootZone%UrbData%PrintRestartMoistDepths(OutFile)
    IF (RootZone%Flags%lNVRV_Defined)  CALL RootZone%NVRVRootZone%NVRV%PrintRestartMoistDepths(OutFile)

  END SUBROUTINE RootZone_v41_PrintRestartMoistDepths
  
  
  ! -------------------------------------------------------------
  ! --- GATEWAY PROCEDURE TO PRINT OUT RESULTS
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_PrintResults(RootZone,AppGrid,ETData,TimeStep,lEndOfSimulation,iColCropCoeff_NonPondedAg,iColCropCoeff_PondedAg,iColCropCoeff_Urban,iColCropCoeff_NVRV)
    CLASS(RootZone_v41_Type)      :: RootZone
    TYPE(AppGridType),INTENT(IN)  :: AppGrid
    TYPE(ETTYpe),INTENT(IN)       :: ETData          !Not used in this version
    TYPE(TimeStepType),INTENT(IN) :: TimeStep        !Not used
    LOGICAL,INTENT(IN)            :: lEndOfSimulation
    INTEGER,OPTIONAL,INTENT(IN)   :: iColCropCoeff_NonPondedAg(:,:),iColCropCoeff_PondedAg(:,:),iColCropCoeff_Urban(:),iColCropCoeff_NVRV(:,:)  !Not used in this version
    
    !Local variables
    REAL(8),DIMENSION(AppGrid%NElements)     :: DemandFracAg,ElemPrecip
    REAL(8),DIMENSION(AppGrid%NSubregions+1) :: RPump_Ag,RPump_Urb, &
                                                RDeli_Ag,RDeli_Urb, &
                                                RUpstrmElemRunoff_Ag,RUpstrmElemRunoff_Urb,RUpstrmElemRunoff_NV,      &
                                                RLUArea_Ag,RLUArea_Urb,RLUArea_NV,RGenericMoist_Ag,RGenericMoist_Urb, &
                                                RGenericMoist_NV
                                                
    !Echo progress
    IF (ASSOCIATED(RootZone%Logger)) THEN
        CALL RootZone%Logger%EchoProgress('Printing results of root zone simulation')
    ELSE
        CALL RootZone%Logger%EchoProgress('Printing results of root zone simulation')
    END IF
    
    !Initialize
    ElemPrecip = RootZone%ElemPrecipData%Precip
    
    ASSOCIATE (pFlags            => RootZone%Flags                                , &
               prGenericMoisture => RootZone%GenericMoistureData%rGenericMoisture )

      !Compute total agricultural element demand fractions
      DemandFracAg = 0.0
      IF (pFlags%lNonPondedAg_Defined) DemandFracAg = SUM(RootZone%NonPondedAgRootZone%Crops%ElemDemandFrac ,DIM=1)
      IF (pFlags%lPondedAg_Defined)    DemandFracAg = DemandFracAg + SUM(RootZone%PondedAgRootZone%Crops%ElemDemandFrac ,DIM=1)
     
      !Compute variables necessary for both land&water use and root zone budget files
      IF (pFlags%LWUseBudRawFile_Defined .OR. pFlags%RootZoneBudRawFile_Defined) THEN
        RPump_Ag              = RegionalPumping(RootZone,AppGrid,f_iLandUse_Ag)
        RPump_Urb             = RegionalPumping(RootZone,AppGrid,f_iLandUse_Urb)
        RDeli_Ag              = RegionalDeliveries(RootZone,AppGrid,f_iLandUse_Ag)
        RDeli_Urb             = RegionalDeliveries(RootZone,AppGrid,f_iLandUse_Urb)
        RUpstrmElemRunoff_Ag  = RegionalUpStrmElemFlow(AppGrid,RootZone,DemandFracAg,f_iLandUse_Ag)
        RUpstrmElemRunoff_Urb = RegionalUpStrmElemFlow(AppGrid,RootZone,DemandFracAg,f_iLandUse_Urb)
        RUpstrmElemRunoff_NV  = RegionalUpStrmElemFlow(AppGrid,RootZone,DemandFracAg,f_iLandUse_NVRV)
        RLUArea_Ag            = RegionalLUArea(RootZone,AppGrid,f_iLandUse_Ag)
        RLUArea_Urb           = RegionalLUArea(RootZone,AppGrid,f_iLandUse_Urb)
        RLUArea_NV            = RegionalLUArea(RootZone,AppGrid,f_iLandUse_NVRV)
        IF (pFlags%lGenericMoistureFile_Defined) THEN
            RGenericMoist_Ag  = RegionalGenericMoistInflow(RootZone,AppGrid,f_iLandUse_Ag)
            RGenericMoist_Urb = RegionalGenericMoistInflow(RootZone,AppGrid,f_iLandUse_Urb)
            RGenericMoist_NV  = RegionalGenericMoistInflow(RootZone,AppGrid,f_iLandUse_NVRV)
        ELSE
            RGenericMoist_Ag  = 0.0
            RGenericMoist_Urb = 0.0
            RGenericMoist_NV  = 0.0
        END IF
      END IF
          
      !Land and water use budget file
      IF (pFlags%LWUseBudRawFile_Defined) CALL WriteLWUseFlowsToBudRawFile(RootZone,AppGrid,RLUArea_Ag,RLUArea_Urb,RPump_Ag,RPump_Urb,RDeli_Ag,RDeli_Urb,RUpstrmElemRunoff_Ag,RUpstrmElemRunoff_Urb)
      
      !Root zone budget file
      IF (pFlags%RootZoneBudRawFile_Defined) CALL WriteRootZoneFlowsToBudRawFile(AppGrid,RPump_Ag,RDeli_Ag,RGenericMoist_Ag,RPump_Urb,RDeli_Urb,RGenericMoist_Urb,RUpstrmElemRunoff_Ag,RUpstrmElemRunoff_Urb,RUpstrmElemRunoff_NV,RLUArea_Ag,RLUArea_Urb,RLUArea_NV,RGenericMoist_NV,RootZone)
      
      !Non-ponded ag results print-out
      CALL RootZone%NonPondedAgRootZone%PrintResults(AppGrid,RootZone%ElemSupply,ElemPrecip,prGenericMoisture)

      !Ponded ag results print-out
      CALL RootZone%PondedAgRootZone%PrintResults(AppGrid,RootZone%ElemSupply,ElemPrecip,prGenericMoisture)

      !Final moisture print-out
      IF (lEndOfSimulation) THEN
        IF (pFlags%FinalMoistureOutFile_Defined) CALL WriteFinalMoistures(AppGrid%NElements,AppGrid%AppElement%ID,RootZone)
      END IF

    END ASSOCIATE
    
  END SUBROUTINE RootZone_v41_PrintResults
  
  
  ! -------------------------------------------------------------
  ! --- PRINT OUT FINAL MOISTURES
  ! -------------------------------------------------------------
  SUBROUTINE WriteFinalMoistures(NElements,iElemIDs,RootZone)
    INTEGER,INTENT(IN)      :: NElements,iElemIDs(NElements)
    TYPE(RootZone_v41_Type) :: RootZone
    
    !Local variables
    INTEGER           :: iNCrops,indxCrop,indxElem
    CHARACTER(LEN=16) :: cArrayNP(RootZone%NonPondedAgRootZone%NCrops+1) , &
                         cArrayP(RootZone%PondedAgRootZone%iNCrops+1)    , &
                         cArrayU(2)                                      , &
                         cArrayNVRV(RootZone%NVRVRootZone%iNNVRV+1)
    CHARACTER         :: FormatSpec*50
    
    ASSOCIATE (pOutFile     => RootZone%FinalMoistureOutfile , &
               pFlags       => RootZone%Flags                , &
               pNonPondedAg => RootZone%NonPondedAgRootZone  , &
               pPondedAg    => RootZone%PondedAgRootZone     , &
               pUrban       => RootZone%UrbanRootZone        , &
               pNVRV        => RootZone%NVRVRootZone         )
    
      !Non-ponded ag moistures
      IF (pFlags%lNonPondedAg_Defined) THEN
       
        !Initialize
        iNCrops    = pNonPondedAg%NCrops
        FormatSpec = ''
        FormatSpec = '(' // TRIM(IntToText(iNCrops+1)) // '(A16,2X))' 
    
        !Titles
        cArrayNP    = ''
        cArrayNP(1) = 'C             IE'
        DO indxCrop=1,iNCrops
          cArrayNP(indxCrop+1) = 'SOILM[' // pNonPondedAg%CropCodes(indxCrop) // ']'
          cArrayNP(indxCrop+1) = ADJUSTR(cArrayNP(indxCrop+1))
        END DO
        CALL pOutFile%WriteData('C*******************************************************************************')
        CALL pOutFile%WriteData('C                           Final Soil Moisture Contents')                       
        CALL pOutFile%WriteData('C                          For Non-Ponded Agricultural Lands')
        CALL pOutFile%WriteData('C')                                                                              
        CALL pOutFile%WriteData('C   IE   ;   Element ID')                                                         
        CALL pOutFile%WriteData('C   SOILM;   Final root zone moisture content; [L/L]')
        CALL pOutFile%WriteData('C') 
        CALL pOutFile%WriteData('C-------------------------------------------------------------------------------')
        CALL pOutFile%WriteData(cArrayNP,FormatSpec=FormatSpec)
        CALL pOutFile%WriteData('C-------------------------------------------------------------------------------')
      
        !Values
        DO indxElem=1,NElements
          cArrayNP    = ''
          cArrayNP(1) = ADJUSTR(TRIM(IntToText(iElemIDs(indxElem))))
          DO indxCrop=1,iNCrops
            WRITE (cArrayNP(indxCrop+1),'(F8.6)') (pNonPondedAg%Crops%SoilM_Precip(indxCrop,indxElem) + pNonPondedAg%Crops%SoilM_AW(indxCrop,indxElem) + pNonPondedAg%Crops%SoilM_Oth(indxCrop,indxElem)) / (pNonPondedAg%RootDepth(indxCrop) * pNonPondedAg%rSpatialRootDepthFractions(indxCrop,indxElem))
          END DO
          CALL pOutFile%WriteData(cArrayNP,FormatSpec=FormatSpec)
        END DO
      END IF
    
      !Ponded ag moistures
      IF (pFlags%lPondedAg_Defined) THEN
       
        !Initialize
        iNCrops    = pPondedAg%iNCrops
        FormatSpec = ''
        FormatSpec = '(' // TRIM(IntToText(iNCrops+1)) // '(A16,2X))'
    
        !Titles
        cArrayP     = ''
        cArrayP(1)  = 'C             IE'
        DO indxCrop=1,iNCrops
          cArrayP(indxCrop+1) = 'SOILM[' // TRIM(pPondedAg%cCropCodes(indxCrop)) // ']'
          cArrayP(indxCrop+1) = ADJUSTR(cArrayP(indxCrop+1))
        END DO
        CALL pOutFile%WriteData('C*******************************************************************************')
        CALL pOutFile%WriteData('C                           Final Soil Moisture Contents')                       
        CALL pOutFile%WriteData('C                          For Ponded Agricultural Lands')
        CALL pOutFile%WriteData('C')                                                                              
        CALL pOutFile%WriteData('C   IE   ;   Element ID')                                                         
        CALL pOutFile%WriteData('C   SOILM;   Final root zone moisture content; [L/L]')
        CALL pOutFile%WriteData('C') 
        CALL pOutFile%WriteData('C-------------------------------------------------------------------------------')
        CALL pOutFile%WriteData(cArrayP,FormatSpec=FormatSpec)
        CALL pOutFile%WriteData('C-------------------------------------------------------------------------------')
      
        !Values
        DO indxElem=1,NElements
          cArrayP    = ''
          cArrayP(1) = ADJUSTR(TRIM(IntToText(iElemIDs(indxElem))))
          DO indxCrop=1,iNCrops
            WRITE (cArrayP(indxCrop+1),'(F8.6)') (pPondedAg%Crops%SoilM_Precip(indxCrop,indxElem) + pPondedAg%Crops%SoilM_AW(indxCrop,indxElem) + pPondedAg%Crops%SoilM_Oth(indxCrop,indxElem)) / pPondedAg%rRootDepth(indxCrop,indxElem)
          END DO
          CALL pOutFile%WriteData(cArrayP,FormatSpec=FormatSpec)
        END DO
      END IF
      
      !Urban moistures
      IF (pFlags%lUrban_Defined) THEN
       
        !Initialize
        FormatSpec = ''
        FormatSpec = '(2(A16,2X))' 
    
        !Titles
        CALL pOutFile%WriteData('C*******************************************************************************')
        CALL pOutFile%WriteData('C                           Final Soil Moisture Contents')                       
        CALL pOutFile%WriteData('C                                For Urban Lands')
        CALL pOutFile%WriteData('C')                                                                              
        CALL pOutFile%WriteData('C   IE   ;   Element ID')                                                         
        CALL pOutFile%WriteData('C   SOILM;   Final root zone moisture content; [L/L]')
        CALL pOutFile%WriteData('C') 
        CALL pOutFile%WriteData('C-------------------------------------------------------------------------------')
        CALL pOutFile%WriteData('C             IE      SOILM[URBAN]')
        CALL pOutFile%WriteData('C-------------------------------------------------------------------------------')
      
        !Values
        DO indxElem=1,NElements
          cArrayU    = ''
          cArrayU(1) = ADJUSTR(TRIM(IntToText(iElemIDs(indxElem))))
          WRITE (cArrayU(2),'(F8.6)') (pUrban%UrbData%SoilM_Precip(indxElem,1) + pUrban%UrbData%SoilM_AW(indxElem,1) + pUrban%UrbData%SoilM_Oth(indxElem,1)) / pUrban%RootDepth(indxElem)
          CALL pOutFile%WriteData(cArrayU,FormatSpec=FormatSpec)
        END DO
      END IF
      
      !Native and riparian veg moistures
      IF (pFlags%lNVRV_Defined) THEN
       
        !Initialize
        iNCrops    = 2
        FormatSpec = ''
        FormatSpec = '(3(A16,2X))' 
    
        !Titles
        cArrayNVRV     = ''
        cArrayNVRV(1)  = 'C             IE'
        DO indxCrop=1,pNVRV%iNNVRV
          cArrayNVRV(indxCrop+1) = 'SOILM[' // TRIM(pNVRV%cVegCodes(indxCrop)) // ']'
          cArrayNVRV(indxCrop+1) = ADJUSTR(cArrayNVRV(indxCrop+1))
        END DO
        CALL pOutFile%WriteData('C*******************************************************************************')
        CALL pOutFile%WriteData('C                           Final Soil Moisture Contents')                       
        CALL pOutFile%WriteData('C                      For Native and Riparian Vegetation Lands')
        CALL pOutFile%WriteData('C')                                                                              
        CALL pOutFile%WriteData('C   IE   ;   Element ID')                                                         
        CALL pOutFile%WriteData('C   SOILM;   Final root zone moisture content; [L/L]')
        CALL pOutFile%WriteData('C') 
        CALL pOutFile%WriteData('C-------------------------------------------------------------------------------')
        CALL pOutFile%WriteData(cArrayNVRV,FormatSpec=FormatSpec)
        CALL pOutFile%WriteData('C-------------------------------------------------------------------------------')
      
        !Values
        DO indxElem=1,NElements
          cArrayNVRV    = ''
          cArrayNVRV(1) = ADJUSTR(TRIM(IntToText(iElemIDs(indxElem))))
          DO indxCrop=1,pNVRV%iNNVRV
              WRITE (cArrayNVRV(indxCrop+1),'(F8.6)') (pNVRV%NVRV%SoilM_Precip(indxCrop,indxElem) + pNVRV%NVRV%SoilM_AW(indxCrop,indxElem) + pNVRV%NVRV%SoilM_Oth(indxCrop,indxElem)) / pNVRV%rRootDepth(indxCrop,indxElem)
          END DO
          CALL pOutFile%WriteData(cArrayNVRV,FormatSpec=FormatSpec)
        END DO
      END IF
      
    END ASSOCIATE
    
  END SUBROUTINE WriteFinalMoistures
  
  
  ! -------------------------------------------------------------
  ! --- PRINT OUT FLOWS TO ROOT ZONE BUDGET FILE FOR POST-PROCESSING
  ! -------------------------------------------------------------
  SUBROUTINE WriteRootZoneFlowsToBudRawFile(AppGrid,RPump_Ag,RDeli_Ag,RGenericMoist_Ag,RPump_Urb,RDeli_Urb,RGenericMoist_Urb,RUpstrmElemRunoff_Ag,RUpstrmElemRunoff_Urb,RUpstrmElemRunoff_NV,RLUArea_Ag,RLUArea_Urb,RLUArea_NV,RGenericMoist_NV,RootZone)
    TYPE(AppGridType),INTENT(IN)    :: AppGrid
    REAL(8),DIMENSION(:),INTENT(IN) :: RPump_Ag,RDeli_Ag,RGenericMoist_Ag,RPump_Urb,RDeli_Urb,RGenericMoist_Urb,RUpstrmElemRunoff_Ag,RUpstrmElemRunoff_Urb,RUpstrmElemRunoff_NV,RLUArea_Ag,RLUArea_Urb,RLUArea_NV,RGenericMoist_NV
    TYPE(RootZone_v41_Type)         :: RootZone
    
    !Local variables
    INTEGER                                  :: NRegions,NElements
    REAL(8)                                  :: DummyArray(f_iNRootZoneBudColumns,(AppGrid%NSubregions+1)) 
    REAL(8),DIMENSION(AppGrid%NSubregions+1) :: RRunoff_Ag,RRunoff_Urb,RRunoff_NV,                   &
                                                RPrecip_Ag,RPrecip_Urb,RPrecip_NV,                   &
                                                RReuse_Ag,RReuse_Urb,                                &
                                                RReturn_Ag,RReturn_Urb,                              &
                                                RDrain_Ag,                                           &
                                                RSoilMCh_Ag,RSoilMCh_Urb,RSoilMCh_NV,                &
                                                RInfilt_Ag,RInfilt_Urb,RInfilt_NV,                   &
                                                RGWInflow_Ag,RGWInflow_Urb,RGWInflow_NV,             &
                                                RRVETFromStrm_NV,                                    &
                                                RETPot_Ag,RETPot_Urb,RETPot_NV,                      &
                                                RETa_Ag,RETa_Urb,RETa_NV,                            &
                                                RPerc_Ag,RPerc_Urb,RPerc_NV,                         &
                                                Error_Ag,Error_Urb,Error_NV
    
    !Initialize
    NRegions  = AppGrid%NSubregions
    NElements = AppGrid%NElements
    
    RETPot_Ag         = 0.0
    RPrecip_Ag        = 0.0
    RRunoff_Ag        = 0.0
    RReuse_Ag         = 0.0
    RReturn_Ag        = 0.0
    RDrain_Ag         = 0.0
    RSoilMCh_Ag       = 0.0
    RInfilt_Ag        = 0.0
    RGWInflow_Ag      = 0.0    
    RETa_Ag           = 0.0
    RPerc_Ag          = 0.0
    Error_Ag          = 0.0
    RETPot_Urb        = 0.0
    RPrecip_Urb       = 0.0
    RRunoff_Urb       = 0.0
    RReuse_Urb        = 0.0
    RReturn_Urb       = 0.0
    RSoilMCh_Urb      = 0.0
    RInfilt_Urb       = 0.0
    RGWInflow_Urb     = 0.0    
    RETa_Urb          = 0.0
    RPerc_Urb         = 0.0
    Error_Urb         = 0.0
    RETPot_NV         = 0.0
    RRunoff_NV        = 0.0
    RPrecip_NV        = 0.0
    RSoilMCh_NV       = 0.0
    RInfilt_NV        = 0.0
    RGWInflow_NV      = 0.0 
    RRVETFromStrm_NV  = 0.0
    RETa_NV           = 0.0
    RPerc_NV          = 0.0
    Error_NV          = 0.0
    
    ASSOCIATE (pFlags => RootZone%Flags)
               
      !Regional moisture storages
      RootZone%RSoilM = RegionalMoistStorage(RootZone,AppGrid)
      CALL RootZone%PondedAgRootZone%ComputeRegionalPondStorage(AppGrid,lAssignToPreviousTime=.FALSE.)
    
      !Compute subregional values
      !---------------------------
      !Ponded and non-ponded ag
      IF (pFlags%lNonPondedAg_Defined .OR. pFlags%lPondedAg_Defined) THEN
          CALL RegionalETPot(RootZone,AppGrid,f_iLandUse_Ag,RETPot_Ag)
          RPrecip_Ag   = RegionalPrecip(RootZone,AppGrid,f_iLandUse_Ag)       
          RRunoff_Ag   = RegionalRunoff(AppGrid,RootZone,f_iLandUse_Ag)       
          RReuse_Ag    = RegionalReuse(RootZone,AppGrid,f_iLandUse_Ag)       
          RReturn_Ag   = RegionalReturn(AppGrid,RootZone,f_iLandUse_Ag)       
          RSoilMCh_Ag  = RegionalSoilMChange(RootZone,AppGrid,f_iLandUse_Ag) 
          RInfilt_Ag   = RegionalInfiltration(AppGrid,RootZone,f_iLandUse_Ag)
          RDrain_Ag    = RegionalDrain(AppGrid,RootZone,f_iLandUse_Ag)       
          RETa_Ag      = RegionalETa(RootZone,AppGrid,f_iLandUse_Ag)        
          RPerc_Ag     = RegionalPerc_ForLU(AppGrid,RootZone,f_iLandUse_Ag)       
          RGWInflow_Ag = RegionalGWInflow(RootZone,AppGrid,f_iLandUse_Ag)       
          Error_Ag     = RootZone%RSoilM_P(:,1) + RSoilMCh_Ag + RInfilt_Ag + RGWInflow_Ag + RGenericMoist_Ag - RDrain_Ag - RETa_Ag - RPerc_Ag - RootZone%RSoilM(:,1)
      END IF
            
      !Urban
      IF (pFlags%lUrban_Defined) THEN
          CALL RegionalETPot(RootZone,AppGrid,f_iLandUse_Urb,RETPot_Urb)
          RPrecip_Urb   = RegionalPrecip(RootZone,AppGrid,f_iLandUse_Urb)       
          RRunoff_Urb   = RegionalRunoff(AppGrid,RootZone,f_iLandUse_Urb)       
          RReuse_Urb    = RegionalReuse(RootZone,AppGrid,f_iLandUse_Urb)       
          RReturn_Urb   = RegionalReturn(AppGrid,RootZone,f_iLandUse_Urb)       
          RSoilMCh_Urb  = RegionalSoilMChange(RootZone,AppGrid,f_iLandUse_Urb)        
          RInfilt_Urb   = RegionalInfiltration(AppGrid,RootZone,f_iLandUse_Urb)       
          RETa_Urb      = RegionalETa(RootZone,AppGrid,f_iLandUse_Urb)       
          RPerc_Urb     = RegionalPerc_ForLU(AppGrid,RootZone,f_iLandUse_Urb)       
          RGWInflow_Urb = RegionalGWInflow(RootZone,AppGrid,f_iLandUse_Urb)       
          Error_Urb     = RootZone%RSoilM_P(:,2) + RSoilMCh_Urb + RInfilt_Urb + RGWInflow_Urb + RGenericMoist_Urb - RETa_Urb - RPerc_Urb - RootZone%RSoilM(:,2)
      END IF
      
      !Native and riparian veg
      IF (pFlags%lNVRV_Defined) THEN
          CALL RegionalETPot(RootZone,AppGrid,f_iLandUse_NVRV,RETPot_NV)
          RPrecip_NV       = RegionalPrecip(RootZone,AppGrid,f_iLandUse_NVRV)          
          RRunoff_NV       = RegionalRunoff(AppGrid,RootZone,f_iLandUse_NVRV)
          RSoilMCh_NV      = RegionalSoilMChange(RootZone,AppGrid,f_iLandUse_NVRV) 
          RInfilt_NV       = RegionalInfiltration(AppGrid,RootZone,f_iLandUse_NVRV)
          CALL RootZone%NVRVRootZone%GetRegionalRVETFromStrm(AppGrid,RRVETFromStrm_NV)
          RETa_NV          = RegionalETa(RootZone,AppGrid,f_iLandUse_NVRV)  
          RPerc_NV         = RegionalPerc_ForLU(AppGrid,RootZone,f_iLandUse_NVRV)
          RGWInflow_NV     = RegionalGWInflow(RootZone,AppGrid,f_iLandUse_NVRV)
          Error_NV         = RootZone%RSoilM_P(:,3) + RSoilMCh_NV + RInfilt_NV + RGWInflow_NV + RGenericMoist_NV + RRVETFromStrm_NV - RETa_NV - RPerc_NV - RootZone%RSoilM(:,3)
      END IF
      
    END ASSOCIATE
    
    !Store in temporary array
    DummyArray(1,:)  = RLUArea_Ag                                                  !Agricultural area
    DummyArray(2,:)  = RETPot_Ag                                                   !Potential ET on ag lands
    DummyArray(3,:)  = RPrecip_Ag                                                  !Precipitation on ag lands
    DummyArray(4,:)  = RRunoff_Ag                                                  !Runoff from ag lands
    DummyArray(5,:)  = RDeli_Ag + RPump_Ag                                         !Prime applied water on ag lands prior to application of re-use water
    DummyArray(6,:)  = RUpstrmElemRunoff_Ag                                        !Surface runoff from upstream elements/subregions used on ag lands
    DummyArray(7,:)  = RReuse_Ag                                                   !Applied recycled water on ag lands 
    DummyArray(8,:)  = RReturn_Ag                                                  !Return flow from ag lands
    DummyArray(9,:)  = RootZone%RSoilM_P(:,1)                                      !Storage at the beginning of the time interval
    DummyArray(10,:) = RSoilMCh_Ag                                                 !Soil moisture change due to expansion/contraction of ag lands
    DummyArray(11,:) = RInfilt_Ag                                                  !Infiltration on ag lands
    DummyArray(12,:) = RGWInflow_Ag                                                !Groundwater inflow on ag lands
    DummyArray(13,:) = RGenericMoist_Ag                                            !Generic moisture inflow to ag lands
    DummyArray(14,:) = RDrain_Ag                                                   !Rice/refuge pond drainage on ag lands
    DummyArray(15,:) = RETa_Ag                                                     !ET on ag lands
    DummyArray(16,:) = RPerc_Ag                                                    !Percolation on ag lands
    DummyArray(17,:) = RootZone%RSoilM(:,1)                                        !Storage at the end of the time interval
    DummyArray(18,:) = Error_Ag                                                    !Mass balance error for ag lands
    DummyArray(19,:) = RLUArea_Urb                                                 !Urban area
    DummyArray(20,:) = RETPot_Urb                                                  !Potential ET on urban lands
    DummyArray(21,:) = RPrecip_Urb                                                 !Precipitation on urban lands
    DummyArray(22,:) = RRunoff_Urb                                                 !Runoff from urban lands
    DummyArray(23,:) = RDeli_Urb + RPump_Urb                                       !Prime applied water on urban lands prior to re-used water
    DummyArray(24,:) = RUpstrmElemRunoff_Urb                                       !Surface runoff from upstream elements/subregions used on urban lands
    DummyArray(25,:) = RReuse_Urb                                                  !Applied recycled water on urban indoors and outdoors
    DummyArray(26,:) = RReturn_Urb                                                 !Return flow from urban lands
    DummyArray(27,:) = RootZone%RSoilM_P(:,2)                                      !Storage at the beginning of the time interval
    DummyArray(28,:) = RSoilMCh_Urb                                                !Soil moisture change due to expansion/contraction of urban lands
    DummyArray(29,:) = RInfilt_Urb                                                 !Infiltration on urban lands
    DummyArray(30,:) = RGWInflow_Urb                                               !Groundwater inflow on urban lands
    DummyArray(31,:) = RGenericMoist_Urb                                           !Generic moisture inflow to urban lands
    DummyArray(32,:) = RETa_Urb                                                    !ET on urban lands
    DummyArray(33,:) = RPerc_Urb                                                   !Percolation on urban lands
    DummyArray(34,:) = RootZone%RSoilM(:,2)                                        !Storage at the end of the time interval     
    DummyArray(35,:) = Error_Urb                                                   !Mass balance error at urban lands
    DummyArray(36,:) = RLUArea_NV                                                  !Natural area
    DummyArray(37,:) = RETPot_NV                                                   !Potential ET on natural lands
    DummyArray(38,:) = RPrecip_NV                                                  !Precipitation on natural lands
    DummyArray(39,:) = RUpstrmElemRunoff_NV                                        !Runoff from upstream elements onto natural lands
    DummyArray(40,:) = RRunoff_NV                                                  !Total surface flow on natural lands
    DummyArray(41,:) = RootZone%RSoilM_P(:,3)                                      !Storage at the beginning of the time interval
    DummyArray(42,:) = RSoilMCh_NV                                                 !Soil moisture change due to expansion/contraction of natural lands
    DummyArray(43,:) = RInfilt_NV                                                  !Infiltration on natural lands
    DummyArray(44,:) = RGWInflow_NV                                                !Groundwater inflow on natural lands
    DummyArray(45,:) = RGenericMoist_NV                                            !Generic moisture inflow to natural lands
    DummyArray(46,:) = RRVETFromStrm_NV                                            !Stream inflow to meet riparian ET
    DummyArray(47,:) = RETa_NV                                                     !ET on natural lands
    DummyArray(48,:) = RPerc_NV                                                    !Percolation on natural lands
    DummyArray(49,:) = RootZone%RSoilM(:,3)                                        !Storage at the end of the time interval          
    DummyArray(50,:) = Error_NV                                                    !Mass balance error at native and riparian lands

    !Print out values to binary file
    CALL RootZone%RootZoneBudRawFile%WriteData(DummyArray)

  END SUBROUTINE WriteRootZoneFlowsToBudRawFile
  
  
  ! -------------------------------------------------------------
  ! --- PRINT OUT FLOWS TO LAND & WATER USE BUDGET FILE FOR POST-PROCESSING
  ! -------------------------------------------------------------
  SUBROUTINE WriteLWUseFlowsToBudRawFile(RootZone,AppGrid,RLUArea_Ag,RLUArea_Urb,RPump_Ag,RPump_Urb,RDeli_Ag,RDeli_Urb,RUpstrmElemRunoff_Ag,RUpstrmElemRunoff_Urb)
    CLASS(RootZone_v41_Type)        :: RootZone
    TYPE(AppGridType),INTENT(IN)    :: AppGrid
    REAL(8),DIMENSION(:),INTENT(IN) :: RLUArea_Ag,RLUArea_Urb,RPump_Ag,RPump_Urb,RDeli_Ag,RDeli_Urb,RUpstrmElemRunoff_Ag,RUpstrmElemRunoff_Urb
    
    !Local variables
    REAL(8)                                  :: DummyArray(f_iNLWUseBudColumns,(AppGrid%NSubregions+1))
    REAL(8),DIMENSION(AppGrid%NSubregions+1) :: RDemandRaw_Ag,RDemand_Ag,RDemand_Urb, &
                                                RDemandShort_Ag,RDemandShort_Urb,     &
                                                RETAW,RETP,RETOth,RETGW
    
    !Compute budget terms
    IF (RootZone%Flags%lNonPondedAg_Defined .OR. RootZone%Flags%lPondedAg_Defined) THEN
      RDemandRaw_Ag   = RegionalAgRawDemand(RootZone,AppGrid)
      RDemand_Ag      = RegionalDemand(RootZone,AppGrid,f_iLandUse_Ag)
      RDemandShort_Ag = RDemand_Ag - RPump_Ag - RDeli_Ag - RUpstrmElemRunoff_Ag
      RETAW           = RegionalETAW(RootZone,AppGrid)
      RETP            = RegionalETP(RootZone,AppGrid)
      RETOth          = RegionalETOth(RootZone,AppGrid)
      RETGW           = RegionalETGW(RootZone,AppGrid)
    ELSE
      RDemandRaw_Ag   = 0.0
      RDemand_Ag      = 0.0
      RDemandShort_Ag = 0.0
      RETAW           = 0.0
      RETP            = 0.0
      RETOth          = 0.0
      RETGW           = 0.0
    END IF
    
    IF (RootZone%Flags%lUrban_Defined) THEN
      RDemand_Urb      = RegionalDemand(RootZone,AppGrid,f_iLandUse_Urb)
      RDemandShort_Urb = RDemand_Urb - RPump_Urb - RDeli_Urb - RUpstrmElemRunoff_Urb
    ELSE
      RDemand_Urb      = 0.0
      RDEmandShort_Urb = 0.0
    END IF
    
    !Store in temporary array
    DummyArray(1,:)  = RLUArea_Ag
    DummyArray(2,:)  = RDemandRaw_Ag
    DummyArray(3,:)  = RDemand_Ag
    DummyArray(4,:)  = RPump_Ag
    DummyArray(5,:)  = RDeli_Ag
    DummyArray(6,:)  = RUpstrmElemRunoff_Ag
    DummyArray(7,:)  = RDemandShort_Ag
    DummyArray(8,:)  = RETAW
    DummyArray(9,:)  = RETP
    DummyArray(10,:) = RETGW
    DummyArray(11,:) = RETOth
    DummyArray(12,:) = RLUArea_Urb
    DummyArray(13,:) = RDemand_Urb
    DummyArray(14,:) = RPump_Urb
    DummyArray(15,:) = RDeli_Urb
    DummyArray(16,:) = RUpstrmElemRunoff_Urb
    DummyArray(17,:) = RDemandShort_Urb

    !Print out values to binary file
    CALL RootZone%LWUseBudRawFile%WriteData(DummyArray)

    
  END SUBROUTINE WriteLWUseFlowsToBudRawFile

  
  
    
! ******************************************************************
! ******************************************************************
! ******************************************************************
! ***
! *** DEMAND COMPUTATIONS AND ROUTING
! ***
! ******************************************************************
! ******************************************************************
! ******************************************************************

  ! -------------------------------------------------------------
  ! --- COMPUTE AGRICULTURAL WATER DEMAND
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_ComputeWaterDemand(RootZone,AppGrid,TimeStep,ETData,iStat)
    CLASS(RootZone_v41_Type)      :: RootZone
    TYPE(AppGridType),INTENT(IN)  :: AppGrid
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    TYPE(ETType),INTENT(IN)       :: ETData
    INTEGER,INTENT(OUT)           :: iStat
    
    !Local variables
    INTEGER :: iElemIDs(AppGrid%NElements),iNElements,iStatArray(3)
    
    !Initialize
    iStat      = 0
    iStatArray = 0
    iNElements = AppGrid%NElements
    iElemIDs   = AppGrid%AppElement%ID
    
    !Return if root zone is not simulated
    IF (RootZone%NLands .EQ. 0) RETURN
    
    !Riparian ET demand from streams
    IF (RootZone%Flags%lNVRV_Defined)  THEN
        IF (ASSOCIATED(RootZone%Logger)) THEN
            CALL RootZone%Logger%EchoProgress('Computing riparian ET demand from streams...')
        ELSE
            CALL RootZone%Logger%EchoProgress('Computing riparian ET demand from streams...')
        END IF
        CALL RootZone%NVRVRootZone%ComputeWaterDemand(iNElements                                   , &
                                                      iElemIDs                                     , &
                                                      ETData                                       , &
                                                      TimeStep%DeltaT                              , &
                                                      RootZone%ElemPrecipData%Precip               , &
                                                      RootZone%GenericMoistureData%rGenericMoisture, &
                                                      RootZone%ElemSoilsData                       , &
                                                      RootZone%SolverData                          , &
                                                      RootZone%Flags%lLakeElems                    , &
                                                      iStatArray(1)                                )
    END IF

    !Echo progress
    IF (ASSOCIATED(RootZone%Logger)) THEN
        CALL RootZone%Logger%EchoProgress('Computing agricultural water demand...')
    ELSE
        CALL RootZone%Logger%EchoProgress('Computing agricultural water demand...')
    END IF

    !Compute ag water demand (urban water demands are read in as input)
    !Non-ponded ag
    IF (RootZone%Flags%lNonPondedAg_Defined) THEN
        CALL RootZone%NonPondedAgRootZone%ComputeWaterDemand(AppGrid                                      , &
                                                             ETData                                       , &
                                                             TimeStep%DeltaT                              , &
                                                             RootZone%ElemPrecipData%Precip               , &
                                                             RootZone%GenericMoistureData%rGenericMoisture, &
                                                             RootZone%ElemSoilsData                       , &
                                                             RootZone%AgWaterDemandFile%rValues           , &
                                                             RootZone%ReuseFracFile%rValues               , &
                                                             RootZone%ReturnFracFile%rValues              , &
                                                             RootZone%IrigPeriodFile%iValues              , &
                                                             RootZone%SolverData                          , &
                                                             RootZone%Flags%lLakeElems                    , &
                                                             RootZone%Flags%lReadNonPondedAgWaterDemand   , &
                                                             iStatArray(2)                                )
    END IF

    !Ponded ag
    IF (RootZone%Flags%lPondedAg_Defined) THEN
        CALL RootZone%PondedAgRootZone%ComputeWaterDemand(AppGrid                                      , &
                                                          ETData                                       , &
                                                          TimeStep%DeltaT                              , &
                                                          RootZone%ElemPrecipData%Precip               , &
                                                          RootZone%GenericMoistureData%rGenericMoisture, &
                                                          RootZone%ElemSoilsData                       , &
                                                          RootZone%HydCondPonded                       , &
                                                          RootZone%AgWaterDemandFile%rValues           , &
                                                          RootZone%IrigPeriodFile%iValues              , &
                                                          RootZone%Flags%lLakeElems                    , &
                                                          RootZone%Flags%lReadPondedAgWaterDemand      , &
                                                          iStatArray(3)                                )
    END IF
    
    !Check for errors
    IF (SUM(iStatArray) .NE. 0) THEN
        iStat = -1
        RETURN
    END IF
    
    !Compute demand and supply related fractions
    CALL RootZone%ComputeDemandSupplyRelatedFracs(AppGrid)

  END SUBROUTINE RootZone_v41_ComputeWaterDemand
  
  
  ! -------------------------------------------------------------
  ! --- COMPUTE FUTURE AGRICULTURAL WATER DEMAND UNTIL A SPECIFIED DATE
  ! --- NOTE: Effect of GW on demand is ignored to avoid solving gw system into the future
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_ComputeFutureWaterDemand(RootZone,AppGrid,TimeStep,Precip,ET,cEndComputeDate,iStat)
    CLASS(RootZone_v41_Type)      :: RootZone
    TYPE(AppGridType),INTENT(IN)  :: AppGrid
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    TYPE(PrecipitationType)       :: Precip
    TYPE(ETType)                  :: ET
    CHARACTER(LEN=*),INTENT(IN)   :: cEndComputeDate
    INTEGER,INTENT(OUT)           :: iStat 
    
    !Local variables
    INTEGER                 :: iNPeriods,iErrorCode,indxTime,iDim
    REAL(8)                 :: rDemand_Ag(AppGrid%NElements),rDemand_Urb(AppGrid%NElements)
    CLASS(RootZone_v41_Type),ALLOCATABLE :: RootZone_Work   !Same version as RootZone (v4.11 and v4.12 extend v4.1)
    TYPE(TimeStepType)      :: TimeStep_Work
    
    !Initialize
    iStat = 0

    !Return if root zone is not simulated
    IF (RootZone%NLands .EQ. 0) RETURN
    
    !Return if future demands are already computed until the date
    IF (ALLOCATED(RootZone%cFutureDemandDates)) THEN
        iDim = SIZE(RootZone%cFutureDemandDates)
        IF (RootZone%cFutureDemandDates(iDim) .TSGE. cEndComputeDate) RETURN
    END IF
    
    !Echo progress
    IF (ASSOCIATED(RootZone%Logger)) THEN
        CALL RootZone%Logger%EchoProgress('Computing future water demand')
    ELSE
        CALL RootZone%Logger%EchoProgress('Computing future water demand')
    END IF
    
    !Initialize the working RootZone and TimeStep objects
    ALLOCATE (RootZone_Work , SOURCE=RootZone)
    TimeStep_Work = TimeStep
    
    !Calculate the number of time steps until cEndComputeDate
    iNPeriods = NPeriods(TimeStep%DELTAT_InMinutes,TimeStep%CurrentDateAndTime,cEndComputeDate) + 1
    
    !Allocate memory
    DEALLOCATE (RootZone%cFutureDemandDates , RootZone%rFutureAgElemDemand , RootZone%rFutureUrbElemDemand , STAT=iErrorCode)
    ALLOCATE (RootZone%cFutureDemandDates(iNPeriods) , RootZone%rFutureAgElemDemand(AppGrid%NElements,iNPeriods) , RootZone%rFutureUrbElemDemand(AppGrid%NElements,iNPeriods))

    !Loop through timesteps to simulate future demand
    DO indxTime=1,iNPeriods
        !Demand computation date
        RootZone%cFutureDemandDates(indxTime) = TimeStep_Work%CurrentDateAndTime

        !Read time series data
        CALL Precip%ReadTSData(TimeStep_Work,.TRUE.,iStat)                          ;  IF (iStat .NE. 0) RETURN
        CALL ET%ReadTSData(TimeStep_Work,.TRUE.,iStat)                              ;  IF (iStat .NE. 0) RETURN
        CALL RootZone_Work%ReadTSData(AppGrid,TimeStep_Work,Precip,ET,iStat=iStat)  ;  IF (iStat .NE. 0) RETURN

        !Compute water demand
        CALL RootZone_Work%ComputeWaterDemand(AppGrid,TimeStep_Work,ET,iStat)
        IF (iStat .NE. 0) RETURN
        
        !Retrieve water demands
        CALL RootZone_Work%GetWaterDemandAll(f_iLandUse_Ag,rDemand_Ag)    ;  RootZone%rFutureAgElemDemand(:,indxTime)  = rDemand_Ag
        CALL RootZone_Work%GetWaterDemandAll(f_iLandUse_Urb,rDemand_urb)  ;  RootZone%rFutureUrbElemDemand(:,indxTime) = rDemand_Urb

        !Set the water supply to be equal to water demand and from diversions
        CALL RootZone_Work%ZeroSupply()
        CALL RootZone_Work%SetSupply(rDemand_Ag,f_iSupply_Diversion,f_iLandUse_Ag)
        CALL RootZone_Work%SetSupply(rDemand_Urb,f_iSupply_Diversion,f_iLandUse_Urb)
        
        !Simulate flows
        CALL RootZone_Work%Simulate(AppGrid,TimeStep_Work,ET,iStat)
        IF (iStat .NE. 0) RETURN
        
        !Advance state
        CALL RootZone_Work%AdvanceState()
        
        !Advance time
        TimeStep_Work%CurrentDateAndTime = IncrementTimeStamp(TimeStep_Work%CurrentDateAndTime,TimeStep_Work%DELTAT_InMinutes)
        TimeStep_Work%CurrentTimeStep    = TimeStep_Work%CurrentTimeStep + 1
        
    END DO
    
    !Rewind timeseries input files
    CALL Precip%File%RewindFile_To_BeginningOfTSData(iStat)  ;  IF (iStat .NE. 0) RETURN
    CALL Precip%ReadTSData(TimeStep,.TRUE.,iStat)            ;  IF (iStat .NE. 0) RETURN
    CALL ET%File%RewindFile_To_BeginningOfTSData(iStat)      ;  IF (iStat .NE. 0) RETURN
    CALL ET%ReadTSData(TimeStep,.TRUE.,iStat)                ;  IF (iStat .NE. 0) RETURN
    CALL RewindTSInputFilesToTimeStamp(RootZone,AppGrid%AppElement%ID,AppGrid%AppElement%Area,TimeStep,iStat)             

  END SUBROUTINE RootZone_v41_ComputeFutureWaterDemand
  
  
  ! -------------------------------------------------------------
  ! --- SIMULATE SOIL MOISTURE IN ROOT ZONE
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_Simulate(RootZone,AppGrid,TimeStep,ETData,iStat)
    CLASS(RootZone_v41_Type)      :: RootZone
    TYPE(AppGridType),INTENT(IN)  :: AppGrid
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    TYPE(ETType),INTENT(IN)       :: ETData
    INTEGER,INTENT(OUT)           :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+21) :: ThisProcedure = ModName // 'RootZone_v41_Simulate'
    INTEGER                      :: indxElem,indxIter,iNElements,iElemID,iStatArray(4) 
    REAL(8)                      :: rAchievedConv,rDeltaT,rArea,rRunoff,rRunoff_P,rElemUrbSupply(AppGrid%NElements), &
                                    rIrigSupply_Ag(AppGrid%NElements),rIrigSupply_Urb(AppGrid%NElements),            &
                                    rUpstrmElemRunoff_P(AppGrid%NElements),rSurfaceFlow(AppGrid%NElements),          &                                
                                    rElemCropSupply(RootZone%NonPondedAgRootZone%NCrops,AppGrid%NElements),          &
                                    rElemPondSupply(RootZone%PondedAgRootZone%iNCrops,AppGrid%NElements),            &
                                    rInRunoffNP(RootZone%NonPondedAgRootZone%NCrops,AppGrid%NElements),              &
                                    rInRunoffP(RootZone%PondedAgRootZone%iNCrops,AppGrid%NElements),                 &
                                    rInRunoffUrb(1,AppGrid%NElements),rInRunoffNVRV(1,AppGrid%NElements),            &
                                    rETCoeff(AppGrid%NElements),rUpstrmRunoff_FromNP(AppGrid%NElements),             &
                                    rUpstrmRunoff_FromP(AppGrid%NElements),rUpstrmRunoff_FromUR(AppGrid%NElements),  &
                                    rUpstrmRunoff_FromNVRV(AppGrid%NElements)
    
    !Initialize
    iStat      = 0
    iStatArray = 0
    rETCoeff   = 1d0

    ASSOCIATE (pElemSupply        => RootZone%ElemSupply                           , &
               pSoilsData         => RootZone%ElemSoilsData                        , &
               pElemPrecip        => RootZone%ElemPrecipData%Precip                , &
               pElemsToGW         => RootZone%ElemFlowToGW                         , &
               prGenericMoisture  => RootZone%GenericMoistureData%rGenericMoisture , &
               pReuseFracs        => RootZone%ReuseFracFile%rValues                , &
               pReturnFracs       => RootZone%ReturnFracFile%rValues               , &
               pSolverData        => RootZone%SolverData                           , &
               pNVRV              => RootZone%NVRVRootZone                         )
               
        !Initialize
        rDeltaT         = TimeStep%DeltaT
        iNElements      = AppGrid%NElements
        rIrigSupply_Ag  = pElemSupply%Diversion_Ag  + pElemSupply%Pumping_Ag
        rIrigSupply_Urb = pElemSupply%Diversion_Urb + pElemSupply%Pumping_Urb
        
        !Check water supply vs. irrigable lands
        !$OMP PARALLEL DO DEFAULT(SHARED) PRIVATE(indxElem,iElemID,rArea) SCHEDULE(DYNAMIC,500)
        DO indxElem=1,iNElements
            !If this is a lake element, report that to the user
            IF (RootZone%Flags%lLakeElems(indxElem)) THEN
                IF (rIrigSupply_Ag(indxElem)+rIrigSupply_Urb(indxElem) .GT. 0.0) THEN
                    !$OMP CRITICAL (CRIT_RZ_LAKE)
                    iElemID         = AppGrid%AppElement(indxElem)%ID
                    MessageArray(1) = 'Element '//TRIM(IntToText(iElemID))//' is a lake element.'
                    MessageArray(2) = 'Water supply for lake elements must be zero!'
                    IF (ASSOCIATED(RootZone%Logger)) THEN
                        CALL RootZone%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
                    ELSE
                        CALL RootZone%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
                    END IF
                    iStat = -1
                    !$OMP END CRITICAL (CRIT_RZ_LAKE)
                    CYCLE
                END IF
            END IF
            !Check ag area vs. ag water supply
            IF (rIrigSupply_Ag(indxElem) .GT. 0.0) THEN
                rArea = 0.0
                IF (RootZone%Flags%lNonPondedAg_Defined) rArea = rArea + SUM(RootZone%NonPondedAgRootZone%Crops%Area(:,indxElem))
                IF (RootZone%Flags%lPondedAg_Defined)    rArea = rArea + SUM(RootZone%PondedAgRootZone%Crops%Area(:,indxElem))
                IF (rArea .EQ. 0.0) THEN
                    !$OMP CRITICAL (CRIT_RZ_AGAREA)
                    iElemID         = AppGrid%AppElement(indxElem)%ID
                    MessageArray(1) = 'Agricultural applied water at element '//TRIM(IntToText(iElemID))//' cannot be non-zero'
                    MessageArray(2) = 'when agricultural area is zero!'
                    IF (ASSOCIATED(RootZone%Logger)) THEN
                        CALL RootZone%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
                    ELSE
                        CALL RootZone%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
                    END IF
                    iStat = -1
                    !$OMP END CRITICAL (CRIT_RZ_AGAREA)
                    CYCLE
                END IF
            END IF
            !Check urban area vs. urban water supply
            IF (rIrigSupply_Urb(indxElem) .GT. 0.0) THEN
                IF (RootZone%Flags%lUrban_Defined) THEN
                    rArea = RootZone%UrbanRootZone%UrbData%Area(indxElem,1)
                ELSE
                    rArea = 0.0
                END IF
                IF (rArea .EQ. 0.0) THEN
                    !$OMP CRITICAL (CRIT_RZ_URBAREA)
                    iElemID         = AppGrid%AppElement(indxElem)%ID
                    MessageArray(1) = 'Urban applied water at element '//TRIM(IntToText(iElemID))//' cannot be non-zero'
                    MessageArray(2) = 'when urban area is zero!'
                    IF (ASSOCIATED(RootZone%Logger)) THEN
                        CALL RootZone%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
                    ELSE
                        CALL RootZone%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
                    END IF
                    iStat = -1
                    !$OMP END CRITICAL (CRIT_RZ_URBAREA)
                    CYCLE
                END IF
            END IF
        END DO
        !$OMP END PARALLEL DO
        
        !Return if there was an error
        IF (iStat .EQ. -1) RETURN
        
        !Iterative solution
        DO indxIter=1,pSolverData%IterMax
            !Store rUpstrmElemRunoff values in temporary stoarge and zero it out
            IF (indxIter .EQ. 1) THEN
                rUpstrmElemRunoff_P = 0.0
            ELSE
                rUpstrmElemRunoff_P = pElemSupply%UpstrmRunoff
            END IF
            pElemSupply%UpstrmRunoff = 0.0
            
            !Simulate non-ponded ag lands
            rUpstrmRunoff_FromNP = 0.0
            IF (RootZone%Flags%lNonPondedAg_Defined) THEN
                CALL ComputeUpstrmElemRunoffToLandUse(AppGrid,rUpstrmElemRunoff_P,RootZone,f_iLandUse_NonPondedAg,rInRunoffNP)
                !$OMP PARALLEL DO DEFAULT(SHARED) PRIVATE(indxElem) SCHEDULE(STATIC,160)
                DO indxElem=1,iNElements
                    rElemCropSupply(:,indxElem) = rInRunoffNP(:,indxElem) + rIrigSupply_Ag(indxElem) * RootZone%NonPondedAgRootZone%Crops%ElemDemandFrac_Ag(:,indxElem)
                END DO
                !$OMP END PARALLEL DO
                CALL RootZone%NonPondedAgRootZone%Simulate(AppGrid                   , &
                                                           ETData                    , &
                                                           rDeltaT                   , &
                                                           pElemPrecip               , &
                                                           prGenericMoisture         , &
                                                           pSoilsData                , &
                                                           rElemCropSupply           , &
                                                           pReuseFracs               , &
                                                           pReturnFracs              , &
                                                           pElemsToGW                , &
                                                           pSolverData               , &
                                                           RootZone%Flags%lLakeElems , &
                                                           iStatArray(1)             )
                !$OMP PARALLEL DO DEFAULT(SHARED) PRIVATE(indxElem) SCHEDULE(STATIC,160)
                DO indxElem=1,iNElements
                    rSurfaceFlow(indxElem) = SUM(RootZone%NonPondedAgRootZone%Crops%Runoff(:,indxElem) + RootZone%NonPondedAgRootZone%Crops%ReturnFlow(:,indxElem) , DIM=1)
                END DO
                !$OMP END PARALLEL DO
                CALL FlowToElements(rSurfaceFlow        , &
                                    AppGrid             , &
                                    RootZone            , &
                                    f_iLandUse_NVRV     , &
                                    rUpstrmRunoff_FromNP)
            END IF
            
            
            !Simulate ponded ag lands
            rUpstrmRunoff_FromP    = 0.0
            IF (RootZone%Flags%lPondedAg_Defined) THEN
                CALL ComputeUpstrmElemRunoffToLandUse(AppGrid,rUpstrmElemRunoff_P,RootZone,f_iLandUse_PondedAg,rInRunoffP)
                !$OMP PARALLEL DO DEFAULT(SHARED) PRIVATE(indxElem) SCHEDULE(STATIC,160)
                DO indxElem=1,iNElements
                    rElemPondSupply(:,indxElem) = rInRunoffP(:,indxElem) + rIrigSupply_Ag(indxElem) * RootZone%PondedAgRootZone%Crops%ElemDemandFrac_Ag(:,indxElem)
                END DO
                !$OMP END PARALLEL DO
                CALL RootZone%PondedAgRootZone%Simulate(AppGrid                   , &
                                                        ETData                    , &
                                                        rDeltaT                   , &
                                                        pElemPrecip               , &
                                                        prGenericMoisture         , &
                                                        pSoilsData                , &
                                                        RootZone%HydCondPonded    , &
                                                        rElemPondSupply           , &
                                                        pElemsToGW                , &
                                                        pSolverData               , &
                                                        RootZone%Flags%lLakeElems , &
                                                        iStatArray(2)             )
                !$OMP PARALLEL DO DEFAULT(SHARED) PRIVATE(indxElem) SCHEDULE(STATIC,160)
                DO indxElem=1,iNElements
                    rSurfaceFlow(indxElem) = SUM(RootZone%PondedAgRootZone%Crops%Runoff(:,indxElem) + RootZone%PondedAgRootZone%Crops%ReturnFlow(:,indxElem) + RootZone%PondedAgRootZone%Crops%Drain(:,indxElem) , DIM=1)
                END DO
                !$OMP END PARALLEL DO
                CALL FlowToElements(rSurfaceFlow       , &
                                    AppGrid            , &
                                    RootZone           , &
                                    f_iLandUse_NVRV    , &
                                    rUpstrmRunoff_FromP)
            END IF
            
            
            !Simulate urban lands
            rUpstrmRunoff_FromUR = 0.0
            IF (RootZone%Flags%lUrban_Defined) THEN 
                CALL ComputeUpstrmElemRunoffToLandUse(AppGrid,rUpstrmElemRunoff_P,RootZone,f_iLandUse_Urb,rInRunoffUrb)
                !$OMP PARALLEL DO DEFAULT(SHARED) PRIVATE(indxElem) SCHEDULE(STATIC,160)
                DO indxElem=1,iNElements
                    rElemUrbSupply(indxElem) = rInRunoffUrb(1,indxElem) + rIrigSupply_Urb(indxElem)
                END DO
                !$OMP END PARALLEL DO
                CALL RootZone%UrbanRootZone%Simulate(AppGrid                    , &
                                                     ETData                     , &
                                                     rDeltaT                    , &
                                                     pElemPrecip                , &
                                                     prGenericMoisture          , &
                                                     pSoilsData                 , &
                                                     rElemUrbSupply             , &
                                                     pReuseFracs                , &
                                                     pReturnFracs               , &
                                                     pElemsToGW                 , &
                                                     pSolverData                , &
                                                     RootZone%Flags%lLakeElems  , &
                                                     iStatArray(3)              )
                CALL FlowToElements(RootZone%UrbanRootZone%UrbData%Runoff(:,1) + RootZone%UrbanRootZone%UrbData%ReturnFlowIn(:,1) + RootZone%UrbanRootZone%UrbData%ReturnFlowOut(:,1), &
                                    AppGrid                                                                                                                                          , &
                                    RootZone                                                                                                                                         , &
                                    f_iLandUse_NVRV                                                                                                                                  , &
                                    rUpstrmRunoff_FromUR                                                                                                                             )
            END IF
            
            
            !Simulate native and riparian veg lands
            rUpstrmRunoff_FromNVRV = 0.0
            IF (RootZone%Flags%lNVRV_Defined) THEN
                CALL ComputeUpstrmElemRunoffToLandUse(AppGrid,rUpstrmElemRunoff_P,RootZone,f_iLandUse_NVRV,rInRunoffNVRV)
                CALL pNVRV%Simulate(AppGrid                    , &
                                    ETData                     , &
                                    rDeltaT                    , &
                                    pElemPrecip                , &
                                    prGenericMoisture          , &
                                    pSoilsData                 , &
                                    rInRunoffNVRV(1,:)         , &
                                    pElemsToGW                 , &
                                    pSolverData                , &
                                    RootZone%Flags%lLakeElems  , &
                                    iStatArray(4)              )
                !$OMP PARALLEL DO DEFAULT(SHARED) PRIVATE(indxElem) SCHEDULE(STATIC,500)
                DO indxElem=1,iNElements
                    rSurfaceFlow(indxElem) = SUM(RootZone%NVRVRootZone%NVRV%Runoff(:,indxElem) , DIM=1)
                END DO
                !$OMP END PARALLEL DO
                CALL FlowToElements(rSurfaceFlow          , &
                                    AppGrid               , &
                                    RootZone              , &
                                    f_iLandUse_NVRV       , &
                                    rUpstrmRunoff_FromNVRV)
            END IF
            
            !Check for errors
            IF (SUM(iStatArray) .NE. 0) THEN
                iStat = -1
                RETURN
            END IF
            
            !Sum up element upstrm runoff
            pElemSupply%UpstrmRunoff = rUpstrmRunoff_FromNP + rUpstrmRunoff_FromP + rUpstrmRunoff_FromUR + rUpstrmRunoff_FromNVRV
                        
            !Check convergence
            rAchievedConv = 0.0
            IF (ANY(pElemSupply%UpstrmRunoff .NE. 0.0)) THEN  !Needed to add this check to avoid a signaling IEEE_INVALID flag
                DO indxElem=1,iNElements
                    rRunoff   = pElemSupply(indxElem)%UpstrmRunoff
                    rRunoff_P = rUpstrmElemRunoff_P(indxElem)
                    IF (rRunoff .EQ. 0.0) THEN
                        IF (rRunoff_P .EQ. 0.0) THEN
                            CYCLE
                        ELSE
                            rAchievedConv = MAX(rAchievedConv , 1D0)  ! 1D0 = ABS((rRunoff - rRunoff_P) / rRunoff_P))
                        END IF
                    ELSE
                        rAchievedConv = MAX(rAchievedConv , ABS((rRunoff - rRunoff_P) / rRunoff))
                    END IF
                END DO
            END IF
            IF (rAchievedConv .LT. RootZone%SolverData%Tolerance) THEN
                 rAchievedConv = 0.0
                 EXIT
            END IF
        END DO
    END ASSOCIATE
    
  END SUBROUTINE RootZone_v41_Simulate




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
  ! --- COMPUTE REGIONAL GW INFLOW
  ! -------------------------------------------------------------
  FUNCTION RegionalGWInflow(RootZone,AppGrid,iLUType) RESULT(RGWInflow)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    INTEGER,INTENT(IN)                  :: iLUType
    REAL(8)                             :: RGWInflow(AppGrid%NSubregions+1)
    
    !Local variables
    INTEGER                              :: NRegions
    REAL(8),DIMENSION(AppGrid%NElements) :: ElemValue
    
    !Initialize
    NRegions  = AppGrid%NSubregions
    RGWInflow = 0.0
    
    !Return if ET from GW is not simulated
    IF (.NOT. RootZone%Flags%lComputeETFromGW) RETURN
    
    SELECT CASE (iLUType)
    
      !Ponded and non-ponded ag
      CASE (f_iLandUse_Ag)
          ElemValue = 0.0
          ASSOCIATE (pNonPondedCrops => RootZone%NonPondedAgRootZone%Crops  ,  &
                     pPondedCrops    => RootZone%PondedAgRootZone%Crops     )
              IF (RootZone%Flags%lNonPondedAg_Defined) ElemValue = SUM(pNonPondedCrops%ETFromGW_Actual , DIM=1)
              IF (RootZone%Flags%lPondedAg_Defined)    ElemValue = ElemValue + SUM(pPondedCrops%ETFromGW_Actual , DIM=1)
          END ASSOCIATE
          
      !Urban
      CASE (f_iLandUse_Urb)
          IF (RootZone%Flags%lUrban_Defined)   &
             ElemValue = RootZone%UrbanRootZone%UrbData%ETFromGW_Actual(:,1)
      
      !Native and riparian vegetation
      CASE (f_iLandUse_NVRV)
          IF (RootZone%Flags%lNVRV_Defined)  &
              ElemValue = SUM(RootZone%NVRVRootZone%NVRV%ETFromGW_Actual , DIM=1)
      
    END SELECT
    
    !Regional GW inflow
    RGWInflow(1:NRegions) = AppGrid%AccumElemValuesToSubregions(ElemValue)
    RGWInflow(NRegions+1) = SUM(RGWInflow(1:NRegions))

  END FUNCTION RegionalGWInflow
  
  
  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL DEMAND
  ! -------------------------------------------------------------
  FUNCTION RegionalDemand(RootZone,AppGrid,iLUType) RESULT(RDemand)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    INTEGER,INTENT(IN)                  :: iLUType
    REAL(8)                             :: RDemand(AppGrid%NSubregions+1)
    
    !Local variables
    INTEGER                              :: NRegions
    REAL(8),DIMENSION(AppGrid%NElements) :: ElemValue
    
    !Initialize
    NRegions  = AppGrid%NSubregions
    RDemand   = 0.0
    
    SELECT CASE (iLUType)
    
      !Ponded and non-ponded ag
      CASE (f_iLandUse_Ag)
        ElemValue = 0.0
        IF (RootZone%Flags%lNonPondedAg_Defined) ElemValue = SUM(RootZone%NonPondedAgRootZone%Crops%Demand , DIM=1)
        IF (RootZone%Flags%lPondedAg_Defined)    ElemValue = ElemValue + SUM(RootZone%PondedAgRootZone%Crops%Demand , DIM=1)
   
      !Urban
      CASE (f_iLandUse_Urb)
        ElemValue = RootZone%UrbanRootZone%UrbData%Demand(:,1)
      
      !Otherwise
      CASE DEFAULT
        ElemValue = 0.0
        RETURN
      
    END SELECT
    
    !Regional demand
    RDemand(1:NRegions) = AppGrid%AccumElemValuesToSubregions(ElemValue)
    RDemand(NRegions+1) = SUM(RDemand(1:NRegions))

  END FUNCTION RegionalDemand
  
  
  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL RAW (BEFORE RETURN FLOW IS ADDED) AGRICULTURAL DEMAND
  ! -------------------------------------------------------------
  FUNCTION RegionalAgRawDemand(RootZone,AppGrid) RESULT(RDemandRaw)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    REAL(8)                             :: RDemandRaw(AppGrid%NSubregions+1)
    
    !Local variables
    INTEGER                              :: NRegions
    REAL(8),DIMENSION(AppGrid%NElements) :: ElemValue
    
    !Initialize
    NRegions   = AppGrid%NSubregions
    RDemandRaw = 0.0
    ElemValue  = 0.0
    
    !Element values
    IF (RootZone%Flags%lNonPondedAg_Defined) ElemValue = SUM(RootZone%NonPondedAgRootZone%Crops%DemandRaw , DIM=1)
    IF (RootZone%Flags%lPondedAg_Defined)    ElemValue = ElemValue + SUM(RootZone%PondedAgRootZone%Crops%DemandRaw , DIM=1)

    !Regional raw ag demand
    RDemandRaw(1:NRegions) = AppGrid%AccumElemValuesToSubregions(ElemValue)
    RDemandRaw(NRegions+1) = SUM(RDemandRaw(1:NRegions))

  END FUNCTION RegionalAgRawDemand


  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL ETAW
  ! -------------------------------------------------------------
  FUNCTION RegionalETAW(RootZone,AppGrid) RESULT(RETAW)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    REAL(8)                             :: RETAW(AppGrid%NSubregions+1)
    
    !Local variables
    INTEGER                              :: NRegions
    REAL(8),DIMENSION(AppGrid%NElements) :: ElemValue
    
    !Initialize
    NRegions   = AppGrid%NSubregions
    RETAW      = 0.0
    ElemValue  = 0.0
    
    !Element values
    IF (RootZone%Flags%lNonPondedAg_Defined) ElemValue = SUM(RootZone%NonPondedAgRootZone%Crops%ETAW , DIM=1)
    IF (RootZone%Flags%lPondedAg_Defined)    ElemValue = ElemValue + SUM(RootZone%PondedAgRootZone%Crops%ETAW , DIM=1)

    !Regional raw ag demand
    RETAW(1:NRegions) = AppGrid%AccumElemValuesToSubregions(ElemValue)
    RETAW(NRegions+1) = SUM(RETAW(1:NRegions))

  END FUNCTION RegionalETAW


  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL ETP
  ! -------------------------------------------------------------
  FUNCTION RegionalETP(RootZone,AppGrid) RESULT(RETP)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    REAL(8)                             :: RETP(AppGrid%NSubregions+1)
    
    !Local variables
    INTEGER                              :: NRegions
    REAL(8),DIMENSION(AppGrid%NElements) :: ElemValue
    
    !Initialize
    NRegions   = AppGrid%NSubregions
    RETP       = 0.0
    ElemValue  = 0.0
    
    !Element values
    IF (RootZone%Flags%lNonPondedAg_Defined) ElemValue = SUM(RootZone%NonPondedAgRootZone%Crops%ETP , DIM=1)
    IF (RootZone%Flags%lPondedAg_Defined)    ElemValue = ElemValue + SUM(RootZone%PondedAgRootZone%Crops%ETP , DIM=1)

    !Regional raw ag demand
    RETP(1:NRegions) = AppGrid%AccumElemValuesToSubregions(ElemValue)
    RETP(NRegions+1) = SUM(RETP(1:NRegions))

  END FUNCTION RegionalETP


  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL ETGW
  ! -------------------------------------------------------------
  FUNCTION RegionalETGW(RootZone,AppGrid) RESULT(RETGW)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    REAL(8)                             :: RETGW(AppGrid%NSubregions+1)
    
    !Local variables
    INTEGER                              :: NRegions
    REAL(8),DIMENSION(AppGrid%NElements) :: ElemValue
    
    !Initialize
    NRegions   = AppGrid%NSubregions
    RETGW      = 0.0
    
    !Return if ET from GW is not simulated
    IF (.NOT. RootZone%Flags%lComputeETFromGW) RETURN
    
    
    !Element values
    IF (RootZone%Flags%lNonPondedAg_Defined) THEN
        ElemValue = SUM(RootZone%NonPondedAgRootZone%Crops%ETFromGW_Actual , DIM=1)
    ELSE
        ElemValue = 0.0
    END IF
    IF (RootZone%Flags%lPondedAg_Defined)    ElemValue = ElemValue + SUM(RootZone%PondedAgRootZone%Crops%ETFromGW_Actual , DIM=1)

    !Regional raw ag demand
    RETGW(1:NRegions) = AppGrid%AccumElemValuesToSubregions(ElemValue)
    RETGW(NRegions+1) = SUM(RETGW(1:NRegions))

  END FUNCTION RegionalETGW


  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL ETOth
  ! -------------------------------------------------------------
  FUNCTION RegionalETOth(RootZone,AppGrid) RESULT(RETOth)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    REAL(8)                             :: RETOth(AppGrid%NSubregions+1)
    
    !Local variables
    INTEGER                              :: NRegions
    REAL(8),DIMENSION(AppGrid%NElements) :: ElemValue
    
    !Initialize
    NRegions   = AppGrid%NSubregions
    RETOth     = 0.0
    ElemValue  = 0.0
    
    !Element values
    IF (RootZone%Flags%lNonPondedAg_Defined) ElemValue = SUM(RootZone%NonPondedAgRootZone%Crops%ETOth , DIM=1)
    IF (RootZone%Flags%lPondedAg_Defined)    ElemValue = ElemValue + SUM(RootZone%PondedAgRootZone%Crops%ETOth , DIM=1)

    !Regional raw ag demand
    RETOth(1:NRegions) = AppGrid%AccumElemValuesToSubregions(ElemValue)
    RETOth(NRegions+1) = SUM(RETOth(1:NRegions))

  END FUNCTION RegionalETOth


  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL RE-USE
  ! -------------------------------------------------------------
  FUNCTION RegionalReuse(RootZone,AppGrid,iLUType) RESULT(RReuse)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    INTEGER,INTENT(IN)                  :: iLUType
    REAL(8)                             :: RReuse(AppGrid%NSubregions+1)
    
    !Local variables
    INTEGER                              :: NRegions,indxElemRegion,iRegion,iDest,iDestRegion,indx,iElem
    REAL(8),DIMENSION(AppGrid%NElements) :: ElemValue,Supply
    
    !Initialize
    NRegions = AppGrid%NSubregions
    RReuse   = 0.0
    
    !Reuse internal in an element
    SELECT CASE (iLUType)
    
      !Ponded and non-ponded ag
      CASE (f_iLandUse_Ag)
        ElemValue = 0.0
        IF (RootZone%Flags%lNonPondedAg_Defined) ElemValue = SUM(RootZone%NonPondedAgRootZone%Crops%Reuse , DIM=1)
        IF (RootZone%Flags%lPondedAg_Defined)    ElemValue = ElemValue + SUM(RootZone%PondedAgRootZone%Crops%Reuse , DIM=1)
    
      !Urban
      CASE (f_iLandUse_Urb)
        ElemValue = RootZone%UrbanRootZone%UrbData%Reuse(:,1)
        
      !Otherwise
      CASE DEFAULT
        ElemValue = 0.0
        RETURN
      
    END SELECT
    
    !Reuse due to element surface runoff being transferred to an element/subregion
    IF (iLUType .EQ. f_iLandUse_Ag) THEN
      IF (RootZone%Flags%lNonPondedAg_Defined) THEN
          Supply = SUM(RootZone%NonPondedAgRootZone%Crops%ElemDemandFrac, DIM=1)
      ELSE
          Supply = 0.0
      END IF
      IF (RootZone%Flags%lPondedAg_Defined) Supply = Supply + SUM(RootZone%PondedAgRootZone%Crops%ElemDemandFrac, DIM=1) 
      Supply = RootZone%ElemSupply%UpstrmRunoff * Supply
    ELSE
      Supply = RootZone%ElemSupply%UpstrmRunoff * RootZone%UrbanRootZone%UrbData%ElemDemandFrac(:,1)
    END IF
    
    ASSOCIATE (pElemsToElements => RootZone%ElemFlowToElements     , &
               pElemsToSubregions => RootZone%ElemFlowToSubregions )
        !Process element flows to other elements
        DO indx=1,SIZE(pElemsToElements)
            iElem       = pElemsToElements(indx)%iElement
            iDest       = pElemsToElements(indx)%iDest
            iRegion     = AppGrid%AppElement(iElem)%Subregion
            iDestRegion = AppGrid%AppElement(iDest)%Subregion
            IF (iRegion .EQ. iDestRegion) RReuse(iDestRegion) = RReuse(iDestRegion) + Supply(iDest)
        END DO
        
        !Process elements flows to subregions
        DO indx=1,SIZE(pElemsToSubregions)
            iElem       = pElemsToSubregions(indx)%iElement
            iRegion     = AppGrid%AppElement(iElem)%Subregion
            iDestRegion = pElemsToSubregions(indx)%iDest
            IF (iDestRegion .EQ. iRegion) THEN
                DO indxElemRegion=1,AppGrid%AppSubregion(iDestRegion)%NRegionElements
                    iDest               = AppGrid%AppSubregion(iDestRegion)%RegionElements(indxElemRegion)
                    RReuse(iDestRegion) = RReuse(iDestRegion) + Supply(iDest)
                 END DO
            END IF 
        END DO
    END ASSOCIATE
               
    !Regional reuse
    RReuse(1:NRegions) = RReuse(1:NRegions) + AppGrid%AccumElemValuesToSubregions(ElemValue)
    RReuse(NRegions+1) = SUM(RReuse(1:NRegions))

  END FUNCTION RegionalReuse
  
  
  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL PRECIP
  ! -------------------------------------------------------------
  FUNCTION RegionalPrecip(RootZone,AppGrid,iLUType) RESULT(RPrecip)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    INTEGER,INTENT(IN)                  :: iLUType
    REAL(8)                             :: RPrecip(AppGrid%NSubregions+1)
    
    !Local variables
    INTEGER                              :: NRegions
    REAL(8),DIMENSION(AppGrid%NElements) :: ElemValue
    
    !Initialize
    NRegions  = AppGrid%NSubregions
    RPrecip   = 0.0
    
    SELECT CASE (iLUType)
    
      !Ponded and non-ponded ag
      CASE (f_iLandUse_Ag)
        ElemValue = 0.0
        IF (RootZone%Flags%lNonPondedAg_Defined) ElemValue = RootZone%ElemPrecipData%Precip * SUM(RootZone%NonPondedAgRootZone%Crops%Area , DIM=1)
        IF (RootZone%Flags%lPondedAg_Defined)    ElemValue = ElemValue + RootZone%ElemPrecipData%Precip * SUM(RootZone%PondedAgRootZone%Crops%Area , DIM=1)
    
      !Urban
      CASE (f_iLandUse_Urb)
        ElemValue = RootZone%ElemPrecipData%Precip * RootZone%UrbanRootZone%UrbData%Area(:,1)
      
      !Native and riparian vegetation
      CASE (f_iLandUse_NVRV)
        ElemValue = RootZone%ElemPrecipData%Precip * SUM(RootZone%NVRVRootZone%NVRV%Area , DIM=1)
      
    END SELECT
    
    !Regional precip
    RPrecip(1:NRegions) = AppGrid%AccumElemValuesToSubregions(ElemValue)
    RPrecip(NRegions+1) = SUM(RPrecip(1:NRegions))

  END FUNCTION RegionalPrecip
  
  
  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL GENERIC MOISTURE INFLOW
  ! -------------------------------------------------------------
  FUNCTION RegionalGenericMoistInflow(RootZone,AppGrid,iLUType) RESULT(RGenericMoist)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    INTEGER,INTENT(IN)                  :: iLUType
    REAL(8)                             :: RGenericMoist(AppGrid%NSubregions+1)
    
    !Local variables
    INTEGER                              :: NRegions,indxElem,indxCrop,NElements,iNNonPondedCrops,iNPondedCrops,iNNVRV
    REAL(8),DIMENSION(AppGrid%NElements) :: ElemValue
    LOGICAL                              :: lNonPondedAg_Defined,lPondedAg_Defined
    
    !Initialize
    NElements     = AppGrid%NElements
    NRegions      = AppGrid%NSubregions
    RGenericMoist = 0.0
    ElemValue     = 0.0
    
    SELECT CASE (iLUType)
    
      !Ponded and non-ponded ag
      CASE (f_iLandUse_Ag)
        iNNonPondedCrops     = RootZone%NonPondedAgRootZone%NCrops
        iNPondedCrops        = RootZone%PondedAgRootZone%iNCrops
        lNonPondedAg_Defined = RootZone%Flags%lNonPondedAg_Defined
        lPondedAg_Defined    = RootZone%Flags%lPondedAg_Defined
        ASSOCIATE (prGenericMoisture   => RootZone%GenericMoistureData%rGenericMoisture , &
                   pNonPondedRootDepth => RootZone%NonPondedAgRootZone%RootDepth        , &
                   pNonPondedRootDepthScaleFact => RootZone%NonPondedAgRootZone%rSpatialRootDepthFractions , &
                   pNonPondedCrops     => RootZone%NonPondedAgRootZone%Crops            , &
                   pNonPondedGMExcess  => RootZone%NonPondedAgRootZone%Crops%GMExcess   , &
                   pPondedRootDepth    => RootZone%PondedAgRootZone%rRootDepth          , &
                   pPondedCrops        => RootZone%PondedAgRootZone%Crops               )
          DO indxElem=1,NElements
            IF (lNonPondedAg_Defined) THEN
              DO indxCrop=1,iNNonPondedCrops
                ElemValue(indxElem) = ElemValue(indxElem) + (prGenericMoisture(1,indxElem) * pNonPondedRootDepth(indxCrop) * pNonPondedRootDepthScaleFact(indxCrop,indxElem) - pNonPondedCrops%GMExcess(indxCrop,indxElem)) * pNonPondedCrops%Area(indxCrop,indxElem)
              END DO
            END IF
            IF (lPondedAg_Defined) THEN
              DO indxCrop=1,iNPondedCrops
                ElemValue(indxElem) = ElemValue(indxElem) + (prGenericMoisture(1,indxElem) * pPondedRootDepth(indxCrop,indxElem) - pPondedCrops%GMExcess(indxCrop,indxElem)) * pPondedCrops%Area(indxCrop,indxElem)
              END DO
            END IF
          END DO
        END ASSOCIATE
        
      !Urban
      CASE (f_iLandUse_Urb)
        IF (RootZone%Flags%lUrban_Defined) THEN
          ASSOCIATE (pUrbanRootZone => RootZone%UrbanRootZone)
            ElemValue = (RootZone%GenericMoistureData%rGenericMoisture(1,:) * pUrbanRootZone%RootDepth - pUrbanRootZone%UrbData%GMExcess(:,1)) * pUrbanRootZone%UrbData%Area(:,1) * pUrbanRootZone%UrbData%PerviousFrac(:,1)
          END ASSOCIATE
        END IF
        
      !Native and riparian vegetation
      CASE (f_iLandUse_NVRV)
        IF (RootZone%Flags%lNVRV_Defined) THEN
          ASSOCIATE (pNVRVRootZone => RootZone%NVRVRootZone)
              iNNVRV = pNVRVRootZone%iNNVRV
              DO indxElem=1,NElements
                  DO indxCrop=1,iNNVRV
                      ElemValue(indxElem) = ElemValue(indxElem) + (RootZone%GenericMoistureData%rGenericMoisture(1,indxElem) * pNVRVRootZone%rRootDepth(indxCrop,indxElem) - pNVRVRootZone%NVRV%GMExcess(indxCrop,indxElem)) * pNVRVRootZone%NVRV%Area(indxCrop,indxElem)    
                  END DO
              END DO  
          END ASSOCIATE
        END IF
        
    END SELECT
    
    !Regional generic moisture inflow
    RGenericMoist(1:NRegions) = AppGrid%AccumElemValuesToSubregions(ElemValue)
    RGenericMoist(NRegions+1) = SUM(RGenericMoist(1:NRegions))

  END FUNCTION RegionalGenericMoistInflow
  
  
  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL SOIL MISTURE CHANGE DUE TO LAND USE CHANGE
  ! -------------------------------------------------------------
  FUNCTION RegionalSoilMChange(RootZone,AppGrid,iLUType) RESULT(RSoilMCh)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    INTEGER,INTENT(IN)                  :: iLUType
    REAL(8)                             :: RSoilMCh(AppGrid%NSubregions+1)
    
    !Local variables
    INTEGER                              :: NRegions
    REAL(8),DIMENSION(AppGrid%NElements) :: ElemValue
    
    !Initialize
    NRegions  = AppGrid%NSubregions
    RSoilMCh  = 0.0
    
    SELECT CASE (iLUType)
    
      !Ponded and non-ponded ag
      CASE (f_iLandUse_Ag)
        ElemValue = 0.0
        IF (RootZone%Flags%lNonPondedAg_Defined) ElemValue = SUM(RootZone%NonPondedAgRootZone%Crops%SoilMCh , DIM=1)
        IF (RootZone%Flags%lPondedAg_Defined)    ElemValue = ElemValue + SUM(RootZone%PondedAgRootZone%Crops%SoilMCh , DIM=1)
    
      !Urban
      CASE (f_iLandUse_Urb)
        ElemValue = RootZone%UrbanRootZone%UrbData%SoilMCh(:,1)
      
      !Native and riparian vegetation
      CASE (f_iLandUse_NVRV)
        ElemValue = SUM(RootZone%NVRVRootZone%NVRV%SoilMCh , DIM=1)
      
    END SELECT
    
    !Regional soil moisture change due to land use change
    RSoilMCh(1:NRegions) = AppGrid%AccumElemValuesToSubregions(ElemValue)
    RSoilMCh(NRegions+1) = SUM(RSoilMCh(1:NRegions))

  END FUNCTION RegionalSoilMChange
  
  
  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL ACTUAL ET
  ! -------------------------------------------------------------
  FUNCTION RegionalETa(RootZone,AppGrid,iLUType) RESULT(RETa)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    INTEGER,INTENT(IN)                  :: iLUType
    REAL(8)                             :: RETa(AppGrid%NSubregions+1)
    
    !Local variables
    INTEGER                              :: NRegions
    REAL(8),DIMENSION(AppGrid%NElements) :: ElemValue
    
    !Initialize
    NRegions  = AppGrid%NSubregions
    RETa      = 0.0
    
    SELECT CASE (iLUType)
    
      !Ponded and non-ponded ag
      CASE (f_iLandUse_Ag)
        ElemValue = 0.0
        IF (RootZone%Flags%lNonPondedAg_Defined) ElemValue = SUM(RootZone%NonPondedAgRootZone%Crops%ETa , DIM=1)
        IF (RootZone%Flags%lPondedAg_Defined)    ElemValue = ElemValue + SUM(RootZone%PondedAgRootZone%Crops%ETa , DIM=1)
    
      !Urban
      CASE (f_iLandUse_Urb)
        ElemValue = RootZone%UrbanRootZone%UrbData%ETa(:,1)
      
      !Native and riparian vegetation
      CASE (f_iLandUse_NVRV)
        ElemValue = SUM(RootZone%NVRVRootZone%NVRV%ETa , DIM=1)
      
    END SELECT
    
    !Regional actual ET
    RETa(1:NRegions) = AppGrid%AccumElemValuesToSubregions(ElemValue)
    RETa(NRegions+1) = SUM(RETa(1:NRegions))

  END FUNCTION RegionalETa
  
  
  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL PERCOLATION FOR A GIVEN LAND USE TYPE
  ! -------------------------------------------------------------
  FUNCTION RegionalPerc_ForLU(AppGrid,RootZone,iLUType) RESULT(RPerc)
    TYPE(AppGridType),INTENT(IN)       :: AppGrid
    TYPE(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                 :: iLUType
    REAL(8)                            :: RPerc(AppGrid%NSubregions+1)
    
    !Local variables
    INTEGER                              :: NRegions
    REAL(8),DIMENSION(AppGrid%NElements) :: ElemValue
    
    !Initialize
    NRegions  = AppGrid%NSubregions
    RPerc = 0.0
    
    SELECT CASE (iLUType)
    
      !Ponded and non-ponded ag
      CASE (f_iLandUse_Ag)
        ElemValue = 0.0
        IF (RootZone%Flags%lNonPondedAg_Defined) ElemValue = SUM(RootZone%NonPondedAgRootZone%Crops%Perc + RootZone%NonPondedAgRootZone%Crops%PercCh , DIM=1)
        IF (RootZone%Flags%lPondedAg_Defined)    ElemValue = ElemValue + SUM(RootZone%PondedAgRootZone%Crops%Perc + RootZone%PondedAgRootZone%Crops%PercCh , DIM=1)
    
      !Urban
      CASE (f_iLandUse_Urb)
        ElemValue = RootZone%UrbanRootZone%UrbData%Perc(:,1) + RootZone%UrbanRootZone%UrbData%PercCh(:,1)
      
      !Native and riparian vegetation
      CASE (f_iLandUse_NVRV)
        ElemValue = SUM(RootZone%NVRVRootZone%NVRV%Perc + RootZone%NVRVRootZone%NVRV%PercCh , DIM=1)
      
    END SELECT
    
    !Regional perc
    RPerc(1:NRegions) = AppGrid%AccumElemValuesToSubregions(ElemValue)
    RPerc(NRegions+1) = SUM(RPerc(1:NRegions))

  END FUNCTION RegionalPerc_ForLU
  
  
  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL INFILTRATION
  ! -------------------------------------------------------------
  FUNCTION RegionalInfiltration(AppGrid,RootZone,iLUType) RESULT(RInfilt)
    TYPE(AppGridType),INTENT(IN)       :: AppGrid
    TYPE(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                 :: iLUType
    REAL(8)                            :: RInfilt(AppGrid%NSubregions+1)
    
    !Local variables
    INTEGER                              :: NRegions
    REAL(8),DIMENSION(AppGrid%NElements) :: ElemValue
    
    !Initialize
    NRegions  = AppGrid%NSubregions
    RInfilt   = 0.0
    
    SELECT CASE (iLUType)
    
      !Ponded and non-ponded ag
      CASE (f_iLandUse_Ag)
        ElemValue = 0.0
        IF (RootZone%Flags%lNonPondedAg_Defined) ElemValue = SUM(RootZone%NonPondedAgRootZone%Crops%PrecipInfilt + RootZone%NonPondedAgRootZone%Crops%IrigInfilt , DIM=1)
        IF (RootZone%Flags%lPondedAg_Defined)    ElemValue = ElemValue + SUM(RootZone%PondedAgRootZone%Crops%PrecipInfilt + RootZone%PondedAgRootZone%Crops%IrigInfilt , DIM=1)
    
      !Urban
      CASE (f_iLandUse_Urb)
        ElemValue = RootZone%UrbanRootZone%UrbData%PrecipInfilt(:,1) + RootZone%UrbanRootZone%UrbData%IrigInfilt(:,1) 
      
      !Native and riparian vegetation
      CASE (f_iLandUse_NVRV)
        ElemValue = SUM(RootZone%NVRVRootZone%NVRV%PrecipInfilt , DIM=1)
      
    END SELECT
    
    !Regional soil moisture change due to land use change
    RInfilt(1:NRegions) = AppGrid%AccumElemValuesToSubregions(ElemValue)
    RInfilt(NRegions+1) = SUM(RInfilt(1:NRegions))

  END FUNCTION RegionalInfiltration
  
  
  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL LAND USE AREAS
  ! -------------------------------------------------------------
  FUNCTION RegionalLUArea(RootZone,AppGrid,iLUType) RESULT(RLUArea)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    INTEGER,INTENT(IN)                  :: iLUType
    REAL(8)                             :: RLUArea(AppGrid%NSubregions+1)
    
    !Local variables
    INTEGER                              :: NRegions
    REAL(8),DIMENSION(AppGrid%NElements) :: ElemValue
    
    !Initialize
    NRegions  = AppGrid%NSubregions
    RLUArea   = 0.0
    ElemValue = 0.0
    
    SELECT CASE (iLUType)
    
      !Ponded and non-ponded ag
      CASE (f_iLandUse_Ag)
        IF (RootZone%Flags%lNonPondedAg_Defined) ElemValue = SUM(RootZone%NonPondedAgRootZone%Crops%Area , DIM=1)
        IF (RootZone%Flags%lPondedAg_Defined)    ElemValue = ElemValue + SUM(RootZone%PondedAgRootZone%Crops%Area , DIM=1)
    
      !Urban
      CASE (f_iLandUse_Urb)
        IF (RootZone%Flags%lUrban_Defined)  &
            ElemValue = RootZone%UrbanRootZone%UrbData%Area(:,1)
      
      !Native and riparian vegetation
      CASE (f_iLandUse_NVRV)
        IF (RootZone%Flags%lNVRV_Defined)   &
            ElemValue = SUM(RootZone%NVRVRootZone%NVRV%Area , DIM=1)
      
    END SELECT
    
    !Regional land use areas
    RLUArea(1:NRegions) = AppGrid%AccumElemValuesToSubregions(ElemValue)
    RLUArea(NRegions+1) = SUM(RLUArea(1:NRegions))

  END FUNCTION RegionalLUArea
  
  
  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL LAND USE AREAS
  ! -------------------------------------------------------------
  FUNCTION RegionalLUArea_ForSingleRegion(iRegion,AppGrid,RootZone,iLUType) RESULT(Area)
    INTEGER,INTENT(IN)                 :: iRegion,iLUType
    TYPE(AppGridType),INTENT(IN)       :: AppGrid
    TYPE(RootZone_v41_Type),INTENT(IN) :: RootZone
    REAL(8)                            :: Area
    
    !Local variables
    INTEGER :: indxRegionElem,iElem
    
    !Initialize
    Area = 0.0
    
    ASSOCIATE (pAppSubregion => AppGrid%AppSubregion(iRegion))
    
      SELECT CASE (iLUType)
        !Ponded and non-ponded ag
        CASE (f_iLandUse_Ag)
          ASSOCIATE (plNonPondedAg_Defined => RootZone%Flags%lNonPondedAg_Defined  , &
                     plPondedAg_Defined    => RootZone%Flags%lPondedAg_Defined     , &
                     pNonPondedCrops       => RootZone%NonPondedAgRootZone%Crops   , &
                     pPondedCrops          => RootZone%PondedAgRootZone%Crops      )
            DO indxRegionElem=1,pAppSubregion%NRegionElements
              iElem = pAppSubregion%RegionElements(indxRegionElem)
              IF (plNonPondedAg_Defined) Area = Area + SUM(pNonPondedCrops%Area(:,iElem))
              IF (plPondedAg_Defined)    Area = Area + SUM(pPondedCrops%Area(:,iElem))
            END DO
          END ASSOCIATE
    
        !Urban
        CASE (f_iLandUse_Urb)
          IF (RootZone%Flags%lUrban_Defined) THEN
            ASSOCIATE (pUrban => RootZone%UrbanRootZone%UrbData)
              DO indxRegionElem=1,pAppSubregion%NRegionElements
                iElem = pAppSubregion%RegionElements(indxRegionElem)
                Area = Area + pUrban%Area(iElem,1)
              END DO
            END ASSOCIATE
          END IF
      
        !Native and riparian vegetation
        CASE (f_iLandUse_NVRV)
          IF (RootZone%Flags%lNVRV_Defined) THEN
            ASSOCIATE (pNV => RootZone%NVRVRootZone%NVRV)
              DO indxRegionElem=1,pAppSubregion%NRegionElements
                iElem = pAppSubregion%RegionElements(indxRegionElem)
                Area = Area + SUM(pNV%Area(:,iElem))
              END DO
            END ASSOCIATE
          END IF
      
      END SELECT
    
    END ASSOCIATE
    
  END FUNCTION RegionalLUArea_ForSingleRegion
  
  
  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL INFLOW DUE TO SURFACE FLOWS FROM UPSTREAM ELEMENTS/REGIONS 
  ! -------------------------------------------------------------
  FUNCTION RegionalUpStrmElemFlow(AppGrid,RootZone,DemandFracAg,iLUType) RESULT(RInflow)
    TYPE(AppGridType),INTENT(IN)       :: AppGrid
    TYPE(RootZone_v41_Type),INTENT(IN) :: RootZone
    REAL(8),INTENT(IN)                 :: DemandFracAg(:)
    INTEGER,INTENT(IN)                 :: iLUType
    REAL(8)                            :: RInflow(AppGrid%NSubregions+1)
    
    !Local variables
    INTEGER                              :: NRegions,iRegion,iDest,iDestRegion,indx,iElem
    REAL(8),DIMENSION(AppGrid%NElements) :: ElemValue
    
    !Initialize
    NRegions  = AppGrid%NSubregions
    RInflow   = 0.0
    ElemValue = 0.0
    
    SELECT CASE (iLUType)
    
      !Ponded and non-ponded ag
      CASE (f_iLandUse_Ag)
        ElemValue = RootZone%ElemSupply%UpstrmRunoff * DemandFracAg
    
      !Urban
      CASE (f_iLandUse_Urb)
        IF (RootZone%Flags%lUrban_Defined)  &
            ElemValue = RootZone%ElemSupply%UpstrmRunoff * RootZone%UrbanRootZone%UrbData%ElemDemandFrac(:,1) 
      
      !Native and riparian vegetation
      CASE (f_iLandUse_NVRV)
        IF (RootZone%Flags%lNVRV_Defined) THEN 
            WHERE (RootZone%ElemDevelopedArea .EQ. 0.0) ElemValue = RootZone%ElemSupply%UpstrmRunoff 
        END IF
      
    END SELECT
      
    ASSOCIATE (pElemsToElements   => RootZone%ElemFlowToElements   , &
               pElemsToSubregions => RootZone%ElemFlowToSubregions )
        !Process element flow to other elements
        DO indx=1,SIZE(pElemsToElements)
            iElem       = pElemsToElements(indx)%iElement
            iDest       = pElemsToElements(indx)%iDest
            iRegion     = AppGrid%AppElement(iElem)%Subregion
            iDestRegion = AppGrid%AppElement(iDest)%Subregion
            IF (iDestRegion .NE. iRegion) RInflow(iDestRegion) = RInflow(iDestRegion) + ElemValue(iElem)
        END DO
        
        !Process element flow to subregions
        DO indx=1,SIZE(pElemsToSubregions)
            iElem       = pElemsToSubregions(indx)%iElement
            iRegion     = AppGrid%AppElement(iElem)%Subregion
            iDestRegion = pElemsToSubregions(indx)%iDest
            IF (iDestRegion .NE. iRegion) RInflow(iDestRegion) = RInflow(iDestRegion) + ElemValue(iElem)
        END DO
    END ASSOCIATE
          
    !Accumulate to entire domain
    RInflow(NRegions+1) = SUM(RInflow(1:NRegions))
        
  END FUNCTION RegionalUpStrmElemFlow
  

  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL RUNOFF 
  ! -------------------------------------------------------------
  FUNCTION RegionalRunoff(AppGrid,RootZone,iLUType) RESULT(RRunoff)
    TYPE(AppGridType),INTENT(IN)       :: AppGrid
    TYPE(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                 :: iLUType
    REAL(8)                            :: RRunoff(AppGrid%NSubregions+1)

    !Local variables
    INTEGER                              :: NRegions,iRegion,iDest,iDestRegion,indx,iElem
    REAL(8),DIMENSION(AppGrid%NElements) :: ElemValue
    
    !Initialize
    NRegions  = AppGrid%NSubregions
    RRunoff   = 0.0
    
    SELECT CASE (iLUType)
    
      !Ponded and non-ponded ag
      CASE (f_iLandUse_Ag)
        ElemValue = 0.0
        IF (RootZone%Flags%lNonPondedAg_Defined) ElemValue = SUM(RootZone%NonPondedAgRootZone%Crops%Runoff , DIM=1)
        IF (RootZone%Flags%lPondedAg_Defined)    ElemValue =ElemValue + SUM(RootZone%PondedAgRootZone%Crops%Runoff , DIM=1)
    
      !Urban
      CASE (f_iLandUse_Urb)
        ElemValue = RootZone%UrbanRootZone%UrbData%Runoff(:,1) 
      
      !Native and riparian vegetation
      CASE (f_iLandUse_NVRV)
        ElemValue = SUM(RootZone%NVRVRootZone%NVRV%Runoff , DIM=1)
      
    END SELECT
      
    ASSOCIATE (pElemsToOutside    => RootZone%ElemFlowToOutside    , &
               pElemsToStreams    => RootZone%ElemFlowToStreams    , &
               pElemsToLakes      => RootZone%ElemFlowToLakes      , &
               pElemsToGW         => RootZone%ElemFlowToGW         , &
               pElemsToElements   => RootZone%ElemFlowToElements   , &
               pElemsToSubregions => RootZone%ElemFlowToSubregions )
        !Process element flows to outside
        DO indx=1,SIZE(pElemsToOutside)
            iElem            = pElemsToOutside(indx)
            iRegion          = AppGrid%AppElement(iElem)%Subregion
            RRunoff(iRegion) = RRunoff(iRegion) + ElemValue(iElem)
        END DO
        
        !Process element flows to streams
        DO indx=1,SIZE(pElemsToStreams)
            iElem            = pElemsToStreams(indx)%iElement
            iRegion          = AppGrid%AppElement(iElem)%Subregion
            RRunoff(iRegion) = RRunoff(iRegion) + ElemValue(iElem)
        END DO
        
        !Process element flows to lakes
        DO indx=1,SIZE(pElemsToLakes)
            iElem            = pElemsToLakes(indx)%iElement
            iRegion          = AppGrid%AppElement(iElem)%Subregion
            RRunoff(iRegion) = RRunoff(iRegion) + ElemValue(iElem)
        END DO
        
        !Process element flows to groundwater
        DO indx=1,SIZE(pElemsToGW)
            iElem            = pElemsToGW(indx)
            iRegion          = AppGrid%AppElement(iElem)%Subregion
            RRunoff(iRegion) = RRunoff(iRegion) + ElemValue(iElem)
        END DO
        
        !Process element flow to other elements
        DO indx=1,SIZE(pElemsToElements)
            iElem       = pElemsToElements(indx)%iElement
            iDest       = pElemsToElements(indx)%iDest
            iRegion     = AppGrid%AppElement(iElem)%Subregion
            iDestRegion = AppGrid%AppElement(iDest)%Subregion
            IF (iDestRegion .NE. iRegion) RRunoff(iRegion) = RRunoff(iRegion) + ElemValue(iElem)
        END DO
        
        !Process element flow to subregions
        DO indx=1,SIZE(pElemsToSubregions)
            iElem       = pElemsToSubregions(indx)%iElement
            iRegion     = AppGrid%AppElement(iElem)%Subregion
            iDestRegion = pElemsToSubregions(indx)%iDest
            IF (iDestRegion .NE. iRegion) RRunoff(iRegion) = RRunoff(iRegion) + ElemValue(iElem)
        END DO
    END ASSOCIATE
    
    !Accumulate to entire domain
    RRunoff(NRegions+1) = SUM(RRunoff(1:NRegions))
    
  END FUNCTION RegionalRunoff


  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL POND DRAIN FLOW 
  ! -------------------------------------------------------------
  FUNCTION RegionalDrain(AppGrid,RootZone,iLUType) RESULT(RDrain)
    TYPE(AppGridType),INTENT(IN)       :: AppGrid
    TYPE(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                 :: iLUType
    REAL(8)                            :: RDrain(AppGrid%NSubregions+1)

    !Local variables
    INTEGER                              :: NRegions,iRegion,iDest,iDestRegion,indx,iElem
    REAL(8),DIMENSION(AppGrid%NElements) :: ElemValue
    
    !Initialize
    NRegions  = AppGrid%NSubregions
    RDrain    = 0.0
    ElemValue = 0.0
    
    SELECT CASE (iLUType)
    
      !Ponded ag
      CASE (f_iLandUse_Ag)
        IF (RootZone%Flags%lPondedAg_Defined)   &
            ElemValue = SUM(RootZone%PondedAgRootZone%Crops%Drain , DIM=1)
    
      !Otherwise
      CASE DEFAULT
        RETURN
        
    END SELECT
      
    ASSOCIATE (pElemsToOutside    => RootZone%ElemFlowToOutside    , &
               pElemsToStreams    => RootZone%ElemFlowToStreams    , &
               pElemsToLakes      => RootZone%ElemFlowToLakes      , &
               pElemsToGW         => RootZone%ElemFlowToGW         , &
               pElemsToElements   => RootZone%ElemFlowToElements   , &
               pElemsToSubregions => RootZone%ElemFlowToSubregions )
        !Process element flows to outside
        DO indx=1,SIZE(pElemsToOutside)
            iElem            = pElemsToOutside(indx)
            iRegion          = AppGrid%AppElement(iElem)%Subregion
            RDrain(iRegion) = RDrain(iRegion) + ElemValue(iElem)
        END DO
        
        !Process element flows to streams
        DO indx=1,SIZE(pElemsToStreams)
            iElem            = pElemsToStreams(indx)%iElement
            iRegion          = AppGrid%AppElement(iElem)%Subregion
            RDrain(iRegion) = RDrain(iRegion) + ElemValue(iElem)
        END DO
        
        !Process element flows to lakes
        DO indx=1,SIZE(pElemsToLakes)
            iElem            = pElemsToLakes(indx)%iElement
            iRegion          = AppGrid%AppElement(iElem)%Subregion
            RDrain(iRegion) = RDrain(iRegion) + ElemValue(iElem)
        END DO
        
        !Process element flows to groundwater
        DO indx=1,SIZE(pElemsToGW)
            iElem            = pElemsToGW(indx)
            iRegion          = AppGrid%AppElement(iElem)%Subregion
            RDrain(iRegion) = RDrain(iRegion) + ElemValue(iElem)
        END DO
        
        !Process element flow to other elements
        DO indx=1,SIZE(pElemsToElements)
            iElem       = pElemsToElements(indx)%iElement
            iDest       = pElemsToElements(indx)%iDest
            iRegion     = AppGrid%AppElement(iElem)%Subregion
            iDestRegion = AppGrid%AppElement(iDest)%Subregion
            IF (iDestRegion .NE. iRegion) RDrain(iRegion) = RDrain(iRegion) + ElemValue(iElem)
        END DO
        
        !Process element flow to subregions
        DO indx=1,SIZE(pElemsToSubregions)
            iElem       = pElemsToSubregions(indx)%iElement
            iRegion     = AppGrid%AppElement(iElem)%Subregion
            iDestRegion = pElemsToSubregions(indx)%iDest
            IF (iDestRegion .NE. iRegion) RDrain(iRegion) = RDrain(iRegion) + ElemValue(iElem)
        END DO
    END ASSOCIATE
    
    !Accumulate to entire domain
    RDrain(NRegions+1) = SUM(RDrain(1:NRegions))
    
  END FUNCTION RegionalDrain


  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL RETURN FLOW 
  ! -------------------------------------------------------------
  FUNCTION RegionalReturn(AppGrid,RootZone,iLUType) RESULT(RReturn)
    TYPE(AppGridType),INTENT(IN)       :: AppGrid
    TYPE(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                 :: iLUType
    REAL(8)                            :: RReturn(AppGrid%NSubregions+1)

    !Local variables
    INTEGER                              :: NRegions,iRegion,iDest,iDestRegion,indx,iElem
    REAL(8),DIMENSION(AppGrid%NElements) :: ElemValue
    
    !Initialize
    NRegions  = AppGrid%NSubregions
    RReturn   = 0.0
    
    SELECT CASE (iLUType)
    
      !Ponded and non-ponded ag
      CASE (f_iLandUse_Ag)
        ElemValue = 0.0
        IF (RootZone%Flags%lNonPondedAg_Defined) ElemValue = SUM(RootZone%NonPondedAgRootZone%Crops%ReturnFlow , DIM=1)
        IF (RootZone%Flags%lPondedAg_Defined)    ElemValue = ElemValue + SUM(RootZone%PondedAgRootZone%Crops%ReturnFlow , DIM=1)
    
      !Urban
      CASE (f_iLandUse_Urb)
        ElemValue = RootZone%UrbanRootZone%UrbData%ReturnFlowIn(:,1) + RootZone%UrbanRootZone%UrbData%ReturnFlowOut(:,1) 
      
      !Otherwise
      CASE DEFAULT
        ElemValue = 0.0
        RETURN
        
    END SELECT
      
    ASSOCIATE (pElemsToOutside    => RootZone%ElemFlowToOutside    , &
               pElemsToStreams    => RootZone%ElemFlowToStreams    , &
               pElemsToLakes      => RootZone%ElemFlowToLakes      , &
               pElemsToGW         => RootZone%ElemFlowToGW         , &
               pElemsToElements   => RootZone%ElemFlowToElements   , &
               pElemsToSubregions => RootZone%ElemFlowToSubregions )
        !Process element flows to outside
        DO indx=1,SIZE(pElemsToOutside)
            iElem            = pElemsToOutside(indx)
            iRegion          = AppGrid%AppElement(iElem)%Subregion
            RReturn(iRegion) = RReturn(iRegion) + ElemValue(iElem)
        END DO
        
        !Process element flows to streams
        DO indx=1,SIZE(pElemsToStreams)
            iElem            = pElemsToStreams(indx)%iElement
            iRegion          = AppGrid%AppElement(iElem)%Subregion
            RReturn(iRegion) = RReturn(iRegion) + ElemValue(iElem)
        END DO
        
        !Process element flows to lakes
        DO indx=1,SIZE(pElemsToLakes)
            iElem            = pElemsToLakes(indx)%iElement
            iRegion          = AppGrid%AppElement(iElem)%Subregion
            RReturn(iRegion) = RReturn(iRegion) + ElemValue(iElem)
        END DO
        
        !Process element flows to groundwater
        DO indx=1,SIZE(pElemsToGW)
            iElem            = pElemsToGW(indx)
            iRegion          = AppGrid%AppElement(iElem)%Subregion
            RReturn(iRegion) = RReturn(iRegion) + ElemValue(iElem)
        END DO
        
        !Process element flow to other elements
        DO indx=1,SIZE(pElemsToElements)
            iElem       = pElemsToElements(indx)%iElement
            iDest       = pElemsToElements(indx)%iDest
            iRegion     = AppGrid%AppElement(iElem)%Subregion
            iDestRegion = AppGrid%AppElement(iDest)%Subregion
            IF (iDestRegion .NE. iRegion) RReturn(iRegion) = RReturn(iRegion) + ElemValue(iElem)
        END DO
        
        !Process element flow to subregions
        DO indx=1,SIZE(pElemsToSubregions)
            iElem       = pElemsToSubregions(indx)%iElement
            iRegion     = AppGrid%AppElement(iElem)%Subregion
            iDestRegion = pElemsToSubregions(indx)%iDest
            IF (iDestRegion .NE. iRegion) RReturn(iRegion) = RReturn(iRegion) + ElemValue(iElem)
        END DO
    END ASSOCIATE
    
    !Accumulate to entire domain
    RReturn(NRegions+1) = SUM(RReturn(1:NRegions))
    
  END FUNCTION RegionalReturn


  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL PUMPING THAT IS DELIVERED TO MEET DEMAND
  ! -------------------------------------------------------------
  FUNCTION RegionalPumping(RootZone,AppGrid,iLUType) RESULT(RPump)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    INTEGER,INTENT(IN)                  :: iLUType
    REAL(8)                             :: RPump(AppGrid%NSubregions+1)
    
    !Local variables
    INTEGER                              :: NRegions
    REAL(8),DIMENSION(AppGrid%NElements) :: ElemValue
    
    !Initialize
    NRegions = AppGrid%NSubregions
    RPump    = 0.0
    
    SELECT CASE (iLUType)
      
      !Ponded and non-ponded ag
      CASE (f_iLandUse_Ag)
       ElemValue         = RootZone%ElemSupply%Pumping_Ag
       RPump(1:NRegions) = AppGrid%AccumElemValuesToSubregions(ElemValue)
      
      !Urban
      CASE (f_iLandUse_Urb)
        ElemValue         = RootZone%ElemSupply%Pumping_Urb 
        RPump(1:NRegions) = AppGrid%AccumElemValuesToSubregions(ElemValue)
        
      !Otherwise
      CASE DEFAULT
        RETURN
        
    END SELECT
    
    !Accumulate to entire domain
    RPump(NRegions+1) = SUM(RPump(1:NRegions))
    
  END FUNCTION RegionalPumping
  
  
  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL DELIVERIES THAT IS DELIVERED TO MEET DEMAND 
  ! -------------------------------------------------------------
  FUNCTION RegionalDeliveries(RootZone,AppGrid,iLUType) RESULT(RDeli)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    INTEGER,INTENT(IN)                  :: iLUType
    REAL(8)                             :: RDeli(AppGrid%NSubregions+1)
    
    !Local variables
    INTEGER                              :: NRegions
    REAL(8),DIMENSION(AppGrid%NElements) :: ElemValue
    
    !Initialize
    NRegions = AppGrid%NSubregions
    RDeli    = 0.0
    
    SELECT CASE (iLUType)
      
      !Ponded and non-ponded ag
      CASE (f_iLandUse_Ag)
        ElemValue         = RootZone%ElemSupply%Diversion_Ag
        RDeli(1:NRegions) = AppGrid%AccumElemValuesToSubregions(ElemValue)
      
      !Urban
      CASE (f_iLandUse_Urb)
        ElemValue         = RootZone%ElemSupply%Diversion_Urb
        RDeli(1:NRegions) = AppGrid%AccumElemValuesToSubregions(ElemValue)
        
      !Otherwise
      CASE DEFAULT
        RETURN
        
    END SELECT
    
    !Accumulate to entire domain
    RDeli(NRegions+1) = SUM(RDeli(1:NRegions))
    
  END FUNCTION RegionalDeliveries


  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL MOISTURE STORAGE (INCLUDES POND STORAGE)
  ! -------------------------------------------------------------
  FUNCTION RegionalMoistStorage(RootZone,AppGrid) RESULT(RSoilM)
    CLASS(RootZone_v41_Type)     :: RootZone
    TYPE(AppGridType),INTENT(IN) :: AppGrid
    REAL(8)                      :: RSoilM(AppGrid%NSubregions+1,3)
    
    !Local variables
    INTEGER :: NRegions
    REAL(8) :: ElemValues(AppGrid%NElements)
    
    !Initialize
    RSoilM   = 0.0
    NRegions = AppGrid%NSubregions
    
    ASSOCIATE (pFlags       => RootZone%Flags                     , &
               pCrops       => RootZone%NonPondedAgRootZone%Crops , &
               pPondedCrops => RootZone%PondedAgRootZone%Crops    , &
               pUrban       => RootZone%UrbanRootZone%UrbData     , &
               pNVRV        => RootZone%NVRVRootZone%NVRV         ) 
               
      IF (pFlags%lNonPondedAg_Defined) THEN
        ElemValues           = SUM((pCrops%SoilM_Precip + pCrops%SoilM_AW + pCrops%SoilM_Oth) * pCrops%Area , DIM=1)
        RSoilM(1:NRegions,1) = AppGrid%AccumElemValuesToSubregions(ElemValues)
      END IF
      
      IF (pFlags%lPondedAg_Defined) THEN
        ElemValues           = SUM((pPondedCrops%SoilM_Precip + pPondedCrops%SoilM_AW + pPondedCrops%SoilM_Oth) * pPondedCrops%Area , DIM=1)
        RSoilM(1:NRegions,1) = RSoilM(1:NRegions,1) + AppGrid%AccumElemValuesToSubregions(ElemValues)
      END IF
               
      IF (pFlags%lUrban_Defined) THEN
        ElemValues           = (pUrban%SoilM_Precip(:,1) + pUrban%SoilM_AW(:,1) + pUrban%SoilM_Oth(:,1)) * pUrban%Area(:,1) * pUrban%PerviousFrac(:,1)
        RSoilM(1:NRegions,2) = AppGrid%AccumElemValuesToSubregions(ElemValues)
      END IF
      
      IF (pFlags%lNVRV_Defined) THEN
        ElemValues           = SUM((pNVRV%SoilM_Precip + pNVRV%SoilM_AW + pNVRV%SoilM_Oth) * pNVRV%Area , DIM=1)
        RSoilM(1:NRegions,3) = AppGrid%AccumElemValuesToSubregions(ElemValues)
      END IF

    END ASSOCIATE 
    
    !Moisture storage for the entire domain
    RSoilM(NRegions+1,:) = SUM(RSoilM(1:NRegions,:) , DIM=1)

  END FUNCTION RegionalMoistStorage

  
  ! -------------------------------------------------------------
  ! --- COMPUTE REGIONAL POTENTIAL ET
  ! -------------------------------------------------------------
  SUBROUTINE RegionalETPot(RootZone,AppGrid,iLUType,RETp)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    INTEGER,INTENT(IN)                  :: iLUType
    REAL(8),INTENT(OUT)                 :: RETp(:)
    
    !Local variables
    INTEGER :: NRegions
    
    !Initialize
    NRegions = AppGrid%NSubregions
    
    SELECT CASE(iLUType)
        !Agricultural lands
        CASE (f_iLandUse_Ag)
            RETp = 0.0
            IF (RootZone%Flags%lNonPondedAg_Defined) RETp(1:NRegions) = SUM(RootZone%NonPondedAgRootZone%RegionETPot , DIM=1)
            IF (RootZone%Flags%lPondedAg_Defined)    RETp(1:NRegions) = RETp(1:NRegions) + SUM(RootZone%PondedAgRootZone%rRegionETPot , DIM=1)

        !Urban
        CASE (f_iLandUse_Urb)
            IF (RootZone%Flags%lUrban_Defined) THEN
                RETp(1:NRegions) = RootZone%UrbanRootZone%RegionETPot
            ELSE
                RETp = 0.0
            END IF
            
        !Native and riparian
        CASE (f_iLandUse_NVRV)
            IF (RootZone%Flags%lNVRV_Defined) THEN
                RETp(1:NRegions) = SUM(RootZone%NVRVRootZone%rRegionETPot , DIM=1)
            ELSE
                RETp = 0.0
            END IF
    END SELECT
        
    !Potential ET for the entire model domain
    RETp(NRegions+1) = SUM(RETp(1:NRegions))   
    
  END SUBROUTINE RegionalETPot
  
    
  ! -------------------------------------------------------------
  ! --- COMPUTE DISTRIBUTION OF UPSTREAM ELEMENT RUNOFF TO LAND USE TYPES
  ! --- Note: This procedure assumes that existence of land use types have 
  ! ---       been already checked before a call to this procedure.
  ! -------------------------------------------------------------
  SUBROUTINE ComputeUpstrmElemRunoffToLandUse(AppGrid,UpstrmElemRunoff,RootZone,iLUType,InRunoff)
    TYPE(AppGridType),INTENT(IN)       :: AppGrid
    REAL(8),INTENT(IN)                 :: UpstrmElemRunoff(:)
    TYPE(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                 :: iLUType
    REAL(8),INTENT(OUT)                :: InRunoff(:,:)
                                     
    !Local variables
    INTEGER :: indxElem,NElements,iNDim,indxDim
    REAL(8) :: ElemArea(AppGrid%NElements)
    
    !Initialize
    NElements = AppGrid%NElements
    ElemArea  = AppGrid%AppElement%Area
    
    SELECT CASE (iLUType)
        !Flow from upstream runoff to non-ponded crops
        CASE (f_iLandUse_NonPondedAg)
            iNDim = SIZE(InRunoff , DIM=1)
            !$OMP PARALLEL DO COLLAPSE(2) DEFAULT(SHARED) PRIVATE(indxElem,indxDim)
            DO indxElem=1,NElements
                DO indxDim=1,iNDim
                    InRunoff(indxDim,indxElem) = UpstrmElemRunoff(indxElem) * RootZone%NonPondedAgRootZone%Crops%Area(indxDim,indxElem) / ElemArea(indxElem) 
                END DO
            END DO
            !$OMP END PARALLEL DO
            
        !Flow from upstream runoff to ponded crops
        CASE (f_iLandUse_PondedAg)
            iNDim = SIZE(InRunoff , DIM=1)
            !$OMP PARALLEL DO COLLAPSE(2) DEFAULT(SHARED) PRIVATE(indxElem,indxDim)
            DO indxElem=1,NElements
                DO indxDim=1,iNDim
                    InRunoff(indxDim,indxElem) = UpstrmElemRunoff(indxElem) * RootZone%PondedAgRootZone%Crops%Area(indxDim,indxElem) / ElemArea(indxElem) 
                END DO
            END DO
            !$OMP END PARALLEL DO
            
        !Flow from upstream runoff to urban lands
        CASE (f_iLandUse_Urb)
            !$OMP PARALLEL DO DEFAULT(SHARED) PRIVATE(indxElem)
            DO indxElem=1,NElements
                InRunoff(1,indxElem) = UpstrmElemRunoff(indxElem) * RootZone%UrbanRootZone%UrbData%Area(indxElem,1) / ElemArea(indxElem) 
            END DO
            !$OMP END PARALLEL DO
                                       
        !Flow from upstream runoff to native and riparian vegetation lands
        CASE (f_iLandUse_NVRV)
            iNDim = SIZE(InRunoff , DIM=1)
            !$OMP PARALLEL DO DEFAULT(SHARED) PRIVATE(indxElem,indxDim)
            DO indxElem=1,NElements
                DO indxDim=1,iNDim
                    InRunoff(indxDim,indxElem) = UpstrmElemRunoff(indxElem) * RootZone%NVRVRootZone%NVRV%Area(indxDim,indxElem) / ElemArea(indxElem) 
                END DO
            END DO
            !$OMP END PARALLEL DO
          
    END SELECT
    
  END SUBROUTINE ComputeUpstrmElemRunoffToLandUse
                                      
  
  ! -------------------------------------------------------------
  ! --- COMPUTE DEMAND AND SUPPLY RELATED FRACTIONS
  ! -------------------------------------------------------------
  SUBROUTINE ComputeDemandSupplyRelatedFracs(RootZone,AppGrid)
    CLASS(RootZone_v41_Type)     :: RootZone
    TYPE(AppGridType),INTENT(IN) :: AppGrid
    
    !Local variables
    INTEGER             :: indxElem,iNElements,iNCrops,indxRegion,iElem,iNPondedCrops,iNUrban
    REAL(8)             :: rElemDemand_Ag(AppGrid%NElements),RegionDemandArea,RegionArea,           &
                           rElemDemand,RegionalDemand_Ag(AppGrid%NSubregions+1),rElemDemandFrac_Ag, &
                           RegionalDemand_Urb(AppGrid%NSubregions+1)
    REAL(8),ALLOCATABLE :: rElemAgArea(:),rElemDemandFrac(:)
   
    !Initialize
    iNElements     = AppGrid%NElements
    iNCrops        = RootZone%NonPondedAgRootZone%NCrops
    iNPondedCrops  = RootZone%PondedAgRootZone%iNCrops
    rElemDemand_Ag = 0.0
    IF (RootZone%Flags%lUrban_Defined) THEN
        iNUrban = 1
    ELSE
        iNUrban = 0
    END IF
    ALLOCATE (rElemAgArea(iNCrops+iNPondedCrops) , rElemDemandFrac(iNCrops+iNPondedCrops+iNUrban))
    
    !Compute total regional and elemental demands and fractions
    ASSOCIATE (pRatioElemToRegion_Ag  => RootZone%Ratio_ElemSupplyToRegionSupply_Ag     , &
               pRatioElemToRegion_Urb => RootZone%Ratio_ElemSupplyToRegionSupply_Urb    , &
               pCrops                 => RootZone%NonPondedAgRootZone%Crops             , &
               pPondedCrops           => RootZone%PondedAgRootZone%Crops                , &
               pUrban                 => RootZone%UrbanRootZone%UrbData                 , &
               pFlags                 => RootZone%Flags                                 , &
               pAppElement            => AppGrid%AppElement                             )
               
        !Zero out the ratios
        pRatioElemToRegion_Ag  = 0.0
        pRatioElemToRegion_Urb = 0.0
        
        !Subregional total demand and ratio of demand of each irrigable land to total demand in each element
        DO indxElem=1,iNElements
            rElemDemand = 0.0
            IF (pFlags%lNonPondedAg_Defined) rElemDemand_Ag(indxElem) = SUM(pCrops%Demand(:,indxElem)) 
            IF (pFlags%lPondedAg_Defined)    rElemDemand_Ag(indxElem) = rElemDemand_Ag(indxElem) + SUM(pPondedCrops%Demand(:,indxElem))
            rElemDemand = rElemDemand_Ag(indxElem)
            IF (pFlags%lUrban_Defined)       rElemDemand              = rElemDemand + pUrban%Demand(indxElem,1)
            
            !Ratio of each land use demand to total element demand
            rElemDemandFrac = 0.0
            IF (rElemDemand .EQ. 0.0) THEN
                !Use area fractions if total element demand is zero
                IF (pFlags%lNonPondedAg_Defined) rElemDemandFrac(1:iNCrops)                       = pCrops%Area(:,indxElem)
                IF (pFlags%lPondedAg_Defined)    rElemDemandFrac(iNCrops+1:iNCrops+iNPondedCrops) = pPondedCrops%Area(:,indxElem)
                IF (pFlags%lUrban_Defined)       rElemDemandFrac(iNCrops+iNPondedCrops+1)         = pUrban%Area(indxElem,1)
            ELSE
                !Use demand fractions if total demand is greater than zero
                IF (pFlags%lNonPondedAg_Defined) rElemDemandFrac(1:iNCrops)                       = pCrops%Demand(:,indxElem)
                IF (pFlags%lPondedAg_Defined)    rElemDemandFrac(iNCrops+1:iNCrops+iNPondedCrops) = pPondedCrops%Demand(:,indxElem)
                IF (pFlags%lUrban_Defined)       rElemDemandFrac(iNCrops+iNPondedCrops+1)         = pUrban%Demand(indxElem,1)
            END IF
            CALL NormalizeArray(rElemDemandFrac)
            rElemDemandFrac_Ag = SUM(rElemDemandFrac(1:iNCrops+iNPondedCrops)) 
            IF (pFlags%lNonPondedAg_Defined) pCrops%ElemDemandFrac(:,indxElem)       = rElemDemandFrac(1:iNCrops)
            IF (pFlags%lPondedAg_Defined)    pPondedCrops%ElemDemandFrac(:,indxElem) = rElemDemandFrac(iNCrops+1:iNCrops+iNPondedCrops) 
            IF (pFlags%lUrban_Defined)       pUrban%ElemDemandFrac(indxElem,1)       = rElemDemandFrac(iNCrops+iNPondedCrops+1)
            IF (rElemDemandFrac_Ag .EQ. 0.0) THEN
                rElemAgArea = 0.0
                IF (pFlags%lNonPondedAg_Defined) rElemAgArea(1:iNCrops)                    = pCrops%Area(:,indxElem)
                IF (pFlags%lPondedAg_Defined) rElemAgArea(iNCrops+1:iNCrops+iNPondedCrops) = pPondedCrops%Area(:,indxElem)
                IF (SUM(rElemAgArea) .EQ. 0.0) THEN
                    IF (pFlags%lNonPondedAg_Defined) pCrops%ElemDemandFrac_Ag(:,indxElem)       = 0.0
                    IF (pFlags%lPondedAg_Defined)    pPondedCrops%ElemDemandFrac_Ag(:,indxElem) = 0.0
                ELSE
                    CALL NormalizeArray(rElemAgArea)
                    IF (pFlags%lNonPondedAg_Defined) pCrops%ElemDemandFrac_Ag(:,indxElem)       = rElemAgArea(1:iNCrops)
                    IF (pFlags%lPondedAg_Defined)    pPondedCrops%ElemDemandFrac_Ag(:,indxElem) = rElemAgArea(iNCrops+1:iNCrops+iNPondedCrops)
                END IF    
            ELSE
                IF (pFlags%lNonPondedAg_Defined) pCrops%ElemDemandFrac_Ag(:,indxElem)       = rElemDemandFrac(1:iNCrops) / rElemDemandFrac_Ag
                IF (pFlags%lPondedAg_Defined)    pPondedCrops%ElemDemandFrac_Ag(:,indxElem) = rElemDemandFrac(iNCrops+1:iNCrops+iNPondedCrops) / rElemDemandFrac_Ag
            END IF
        END DO
        
        !Compute fractions to distribute regional supply to elements
        IF (pFlags%lNonPondedAg_Defined  .OR. pFlags%lPondedAg_Defined) THEN
            RegionalDemand_Ag  = RegionalDemand(RootZone,AppGrid,f_iLandUse_Ag)
        ELSE
            RegionalDemand_Ag = 0.0
        END IF
        IF (pFlags%lUrban_Defined) THEN
            RegionalDemand_Urb = RegionalDemand(RootZone,AppGrid,f_iLandUse_Urb)
        ELSE
            RegionalDemand_Urb = 0.0
        END IF  
        DO indxRegion=1,AppGrid%NSubregions
            !Ag related information
            !----------------------
            !No ag water demand in the region
            IF (RegionalDemand_Ag(indxRegion) .EQ. 0.0) THEN
                RegionDemandArea = RegionalLUArea_ForSingleRegion(indxRegion,AppGrid,RootZone,f_iLandUse_Ag)
                    
                !Non-zero irrigable area
                IF (RegionDemandArea .GT. 0.0) THEN
                    DO indxElem=1,AppGrid%AppSubregion(indxRegion)%NRegionElements
                        iElem = AppGrid%AppSubregion(indxRegion)%RegionElements(indxElem)
                        IF (pFlags%lNonPondedAg_Defined) pRatioElemToRegion_Ag(iElem) = pRatioElemToRegion_Ag(iElem) + SUM(pCrops%Area(:,iElem)) / RegionDemandArea 
                        IF (pFlags%lPondedAg_Defined)    pRatioElemToRegion_Ag(iElem) = pRatioElemToRegion_Ag(iElem) + SUM(pPondedCrops%Area(:,iElem)) / RegionDemandArea 
                    END DO
                  
                !Zero irrigable area
                ELSE
                    RegionArea = AppGrid%AppSubregion(indxRegion)%Area
                    DO indxElem=1,AppGrid%AppSubregion(indxRegion)%NRegionElements
                        iElem                        = AppGrid%AppSubregion(indxRegion)%RegionElements(indxElem)
                        pRatioElemToRegion_Ag(iElem) = AppGrid%AppElement(iElem)%Area / RegionArea
                    END DO
                END IF
            
            !Otherwise distribution is based on the ag demand at the element
            ELSE
                DO indxElem=1,AppGrid%AppSubregion(indxRegion)%NRegionElements
                    iElem                        = AppGrid%AppSubregion(indxRegion)%RegionElements(indxElem)
                    pRatioElemToRegion_Ag(iElem) = rElemDemand_Ag(iElem) / RegionalDemand_Ag(indxRegion)
                END DO
            END IF
            
            
            !Urban related information
            !----------------------
            IF (.NOT. pFlags%lUrban_Defined) CYCLE
            
            !No urban water demand in the region
            IF (RegionalDemand_Urb(indxRegion) .EQ. 0.0) THEN
                RegionDemandArea = RegionalLUArea_ForSingleRegion(indxRegion,AppGrid,RootZone,f_iLandUse_Urb)
                    
                !Non-zero urban area
                IF (RegionDemandArea .GT. 0.0) THEN
                    DO indxElem=1,AppGrid%AppSubregion(indxRegion)%NRegionElements
                        iElem                         = AppGrid%AppSubregion(indxRegion)%RegionElements(indxElem)
                        pRatioElemToRegion_Urb(iElem) = pUrban%Area(iElem,1) / RegionDemandArea 
                    END DO
                  
                !Zero urban area
                ELSE
                    RegionArea = AppGrid%AppSubregion(indxRegion)%Area
                    DO indxElem=1,AppGrid%AppSubregion(indxRegion)%NRegionElements
                        iElem                         = AppGrid%AppSubregion(indxRegion)%RegionElements(indxElem)
                        pRatioElemToRegion_Urb(iElem) = AppGrid%AppElement(iElem)%Area / RegionArea
                    END DO
                END IF
            
            !Otherwise distribution is based on the urban demand at the element
            ELSE
                DO indxElem=1,AppGrid%AppSubregion(indxRegion)%NRegionElements
                    iElem                         = AppGrid%AppSubregion(indxRegion)%RegionElements(indxElem)
                    pRatioElemToRegion_Urb(iElem) = pUrban%Demand(iElem,1) / RegionalDemand_Urb(indxRegion)
                END DO
            END IF
        END DO
    END ASSOCIATE
    
  END SUBROUTINE ComputeDemandSupplyRelatedFracs
  
  
  ! -------------------------------------------------------------
  ! --- ZERO OUT WATER SUPPLY
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_ZeroSupply(RootZone)
    CLASS(RootZone_v41_Type) :: RootZone
    
    !Inform user
    IF (ASSOCIATED(RootZone%Logger)) THEN
        CALL RootZone%Logger%EchoProgress('Resetting water supply to elements')
    ELSE
        CALL RootZone%Logger%EchoProgress('Resetting water supply to elements')
    END IF
    
    ASSOCIATE (pElemSupply => RootZone%ElemSupply)
      pElemSupply%Diversion_Ag   = 0.0
      pElemSupply%Diversion_Urb  = 0.0
      pElemSupply%Pumping_Ag     = 0.0
      pElemSupply%Pumping_Urb    = 0.0
      pElemSupply%UpstrmRunoff   = 0.0
    END ASSOCIATE
    
  END SUBROUTINE RootZone_v41_ZeroSupply


  ! -------------------------------------------------------------
  ! --- ZERO OUT SURFACE FLOWS
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_ZeroSurfaceFlows(RootZone)
    CLASS(RootZone_v41_Type) :: RootZone
    
    !Inform user
    IF (ASSOCIATED(RootZone%Logger)) THEN
        CALL RootZone%Logger%EchoProgress('Resetting rainfall runoff, return flow and pond drainage from elements')
    ELSE
        CALL RootZone%Logger%EchoProgress('Resetting rainfall runoff, return flow and pond drainage from elements')
    END IF
    
    !Zero out surface flows from non-ponded ag
    IF (RootZone%Flags%lNonPondedAg_Defined) THEN
        RootZone%NonPondedAgRootZone%Crops%Runoff     = 0.0
        RootZone%NonPondedAgRootZone%Crops%ReturnFlow = 0.0
    END IF
    
    !Zero out surface flows from ponded ag
    IF (RootZone%Flags%lPondedAg_Defined) THEN
        RootZone%PondedAgRootZone%Crops%Runoff     = 0.0
        RootZone%PondedAgRootZone%Crops%ReturnFlow = 0.0
        RootZone%PondedAgRootZone%Crops%Drain      = 0.0 
    END IF

    !Zero out surface flows from urban lands
    IF (RootZone%Flags%lUrban_Defined) THEN
        RootZone%UrbanRootZone%UrbData%Runoff        = 0.0
        RootZone%UrbanRootZone%UrbData%ReturnFlowIn  = 0.0
        RootZone%UrbanRootZone%UrbData%ReturnFlowOut = 0.0
    END IF

    !Zero out surface flows from native and riparian veg lands
    IF (RootZone%Flags%lNVRV_Defined) THEN
        RootZone%NVRVRootZone%NVRV%Runoff = 0.0
    END IF
  
  END SUBROUTINE RootZone_v41_ZeroSurfaceFlows


  ! -------------------------------------------------------------
  ! --- CONVERT TIME UNIT OF ROOT ZONE RELATED ENTITIES
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_ConvertTimeUnit(RootZone,NewUnit)
    CLASS(RootZone_v41_Type)    :: RootZone
    CHARACTER(LEN=*),INTENT(IN) :: NewUnit
    
    !Local variables
    REAL(8) :: Factor
    
    !Make sure NewUnit is defined
    IF (NewUnit .EQ. '') RETURN
    
    !Convert
    Factor                         = TimeIntervalConversion(NewUnit,RootZone%VarTimeUnit)
    RootZone%VarTimeUnit           = NewUnit
    RootZone%ElemSoilsData%HydCond = RootZone%ElemSoilsData%HydCond * Factor
    RootZone%HydCondPonded         = RootZone%HydCondPonded * Factor
    
  END SUBROUTINE RootZone_v41_ConvertTimeUnit
  
  
  ! -------------------------------------------------------------
  ! --- ZERO OUT SOIL OISTURE VARIABLES RELATED TO LAND USE AREA CHANGE
  ! -------------------------------------------------------------
  SUBROUTINE ZeroRedistributedMoist(RootZone)
    TYPE(RootZone_v41_Type) :: RootZone
    
    !Only the land uses the model has (the arrays of the others are not allocated)
    IF (ALLOCATED(RootZone%NonPondedAgRootZone%Crops%SoilmCh)) THEN
        RootZone%NonPondedAgRootZone%Crops%SoilmCh = 0.0
        RootZone%NonPondedAgRootZone%Crops%PercCh  = 0.0
    END IF
    IF (ALLOCATED(RootZone%PondedAgRootZone%Crops%SoilmCh)) THEN
        RootZone%PondedAgRootZone%Crops%SoilmCh = 0.0
        RootZone%PondedAgRootZone%Crops%PercCh  = 0.0
    END IF
    IF (ALLOCATED(RootZone%UrbanRootZone%UrbData%SoilmCh)) THEN
        RootZone%UrbanRootZone%UrbData%SoilmCh = 0.0
        RootZone%UrbanRootZone%UrbData%PercCh  = 0.0
    END IF
    IF (ALLOCATED(RootZone%NVRVRootZone%NVRV%SoilmCh)) THEN
        RootZone%NVRVRootZone%NVRV%SoilmCh = 0.0
        RootZone%NVRVRootZone%NVRV%PercCh  = 0.0
    END IF
    
  END SUBROUTINE ZeroRedistributedMoist
  
  
  
  ! -------------------------------------------------------------
  ! --- REDISTRIBUTE MOISTURE BASED ON AREA CHANGES
  ! -------------------------------------------------------------
  SUBROUTINE RedistributeMoist(NElements,DeltaT,RootZone)
    INTEGER,INTENT(IN)      :: NElements
    REAL(8),INTENT(IN)      :: DeltaT
    TYPE(RootZone_v41_Type) :: RootZone

    !Local variables
    INTEGER                                        :: indxElem,indxLU,indxUrban_In,indxUrban_Out,indxNV,NCrops,NLandsExt,       &
                                                      iNPondedCrops
    REAL(8)                                        :: ratio(3),SOILM_INT_Precip,SOILM_INT_AW,SOILM_INT_Oth,TotalReduc,                 &
                                                      Factor_Precip,Factor_AW,Factor_Oth,TotalPorosity,PerviousFrac,                   &
                                                      rValue,rTotalPorosityD
    REAL(8),DIMENSION(RootZone%NLands+1)           :: AreaExpand,AreaReduced,Area,Area_P,SM_Precip,SM_AW,SM_Oth
    REAL(8),DIMENSION(RootZone%NLands+1,NElements) :: SoilMCh_Precip,SoilMCh_AW,SoilMCh_Oth,SoilM_Precip,SoilM_AW,SoilM_Oth,PercCh,RootDepth
    LOGICAL                                        :: lNonPondedAg_Defined,lPondedAg_Defined,lUrban_Defined,lNVRV_Defined
    
    !Initialize
    lNonPondedAg_Defined = RootZone%Flags%lNonPondedAg_Defined
    lPondedAg_Defined    = RootZone%Flags%lPondedAg_Defined
    lUrban_Defined       = RootZone%Flags%lUrban_Defined
    lNVRV_Defined        = RootZone%Flags%lNVRV_Defined
    NCrops               = RootZone%NonPondedAgRootZone%NCrops
    iNPondedCrops        = RootZone%PondedAgRootZone%iNCrops
    NLandsExt            = RootZone%NLands + 1
    indxUrban_In         = NCrops + iNPondedCrops + 1
    indxUrban_Out        = NCrops + iNPondedCrops + 2
    indxNV               = NCrops + iNPondedCrops + 3
    Area                 = 0.0
    Area_P               = 0.0
    SM_Precip            = 0.0
    SM_AW                = 0.0
    SM_Oth               = 0.0
    AreaExpand           = 0.0
    AreaReduced          = 0.0
    RootDepth            = 0.0   ;   IF (lNonPondedAg_Defined) THEN
                                         DO indxElem=1,NElements
                                             RootDepth(1:NCrops,indxElem) = RootZone%NonPondedAgRootZone%RootDepth * RootZone%NonPondedAgRootZone%rSpatialRootDepthFractions(:,indxElem)
                                         END DO
                                     END IF
                                     IF (lPondedAg_Defined) RootDepth(NCrops+1:NCrops+iNPondedCrops,:) = RootZone%PondedAgRootZone%rRootDepth
                                     IF (lUrban_Defined) THEN
                                         RootDepth(indxUrban_In,:)  = RootZone%UrbanRootZone%RootDepth
                                         RootDepth(indxUrban_Out,:) = RootZone%UrbanRootZone%RootDepth
                                     END IF
                                     IF (lNVRV_Defined) RootDepth(indxNV:,:) = RootZone%NVRVRootZone%rRootDepth
    
    ASSOCIATE (pNonPondedCrops => RootZone%NonPondedAgRootZone%Crops , &
               pPondedCrops    => RootZone%PondedAgRootZone%Crops    , &
               pUrban          => RootZone%UrbanRootZone%UrbData     , &
               pNVRV           => RootZone%NVRVRootZone%NVRV         , &
               pSoilsData      => RootZone%ElemSoilsData             )
               
      !Compute the details of land use area expansion and contraction to compute new soil moisture contents
      DO indxElem=1,NElements
          !Cycle if it is a lake element
          IF (RootZone%Flags%lLakeElems(indxElem)) THEN
              SoilM_Precip(:,indxElem)   = 0.0
              SoilM_AW(:,indxElem)       = 0.0
              SoilM_Oth(:,indxElem)      = 0.0
              SoilMCh_Precip(:,indxElem) = 0.0
              SoilMCh_AW(:,indxElem)     = 0.0
              SoilMCh_Oth(:,indxElem)    = 0.0
              PercCh(:,indxElem)         = 0.0
              CYCLE
          END IF
          
          !Initialize
          TotalPorosity = pSoilsData(indxElem)%TotalPorosity
          IF (lNonPondedAg_Defined) THEN
              Area(1:NCrops)      = pNonPondedCrops%Area(:,indxElem)
              Area_P(1:NCrops)    = pNonPondedCrops%Area_P(:,indxElem)
              SM_Precip(1:NCrops) = pNonPondedCrops%SoilM_Precip_P(:,indxElem)
              SM_AW(1:NCrops)     = pNonPondedCrops%SoilM_AW_P(:,indxElem)
              SM_Oth(1:NCrops)    = pNonPondedCrops%SoilM_Oth_P(:,indxElem)
          END IF 
          IF (lPondedAg_Defined) THEN
              Area(NCrops+1:NCrops+iNPondedCrops)      = pPondedCrops%Area(:,indxElem)
              Area_P(NCrops+1:NCrops+iNPondedCrops)    = pPondedCrops%Area_P(:,indxElem)
              SM_Precip(NCrops+1:NCrops+iNPondedCrops) = pPondedCrops%SoilM_Precip_P(:,indxElem)
              SM_AW(NCrops+1:NCrops+iNPondedCrops)     = pPondedCrops%SoilM_AW_P(:,indxElem)
              SM_Oth(NCrops+1:NCrops+iNPondedCrops)    = pPondedCrops%SoilM_Oth_P(:,indxElem)
          END IF 
          IF (lUrban_Defined) THEN
              PerviousFrac             = pUrban%PerviousFrac(indxElem,1)
              Area_P(indxUrban_Out)    = pUrban%Area_P(indxElem,1) * PerviousFrac 
              Area_P(indxUrban_In)     = pUrban%Area_P(indxElem,1) - Area_P(indxUrban_Out) 
              Area(indxUrban_Out)      = pUrban%Area(indxElem,1) * PerviousFrac   
              Area(indxUrban_In)       = pUrban%Area(indxElem,1) - Area(indxUrban_Out)   
              SM_Precip(indxUrban_Out) = pUrban%SoilM_Precip_P(indxElem,1)
              SM_AW(indxUrban_Out)     = pUrban%SoilM_AW_P(indxElem,1)
              SM_Oth(indxUrban_Out)    = pUrban%SoilM_Oth_P(indxElem,1)
          END IF
          IF (lNVRV_Defined) THEN
              Area(indxNV:)      = pNVRV%Area(:,indxElem)
              Area_P(indxNV:)    = pNVRV%Area_P(:,indxElem)
              SM_Precip(indxNV:) = pNVRV%SoilM_Precip_P(:,indxElem)
              SM_AW(indxNV:)     = pNVRV%SoilM_AW_P(:,indxElem)        !Although there is no irrigtaion for native and riparian veg, they
              SM_Oth(indxNV:)    = pNVRV%SoilM_Oth_P(:,indxElem)       !  can inherit moisture due to irrigtaion when their area expands into ag and urban lands
          END IF 
          
          !Changes in element land use areas
          AreaExpand  = MAX(Area-Area_P,0.0)                        !Expansion in each land use area
          AreaReduced = MAX(Area_P-Area,0.0)                        !Reduction in each land use area
          TotalReduc  = SUM(AreaReduced)                            !Total area reduction
          IF (TotalReduc .EQ. 0.0) THEN
              SoilM_Precip(:,indxElem)   = SM_Precip
              SoilM_AW(:,indxElem)       = SM_AW
              SoilM_Oth(:,indxElem)      = SM_Oth
              SoilMCh_Precip(:,indxElem) = 0.0
              SoilMCh_AW(:,indxElem)     = 0.0
              SoilMCh_Oth(:,indxElem)    = 0.0
              PercCh(:,indxElem)         = 0.0
              CYCLE
          END IF
          Factor_Precip = SUM(SM_Precip/TotalReduc*AreaReduced)       !Scaling factor for moisture due to precip
          Factor_AW     = SUM(SM_AW/TotalReduc*AreaReduced)           !Scaling factor for moisture due to irrigation
          Factor_Oth    = SUM(SM_Oth/TotalReduc*AreaReduced)          !Scaling factor for moisture due to other generic sources
          
          !Compute new soil moisture volumes under new areas 
          DO indxLU=1,NLandsExt
              !Area did not expand; moisture content in the land use is the same
              IF (AreaExpand(indxLU) .EQ. 0.0) THEN
                  SOILM_INT_Precip = SM_Precip(indxLU) * Area(indxLU)
                  SOILM_INT_AW     = SM_AW(indxLU)     * Area(indxLU)
                  SOILM_INT_Oth    = SM_Oth(indxLU)    * Area(indxLU)
              
              !Area expanded; the moisture content will change to assimilate the new moisture 
              ELSE
                  SOILM_INT_Precip = SM_Precip(indxLU)*Area_P(indxLU) + Factor_Precip*AreaExpand(indxLU)
                  SOILM_INT_AW     = SM_AW(indxLU)    *Area_P(indxLU) + Factor_AW    *AreaExpand(indxLU)
                  SOILM_INT_Oth    = SM_Oth(indxLU)   *Area_P(indxLU) + Factor_Oth   *AreaExpand(indxLU)
              END IF
              
              !Volumetric change in soil moisture
              SoilMCh_Precip(indxLU,indxElem) = SOILM_INT_Precip - SM_Precip(indxLU)*Area_P(indxLU)
              SoilMCh_AW(indxLU,indxElem)     = SOILM_INT_AW     - SM_AW(indxLU)    *Area_P(indxLU)
              SoilMCh_Oth(indxLU,indxElem)    = SOILM_INT_Oth    - SM_Oth(indxLU)   *Area_P(indxLU)
              
              !Modify moisture content in the land use area
              IF (Area(indxLU) .GT. 0.0) THEN
                  SoilM_Precip(indxLU,indxElem) = SOILM_INT_Precip/Area(indxLU)
                  SoilM_AW(indxLU,indxElem)     = SOILM_INT_AW/Area(indxLU)
                  SoilM_Oth(indxLU,indxElem)    = SOILM_INT_Oth/Area(indxLU)
                  !If modified moisture exceeds total porosity turn the excess moisture to perc
                  PercCh(indxLU,indxElem)       = MAX(0.0  ,  SoilM_Precip(indxLU,indxElem) + SoilM_AW(indxLU,indxElem) + SoilM_Oth(indxLU,indxElem) - TotalPorosity*RootDepth(indxLU,indxElem))
                  rValue                        = SoilM_Precip(indxLU,indxElem) + SoilM_AW(indxLU,indxElem) + SoilM_Oth(indxLU,indxElem)
                  IF (rValue .GT. 0.0) THEN
                      ratio                         = [SoilM_Precip(indxLU,indxElem) , SoilM_AW(indxLU,indxElem) , SoilM_Oth(indxLU,indxElem)]
                      CALL NormalizeArray(ratio)
                      SoilM_Precip(indxLU,indxElem) = SoilM_Precip(indxLU,indxElem) - PercCh(indxLU,indxElem) * ratio(1)
                      SoilM_AW(indxLU,indxElem)     = SoilM_AW(indxLU,indxElem)     - PercCh(indxLU,indxElem) * ratio(2)
                      SoilM_Oth(indxLU,indxElem)    = SoilM_Oth(indxLU,indxElem)    - PercCh(indxLU,indxElem) * ratio(3)
                  END IF
                  PercCh(indxLU,indxElem)         = PercCh(indxLU,indxElem) / DeltaT * Area(indxLU)  !Convert perc due to area chnage to volumetric rate
              ELSE
                  SoilM_Precip(indxLU,indxElem) = 0.0
                  SoilM_AW(indxLU,indxElem)     = 0.0
                  SoilM_Oth(indxLU,indxElem)    = 0.0
                  PercCh(indxLU,indxElem)       = 0.0
              END IF
          END DO
      END DO
      
      !Store data in persisting arrays
      !Also, update SoilM_P to reflect changes in the moisture due to land expansion/shrinking
      !*Note: SoilM_P is now the moisture at the beginning of time step after redistribution.
      !       It is necessary to be careful when computing the reporting variables
      IF (lNonPondedAg_Defined) THEN
          pNonPondedCrops%SoilM_Precip = SoilM_Precip(1:NCrops,:) 
          pNonPondedCrops%SoilM_AW     = SoilM_AW(1:NCrops,:) 
          pNonPondedCrops%SoilM_Oth    = SoilM_Oth(1:NCrops,:) 
          pNonPondedCrops%SoilMCh      = SoilMCh_Precip(1:NCrops,:) + SoilMCh_AW(1:NCrops,:) + SoilMCh_Oth(1:NCrops,:)
          pNonPondedCrops%PercCh       = PercCh(1:NCrops,:)
      END IF
      IF (lPondedAg_Defined) THEN
          pPondedCrops%SoilM_Precip = SoilM_Precip(NCrops+1:NCrops+iNPondedCrops,:) 
          pPondedCrops%SoilM_AW     = SoilM_AW(NCrops+1:NCrops+iNPondedCrops,:)
          pPondedCrops%SoilM_Oth    = SoilM_Oth(NCrops+1:NCrops+iNPondedCrops,:)
          pPondedCrops%SoilMCh      = SoilmCh_Precip(NCrops+1:NCrops+iNPondedCrops,:) + SoilMCh_AW(NCrops+1:NCrops+iNPondedCrops,:) + SoilMCh_Oth(NCrops+1:NCrops+iNPondedCrops,:)
          pPondedCrops%PercCh       = PercCh(NCrops+1:NCrops+iNPondedCrops,:)
      END IF
      IF (lUrban_Defined) THEN
          !Consolidate urban values to urban outdoors
          WHERE (pUrban%PerviousFrac(:,1) .GT. 0.0)
              pUrban%SoilM_Precip(:,1) = SoilM_Precip(indxUrban_Out,:) + SoilM_Precip(indxUrban_In,:) * (1d0/pUrban%PerviousFrac(:,1) - 1d0) 
              pUrban%SoilM_AW(:,1)     = SoilM_AW(indxUrban_Out,:) + SoilM_AW(indxUrban_In,:) * (1d0/pUrban%PerviousFrac(:,1) - 1d0) 
              pUrban%SoilM_Oth(:,1)    = SoilM_Oth(indxUrban_Out,:) + SoilM_Oth(indxUrban_In,:) * (1d0/pUrban%PerviousFrac(:,1) - 1d0) 
          END WHERE
          pUrban%SoilMCh(:,1) = SoilmCh_Precip(indxUrban_Out,:) + SoilmCh_Precip(indxUrban_In,:) + SoilmCh_AW(indxUrban_Out,:) + SoilmCh_AW(indxUrban_In,:) + SoilmCh_Oth(indxUrban_Out,:) + SoilmCh_Oth(indxUrban_In,:)
          pUrban%PercCh(:,1)  = PercCh(indxUrban_Out,:) + PercCh(indxUrban_In,:)
          DO indxElem=1,NElements
              rTotalPorosityD = pSoilsData(indxElem)%TotalPorosity*RootDepth(indxUrban_Out,indxElem)
              rValue = pUrban%SoilM_Precip(indxElem,1) + pUrban%SoilM_AW(indxElem,1) + pUrban%SoilM_Oth(indxElem,1)
              IF (rValue .LE. rTotalPorosityD) CYCLE
              pUrban%PercCh(indxElem,1) = pUrban%PercCh(indxElem,1) + (rValue - rTotalPorosityD) / DeltaT * pUrban%Area(indxElem,1) * pUrban%PerviousFrac(indxElem,1)
              ratio                     = [pUrban%SoilM_Precip(indxElem,1) , pUrban%SoilM_AW(indxElem,1) , pUrban%SoilM_Oth(indxElem,1)]
              CALL NormalizeArray(ratio)
              pUrban%SoilM_Precip(indxElem,1) = rTotalPorosityD * ratio(1)
              pUrban%SoilM_AW(indxElem,1)     = rTotalPorosityD * ratio(2)
              pUrban%SoilM_Oth(indxElem,1)    = rTotalPorosityD * ratio(3)
          END DO
      END IF
      IF (lNVRV_Defined) THEN
          pNVRV%SoilM_Precip = SoilM_Precip(indxNV:,:)
          pNVRV%SoilM_AW     = SoilM_AW(indxNV:,:)
          pNVRV%SoilM_Oth    = SoilM_Oth(indxNV:,:)
          pNVRV%SoilMCh      = SoilmCh_Precip(indxNV:,:) + SoilmCh_AW(indxNV:,:) + SoilMCh_Oth(indxNV:,:)
          pNVRV%PercCh       = PercCh(indxNV:,:)
      END IF
      CALL AdvanceStateLocal(RootZone , lAdvanceArea=.FALSE.)  !Do not advance the area in time; we are only updating the soil moisture beacuse it changed
        
    END ASSOCIATE
    
  END SUBROUTINE RedistributeMoist
  
  
  ! -------------------------------------------------------------
  ! --- ADVANCE STATE OF ROOT ZONE IN TIME WITH A CHOICE TO ADVANCE AREA AS WELL
  ! -------------------------------------------------------------
  SUBROUTINE AdvanceStateLocal(RootZone,lAdvanceArea)
    TYPE(RootZone_v41_Type) :: RootZone
    LOGICAL,INTENT(IN)      :: lAdvanceArea
    
    RootZone%RSoilM_P = RootZone%RSoilM
    
    IF (RootZone%Flags%lNonPondedAg_Defined) THEN
        RootZone%NonPondedAgRootZone%Crops%SoilM_Precip_P = RootZone%NonPondedAgRootZone%Crops%SoilM_Precip
        RootZone%NonPondedAgRootZone%Crops%SoilM_AW_P     = RootZone%NonPondedAgRootZone%Crops%SoilM_AW
        RootZone%NonPondedAgRootZone%Crops%SoilM_Oth_P    = RootZone%NonPondedAgRootZone%Crops%SoilM_Oth
        IF (lAdvanceArea)  &
            RootZone%NonPondedAgRootZone%Crops%Area_P     = RootZone%NonPondedAgRootZone%Crops%Area
    END IF
    
    IF (RootZone%Flags%lPondedAg_Defined) THEN
        RootZone%PondedAgRootZone%Crops%SoilM_Precip_P       = RootZone%PondedAgRootZone%Crops%SoilM_Precip
        RootZone%PondedAgRootZone%Crops%SoilM_AW_P           = RootZone%PondedAgRootZone%Crops%SoilM_AW
        RootZone%PondedAgRootZone%Crops%SoilM_Oth_P          = RootZone%PondedAgRootZone%Crops%SoilM_Oth
        RootZone%PondedAgRootZone%RegionalPondStor_P         = RootZone%PondedAgRootZone%RegionalPondStor
        RootZone%PondedAgRootZone%RPondStor_ForBudgetCrops_P = RootZone%PondedAgRootZone%RPondStor_ForBudgetCrops
        IF (lAdvanceArea)  &                                            
            RootZone%PondedAgRootZone%Crops%Area_P = RootZone%PondedAgRootZone%Crops%Area
    END IF
    
    IF (RootZone%Flags%lUrban_Defined) THEN
        RootZone%UrbanRootZone%UrbData%SoilM_Precip_P = RootZone%UrbanRootZone%UrbData%SoilM_Precip
        RootZone%UrbanRootZone%UrbData%SoilM_AW_P     = RootZone%UrbanRootZone%UrbData%SoilM_AW
        RootZone%UrbanRootZone%UrbData%SoilM_Oth_P    = RootZone%UrbanRootZone%UrbData%SoilM_Oth
        IF (lAdvanceArea)  &
             RootZone%UrbanRootZone%UrbData%Area_P    = RootZone%UrbanRootZone%UrbData%Area
    END IF
    
    IF (RootZone%Flags%lNVRV_Defined) CALL RootZone%NVRVRootZone%AdvanceState(lAdvanceArea)
    
  END SUBROUTINE AdvanceStateLocal
  
  
  ! -------------------------------------------------------------
  ! --- ADVANCE STATE OF ROOT ZONE IN TIME INCLUDING AREA
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_AdvanceState(RootZone)
    CLASS(RootZone_v41_Type) :: RootZone
    
    !Store previous moisture stoarge in special arrays before they may be updated
    IF (RootZone%Flags%lNonPondedAg_Defined) THEN
        RootZone%NonPondedAgRootZone%RootDepth_P                       = RootZone%NonPondedAgRootZone%RootDepth
        RootZone%NonPondedAgRootZone%Crops%SoilM_Precip_P_BeforeUpdate = RootZone%NonPondedAgRootZone%Crops%SoilM_Precip
        RootZone%NonPondedAgRootZone%Crops%SoilM_AW_P_BeforeUpdate     = RootZone%NonPondedAgRootZone%Crops%SoilM_AW
        RootZone%NonPondedAgRootZone%Crops%SoilM_Oth_P_BeforeUpdate    = RootZone%NonPondedAgRootZone%Crops%SoilM_Oth
    END IF
    IF (RootZone%Flags%lPondedAg_Defined) THEN
        RootZone%PondedAgRootZone%Crops%SoilM_Precip_P_BeforeUpdate = RootZone%PondedAgRootZone%Crops%SoilM_Precip
        RootZone%PondedAgRootZone%Crops%SoilM_AW_P_BeforeUpdate     = RootZone%PondedAgRootZone%Crops%SoilM_AW
        RootZone%PondedAgRootZone%Crops%SoilM_Oth_P_BeforeUpdate    = RootZone%PondedAgRootZone%Crops%SoilM_Oth
        RootZone%PondedAgRootZone%Crops%rPondStor_P                 = RootZone%PondedAgRootZone%Crops%PondDepth * RootZone%PondedAgRootZone%Crops%Area
    END IF
    IF (RootZone%Flags%lUrban_Defined) THEN
        RootZone%UrbanRootZone%UrbData%SoilM_Precip_P_BeforeUpdate = RootZone%UrbanRootZone%UrbData%SoilM_Precip
        RootZone%UrbanRootZone%UrbData%SoilM_AW_P_BeforeUpdate     = RootZone%UrbanRootZone%UrbData%SoilM_AW
        RootZone%UrbanRootZone%UrbData%SoilM_Oth_P_BeforeUpdate    = RootZone%UrbanRootZone%UrbData%SoilM_Oth
    END IF
    IF (RootZone%Flags%lNVRV_Defined) THEN
        RootZone%NVRVRootZone%NVRV%SoilM_Precip_P_BeforeUpdate   = RootZone%NVRVRootZone%NVRV%SoilM_Precip
        RootZone%NVRVRootZone%NVRV%SoilM_AW_P_BeforeUpdate       = RootZone%NVRVRootZone%NVRV%SoilM_AW
        RootZone%NVRVRootZone%NVRV%SoilM_Oth_P_BeforeUpdate      = RootZone%NVRVRootZone%NVRV%SoilM_Oth
    END IF
    
    CALL AdvanceStateLocal(RootZone,lAdvanceArea=.TRUE.)
        
  END SUBROUTINE RootZone_v41_AdvanceState

  
  ! -------------------------------------------------------------
  ! --- DISTRIBUTE A FLOW DESTINED TO ELEMENT OR SUBREGION TO ELEMENTS
  ! -------------------------------------------------------------
  SUBROUTINE FlowToElements(Flow,AppGrid,RootZone,SupplyToLUType,ToElements)
    REAL(8),INTENT(IN)                 :: Flow(:)
    TYPE(AppGridType),INTENT(IN)       :: AppGrid
    TYPE(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                 :: SupplyToLUType
    REAL(8)                            :: ToElements(:)
    
    !Local variables
    INTEGER :: indx,iDest,indxElem,iElem,iElemRegion
    REAL(8) :: rFlow,rFraction
    
    !First process flows to elements
    DO indx=1,SIZE(RootZone%ElemFlowToElements)
        iElem             = RootZone%ElemFlowToElements(indx)%iElement
        iDest             = RootZone%ElemFlowToElements(indx)%iDest
        ToElements(iDest) = ToElements(iDest) + Flow(iElem)
    END DO
    
    !Then process flows to subregions
    DO indx=1,SIZE(RootZone%ElemFlowToSubregions)
        iElem = RootZone%ElemFlowToSubregions(indx)%iElement
        rFlow = Flow(iElem)
        IF (rFlow .EQ. 0.0) CYCLE
        iDest = RootZone%ElemFlowToSubregions(indx)%iDest
        DO indxElem=1,AppGrid%AppSubregion(iDest)%NRegionElements
            iElemRegion = AppGrid%AppSubregion(iDest)%RegionElements(indxElem)
            SELECT CASE (SupplyToLUType)
              !Ag supply in element
              CASE (f_iLandUse_Ag)
                ToElements(iElemRegion) = ToElements(iElemRegion) + RootZone%Ratio_ElemSupplyToRegionSupply_Ag(iElemRegion) * rFlow
              !Urban supply in element
              CASE (f_iLandUse_Urb)
                ToElements(iElemRegion) = ToElements(iElemRegion) + RootZone%Ratio_ElemSupplyToRegionSupply_Urb(iElemRegion) * rFlow
              !Flow from upstream elements into element
              CASE DEFAULT
                rFraction               = (RootZone%Ratio_ElemSupplyToRegionSupply_Urb(iElemRegion) + RootZone%Ratio_ElemSupplyToRegionSupply_Ag(iElemRegion)) /2d0
                ToElements(iElemRegion) = ToElements(iElemRegion) + rFraction * rFlow
            END SELECT  
        END DO
    END DO
            
  END SUBROUTINE FlowToElements


  ! -------------------------------------------------------------
  ! --- COMPUTE SUBREGIONAL TOTAL PERCOLATION FROM ALL LAND USES
  ! -------------------------------------------------------------
  FUNCTION RootZone_v41_RegionalPerc(RootZone,AppGrid) RESULT(RPERC)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    REAL(8)                             :: RPERC(AppGrid%NSubregions+1)
    
    !Ag lands
    RPERC = RegionalPerc_ForLU(AppGrid,RootZone,f_iLandUse_Ag)
    
    !Urban
    RPERC = RPERC + RegionalPerc_ForLU(AppGrid,RootZone,f_iLandUse_Urb)
    
    !Native and riparian veg
    RPERC = RPERC + RegionalPerc_ForLU(AppGrid,RootZone,f_iLandUse_NVRV)

  END FUNCTION RootZone_v41_RegionalPerc
  

  ! -------------------------------------------------------------
  ! --- COMPUTE SUBREGIONAL RETURN FLOW FROM AG LANDS
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_RegionalReturnFlow_Ag(RootZone,AppGrid,RReturnFlow)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    REAL(8),INTENT(OUT)                 :: RReturnFlow(AppGrid%NSubregions+1)
    
    !Return if ag lands are not simulated
    IF (.NOT. RootZone%Flags%lNonPondedAg_Defined) THEN
        IF (.NOT. RootZone%Flags%lPondedAg_Defined) THEN
            RReturnFlow = 0.0
            RETURN
        END IF
    END IF
    
    !Calculate
    RReturnFlow = RegionalReturn(AppGrid,RootZone,f_iLandUse_Ag)
                       
  END SUBROUTINE RootZone_v41_RegionalReturnFlow_Ag
  

  ! -------------------------------------------------------------
  ! --- COMPUTE SUBREGIONAL RETURN FLOW FROM URBAN LANDS
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_RegionalReturnFlow_Urb(RootZone,AppGrid,RReturnFlow)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)        :: AppGrid
    REAL(8),INTENT(OUT)                 :: RReturnFlow(AppGrid%NSubregions+1)
    
    !Return if urban root zone is not simulated
    IF (.NOT. RootZone%Flags%lUrban_Defined) THEN
        RReturnFlow = 0.0
        RETURN
    END IF
    
    !Calculate
    RReturnFlow = RegionalReturn(AppGrid,RootZone,f_iLandUse_Urb)
                       
  END SUBROUTINE RootZone_v41_RegionalReturnFlow_Urb
  

  ! -------------------------------------------------------------
  ! --- PROCESS LAND USE AREA
  ! -------------------------------------------------------------
  SUBROUTINE ProcessLandUseAreas(AppGrid,TimeStep,RootZone,iStat)
    TYPE(AppGridType),INTENT(IN)          :: AppGrid
    TYPE(TimeStepType),INTENT(IN)         :: TimeStep
    TYPE(RootZone_v41_Type),INTENT(INOUT) :: RootZone
    INTEGER,INTENT(OUT)                   :: iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+19) :: ThisProcedure = ModName // 'ProcessLandUseAreas'
    INTEGER                      :: indxElem,iNNonPondCrops,iNAllCrops,iNElements,ID,indxNVRV
    REAL(8)                      :: rElemArea,rLUArea(RootZone%NLands,AppGrid%NElements),  &
                                    rAreaScalingFactor(AppGrid%NElements)
    LOGICAL                      :: lAreasGiven
    CHARACTER                    :: cOutputLine*(16+9*AppGrid%NElements)
    
    !Initialize
    iStat          = 0
    iNElements     = AppGrid%NElements
    iNNonPondCrops = RootZone%NonPondedAgRootZone%NCrops
    iNAllCrops     = iNNonPondCrops + RootZone%PondedAgRootZone%iNCrops
    IF (RootZone%Flags%lUrban_Defined) THEN
        indxNVRV = iNAllCrops + 2
    ELSE
        indxNVRV = iNAllCrops + 1
    END IF
        
    !Zero out the variables that hold information regarding soil moisture change due to land area change
    CALL ZeroRedistributedMoist(RootZone) 
    
    !Return if new data is not read
    IF (.NOT. RootZone_v41_IsLandUseUpdated(RootZone)) RETURN
        
    !Check for errors and process data
    rLUArea = 0.0
    !$OMP PARALLEL DO DEFAULT(PRIVATE) SHARED(iNElements,RootZone,rLUArea,AppGrid,iStat,ThisProcedure,iNNonPondCrops,iNAllCrops,indxNVRV,rAreaScalingFactor)
    DO indxElem=1,iNElements
        !If lake element, zero out areas and cycle
        IF (RootZone%Flags%lLakeElems(indxElem)) THEN
            rLUArea(:,indxElem)          = 0.0
            rAreaScalingFactor(indxElem) = 1.0
            CYCLE
        END IF
          
        !Store data in the work array
        IF (RootZone%Flags%lNonPondedAg_Defined) rLUArea(1:iNNonPondCrops,indxElem) = RootZone%NonPondedAgRootZone%Crops%Area(:,indxElem)
        IF (RootZone%Flags%lPondedAg_Defined)    rLUArea(iNNonPondCrops+1:iNAllCrops,indxElem) = RootZone%PondedAgRootZone%Crops%Area(:,indxElem)
        IF (RootZone%Flags%lUrban_Defined)       rLUArea(iNAllCrops+1,indxElem) = RootZone%UrbanRootZone%UrbData%Area(indxElem,1)
        IF (RootZone%Flags%lNVRV_Defined)        rLUArea(indxNVRV:,indxElem) = RootZone%NVRVRootZone%NVRV%Area(:,indxElem)
        
        !Check for zero area
        IF (ALL(rLUArea(:,indxElem) .LE. 0.0)) THEN
            !$OMP CRITICAL (CRIT_RZ_LUAREA)
            ID = AppGrid%AppElement(indxElem)%ID
            IF (ASSOCIATED(RootZone%Logger)) THEN
                CALL RootZone%Logger%SetLastMessage('Total land use area is zero at element ' // TRIM(IntToText(ID)) // '!',f_iFatal,ThisProcedure)
            ELSE
                CALL RootZone%Logger%SetLastMessage('Total land use area is zero at element ' // TRIM(IntToText(ID)) // '!',f_iFatal,ThisProcedure)
            END IF
            iStat = -1
            !$OMP END CRITICAL (CRIT_RZ_LUAREA)
            CYCLE
        END IF
        
        !Area scaling factor
        !-------------------
        !First, determine if landuse areas are actually areas or fractions
        !Note: Below code logic may fail to identify if fractions or areas are 
        !      provided if all given areas are <= 1 and element area <= 1, but
        !      this is generally a rare case
        lAreasGiven = .TRUE.
        rElemArea   = AppGrid%AppElement(indxElem)%Area
        IF (ALL(rLUArea(:,indxElem).LE.1.0)) THEN
            IF (rElemArea .GT. 1.0) lAreasGiven = .FALSE.
        END IF
        !Then, compute scaling factor
        IF (lAreasGiven) THEN
            rAreaScalingFactor(indxElem) = rElemArea / SUM(rLUArea(:,indxElem))
        ELSE
            rAreaScalingFactor(indxElem) = 1d0 / SUM(rLUArea(:,indxElem))
        END IF
        
        !Normalize the land use areas
        CALL NormalizeArray(rLUArea(:,indxElem))        
        
        !Compute final land use areas 
        rLUArea(:,indxElem) = rLUArea(:,indxElem) * rElemArea
    END DO
    !$OMP END PARALLEL DO
    
    IF (iStat .EQ. -1) RETURN
    
    !Print area scaling factors, if necessary
    !Note: Since landuse area is not read in every single timestep, we 
    !      will set the lEndOfSimulation argument to .FALSE. and will 
    !      clode the file manually at the end of the run
    IF (RootZone%LUAreaScaleFactorOutFile%iGetFileType() .NE. f_iUNKNOWN) THEN
        WRITE (cOutputLine,'(A16,*(2X,F7.2))') TimeStep%CurrentDateAndTime,[(rAreaScalingFactor(indxElem),indxElem=1,iNElements)]
        CALL RootZone%LUAreaScaleFactorOutFile%WriteData(TRIM(cOutputLine))
    END IF
      
    ASSOCIATE (pNonPondedAg => RootZone%NonPondedAgRootZone , &
               pPondedAg    => RootZone%PondedAgRootZone    , &
               pUrban       => RootZone%UrbanRootZone       , &
               pNVRV        => RootZone%NVRVRootZone        )
               
      !Store the areas in persistent objects
      IF (RootZone%Flags%lNonPondedAg_Defined) CALL pNonPondedAg%SetAreas(rLUArea(1:iNNonPondCrops,:))
      IF (RootZone%Flags%lPondedAg_Defined)    CALL pPondedAg%SetAreas(rLUArea(iNNonPondCrops+1:iNAllCrops,:)) 
      IF (RootZone%Flags%lUrban_Defined)       CALL pUrban%SetAreas(rLUArea(iNAllCrops+1,:)) 
      IF (RootZone%Flags%lNVRV_Defined)        CALL pNVRV%SetAreas(rLUArea(indxNVRV:,:))
    
      !If first time step, do the advancement of land use areas in time again since previous one had no effect
      IF (TimeStep%CurrentTimeStep .EQ. 1) THEN
          IF (RootZone%Flags%lNonPondedAg_Defined) CALL pNonPondedAg%AdvanceAreas()
          IF (RootZone%Flags%lPondedAg_Defined)    CALL pPondedAg%AdvanceAreas() 
          IF (RootZone%Flags%lUrban_Defined)       CALL pUrban%AdvanceAreas() 
          IF (RootZone%Flags%lNVRV_Defined)        CALL pNVRV%AdvanceAreas() 
 
      !Otherwise redistribute soil moisture based on the decreased/increased land use area
      ELSE
          CALL RedistributeMoist(iNElements,TimeStep%DeltaT,RootZone)
      END IF
      
      !Compute developed areas in each element
      RootZone%ElemDevelopedArea = 0.0
      IF (RootZone%Flags%lNonPondedAg_Defined) RootZone%ElemDevelopedArea = SUM(RootZone%NonPondedAgRootZone%Crops%Area , DIM=1)
      IF (RootZone%Flags%lPondedAg_Defined)    RootZone%ElemDevelopedArea = RootZone%ElemDevelopedArea + SUM(RootZone%PondedAgRootZone%Crops%Area , DIM=1)
      IF (RootZone%Flags%lUrban_Defined)       RootZone%ElemDevelopedArea = RootZone%ElemDevelopedArea + RootZone%UrbanRootZone%UrbData%Area(:,1)
      
    END ASSOCIATE
    
  END SUBROUTINE ProcessLandUseAreas
  
  
  ! -------------------------------------------------------------
  ! --- CHECK IF PROPER TIME-SERIES DATA COLUMNS ARE POINTED TO
  ! -------------------------------------------------------------
  SUBROUTINE CheckTSDataPointers(RootZone,iElemIDs,Precip,ET,iStat)
    CLASS(RootZone_v41_Type),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                  :: iElemIDs(:)
    TYPE(PrecipitationType),INTENT(IN)  :: Precip
    TYPE(ETType),INTENT(IN)             :: ET
    INTEGER,INTENT(OUT)                 :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+19) :: ThisProcedure = ModName // 'CheckTSDataPointers'
    INTEGER                      :: iElem(1),iETColMax,indxElem,iCrop(1),iReturnFlowCol(1),iReuseCol(1),ID
    LOGICAL                      :: lNonPondedAg_Defined,lPondedAg_Defined,lUrban_Defined,lNVRV_Defined
    
    !Initialize
    iStat                = 0
    lNonPondedAg_Defined = RootZone%Flags%lNonPondedAg_Defined
    lPondedAg_Defined    = RootZone%Flags%lPondedAg_Defined
    lUrban_Defined       = RootZone%Flags%lUrban_Defined
    lNVRV_Defined        = RootZone%Flags%lNVRV_Defined
    
    ASSOCIATE (pElemPrecipData => RootZone%ElemPrecipData      , &
               pNonPondedAg    => RootZone%NonPondedAgRootZone , &
               pPondedAg       => RootZone%PondedAgRootZone    , &
               pUrban          => RootZone%UrbanRootZone       , &
               pNVRV           => RootZone%NVRVRootZone        )
    
        !Check precipitation
        IF (Precip%GetNDataColumns() .LT. MAXVAL(pElemPrecipData%iColPrecip)) THEN
            iElem = MAXLOC(pElemPrecipData%iColPrecip)
            ID    = iElemIDs(iElem(1)) 
            MessageArray(1) = 'Precipitation data column for element '//TRIM(IntToText(ID))//' in the root zone component'
            MessageArray(2) = 'is greater than the available data columns in the Precipitation Data file!'
            IF (ASSOCIATED(RootZone%Logger)) THEN
                CALL RootZone%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
            ELSE
                CALL RootZone%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
            END IF
            iStat = -1
            RETURN
        END IF
        
        !Check ET and other data
        iETColMax = ET%GetNDataColumns()
        DO indxElem=1,SIZE(pElemPrecipData)
          !Non-ponded crops
          IF (lNonPondedAg_Defined) THEN
              IF (iETColMax .LT. MAXVAL(pNonPondedAg%Crops%iColETc(:,indxElem))) THEN
                  iCrop = MAXLOC(pNonPondedAg%Crops%iColETc(:,indxElem))
                  MessageArray(1) = 'Evapotranspiration data column for element '//TRIM(IntToText(iElemIDs(indxElem)))//' and non-ponded crop '//TRIM(pNonPondedAg%CropCodes(iCrop(1)))
                  MessageArray(2) = 'is greater than the available data columns in the Evapotranspiration Data file!'
                  IF (ASSOCIATED(RootZone%Logger)) THEN
                      CALL RootZone%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
                  ELSE
                      CALL RootZone%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
                  END IF
                  iStat = -1
                  RETURN
              END IF
              CALL RootZone%ReturnFracFile%CheckColNum('Return flow fractions data file (referenced by non-ponded crop data file for element '//TRIM(IntToText(iElemIDs(indxElem)))//')',pNonPondedAg%Crops%iColReturnFrac(:,indxElem),.TRUE.,iStat)  ;  IF (iStat .EQ. -1) RETURN
              CALL RootZone%ReuseFracFile%CheckColNum('Re-use fractions data file (referenced by non-ponded crop data file for element '//TRIM(IntToText(iElemIDs(indxElem)))//')',pNonPondedAg%Crops%iColReuseFrac(:,indxElem),.TRUE.,iStat)         ;  IF (iStat .EQ. -1) RETURN
              CALL RootZone%IrigPeriodFile%CheckColNum('Irrigation periods data file (referenced by non-ponded crop data file for element '//TRIM(IntToText(iElemIDs(indxElem)))//')',pNonPondedAg%Crops%iColIrigPeriod(:,indxElem),.TRUE.,iStat)     ;  IF (iStat .EQ. -1) RETURN
              CALL RootZone%AgWaterDemandFile%CheckColNum('Agricultural demand data file (referenced by non-ponded crop data file for element '//TRIM(IntToText(iElemIDs(indxElem)))//')',pNonPondedAg%iColAgDemand(:,indxElem),.FALSE.,iStat)        ;  IF (iStat .EQ. -1) RETURN
          END IF
          
          !Ponded crops
          IF (lPondedAg_Defined) THEN
              IF (iETColMax .LT. MAXVAL(pPondedAg%Crops%iColETc(:,indxElem))) THEN
                  iCrop = MAXLOC(pPondedAg%Crops%iColETc(:,indxElem))
                  MessageArray(1) = 'Evapotranspiration data column for element '//TRIM(IntToText(iElemIDs(indxElem)))//' and ponded crop '//TRIM(pPondedAg%cCropCodes(iCrop(1)))
                  MessageArray(2) = 'is greater than the available data columns in the Evapotranspiration Data file!'
                  IF (ASSOCIATED(RootZone%Logger)) THEN
                      CALL RootZone%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
                  ELSE
                      CALL RootZone%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
                  END IF
                  iStat = -1
                  RETURN
              END IF
              CALL RootZone%IrigPeriodFile%CheckColNum('Irrigation periods data file (referenced by ponded crop data file for element '//TRIM(IntToText(iElemIDs(indxElem)))//')',pPondedAg%Crops%iColIrigPeriod(:,indxElem),.TRUE.,iStat)  ;  IF (iStat .EQ. -1) RETURN
              CALL RootZone%AgWaterDemandFile%CheckColNum('Agricultural demand data file (referenced by ponded crop data file for element '//TRIM(IntToText(iElemIDs(indxElem)))//')',pPondedAg%Crops%iColAgDemand(:,indxElem),.FALSE.,iStat)     ;  IF (iStat .EQ. -1) RETURN
          END IF
          
          !Urban
          IF (lUrban_Defined) THEN
              IF (iETColMax .LT. pUrban%UrbData%iColETc(indxElem,1)) THEN
                  MessageArray(1) = 'Evapotranspiration data column for element '//TRIM(IntToText(iElemIDs(indxElem)))//' at urban lands '
                  MessageArray(2) = 'is greater than the available data columns in the Evapotranspiration Data file!'
                  IF (ASSOCIATED(RootZone%Logger)) THEN
                      CALL RootZone%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
                  ELSE
                      CALL RootZone%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
                  END IF
                  iStat = -1
                  RETURN
              END IF 
              iReturnFlowCol(1) = pUrban%UrbData%iColReturnFrac(indxElem,1)
              iReuseCol(1)      = pUrban%UrbData%iColReuseFrac(indxElem,1)
              CALL RootZone%ReturnFracFile%CheckColNum('Return flow fractions data file (referenced by urban data file for element '//TRIM(IntToText(iElemIDs(indxElem)))//')',iReturnFlowCol,.TRUE.,iStat)  ;  IF (iStat .EQ. -1) RETURN
              CALL RootZone%ReuseFracFile%CheckColNum('Re-use fractions data file (referenced by urban data file for element '//TRIM(IntToText(iElemIDs(indxElem)))//')',iReuseCol,.TRUE.,iStat)             ;  IF (iStat .EQ. -1) RETURN
          END IF
          
          !Native and riparian veg
          IF (lNVRV_Defined) THEN
              IF (iETColMax .LT. MAXVAL(pNVRV%NVRV%iColETc(:,indxElem))) THEN
                  MessageArray(1) = 'Evapotranspiration data column for element '//TRIM(IntToText(iElemIDs(indxElem)))//' at native and riparian vegetation lands '
                  MessageArray(2) = 'is greater than the available data columns in the Evapotranspiration Data file!'
                  IF (ASSOCIATED(RootZone%Logger)) THEN
                      CALL RootZone%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
                  ELSE
                      CALL RootZone%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
                  END IF
                  iStat = -1
                  RETURN
              END IF 
          END IF   
        END DO
        
    END ASSOCIATE
    
  END SUBROUTINE CheckTSDataPointers
  

  ! -------------------------------------------------------------
  ! --- COMPUTE MAXIMUM POSSIBLE ET FROM GW 
  ! -------------------------------------------------------------
  SUBROUTINE RootZone_v41_ComputeETFromGW_Max(RootZone,DepthToGW,Sy)
    CLASS(RootZone_v41_Type) :: RootZone
    REAL(8),INTENT(IN)       :: DepthToGW(:),Sy(:)
    
    REAL(8) :: CapillaryRise(SIZE(RootZone%ElemSoilsData))
    
    IF (.NOT. RootZone%Flags%lComputeETFromGW) RETURN
    
    !Compute gw inflow if necessary
    ASSOCIATE (pFlags => RootZone%Flags)
        CapillaryRise = RootZone%ElemSoilsData%CapillaryRise
        IF (pFlags%lNonPondedAg_Defined) CALL RootZone%NonPondedAgRootZone%ComputeETFromGW_Max(DepthToGW,Sy,CapillaryRise)
        IF (pFlags%lPondedAg_Defined)    CALL RootZone%PondedAgRootZone%ComputeETFromGW_Max(DepthToGW,Sy,CapillaryRise)
        IF (pFlags%lUrban_Defined)       CALL RootZone%UrbanRootZone%ComputeETFromGW_Max(DepthToGW,Sy,CapillaryRise)
        IF (pFlags%lNVRV_Defined)        CALL RootZone%NVRVRootZone%ComputeETFromGW_Max(DepthToGW,Sy,CapillaryRise)
    END ASSOCIATE
   
  END SUBROUTINE RootZone_v41_ComputeETFromGW_Max
  
  
  ! -------------------------------------------------------------
  ! --- REWIND TIMESERIES INPUT FILES TO  A TIMESTAMP
  ! -------------------------------------------------------------
  SUBROUTINE RewindTSInputFilesToTimeStamp(RootZone,iElemIDs,rElemAreas,TimeStep,iStat)
    CLASS(RootZone_v41_Type)      :: RootZone
    INTEGER,INTENT(IN)            :: iElemIDs(:)
    REAL(8),INTENT(IN)            :: rElemAreas(:) 
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    INTEGER,INTENT(OUT)           :: iStat
    
    !Local variables
    LOGICAL :: lUpdated
    
    !Rewind return flow fraction file
    IF (RootZone%ReturnFracFile%File%iGetFileType() .NE. f_iUNKNOWN) THEN
        CALL RootZone%ReturnFracFile%File%RewindFile_To_BeginningOfTSData(iStat)       ;  IF (iStat .NE. 0) RETURN  
        CALL ReadReturnFlowFractions(RootZone%Logger,TimeStep,RootZone%ReturnFracFile,lUpdated,iStat)  ;  IF (iStat .NE. 0) RETURN        
    END IF

    !Rewind reuse fraction file
    IF (RootZone%ReuseFracFile%File%iGetFileType() .NE. f_iUNKNOWN) THEN
        CALL RootZone%ReuseFracFile%File%RewindFile_To_BeginningOfTSData(iStat)  ;  IF (iStat .NE. 0) RETURN
        CALL ReadReuseFractions(RootZone%Logger,TimeStep,RootZone%ReuseFracFile,lUpdated,iStat)  ;  IF (iStat .NE. 0) RETURN
    END IF

    !Rewind irrigation period file
    IF (RootZone%IrigPeriodFile%File%iGetFileType() .NE. f_iUNKNOWN) THEN
        CALL RootZone%IrigPeriodFile%File%RewindFile_To_BeginningOfTSData(iStat)  ;  IF (iStat .NE. 0) RETURN
        CALL ReadIrigPeriodData(TimeStep,RootZone%IrigPeriodFile,lUpdated,iStat)  ;  IF (iStat .NE. 0) RETURN
    END IF
    
    !Rewind generic moisture file
    IF (RootZone%GenericMoistureData%File%iGetFileType() .NE. f_iUNKNOWN) THEN
        CALL RootZone%GenericMoistureData%File%RewindFile_To_BeginningOfTSData(iStat)  ;  IF (iStat .NE. 0) RETURN
        CALL RootZone%GenericMoistureData%ReadTSData(TimeStep,iStat)                   ;  IF (iStat .NE. 0) RETURN
    END IF

    !Rewind ag water demand file
    IF (RootZone%AgWaterDemandFile%File%iGetFileType() .NE. f_iUNKNOWN) THEN
        CALL RootZone%AgWaterDemandFile%File%RewindFile_To_BeginningOfTSData(iStat)  ;  IF (iStat .NE. 0) RETURN
        CALL ReadAgWaterDemand(TimeStep,RootZone%AgWaterDemandFile,lUpdated,iStat)   ;  IF (iStat .NE. 0) RETURN
        IF (lUpdated) RootZone%AgWaterDemandFile%rValues = RootZone%AgWaterDemandFile%rValues * RootZone%AgWaterDemandFactor
    END IF

    !Rewind for non-ponded ag
    IF (RootZone%Flags%lNonPondedAg_Defined) THEN
        CALL RootZone%NonPondedAgRootZone%RewindTSInputFilesToTimeStamp(iElemIDs,rElemAreas,TimeStep,iStat)
        IF (iStat .NE. 0) RETURN
    END IF
    
    !Rewind for ponded ag
    IF (RootZone%Flags%lPondedAg_Defined) THEN
        CALL RootZone%PondedAgRootZone%RewindTSInputFilesToTimeStamp(iElemIDs,rElemAreas,TimeStep,iStat)
        IF (iStat .NE. 0) RETURN
    END IF
    
    !Rewind for urban
    IF (RootZone%Flags%lUrban_Defined) THEN
        CALL RootZone%UrbanRootZone%RewindTSInputFilesToTimeStamp(iElemIDs,rElemAreas,TimeStep,iStat)
        IF (iStat .NE. 0) RETURN
    END IF
    
    !Rewind for NVRV
    IF (RootZone%Flags%lNVRV_Defined) THEN
        CALL RootZone%NVRVRootZone%RewindTSInputFilesToTimeStamp(iElemIDs,rElemAreas,TimeStep,iStat)
        IF (iStat .NE. 0) RETURN
    END IF   
    
  END SUBROUTINE RewindTSInputFilesToTimeStamp
    
END MODULE