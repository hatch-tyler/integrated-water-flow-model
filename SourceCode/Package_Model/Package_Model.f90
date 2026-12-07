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
MODULE Package_Model                                                                  
  USE ProgramTimer                , ONLY: ProgramTimerType
  USE MessageLogger               , ONLY: MessageLoggerType                              , &
                                          DefaultLogger                                , &
                                          SetFlagToEchoProgress                       , &
                                          SetDefaultMessageDestination                , &
                                          GetLastMessage                              , &
                                          IsLogFileDefined                            , &
                                          MessageArray                                , &
                                          f_iYesEchoProgress                          , &
                                          f_iNoEchoProgress                           , &
                                          f_iFatal                                    , &
                                          f_iMessage                                  , &
                                          f_iWarn                                     , &
                                          f_iInfo                                     , &
                                          f_iSCREEN                                   , &
                                          f_iFILE                                     , &
                                          f_lLogPerfMarkers
  USE GeneralUtilities            , ONLY: IntToText                                   , &
                                          NativePathName                              , &
                                          StripTextUntilCharacter                     , &
                                          CleanSpecialCharacters                      , &
                                          UpperCase                                   , &
                                          GetFileDirectory                            , &
                                          EstablishAbsolutePathFileName               , &
                                          ConvertID_To_Index                          , &
                                          LocateInList                                , &
                                          ShellSort                                   , &
                                          GetUniqueArrayComponents                    , &
                                          f_cLineFeed, &
                                   f_cInlineCommentChar
  USE TimeSeriesUtilities         , ONLY: TimeStepType                                , &
                                          SetSimulationTimeStep                       , &
                                          SetCacheLimit                               , &
                                          IsTimeStampValid                            , &
                                          IsTimeIntervalValid                         , &
                                          StripTimeStamp                              , &
                                          NPeriods                                    , &
                                          TimeStampToJulianDateAndMinutes             , &
                                          JulianDateAndMinutesToTimeStamp             , &
                                          DayMonthYearToJulianDate                    , &
                                          IncrementTimeStamp                          , &
                                          ExtractMonth                                , &
                                          ExtractYear                                 , &
                                          CTimeStep_To_RTimeStep                      , &
                                          f_iTimeStampLength                          , &
                                          f_cRecognizedIntervals                      , &
                                          f_iRecognizedIntervals_InMinutes            , &
                                          OPERATOR(.TSLT.)                            , &
                                          OPERATOR(.TSGT.)                            , &
                                          OPERATOR(.TSGE.)                            
  USE IOInterface                 , ONLY: GenericFileType                             , &
                                          DoesFileExist                               , &
                                          f_iUNKNOWN                                     
  USE IWFM_Kernel_Version         , ONLY: IWFMKernelVersion
  USE IWFM_Version                , ONLY: IWFMVersion
  ! Logger propagated via Model%Logger type component (no module-level logger pointer)
  USE Package_Misc                , ONLY: FlowDestinationType                         , &
                                          SolverDataType                              , &
                                          Print_Screen                                , &
                                          Get_Main_File                               , &
                                          f_iFlowDest_Element                         , &
                                          f_iFlowDest_Subregion                       , &
                                          f_iFlowDest_ElementSet                      , &
                                          f_iSupply_Well                              , &
                                          f_iSupply_ElemPump                          , &
                                          f_iStrmComp                                 , &
                                          f_iLakeComp                                 , &
                                          f_iGWComp                                   , &
                                          f_iRootZoneComp                             , &
                                          f_iUnsatZoneComp                            , &
                                          f_iSWShedComp                               , &
                                          f_iLocationType_Subregion                   , &
                                          f_iLocationType_Zone                        , &
                                          f_iLocationType_Node                        , &
                                          f_iLocationType_Element                     , &
                                          f_iLocationType_GWHeadObs                   , &
                                          f_iLocationType_SubsidenceObs               , &
                                          f_iLocationType_StrmReach                   , &
                                          f_iLocationType_StrmNode                    , &
                                          f_iLocationType_StrmHydObs                  , &
                                          f_iLocationType_Lake                        , &
                                          f_iLocationType_TileDrainObs                , &
                                          f_iLocationType_SmallWatershed              , &   
                                          f_iLocationType_Diversion                   , &
                                          f_iLocationType_Bypass                      , &
                                          f_iLocationType_StrmNodeBud                 , &
                                          f_iLocationType_Well                        , &
                                          f_iLocationType_ElemPump                    , &
                                          f_iSupply_Diversion                         , &
                                          f_iSupply_ElemPump                          , &
                                          f_iSupply_Well                              , &
                                          f_iLandUse_Ag                               , &
                                          f_iLandUse_Urb 
  USE Package_Discretization      , ONLY: AppGridType                                 , &
                                          StratigraphyType                            , &
                                          Discretization_GetNodeLayer
  USE Package_AppGW               , ONLY: AppGWType                                   , &
                                          f_iSpFlowBCID                               , &
                                          f_iSpHeadBCID                               , &
                                          f_iGHBCID                                   , &
                                          f_iConstrainedGHBCID                        , &
                                          f_iTileDrain                                , &
                                          f_iPump_Well                                , &
                                          f_iPump_ElemPump                            , &
                                          f_iBudgetType_GW
  USE Package_AppSubsidence       , ONLY: AppSubsidenceType
  USE TransportManager            , ONLY: TransportManagerType
  USE Package_AppStream           , ONLY: AppStreamType                               , &
                                          f_iAllRecvLoss                              , &
                                          f_iBudgetType_StrmNode                      , &
                                          f_iBudgetType_StrmReach                     , &
                                          f_iBudgetType_DiverDetail        
  USE Package_AppLake             , ONLY: AppLakeType                                 , &
                                          f_iBudgetType_Lake
  USE Package_RootZone            , ONLY: RootZoneType                                , &
                                          f_iBudgetType_RootZone                      , &
                                          f_iBudgetType_LWU                           , &
                                          f_iBudgetType_NonPondedCrop_RZ              , &
                                          f_iBudgetType_NonPondedCrop_LWU             , &
                                          f_iBudgetType_PondedCrop_RZ                 , &
                                          f_iBudgetType_PondedCrop_LWU                , &
                                          f_iZBudgetType_RootZone                     , & 
                                          f_iZBudgetType_LWU                           
  USE Package_AppUnsatZone        , ONLY: AppUnsatZoneType                            , &
                                          f_iBudgetType_UnsatZone                     , &
                                          f_iZBudgetType_UnsatZone             
  USE Package_AppSmallWatershed   , ONLY: AppSmallWatershedType                       , &
                                          f_iBudgetType_SWShed
  USE Package_ComponentConnectors , ONLY: StrmLakeConnectorType                       , &
                                          StrmGWConnectorType                         , &
                                          LakeGWConnectorType                         , &
                                          SupplyDestinationConnectorType              , &
                                          f_iLakeToStrmFlow
  USE Package_PrecipitationET     , ONLY: PrecipitationType                           , &
                                          ETType
  USE Package_Matrix              , ONLY: MatrixType                                  , &
                                          ConnectivityListType
  USE Package_GWZBudget           , ONLY: GWZBudgetType                               , &
                                          f_iZBudgetType_GW                              
  USE Package_Supply              , ONLY: SupplyAdjustmentType                        , &
                                          IrigFracFileType                            , &
                                          Supply                                      , &
                                          f_iAdjustNone                               , &
                                          f_iAdjustDiver                              , &
                                          f_iAdjustPump                               , &
                                          f_iAdjustPumpDiver                          , &
                                          f_iAdjustHoldDiver
  USE Package_ZBudget             , ONLY: ZBudgetType                                 , &
                                          ZoneListType                                          
  USE Class_Model_ForInquiry      , ONLY: Model_ForInquiry_Type                       , &
                                          f_iFilePathLen                              , &
                                          f_iDataDescriptionLen
  USE WSA_ANN                     , ONLY: WSA_ANN_Type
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
  PUBLIC :: ModelType                    , &
            DeleteModelInquiryDataFile   , &
            nPP_InputFiles               , &
            PP_BinaryOutputFileID        , &    
            PP_ElementConfigFileID       , &    
            PP_NodeFileID                , &    
            PP_StratigraphyFileID        , &    
            PP_StreamDataFileID          , &    
            PP_LakeDataFileID            , &       
            nSIM_InputFiles              , &
            SIM_BinaryInputFileID        , &     
            SIM_GWDataFileID             , &     
            SIM_StrmDataFileID           , &     
            SIM_LakeDataFileID           , &     
            SIM_RootZoneDataFileID       , &     
            SIM_SmallWatershedDataFileID , &     
            SIM_UnsatZoneDataFileID      , &     
            SIM_IrigFracDataFileID       , &     
            SIM_SuppAdjSpecFileID        , &     
            SIM_PrecipDataFileID         , &     
            SIM_ETDataFileID             , &
            SIM_CropCoeffFileID          , &
            Sim_KDEB_NoPrintTimeStep     , &
            Sim_KDEB_PrintTimeStep       , &
            Sim_KDEB_PrintMessages       , &
            PP_KDEB_PrintMessages        , &
            PP_KDEB_PrintFEStiffness     , &
            PP_KDEB_Otherwise            , &
            f_iRestart_BDT               , &
            f_iRestart                   , &
            f_iNoRestart                
  

  ! -------------------------------------------------------------
  ! --- DEBUGGING OPTION FLAGS FOR SIMULATION AND PRE-PROCESSOR
  ! -------------------------------------------------------------
  INTEGER,PARAMETER :: Sim_KDEB_NoPrintTimeStep  = -1 , &
                       Sim_KDEB_PrintTimeStep    = 0  , &
                       Sim_KDEB_PrintMessages    = 1  , &
                       PP_KDEB_PrintMessages     = 2  , &
                       PP_KDEB_PrintFEStiffness  = 1  , &
                       PP_KDEB_Otherwise         = 0  , &
                       f_iRestart_BDT            = 2  , &
                       f_iRestart                = 1  , &
                       f_iNoRestart              = 0
  
  
  ! -------------------------------------------------------------
  ! --- CONVERGENCE DATA TYPE
  ! -------------------------------------------------------------
  TYPE,EXTENDS(SolverDataType) :: ConvergenceType
      REAL(8) :: rVolumeTolerance      = HUGE(0d0)          !Volumetric convergence creterion provided as a fraction of the L2-norm of RHS vector at a Newton iteration to the L2-norm of the RHS vector at the first Newton iteration at each time step
      REAL(8) :: DIFF_L2_OLD           = HUGE(0d0)          !L2-norm of the difference array from the last Newton-Raphson iteration 
      REAL(8) :: DIFFMAX_OLD           = HUGE(0d0)          !Maximum difference from the last Newton-Raphson iteration
      REAL(8) :: rCooleyFactor         = 1.0                !Damping factor computed using Cooley's method (1983)
      INTEGER :: NODEMAX_OLD           = 0                  !Variable at which maximum difference was observed in the last Newton-Raphson iteration
      INTEGER :: iCount_DampingFactor  = 0                  !Counter to update scaling factor for Newton step
  END TYPE ConvergenceType
  
  
  ! -------------------------------------------------------------
  ! --- MODEL DATA TYPE
  ! -------------------------------------------------------------
  TYPE ModelType
      TYPE(ProgramTimerType)               :: Timer
      TYPE(MessageLoggerType)              :: Logger
      INTEGER                              :: iRestartOption                 = f_iNoRestart
      LOGICAL                              :: lIsForInquiry                  = .FALSE.
      LOGICAL                              :: lAppUnsatZone_Defined          = .FALSE.
      LOGICAL                              :: lRootZone_Defined              = .FALSE.
      LOGICAL                              :: lModel_ForInquiry_Defined      = .FALSE.
      LOGICAL                              :: lTransport_Defined             = .FALSE. 
      LOGICAL                              :: lFlow_Simulated                = .TRUE.
      CHARACTER(:),ALLOCATABLE             :: cPPWorkingDirectory            
      CHARACTER(:),ALLOCATABLE             :: cSIMWorkingDirectory           
      CHARACTER                            :: cGWMainInputFileName*500       = ''       
      CHARACTER                            :: cStrmSimMainInputFileName*500  = ''       
      CHARACTER                            :: cRootZoneMainInputFileName*500 = ''       
      TYPE(Model_ForInquiry_Type)          :: Model_ForInquiry
      TYPE(AppGridType)                    :: AppGrid
      TYPE(StratigraphyType)               :: Stratigraphy
      TYPE(AppGWType)                      :: AppGW
      TYPE(AppStreamType)                  :: AppStream
      TYPE(AppLakeType)                    :: AppLake
      TYPE(RootZoneType)                   :: RootZone
      TYPE(AppUnsatZoneType)               :: AppUnsatZone
      TYPE(TransportManagerType)           :: Transport
      TYPE(AppSmallWatershedType)          :: AppSWShed
      TYPE(StrmLakeConnectorType)          :: StrmLakeConnector
      TYPE(StrmGWConnectorType)            :: StrmGWConnector
      TYPE(LakeGWConnectorType)            :: LakeGWConnector
      TYPE(PrecipitationType)              :: PrecipData
      TYPE(ETType)                         :: ETData
      TYPE(MatrixType)                     :: Matrix
      TYPE(GWZBudgetType)                  :: GWZBudget
      TYPE(SupplyAdjustmentType)           :: SupplyAdjust
      TYPE(IrigFracFileType)               :: IrigFracFile
      TYPE(SupplyDestinationConnectorType) :: DiverDestinationConnector
      TYPE(SupplyDestinationConnectorType) :: WellDestinationConnector
      TYPE(SupplyDestinationConnectorType) :: ElemPumpDestinationConnector
      TYPE(ConvergenceType)                :: Convergence
      TYPE(WSA_ANN_Type)                   :: WSA
      INTEGER                              :: iNRHSFunctionCalls             = 0
      INTEGER                              :: KDEB                           = Sim_KDEB_PrintTimeStep !Simulation debugging option
      TYPE(TimeStepType)                   :: TimeStep                       
      INTEGER                              :: NTIME                          = 0                     !Number of time steps in simulation
      INTEGER                              :: JulianDate                     = 0                     !Current date in simulation in terms of Julian date (used only when date and time is tracked)
      INTEGER                              :: MinutesAfterMidnight           = 0                     !In the current date in simulation, number of minutes past after midnight (used only when date and time is tracked)
      LOGICAL                              :: lEndOfSimulation               = .FALSE.               !Flag to check if it is end of simulation
      INTEGER                              :: iDemandCalcLocation            = f_iFlowDest_Element   !Location where water demand calculated (element or subregion)
      LOGICAL                              :: lPumpingAdjusted               = .FALSE.               !Flag to check if pumping is adjusted to meet demand
      LOGICAL                              :: lDiversionAdjusted             = .FALSE.               !Flag to check if diversions are adjusted to meet demand
      REAL(8),ALLOCATABLE                  :: LakeRunoff(:)                                          !Rainfall runoff into each (lake)
      REAL(8),ALLOCATABLE                  :: LakeReturnFlow(:)                                      !Irrigation return flow into each (lake)
      REAL(8),ALLOCATABLE                  :: LakePondDrain(:)                                       !Ponded ag pond drains into each (lake)
      REAL(8),ALLOCATABLE                  :: QTDRAIN(:)                                             !Tile drainage into each (stream node)
      REAL(8),ALLOCATABLE                  :: QTRIB(:)                                               !Tributary inflows into each (stream node)
      REAL(8),ALLOCATABLE                  :: QRPONDDRAIN(:)                                         !Ponded ag pond drain into each (stream node)
      REAL(8),ALLOCATABLE                  :: QRTRN(:)                                               !Irrigation return flow into each (stream node)
      REAL(8),ALLOCATABLE                  :: QROFF(:)                                               !Rainfall runoff into each (stream node)
      REAL(8),ALLOCATABLE                  :: QRVET(:)                                               !Outflow due to riparian ET from each (stream node)
      REAL(8),ALLOCATABLE                  :: QRVETFRAC(:)                                           !Fraction of riparian ET that is actually taken out from each (stream node)      
      REAL(8),ALLOCATABLE                  :: QERELS(:)                                              !Recoverbale loss used as recharge to gw at each (element)
      REAL(8),ALLOCATABLE                  :: QDEEPPERC(:)                                           !Deep percolation at each (element)
      REAL(8),ALLOCATABLE                  :: QPERC(:)                                               !Percolation at each (element)
      REAL(8),ALLOCATABLE                  :: SyElem(:)                                              !Average specific yield at each (element) for the top aquifre layer
      REAL(8),ALLOCATABLE                  :: DepthToGW(:)                                           !Depth-to-groundwatr computed at each (element)
      REAL(8),ALLOCATABLE                  :: GWToRZFlows(:)                                         !Groundwater inflow into root zone at each (element)
      REAL(8),ALLOCATABLE                  :: NetElemSource(:)                                       !Net source to groundwater at each (element)
      REAL(8),ALLOCATABLE                  :: FaceFlows(:,:)                                         !Groundwater face flows at each (face,layer)
      REAL(8),ALLOCATABLE                  :: GWHeads(:,:)                                           !Groundwater heads at each (node,layer) used to transfer info between gw component and other components
      REAL(8),ALLOCATABLE                  :: DestAgAreas(:)                                         !Ag areas at demand locations; (element) or (subregion)
      REAL(8),ALLOCATABLE                  :: DestUrbAreas(:)                                        !Urban areas at demand locations; (element) or (subregion)
  CONTAINS
      PROCEDURE,PASS   :: SetStaticComponent
      PROCEDURE,PASS   :: SetStaticComponent_FromBinFile
      PROCEDURE,PASS   :: SetStaticComponent_AllDataSupplied
      PROCEDURE,PASS   :: SetAllComponents
      PROCEDURE,PASS   :: SetAllComponents_WithoutBinFile
      PROCEDURE,PASS   :: SetAllComponents_WithoutBinFile_AllDataSupplied
      PROCEDURE,PASS   :: Kill
      PROCEDURE,PASS   :: GetBudget_N
      PROCEDURE,PASS   :: GetBudget_List
      PROCEDURE,PASS   :: GetBudget_NColumns
      PROCEDURE,PASS   :: GetBudget_ColumnTitles
      PROCEDURE,PASS   :: GetBudget_MonthlyAverageFlows
      PROCEDURE,PASS   :: GetBudget_AnnualFlows
      PROCEDURE,PASS   :: GetBudget_TSData
      PROCEDURE,PASS   :: GetBudget_CumGWStorChange
      PROCEDURE,PASS   :: GetBudget_AnnualCumGWStorChange
      PROCEDURE,PASS   :: GetZBudget_N
      PROCEDURE,PASS   :: GetZBudget_List
      PROCEDURE,PASS   :: GetZBudget_NColumns
      PROCEDURE,PASS   :: GetZBudget_ColumnTitles
      PROCEDURE,PASS   :: GetZBudget_MonthlyAverageFlows
      PROCEDURE,PASS   :: GetZBudget_AnnualFlows
      PROCEDURE,PASS   :: GetZBudget_TSData
      PROCEDURE,PASS   :: GetZBudget_CumGWStorChange
      PROCEDURE,PASS   :: GetZBudget_AnnualCumGWStorChange
      PROCEDURE,PASS   :: GetNames
      PROCEDURE,PASS   :: GetAppGrid
      PROCEDURE,PASS   :: GetNodeIDs
      PROCEDURE,PASS   :: GetNodeXY
      PROCEDURE,PASS   :: GetNNodes
      PROCEDURE,PASS   :: GetBoundaryLengthAtNode
      PROCEDURE,PASS   :: GetNElements
      PROCEDURE,PASS   :: GetElementIDs
      PROCEDURE,PASS   :: GetElementConfigData
      PROCEDURE,PASS   :: GetElementAreas
      PROCEDURE,PASS   :: GetElemSubregions
      PROCEDURE,PASS   :: GetNLayers
      PROCEDURE,PASS   :: GetNSubregions
      PROCEDURE,PASS   :: GetSubregionName
      PROCEDURE,PASS   :: GetSubregionIDs
      PROCEDURE,PASS   :: GetNTileDrainNodes
      PROCEDURE,PASS   :: GetTileDrainIDs
      PROCEDURE,PASS   :: GetTileDrainNodes
      PROCEDURE,NOPASS :: GetGWBCFlags
      PROCEDURE,PASS   :: GetGWHead_AtOneNodeLayer
      PROCEDURE,PASS   :: GetGWHeads_All
      PROCEDURE,PASS   :: GetGWHeads_ForALayer
      PROCEDURE,PASS   :: GetGWHeadsIC
      PROCEDURE,PASS   :: GetGWStorage_ForNodeLayer
      PROCEDURE,PASS   :: GetGWBoundaryFlow_ForNodeLayer
      PROCEDURE,PASS   :: GetGWBoundaryFlow_ForNodeLayerIndex
      PROCEDURE,PASS   :: GetSubsidence_All
      PROCEDURE,PASS   :: GetNWells
      PROCEDURE,PASS   :: GetWellIDs
      PROCEDURE,PASS   :: GetWellCoordinates
      PROCEDURE,PASS   :: GetWellPerfTopBottom
      PROCEDURE,PASS   :: GetWellNElems
      PROCEDURE,PASS   :: GetWellElems
      PROCEDURE,PASS   :: GetNElemPumps
      PROCEDURE,PASS   :: GetElemPumpIDs
      PROCEDURE,PASS   :: GetPumping
      PROCEDURE,PASS   :: GetPumpDistHeads
      PROCEDURE,PASS   :: GetNodalGWPumping_Actual
      PROCEDURE,PASS   :: GetNodalGWPumping_Required
      PROCEDURE,PASS   :: GetSWShedPercolationFlows
      PROCEDURE,PASS   :: GetSWShedRootZonePercolation_ForOneSWShed
      PROCEDURE,PASS   :: GetGSElev
      PROCEDURE,PASS   :: GetAquiferTopElev
      PROCEDURE,PASS   :: GetAquiferBottomElev
      PROCEDURE,PASS   :: GetStratigraphy_AtXYCoordinate
      PROCEDURE,PASS   :: GetAquiferHorizontalK
      PROCEDURE,PASS   :: GetAquiferVerticalK
      PROCEDURE,PASS   :: GetAquitardVerticalK
      PROCEDURE,PASS   :: GetAquiferSy
      PROCEDURE,PASS   :: GetAquiferSs
      PROCEDURE,PASS   :: GetAquiferParameters
      PROCEDURE,PASS   :: GetGWNParametricGrids
      PROCEDURE,PASS   :: GetGWNParametricNodes
      PROCEDURE,PASS   :: GetGWNParametricElements
      PROCEDURE,PASS   :: GetGWParametricNodeXY
      PROCEDURE,PASS   :: GetGWParametricElementConfigData
      PROCEDURE,PASS   :: GetGWParametricAquiferParameters
      PROCEDURE,PASS   :: GetAppStream
      PROCEDURE,PASS   :: GetStrmNodeIDs
      PROCEDURE,PASS   :: GetNStrmNodes
      PROCEDURE,PASS   :: GetStrmReachIDs
      PROCEDURE,PASS   :: GetNReaches
      PROCEDURE,PASS   :: GetNRatingTablePoints
      PROCEDURE,PASS   :: GetReachNNodes
      PROCEDURE,PASS   :: GetReachUpstrmNodes
      PROCEDURE,PASS   :: GetReachDownstrmNodes
      PROCEDURE,PASS   :: GetReachOutflowDest
      PROCEDURE,PASS   :: GetReachOutflowDestTypes
      PROCEDURE,PASS   :: GetReachGWNodes
      PROCEDURE,PASS   :: GetReachStrmNodes
      PROCEDURE,PASS   :: GetReachNUpstrmReaches
      PROCEDURE,PASS   :: GetReachUpstrmReaches
      PROCEDURE,PASS   :: GetReaches_ForStrmNodes
      PROCEDURE,PASS   :: GetNDiversions
      PROCEDURE,PASS   :: GetDiversionIDs
      PROCEDURE,PASS   :: GetNBypasses
      PROCEDURE,PASS   :: GetBypassIDs
      PROCEDURE,PASS   :: GetBypassDiversionOriginDestData
      PROCEDURE,PASS   :: GetBypassReceived_FromABypass
      PROCEDURE,PASS   :: GetBypassOutflows
      PROCEDURE,PASS   :: GetBypassRecoverableLossFactor
      PROCEDURE,PASS   :: GetBypassNonRecoverableLossFactor
      PROCEDURE,PASS   :: GetStrmBottomElevs
      PROCEDURE,PASS   :: GetStrmRatingTable
      PROCEDURE,PASS   :: GetStrmNUpstrmNodes
      PROCEDURE,PASS   :: GetStrmUpstrmNodes
      PROCEDURE,PASS   :: GetStrmSeepToGW_AtOneNode
      PROCEDURE,PASS   :: GetStrmHead_AtOneNode
      PROCEDURE,PASS   :: GetStrmNInflows
      PROCEDURE,PASS   :: GetStrmInflowNodes
      PROCEDURE,PASS   :: GetStrmInflowIDs
      PROCEDURE,PASS   :: GetStrmInflow_AtANode
      PROCEDURE,PASS   :: GetStrmInflows_AtSomeNodes
      PROCEDURE,PASS   :: GetStrmInflows_AtSomeInflows
      PROCEDURE,PASS   :: GetStrmFlow
      PROCEDURE,PASS   :: GetStrmFlows
      PROCEDURE,PASS   :: GetStrmStages
      PROCEDURE,PASS   :: GetStrmDiversionDelivery
      PROCEDURE,PASS   :: GetStrmDiversionsExportNodes
      PROCEDURE,PASS   :: GetStrmDiversionNElems
      PROCEDURE,PASS   :: GetStrmDiversionElems
      PROCEDURE,PASS   :: GetStrmDiversionReturnLocations
      PROCEDURE,PASS   :: GetStrmDiversionRechargeZone
      PROCEDURE,PASS   :: GetStrmTributaryInflows
      PROCEDURE,PASS   :: GetStrmRainfallRunoff
      PROCEDURE,PASS   :: GetStrmReturnFlows
      PROCEDURE,PASS   :: GetStrmPondDrains
      PROCEDURE,PASS   :: GetStrmTileDrains
      PROCEDURE,PASS   :: GetStrmRiparianETs
      PROCEDURE,PASS   :: GetStrmEvap
      PROCEDURE,PASS   :: GetStrmGainFromGW
      PROCEDURE,PASS   :: GetStrmGainFromLakes
      PROCEDURE,PASS   :: GetStrmNetBypassInflows
      PROCEDURE,PASS   :: GetStrmBypassInflows
      PROCEDURE,PASS   :: GetStrmRequiredDiversions_AtSomeDiversions
      PROCEDURE,PASS   :: GetStrmDiversionDataValues
      PROCEDURE,PASS   :: GetStrmActualDiversions_AtSomeDiversions
      PROCEDURE,PASS   :: GetStrmWSAs
      PROCEDURE,PASS   :: GetNLakes
      PROCEDURE,PASS   :: GetLakeIDs
      PROCEDURE,PASS   :: GetNElementsInLake
      PROCEDURE,PASS   :: GetElementsInLake
      PROCEDURE,PASS   :: GetAllLakeElements
      PROCEDURE,PASS   :: GetSubregionAgPumpingAverageDepthToGW
      PROCEDURE,PASS   :: GetZoneAgPumpingAverageDepthToGW
      PROCEDURE,PASS   :: GetNAgCrops
      PROCEDURE,PASS   :: GetLandUseAreasForTimePeriod
      PROCEDURE,PASS   :: GetSupplyPurpose
      PROCEDURE,PASS   :: GetSupplyRequirement
      PROCEDURE,PASS   :: GetSupplyShortAtOrigin_ForSomeSupplies
      PROCEDURE,PASS   :: GetMaxAndMinNetReturnFlowFrac
      PROCEDURE,PASS   :: GetTimeSpecs
      PROCEDURE,PASS   :: GetCurrentDateAndTime
      PROCEDURE,PASS   :: GetNHydrographTypes
      PROCEDURE,PASS   :: GetHydrographTypeList
      PROCEDURE,PASS   :: GetNHydrographs
      PROCEDURE,PASS   :: GetHydrographIDs
      PROCEDURE,PASS   :: GetHydrographCoordinates
      PROCEDURE,PASS   :: GetHydrograph
      PROCEDURE,PASS   :: GetNLocations
      PROCEDURE,PASS   :: GetLocationIDs
      PROCEDURE,PASS   :: GetFutureWaterDemand_ForDiversion
      PROCEDURE,NOPASS :: GetVersion
      PROCEDURE,PASS   :: SetStreamDiversionRead
      PROCEDURE,PASS   :: SetStreamFlow
      PROCEDURE,PASS   :: SetStreamInflow
      PROCEDURE,PASS   :: SetBypassFlows_AtABypass
      PROCEDURE,PASS   :: SetGWBCNodes
      PROCEDURE,PASS   :: SetGWBC
      PROCEDURE,PASS   :: SetSupplyAdjustmentTolerance
      PROCEDURE,PASS   :: SetSupplyAdjustmentMaxIters
      PROCEDURE,PASS   :: ReadTSData
      PROCEDURE,NOPASS :: PrintVersionNumbers
      PROCEDURE,PASS   :: SimulateAll
      PROCEDURE,PASS   :: SimulateOneTimeStep
      PROCEDURE,PASS   :: SimulateTransportOneTimeStep
      PROCEDURE,PASS   :: SimulateForAnInterval
      PROCEDURE,PASS   :: PrintResults
      PROCEDURE,PASS   :: PrintRestartData
      PROCEDURE,PASS   :: AdvanceTime
      PROCEDURE,PASS   :: AdvanceState
      PROCEDURE,PASS   :: IsStrmUpstreamNode
      PROCEDURE,PASS   :: IsFlowSimulated
      PROCEDURE,PASS   :: IsEndOfSimulation
      PROCEDURE,PASS   :: IsBoundaryNode
      PROCEDURE,PASS   :: ConvertTimeUnit
      PROCEDURE,PASS   :: ConvertStreamFlowsToHeads
      PROCEDURE,NOPASS :: DeleteModelInquiryDataFile
      PROCEDURE,PASS   :: RemoveGWBC
      PROCEDURE,PASS   :: AddBypass
      PROCEDURE,PASS   :: TurnSupplyAdjustOnOff
      PROCEDURE,PASS   :: RestorePumpingToReadValues
      PROCEDURE,PASS   :: ComputeFutureWaterDemands
      PROCEDURE,PASS   :: RHSFunction
      PROCEDURE,PASS   :: FEInterpolate
      GENERIC          :: New               => SetStaticComponent                                  , &
                                               SetStaticComponent_FromBinFile                      , &
                                               SetStaticComponent_AllDataSupplied                  , &
                                               SetAllComponents                                    , &
                                               SetAllComponents_WithoutBinFile                     , &
                                               SetAllComponents_WithoutBinFile_AllDataSupplied     
      GENERIC          :: Simulate          => SimulateAll                                         , &
                                               SimulateOneTimeStep                                 , &
                                               SimulateForAnInterval                              
  END TYPE ModelType
  
  
  ! -------------------------------------------------------------
  ! --- PRE-PROCESSOR RELATED DATA
  ! -------------------------------------------------------------
  INTEGER,PARAMETER :: nPP_InputFiles          = 6 , &
                       PP_BinaryOutputFileID   = 1 , &     !!!
                       PP_ElementConfigFileID  = 2 , &     !
                       PP_NodeFileID           = 3 , &     !
                       PP_StratigraphyFileID   = 4 , &     !File ID numbers as appeared in the Pre-Processor main control file
                       PP_StreamDataFileID     = 5 , &     !
                       PP_LakeDataFileID       = 6         !!!
  
  
  ! -------------------------------------------------------------
  ! --- SIMULATION RELATED DATA
  ! -------------------------------------------------------------
  INTEGER,PARAMETER :: nSIM_InputFiles              = 13 , &
                       SIM_BinaryInputFileID        = 1  , &     !!!!
                       SIM_GWDataFileID             = 2  , &     !
                       SIM_StrmDataFileID           = 3  , &     !
                       SIM_LakeDataFileID           = 4  , &     !File ID numbers as appeared in the main control file
                       SIM_RootZoneDataFileID       = 5  , &     !
                       SIM_SmallWatershedDataFileID = 6  , &     !
                       SIM_UnsatZoneDataFileID      = 7  , &     !
                       SIM_IrigFracDataFileID       = 8  , &     !
                       SIM_SuppAdjSpecFileID        = 9  , &     !
                       SIM_PrecipDataFileID         = 10 , &     !
                       SIM_ETDataFileID             = 11 , &     !
		               SIM_CropCoeffFileID          = 12 , &     !
                       SIM_TransManFILEID           = 13    !!!!
  ! -------------------------------------------------------------
  ! --- MISC. ENTITIES
  ! -------------------------------------------------------------
  INTEGER,PARAMETER                   :: ModNameLen = 15
  CHARACTER(LEN=ModNameLen),PARAMETER :: ModName    = 'Package_Model::'

  !Tag of the root zone moisture depths that follow the restart data (see PrintRestartData)
  CHARACTER(LEN=16),PARAMETER         :: cRestartMoistDepthsTag = 'RZ MOIST DEPTHS '
  
  !Footer at the end of the restart file: tag, format version and the model dimensions the
  !data were written for (see PrintRestartData); 16 characters and 8 default integers
  CHARACTER(LEN=16),PARAMETER         :: cRestartFooterTag      = 'IWFM RESTART END'
  INTEGER,PARAMETER                   :: iRestartFormatVersion  = 1             , &
                                         iRestartFooterNInt     = 8

CONTAINS


  ! -------------------------------------------------------------
  ! --- LOG INITIALIZATION SECTION TIME (performance instrumentation)
  ! -------------------------------------------------------------
  SUBROUTINE LogInitTime(Logger, cSection, iStart, iEnd)
    TYPE(MessageLoggerType),TARGET,INTENT(INOUT) :: Logger
    CHARACTER(LEN=*), INTENT(IN) :: cSection
    INTEGER, INTENT(IN)          :: iStart(8), iEnd(8)

    REAL(8) :: rStartSec, rEndSec, rElapsed
    CHARACTER(LEN=100) :: cMsg

    !Diagnostic-only — gated behind compile-time flag in MessageLogger.
    IF (.NOT. f_lLogPerfMarkers) RETURN

    rStartSec = iStart(5)*3600.0d0 + iStart(6)*60.0d0 + iStart(7) + iStart(8)/1000.0d0
    rEndSec   = iEnd(5)*3600.0d0   + iEnd(6)*60.0d0   + iEnd(7)   + iEnd(8)/1000.0d0
    rElapsed  = rEndSec - rStartSec
    IF (rElapsed < 0.0d0) rElapsed = rElapsed + 86400.0d0  ! Handle midnight rollover

    WRITE(cMsg, '(A,A,A,F8.3,A)') '  [PERF] ', TRIM(cSection), ': ', rElapsed, ' sec'
    CALL Logger%LogMessage(TRIM(cMsg), f_iInfo, '')
  END SUBROUTINE LogInitTime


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
  ! --- NEW MODEL (STATIC COMPONENT)
  ! -------------------------------------------------------------
  SUBROUTINE SetStaticComponent(Model,cPPFilename,lRoutedStreams,lPrintBinFile,iStat,lWSA_Opt)
    CLASS(ModelType),TARGET,INTENT(OUT) :: Model
    CHARACTER(LEN=*),INTENT(IN)  :: cPPFileName
    LOGICAL,INTENT(IN)           :: lRoutedStreams,lPrintBinFile
    INTEGER,INTENT(OUT)          :: iStat
    LOGICAL,OPTIONAL,INTENT(IN)  :: lWSA_Opt      !Water supply adjustments simulated (v4.2 streams with WSA); default no
    
    !Local variables
    CHARACTER(LEN=ModNameLen+18)           :: ThisProcedure = ModName // 'SetStaticComponent'
    CHARACTER                              :: ProjectTitles(3)*200,ProjectFileNames(nPP_InputFiles)*1000,UNITLTOU*10,UNITAROU*10
    INTEGER                                :: indx,KOUT,KDEB,FileID,NNodes,NLayers,NStrmNodes,NLakes
    REAL(8)                                :: FACTLTOU,FACTAROU
    LOGICAL                                :: lWSA 
    INTEGER,ALLOCATABLE                    :: iStrmNodeIDs(:),iLakeIDs(:)
    TYPE(ConnectivityListType),ALLOCATABLE :: StrmConnectivity(:)
    TYPE(GenericFileType)                  :: BinaryOutputFile
    INTEGER,PARAMETER                      :: RequiredFiles(3) = [PP_ElementConfigFileID , &
                                                                  PP_NodeFileID          , &
                                                                  PP_StratigraphyFileID  ]
    CHARACTER(LEN=45),PARAMETER            :: FileDescriptor(nPP_InputFiles) = ['Binary output             '  , &
                                                                                'Element configuration data'  , &
                                                                                'Node data                 '  , &
                                                                                'Stratigraphy data         '  , &
                                                                                'Stream data               '  , &
                                                                                'Lake data                 '  ]
    
    !Initialize
    iStat = 0

    CALL Model%Logger%UseLogFileOf(DefaultLogger)   !Write model messages into the program's log file (not a separate Message.log)
    CALL Model%Matrix%SetLogger(Model%Logger)       !The matrix reports solver errors through it
    !Pre-processor working directory
    CALL GetFileDirectory(cPPFileName,Model%cPPWorkingDirectory)
    
    !Read in the main control data
    CALL PP_ReadMainControlData(cPPFileName,Model%cPPWorkingDirectory,ProjectTitles,ProjectFileNames,KOUT,KDEB,FACTLTOU,UNITLTOU,FACTAROU,UNITAROU,iStat)
    IF (iStat .EQ. -1) RETURN
    
    !Check if all required files are supplied
    DO indx=1,SIZE(RequiredFiles)
        FileID = RequiredFiles(indx)
        IF (ProjectFileNames(FileID) .EQ. '') THEN
            CALL Model%Logger%SetLastMessage(TRIM(FileDescriptor(FileID))//' file is missing',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
    END DO

    !Set output flag
    IF (KDEB .EQ. PP_KDEB_PrintMessages) THEN
        CALL SetFlagToEchoProgress(f_iYesEchoProgress,iStat)
        IF (iStat .EQ. -1) RETURN
    END IF

    !Print out project titles and filenames
    IF (IsLogFileDefined()) CALL PrintProjectTitleAndFiles(Model%Logger,ProjectTitles,ProjectFileNames)
    
    !Set the application grid
    CALL Model%AppGrid%New(Model%Logger, ProjectFileNames(PP_NodeFileID) , ProjectFileNames(PP_ElementConfigFileID) , iStat)  ;  IF (iStat .EQ. -1) RETURN
    NNodes = Model%AppGrid%NNodes

    !Set the stratigraphy
    CALL Model%Stratigraphy%New(Model%Logger, NNodes , Model%AppGrid%AppNode%ID , ProjectFileNames(PP_StratigraphyFileID),iStat)  ;  IF (iStat .EQ. -1) RETURN  
    NLayers = Model%Stratigraphy%NLayers
   
    !Set the application streams
    lWSA = .FALSE.
    IF (PRESENT(lWSA_Opt)) lWSA = lWSA_Opt
    Model%StrmGWConnector%Logger => Model%Logger
    Model%StrmLakeConnector%Logger => Model%Logger
    CALL Model%AppStream%New(Model%Logger,ProjectFileNames(PP_StreamDataFileID),Model%AppGrid,Model%Stratigraphy,lRoutedStreams,lWSA,Model%StrmGWConnector,Model%StrmLakeConnector,iStat)
    IF (iStat .EQ. -1) RETURN
    NStrmNodes = Model%AppStream%GetNStrmNodes()
    ALLOCATE (iStrmNodeIDs(NStrmNodes))
    CALL Model%AppStream%GetStrmNodeIDs(iStrmNodeIDs)

    !Set the application lakes
    Model%LakeGWConnector%Logger => Model%Logger
    CALL Model%AppLake%New(ProjectFileNames(PP_LakeDataFileID),Model%Stratigraphy,Model%AppGrid,Model%StrmLakeConnector,Model%LakeGWConnector,iStat)
    IF (iStat .EQ. -1) RETURN
    NLakes = Model%AppLake%GetNLakes()
    ALLOCATE (iLakeIDs(NLakes))
    CALL Model%AppLake%GetLakeIDs(iLakeIDs)

    !Convert IDs used in stream-lake connection to indices
    IF (lRoutedStreams) THEN
        CALL Model%StrmLakeConnector%IDs_To_Indices(NLakes,NStrmNodes,iStrmNodeIDs,iLakeIDs,iStat)  ;  IF (iStat .EQ. -1) RETURN
        CALL Model%AppLake%DestinationIDs_To_Indices(iStrmNodeIDs,iStat)  ;  IF (iStat .EQ. -1) RETURN
        CALL Model%AppStream%DestinationIDs_To_Indices(iLakeIDs,iStat)  ;  IF (iStat .EQ. -1) RETURN
    END IF

    !Add model components and their connectivity to Matrix
    IF (lRoutedStreams) THEN
        CALL Model%AppStream%RegisterWithMatrix(Model%Matrix,iStat)
        IF (iStat .EQ. -1) RETURN
    END IF
    CALL Model%AppLake%RegisterWithMatrix(Model%Matrix,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL Model%AppGW%RegisterWithMatrix(Model%Logger,Model%AppGrid,Model%Stratigraphy,Model%Matrix,iStat)  ;  IF (iStat .EQ. -1) RETURN
    IF (lRoutedStreams) THEN
        CALL Model%AppStream%GetStrmConnectivity(StrmConnectivity)
        CALL Model%StrmGWConnector%RegisterWithMatrix(StrmConnectivity,Model%AppGrid,Model%Matrix,iStat)
        IF (iStat .EQ. -1) RETURN
    END IF
    IF (lRoutedStreams) CALL Model%StrmLakeConnector%RegisterWithMatrix(Model%Matrix)
    CALL Model%LakeGWConnector%RegisterWithMatrix(Model%AppGrid,Model%Matrix,iStat)  ;  IF (iStat .EQ. -1) RETURN
    
    !Write processed data to binary output file
    IF (lPrintBinFile) THEN
        IF (ProjectFileNames(PP_BinaryOutputFileID) .NE. '') THEN
            CALL BinaryOutputFile%New(FileName=ProjectFileNames(PP_BinaryOutputFileID),InputFile=.FALSE.,iStat=iStat)  ;  IF (iStat .EQ. -1) RETURN
            CALL PrintData_To_PPBinaryOutputFile(Model,BinaryOutputFile,iStat)  ;  IF (iStat .EQ. -1) RETURN
        END IF
    END IF

    !Write processed data to standard output file
    IF (IsLogFileDefined()) &
        CALL PrintData_To_PPStandardOutputFile(Model,KOUT,KDEB,FACTLTOU,UNITLTOU,FACTAROU,UNITAROU,iStat)
    
  END SUBROUTINE SetStaticComponent


  ! -------------------------------------------------------------
  ! --- NEW MODEL (STATIC COMPONENT) WITH ALL INFO SUPPLIED BY DUMMY ARGUMENTS
  ! -------------------------------------------------------------
  SUBROUTINE SetStaticComponent_AllDataSupplied(Model,cProjectTitles,cPP_FileNames,KOUT,KDEB,FACTLTOU,UNITLTOU,FACTAROU,UNITAROU,lRoutedStreams,lPrintBinFile,iStat)
    CLASS(ModelType),TARGET     :: Model
    CHARACTER(LEN=*),INTENT(IN) :: cProjectTitles(3),cPP_FileNames(nPP_InputFiles),UNITLTOU,UNITAROU
    INTEGER,INTENT(IN)          :: KOUT,KDEB
    REAL(8),INTENT(IN)          :: FACTLTOU,FACTAROU
    LOGICAL,INTENT(IN)          :: lRoutedStreams,lPrintBinFile
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+34)           :: ThisProcedure = ModName // 'SetStaticComponent_AllDataSupplied'
    INTEGER                                :: indx,FileID,NNodes,NLayers,NStrmNodes,NLakes
    LOGICAL                                :: lWSA
    INTEGER,ALLOCATABLE                    :: iStrmNodeIDs(:),iLakeIDs(:)
    TYPE(ConnectivityListType),ALLOCATABLE :: StrmConnectivity(:)
    TYPE(GenericFileType)                  :: BinaryOutputFile
    INTEGER,PARAMETER                      :: RequiredFiles(3) = [PP_ElementConfigFileID , &
                                                                  PP_NodeFileID          , &
                                                                  PP_StratigraphyFileID  ]
    CHARACTER(LEN=45),PARAMETER            :: FileDescriptor(nPP_InputFiles) = ['Binary output             '  , &
                                                                                'Element configuration data'  , &
                                                                                'Node data                 '  , &
                                                                                'Stratigraphy data         '  , &
                                                                                'Stream data               '  , &
                                                                                'Lake data                 '  ]
    
    !Initialize
    iStat = 0

    CALL Model%Logger%UseLogFileOf(DefaultLogger)   !Write model messages into the program's log file (not a separate Message.log)
    !Check if all required files are supplied
    DO indx=1,SIZE(RequiredFiles)
        FileID = RequiredFiles(indx)
        IF (cPP_FileNames(FileID) .EQ. '') THEN
            CALL Model%Logger%SetLastMessage(TRIM(FileDescriptor(FileID))//' file is missing',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
    END DO

    !Set output flag
    IF (KDEB .EQ. PP_KDEB_PrintMessages) THEN
        CALL SetFlagToEchoProgress(f_iYesEchoProgress,iStat)
        IF (iStat .EQ. -1) RETURN
    END IF

    !Print out project titles and filenames
    IF (IsLogFileDefined()) CALL PrintProjectTitleAndFiles(Model%Logger,cProjectTitles,cPP_FileNames)
    
    !Set the application grid
    CALL Model%AppGrid%New(Model%Logger, cPP_FileNames(PP_NodeFileID) , cPP_FileNames(PP_ElementConfigFileID) , iStat)  ;  IF (iStat .EQ. -1) RETURN
    NNodes = Model%AppGrid%NNodes

    !Set the stratigraphy
    CALL Model%Stratigraphy%New(Model%Logger, NNodes , Model%AppGrid%AppNode%ID , cPP_FileNames(PP_StratigraphyFileID),iStat)  ;  IF (iStat .EQ. -1) RETURN
    NLayers = Model%Stratigraphy%NLayers
   
    !Set the application streams
    lWSA = .FALSE.
    Model%StrmGWConnector%Logger => Model%Logger
    Model%StrmLakeConnector%Logger => Model%Logger
    CALL Model%AppStream%New(Model%Logger,cPP_FileNames(PP_StreamDataFileID),Model%AppGrid,Model%Stratigraphy,lRoutedStreams,lWSA,Model%StrmGWConnector,Model%StrmLakeConnector,iStat)
    IF (iStat .EQ. -1) RETURN
    NStrmNodes = Model%AppStream%GetNStrmNodes()
    ALLOCATE (iStrmNodeIDs(NStrmNodes))
    CALL Model%AppStream%GetStrmNodeIDs(iStrmNodeIDs)
   
    !Set the application lakes
    Model%LakeGWConnector%Logger => Model%Logger
    CALL Model%AppLake%New(cPP_FileNames(PP_LakeDataFileID),Model%Stratigraphy,Model%AppGrid,Model%StrmLakeConnector,Model%LakeGWConnector,iStat)
    IF (iStat .EQ. -1) RETURN
    NLakes = Model%AppLake%GetNLakes()
    ALLOCATE (iLakeIDs(NLakes))
    CALL Model%AppLake%GetLakeIDs(iLakeIDs)
    
    !Convert IDs used in stream-lake connectivity to indices
    IF (lRoutedStreams) THEN
        CALL Model%StrmLakeConnector%IDs_To_Indices(NLakes,NStrmNodes,iStrmNodeIDs,iLakeIDs,iStat)  ;  IF (iStat .EQ. -1) RETURN
        CALL Model%AppLake%DestinationIDs_To_Indices(iStrmNodeIDs,iStat)  ;  IF (iStat .EQ. -1) RETURN
        CALL Model%AppStream%DestinationIDs_To_Indices(iLakeIDs,iStat)  ;  IF (iStat .EQ. -1) RETURN
    END IF
  
    !Add model components and their connectivity to Matrix
    IF (lRoutedStreams) THEN
        CALL Model%AppStream%RegisterWithMatrix(Model%Matrix,iStat)
        IF (iStat .EQ. -1) RETURN
    END IF
    CALL Model%AppLake%RegisterWithMatrix(Model%Matrix,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL Model%AppGW%RegisterWithMatrix(Model%Logger,Model%AppGrid,Model%Stratigraphy,Model%Matrix,iStat)  ;  IF (iStat .EQ. -1) RETURN
    IF (lRoutedStreams) THEN
        CALL Model%AppStream%GetStrmConnectivity(StrmConnectivity)
        CALL Model%StrmGWConnector%RegisterWithMatrix(StrmConnectivity,Model%AppGrid,Model%Matrix,iStat)
        IF (iStat .EQ. -1) RETURN
    END IF
    IF (lRoutedStreams) CALL Model%StrmLakeConnector%RegisterWithMatrix(Model%Matrix)
    CALL Model%LakeGWConnector%RegisterWithMatrix(Model%AppGrid,Model%Matrix,iStat)  ;  IF (iStat .EQ. -1) RETURN
    
    !Write processed data to binary output file
    IF (lPrintBinFile) THEN
        IF (cPP_FileNames(PP_BinaryOutputFileID) .NE. '') THEN
            CALL BinaryOutputFile%New(FileName=cPP_FileNames(PP_BinaryOutputFileID),InputFile=.FALSE.,iStat=iStat)  ;  IF (iStat .EQ. -1) RETURN
            CALL PrintData_To_PPBinaryOutputFile(Model,BinaryOutputFile,iStat)  ;  IF (iStat .EQ. -1) RETURN
        END IF
    END IF

    !Write processed data to standard output file
    IF (IsLogFileDefined()) &
        CALL PrintData_To_PPStandardOutputFile(Model,KOUT,KDEB,FACTLTOU,UNITLTOU,FACTAROU,UNITAROU,iStat)
    
  END SUBROUTINE SetStaticComponent_AllDataSupplied


  ! -------------------------------------------------------------
  ! --- NEW MODEL (STATIC COMPONENT FROM PRE-PROCESSED BINARY FILE)
  ! -------------------------------------------------------------
  SUBROUTINE SetStaticComponent_FromBinFile(Model,BinaryFile,iStat)
    CLASS(ModelType),TARGET :: Model
    TYPE(GenericFileType) :: BinaryFile
    INTEGER,INTENT(OUT)   :: iStat
    
    !Local variables
    LOGICAL :: lWSA
    
    !Instantiate grid data 
    CALL Model%AppGrid%New(Model%Logger,BinaryFile,iStat)
    IF (iStat .EQ. -1) RETURN

    !Instantiate stratigraphy data
    CALL Model%Stratigraphy%New(Model%Logger,Model%AppGrid%NNodes,BinaryFile,iStat)  
    IF (iStat .EQ. -1) RETURN

    !Instantiate component connectors
    CALL Model%StrmLakeConnector%New(Model%Logger,BinaryFile,iStat)  ;  IF (iStat .EQ. -1) RETURN
    Model%StrmGWConnector%Logger => Model%Logger
    Model%StrmLakeConnector%Logger => Model%Logger
    CALL Model%StrmGWConnector%New(BinaryFile,iStat)    ;  IF (iStat .EQ. -1) RETURN
    CALL Model%LakeGWConnector%New(Model%Logger,BinaryFile,iStat)    ;  IF (iStat .EQ. -1) RETURN
  
    !Instantiate lakes
    CALL Model%AppLake%New(BinaryFile,iStat)
    IF (iStat .EQ. -1) RETURN
  
    !Instantiate streams 
    lWSA = .FALSE.
    CALL Model%AppStream%New(Model%Logger,BinaryFile,lWSA,iStat)
    IF (iStat .EQ. -1) RETURN
    


    !Matrix data
    CALL Model%Matrix%New(DefaultLogger,BinaryFile,iStat)

  END SUBROUTINE SetStaticComponent_FromBinFile
  
  
  ! -------------------------------------------------------------
  ! --- NEW MODEL (STATIC AND DYNAMIC COMPONENTS; STATIC PART FROM BINARY FILE)
  ! -------------------------------------------------------------
  SUBROUTINE SetAllComponents(Model,cProjectNameForDSS,cSimFileName,cWSAFileName,lForInquiry,iStat)
    CLASS(ModelType),TARGET,INTENT(OUT) :: Model
    CHARACTER(LEN=*),INTENT(IN)  :: cProjectNameForDSS,cSimFileName,cWSAFileName
    LOGICAL,INTENT(IN)           :: lForInquiry
    INTEGER,INTENT(OUT)          :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+16),PARAMETER           :: ThisProcedure = ModName // 'SetAllComponents'
    INTEGER                                          :: MSOLVE,MXITERSP,iAdjustFlag,CACHE,NNodes,NElements,iRestartModel, &
                                                        NFaces,NLayers,NLakes,NStrmNodes,ErrorCode,indxLake
    REAL(8)                                          :: RELAX,STOPCSP
    CHARACTER                                        :: ProjectTitles(3)*200,ProjectFileNames(nSIM_InputFiles)*1000,Text*70,cErrorMsg*300
    LOGICAL                                          :: lDiversions_Defined,lDeepPerc_Defined,lWSA
    INTEGER,ALLOCATABLE                              :: LakeElems(:),iStrmNodeIDs(:),iLakeIDs(:),iHydLocationTypeList(:),iHydCompList(:), &
                                                        iBudgetTypeList(:),iBudgetCompList(:),iBudgetLocationTypeList(:),iZBudgetTypeList(:)
    CHARACTER(LEN=f_iFilePathLen),ALLOCATABLE        :: cHydFiles(:),cBudgetFiles(:),cZBudgetFiles(:)
    CHARACTER(LEN=f_iDataDescriptionLen),ALLOCATABLE :: cHydTypeList(:),cBudgetList(:),cZBudgetList(:)
    CHARACTER(:),ALLOCATABLE                         :: cZBudRawFileName
    TYPE(GenericFileType)                            :: PPBinaryFile
    COMPLEX,ALLOCATABLE                              :: StrmConnectivity(:)
    ! Performance instrumentation
    INTEGER :: iTimerValues(8), iTimerStart(8)
    REAL(8) :: rSectionSec
    TYPE(FlowDestinationType),ALLOCATABLE            :: SupplyDest(:)
    
    !Initialize
    iStat = 0

    CALL Model%Logger%UseLogFileOf(DefaultLogger)   !Write model messages into the program's log file (not a separate Message.log)
    !Are WSAs simulated
    IF (LEN_TRIM(cWSAFileName) .EQ. 0) THEN
        lWSA = .FALSE.
    ELSE
        lWSA = .TRUE.
    END IF
    
    !Set the flag to check if this is for model inquiry or not
    Model%lIsForInquiry = lForInquiry
    
    !Simulation working directory
    CALL GetFileDirectory(cSimFileName,Model%cSIMWorkingDirectory)
    
    !Read simulation control data
    CALL SIM_ReadMainControlData(Model,cSimFileName,ProjectTitles,ProjectFileNames,MSOLVE,MXITERSP,RELAX,STOPCSP,iAdjustFlag,CACHE,iRestartModel,iStat)
    IF (iStat .EQ. -1) RETURN
    
    !Open binary file generated by Pre-processor
    CALL PPBinaryFile%New(FileName=ProjectFileNames(SIM_BinaryInputFileID),InputFile=.TRUE.,IsTSFile=.FALSE.,Descriptor='pre-processor binary data',iStat=iStat)
    IF (iStat .EQ. -1) RETURN

    !If the model is instantiated for inquiry, check if it can be instantiated from a previously generated data file
    IF (lForInquiry) THEN
        IF (Model%Model_ForInquiry%IsInstantiableFromFile(Model%cSIMWorkingDirectory)) THEN
            CALL Model%Model_ForInquiry%New(DefaultLogger,Model%cSIMWorkingDirectory,Model%cGWMainInputFileName,Model%cStrmSIMMainInputFileName,Model%cRootZoneMainInputFileName,Model%TimeStep,Model%NTIME,iStat)
            IF (iStat .EQ. -1) THEN
                CALL Model%Model_ForInquiry%Kill()
                RETURN
            ELSE
                Model%lModel_ForInquiry_Defined = .TRUE.
            END IF
            !Instantiate static component from binary file
            CALL Model%SetStaticComponent_FromBinFile(PPBinaryFile,iStat)  
            IF (iStat .NE. 0) RETURN
            
            !Stream data the simulation input files give
            CALL SetStreamData_ForInquiryFromFile(Model,iStat)
            IF (iStat .NE. 0) RETURN
            
            !Set the global variable that stores the simulation time step length for unit conversions
            CALL SetSimulationTimeStep(Model%TimeStep%DELTAT_InMinutes)
   
            !Return
            RETURN
        END IF
    END IF
    
    !Output option
    IF (Model%KDEB .EQ. Sim_KDEB_PrintMessages) THEN
        CALL SetFlagToEchoProgress(f_iYesEchoProgress,iStat)
        IF (iStat .EQ. -1) RETURN
    END IF
    
    !Cache size
    CALL SetCacheLimit(CACHE)
    
    !Set the global variable that stores the simulation time step length for unit conversions
    CALL SetSimulationTimeStep(Model%TimeStep%DELTAT_InMinutes)
   
    !Print out the simulation control information
    IF (IsLogFileDefined()) THEN
        CALL PrintProjectTitleAndFiles(Model%Logger,ProjectTitles,ProjectFileNames)

        !Print out the supply adjustment option
        SELECT CASE (MOD(iAdjustFlag,f_iAdjustHoldDiver))
            CASE (f_iAdjustNone)
                Text = 'NOTE: NEITHER SURFACE WATER DIVERSION NOR PUMPING WERE ADJUSTED.'      
            CASE (f_iAdjustDiver)
                Text = 'NOTE: SURFACE WATER DIVERSION WAS ADJUSTED, PUMPING WAS NOT ADJUSTED.'      
            CASE (f_iAdjustPump)
                Text = 'NOTE: SURFACE WATER DIVERSION WAS NOT ADJUSTED, PUMPING WAS ADJUSTED.'      
            CASE (f_iAdjustPumpDiver)
                Text = 'NOTE: BOTH SURFACE WATER DIVERSION AND PUMPING WERE ADJUSTED.'
        END SELECT
        CALL Model%Logger%LogMessage(f_cLineFeed//Text,f_iMessage,'',f_iFILE)
        IF (iAdjustFlag .GE. f_iAdjustHoldDiver) CALL Model%Logger%LogMessage('NOTE: DIVERSIONS SHORT OF STREAM FLOW WERE HELD AT THEIR DELIVERIES WHILE PUMPING WAS ADJUSTED.',f_iMessage,'',f_iFILE)
    END IF


    !Set logger for components
    CALL Model%SupplyAdjust%SetLogger(DefaultLogger)
    CALL Model%IrigFracFile%SetLogger(DefaultLogger)
    CALL Model%GWZBudget%SetLogger(DefaultLogger)


    !Solution scheme control data
    CALL Model%Matrix%SetLogger(Model%Logger)   !Before SetSolver, which reports bad solver settings through it
    CALL Model%Matrix%SetSolver(MSOLVE,0.01d0*Model%Convergence%Tolerance,Model%Convergence%IterMax,RELAX,iStat)  ;  iF (iStat .EQ. -1) RETURN
    CALL Model%SupplyAdjust%SetMaxPumpAdjustIter(MXITERSP,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL Model%SupplyAdjust%SetTolerance(STOPCSP,iStat)  ;  IF (iStat .EQ. -1) RETURN
    
    !Set the supply adjustment flag
    CALL Model%SupplyAdjust%SetAdjustFlag(iAdjustFlag,iStat)
    IF (iStat .EQ. -1) RETURN
    
    !Grid data
    CALL DATE_AND_TIME(VALUES=iTimerStart)
    CALL Model%AppGrid%New(Model%Logger,PPBinaryFile,iStat)  ;  IF (iStat .EQ. -1) RETURN
    NNodes    = Model%AppGrid%NNodes
    NElements = Model%AppGrid%NElements
    NFaces    = Model%AppGrid%NFaces

    !Stratigraphy data
    CALL Model%Stratigraphy%New(Model%Logger,NNodes,PPBinaryFile,iStat)  ;  IF (iStat .EQ. -1) RETURN
    NLayers = Model%Stratigraphy%NLayers
    CALL DATE_AND_TIME(VALUES=iTimerValues)
    CALL LogInitTime(Model%Logger, 'Grid+Stratigraphy', iTimerStart, iTimerValues)

    !Transport 
    CALL Model%Transport%New(lForInquiry,ProjectFileNames(SIM_TransManFILEID),Model%cSIMWorkingDirectory, Model%AppGrid,Model%Stratigraphy,Model%TimeStep,iStat)
    IF (iStat .EQ. -1) RETURN
    Model%lTransport_Defined = Model%Transport%IsTransportDefined()
    IF (Model%lTransport_Defined) THEN
        Model%lFlow_Simulated = Model%Transport%IsFlowSimulated()
        IF (.NOT. Model%lFlow_Simulated) RETURN
    ELSE
        Model%lFlow_Simulated = .TRUE.
    END IF

    !Component connectors
    CALL DATE_AND_TIME(VALUES=iTimerStart)
    CALL Model%StrmLakeConnector%New(Model%Logger,PPBinaryFile,iStat)  ;  IF (iStat .EQ. -1) RETURN
    Model%StrmGWConnector%Logger => Model%Logger
    Model%StrmLakeConnector%Logger => Model%Logger
    CALL Model%StrmGWConnector%New(PPBinaryFile,iStat)    ;  IF (iStat .EQ. -1) RETURN
    CALL Model%LakeGWConnector%New(Model%Logger,PPBinaryFile,iStat)    ;  IF (iStat .EQ. -1) RETURN
    CALL DATE_AND_TIME(VALUES=iTimerValues)
    CALL LogInitTime(Model%Logger, 'Component connectors', iTimerStart, iTimerValues)

    !Precipitation data
    CALL DATE_AND_TIME(VALUES=iTimerStart)
    CALL Model%PrecipData%New(Model%Logger,ProjectFileNames(SIM_PrecipDataFileID),Model%cSIMWorkingDirectory,'precipitation',Model%TimeStep,iStat)
    IF (iStat .EQ. -1) RETURN

    !ET data
    CALL Model%ETData%New(Model%Logger,ProjectFileNames(SIM_ETDataFileID),Model%cSIMWorkingDirectory,'ET',Model%TimeStep,iStat,ProjectFileNames(SIM_CropCoeffFileID))
    IF (iStat .EQ. -1) RETURN
    CALL DATE_AND_TIME(VALUES=iTimerValues)
    CALL LogInitTime(Model%Logger, 'Precip+ET data', iTimerStart, iTimerValues)

    !Lakes
    !Make sure lake component is defined, if it is defined in Preprocessor
    IF (Model%LakeGWConnector%IsDefined()) THEN
        IF (LEN_TRIM(ProjectFileNames(SIM_LakeDataFileID)) .EQ. 0) THEN
            CALL Model%Logger%SetLastMessage('Lake component data files must be defined when they are defined in Pre-processor!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
    END IF
    CALL DATE_AND_TIME(VALUES=iTimerStart)
    Model%LakeGWConnector%Logger => Model%Logger
    CALL Model%AppLake%New(lForInquiry,ProjectFileNames(SIM_LakeDataFileID),Model%cSIMWorkingDirectory,Model%TimeStep,Model%NTIME,Model%AppGrid,PPBinaryFile,Model%LakeGWConnector,Model%PrecipData,Model%ETData,iStat)
    IF (iStat .EQ. -1) RETURN
    CALL DATE_AND_TIME(VALUES=iTimerValues)
    CALL LogInitTime(Model%Logger, 'AppLake', iTimerStart, iTimerValues)
    NLakes = Model%AppLake%GetNLakes()
    ALLOCATE (Model%LakeRunoff(NLakes) , Model%LakeReturnFlow(NLakes) , Model%LakePondDrain(NLakes) , iLakeIDs(NLakes) , STAT=ErrorCode , ERRMSG=cErrorMsg)
    IF (ErrorCode .NE. 0) THEN
        CALL Model%Logger%SetLastMessage('Error allocating memory for lake related data!'//f_cLineFeed//TRIM(cErrorMsg),f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    CALL Model%AppLake%GetLakeIDs(iLakeIDs)
    Model%LakeRunoff     = 0.0
    Model%LakeReturnFlow = 0.0
    Model%LakePondDrain  = 0.0

    !Streams
    CALL DATE_AND_TIME(VALUES=iTimerStart)
    !Make sure stream component is defined if it is defined in Preprocessor
    IF (Model%StrmGWConnector%IsDefined()) THEN
        IF (LEN_TRIM(ProjectFileNames(SIM_StrmDataFileID)) .EQ. 0) THEN
            CALL Model%Logger%SetLastMessage('Stream component data files must be defined when they are defined in Pre-processor!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
    END IF
    Model%StrmGWConnector%Logger => Model%Logger
    Model%StrmLakeConnector%Logger => Model%Logger
    CALL Model%AppStream%New(Model%Logger,lForInquiry,lWSA,ProjectFileNames(SIM_StrmDataFileID),Model%cSIMWorkingDirectory,Model%TimeStep,Model%NTIME,iLakeIDs,Model%AppGrid,Model%Stratigraphy,Model%ETData,PPBinaryFile,Model%StrmLakeConnector,Model%StrmGWConnector,iStat)
    IF (iStat .EQ. -1) RETURN
    NStrmNodes          = Model%AppStream%GetNStrmNodes()
    lDiversions_Defined = Model%AppStream%IsDiversionsDefined()
    ALLOCATE (Model%QTRIB(NStrmNodes)       , &
              Model%QRPONDDRAIN(NStrmNodes) , &
              Model%QRTRN(NStrmNodes)       , &
              Model%QROFF(NStrmNodes)       , &
              Model%QTDRAIN(NStrmNodes)     , &
              Model%QRVET(NStrmNodes)       , &
              Model%QRVETFRAC(NStrmNodes)   , &
              iStrmNodeIDs(NStrmNodes)      , &
              STAT=ErrorCode                , &
              ERRMSG=cErrorMsg              )
    IF (ErrorCode .NE. 0) THEN
        CALL Model%Logger%SetLastMessage('Error allocating memory for stream related data!'//f_cLineFeed//TRIM(cErrorMsg),f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    CALL Model%AppStream%GetStrmNodeIDs(iStrmNodeIDs)
    Model%cStrmSimMainInputFileName = TRIM(ProjectFileNames(SIM_StrmDataFileID))
    Model%QTRIB                     = 0.0
    Model%QROFF                     = 0.0
    Model%QRTRN                     = 0.0
    Model%QRPONDDRAIN               = 0.0
    Model%QTDRAIN                   = 0.0
    Model%QRVET                     = 0.0
    Model%QRVETFRAC                 = 0.0
    
    CALL DATE_AND_TIME(VALUES=iTimerValues)
    CALL LogInitTime(Model%Logger, 'AppStream', iTimerStart, iTimerValues)

    !Matrix (skip in inquiry mode — solver not needed for queries)
    CALL DATE_AND_TIME(VALUES=iTimerStart)
    IF (.NOT. lForInquiry) THEN
      CALL Model%Matrix%New(DefaultLogger,PPBinaryFile,iStat)
      IF (iStat .EQ. -1) RETURN
    END IF

    !Groundwater
    CALL Model%AppStream%GetStrmConnectivityInGWNodes(Model%StrmGWConnector,StrmConnectivity)
    CALL Model%AppGW%New(Model%Logger,lForInquiry,ProjectFileNames(SIM_GWDataFileID),Model%cSIMWorkingDirectory,Model%AppGrid,Model%Stratigraphy,StrmConnectivity,iStrmNodeIDs,Model%StrmGWConnector,iLakeIDs,Model%LakeGWConnector,Model%TimeStep,Model%NTIME,iStat)
    IF (iStat .EQ. -1) RETURN
    ALLOCATE (Model%QERELS(NElements) , Model%QPERC(NElements) , Model%QDEEPPERC(NElements) , Model%DepthToGW(NElements) , Model%SyElem(NElements) , Model%GWToRZFlows(NElements) , Model%NetElemSource(NElements) , Model%FaceFlows(NFaces,NLayers) , Model%GWHeads(NNodes,NLayers))
    Model%QERELS      = 0.0
    Model%QPERC       = 0.0
    Model%QDEEPPERC   = 0.0
    Model%GWToRZFlows = 0.0
    Model%FaceFlows   = 0.0
    CALL Model%AppGW%GetElementDepthToGW(Model%AppGrid,Model%Stratigraphy,.TRUE.,Model%DepthToGW)
    CALL Model%AppGW%GetElementSy(Model%AppGrid,Model%Stratigraphy,iLayer=1,Sy=Model%SyElem)
    Model%cGWMainInputFileName = TRIM(ProjectFileNames(SIM_GWDataFileID))
    CALL DATE_AND_TIME(VALUES=iTimerValues)
    CALL LogInitTime(Model%Logger, 'Matrix+AppGW', iTimerStart, iTimerValues)

    !Unsaturated zone
    CALL DATE_AND_TIME(VALUES=iTimerStart)
    CALL Model%AppUnsatZone%New(Model%Logger,lForInquiry,ProjectFileNames(SIM_UnsatZoneDataFileID),Model%cSIMWorkingDirectory,Model%AppGrid,Model%Stratigraphy,Model%TimeStep,Model%NTIME,Model%DepthToGW,iStat)
    IF (iStat .EQ. -1) RETURN
    Model%lAppUnsatZone_Defined = Model%AppUnsatZone%IsDefined()

    !Small watersheds
    CALL Model%AppSWShed%New(Model%Logger,lForInquiry,ProjectFileNames(SIM_SmallWatershedDataFileID),ProjectFileNames(SIM_CropCoeffFileID),Model%cSIMWorkingDirectory,Model%TimeStep,Model%NTIME,NStrmNodes,iStrmNodeIDs,Model%AppGrid,Model%Stratigraphy,Model%PrecipData,Model%ETData,iStat)
    IF (iStat .EQ. -1) RETURN

    !Root zone component (must be instantiated after gw and streams)
    IF (ProjectFileNames(SIM_RootZoneDataFileID) .NE. '') THEN
        CALL Model%RootZone%New(Model%Logger,lForInquiry,cProjectNameForDSS,ProjectFileNames(SIM_RootZoneDataFileID),ProjectFileNames(SIM_CropCoeffFileID),Model%cSIMWorkingDirectory,Model%AppGrid,Model%TimeStep,Model%NTIME,Model%ETData,Model%PrecipData,iStat,iStrmNodeIDs=iStrmNodeIDs,iLakeIDs=iLakeIDs)
        IF (iStat .EQ. -1) RETURN

        !Define the lake elements
        DO indxLake=1,NLakes
            CALL Model%AppLake%GetLakeElements(indxLake,LakeElems)
            CALL Model%RootZone%SetLakeElemFlag(LakeElems)
        END DO
    
        !Demand calculation location (element or subregion)
        Model%iDemandCalcLocation = Model%RootZone%GetDemandCalcLocation()
        
        !Store root zone main file name
        Model%cRootZoneMainInputFileName = TRIM(ProjectFileNames(SIM_RootZoneDataFileID))
      
    END IF
    Model%lRootZone_Defined = Model%RootZone%IsDefined()
    CALL DATE_AND_TIME(VALUES=iTimerValues)
    CALL LogInitTime(Model%Logger, 'UnsatZone+SWShed+RootZone', iTimerStart, iTimerValues)

    !Compile destination-supply connectors
    CALL DATE_AND_TIME(VALUES=iTimerStart)
    CALL Model%AppStream%GetDiversionDestination(SupplyDest)            ;  CALL Model%DiverDestinationConnector%New(Model%Logger,'Diversion',Model%iDemandCalcLocation,SupplyDest,Model%AppGrid,iStat)           ;  IF (iStat .EQ. -1) RETURN
    CALL Model%AppGW%GetPumpDestination(f_iSupply_Well,SupplyDest)      ;  CALL Model%WellDestinationConnector%New(Model%Logger,'Well',Model%iDemandCalcLocation,SupplyDest,Model%AppGrid,iStat)                 ;  IF (iStat .EQ. -1) RETURN
    CALL Model%AppGW%GetPumpDestination(f_iSupply_ElemPump,SupplyDest)  ;  CALL Model%ElemPumpDestinationConnector%New(Model%Logger,'Element pumping',Model%iDemandCalcLocation,SupplyDest,Model%AppGrid,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL DATE_AND_TIME(VALUES=iTimerValues)
    CALL LogInitTime(Model%Logger, 'Supply destination connectors', iTimerStart, iTimerValues)

    !Irrigation fractions data file
    CALL DATE_AND_TIME(VALUES=iTimerStart)
    CALL Model%IrigFracFile%New(ProjectFileNames(SIM_IrigFracDataFileID),Model%cSIMWorkingDirectory,Model%TimeStep,iStat)
    IF (iStat .EQ. -1) RETURN
    CALL DATE_AND_TIME(VALUES=iTimerValues)
    CALL LogInitTime(Model%Logger, 'IrigFrac + SupplyAdjust setup', iTimerStart, iTimerValues)
    
    !Automatic supply adjustment related data
    IF (.NOT. Model%lRootZone_Defined) THEN
        CALL Model%SupplyAdjust%SetAdjustFlag(f_iAdjustNone,iStat)
        IF (iStat .EQ. -1) RETURN
    ELSE
        IF (Model%AppGW%IsPumpingDefined()  .OR.  lDiversions_Defined) THEN
            CALL Model%SupplyAdjust%New(ProjectFileNames(SIM_SuppAdjSpecFileID),Model%cSIMWorkingDirectory,Model%RootZone%GetNDemandLocations(),Model%TimeStep,iStat)
            IF (iStat .EQ. -1) RETURN
        END IF
    END IF
    !Make sure the irrigation fraction and supply adjustment columns of pumping are in their files
    IF (Model%AppGW%IsPumpingDefined()) THEN
        CALL Model%AppGW%CheckSupplyColumns(MERGE(Model%IrigFracFile%GetNDataColumns(),-1,Model%IrigFracFile%GetNDataColumns().GT.0) , &
                                            MERGE(Model%SupplyAdjust%GetNColumns(),-1,Model%lRootZone_Defined)                     , &
                                            iStat)
        IF (iStat .EQ. -1) RETURN
    END IF
    Model%lDiversionAdjusted = Model%SupplyAdjust%IsDiversionAdjusted()
    Model%lPumpingAdjusted   = Model%SupplyAdjust%IsPumpingAdjusted()
    
    !GW ZBudget object
    CALL DATE_AND_TIME(VALUES=iTimerStart)
    cZBudRawFileName  = Model%AppGW%GetZBudgetRawFileName()
    lDeepPerc_Defined = Model%lRootZone_Defined .OR. Model%lAppUnsatZone_Defined
    CALL Model%GWZBudget%New(DefaultLogger                        , &
                             lForInquiry                         , &
                             cZBudRawFileName                    , &
                             Model%AppGrid                       , &
                             Model%Stratigraphy                  , &
                             Model%AppGW                         , &
                             Model%AppStream                     , &
                             Model%AppLake                       , &
                             Model%AppSWShed                     , &
                             Model%StrmGWConnector               , &
                             Model%TimeStep                      , &
                             Model%NTIME                         , &
                             lDeepPerc_Defined                   , &
                             Model%lRootZone_Defined             , &
                             Model%lTransport_Defined , &
                             iStat                               )
    IF (iStat .EQ. -1) RETURN
    CALL DATE_AND_TIME(VALUES=iTimerValues)
    CALL LogInitTime(Model%Logger, 'GWZBudget', iTimerStart, iTimerValues)

    !Check consistency between model components
    CALL DATE_AND_TIME(VALUES=iTimerStart)
    CALL CheckModelConsistency(Model,iStat)
    IF (iStat .EQ. -1) RETURN
    CALL DATE_AND_TIME(VALUES=iTimerValues)
    CALL LogInitTime(Model%Logger, 'CheckModelConsistency', iTimerStart, iTimerValues)
    
    !Convert time unit to a consistent unit
    CALL ConvertTimeUnit(Model)
    
    !Close binary file
    CALL PPBinaryFile%Kill()
    
    !If the model is being restarted, either from previous run or beginning using available restart data
    IF (iRestartModel .NE. f_iNoRestart) THEN
        IF (iRestartModel .EQ. f_iRestart) THEN
            CALL ReadRestartData(Model,.TRUE.,iStat)   !When model will be retsarted from the point that it stopped last, convert moisture contents to depths
        ELSE
            CALL ReadRestartData(Model,.FALSE.,iStat)  !When model will be started from BDT but with initial conditions from the Restart file, keep moisture content as content (they will be converted to depth when root depths are read in later)
        END IF
        IF (iStat .NE. 0) RETURN
        CALL Model%AppGW%ReprintInitialValues(Model%AppGrid,Model%Stratigraphy,ProjectFileNames(SIM_GWDataFileID),StrmConnectivity,Model%TimeStep,Model%NTIME,iStat)  
        IF (iStat .NE. 0) RETURN
        CALL Model%AdvanceState()
    END IF
    
    !If the model is instantiated for inquiry, print the model data to instantiate it faster next time
    IF (lForInquiry) THEN
        CALL DATE_AND_TIME(VALUES=iTimerStart)
        CALL Model%GetHydrographTypeList(cHydTypeList,iHydLocationTypeList,iHydCompList,cHydFiles)
        CALL Model%GetBudget_List(cBudgetList,iBudgetTypeList,iBudgetCompList,iBudgetLocationTypeList,cBudgetFiles)
        CALL Model%GetZBudget_List(cZBudgetList,iZBudgetTypeList,cZBudgetFiles)
        CALL Model%Model_ForInquiry%PrintModelData(Model%cSIMWorkingDirectory      , &
                                                   Model%cGWMainInputFileName      , &
                                                   Model%cStrmSimMainInputFileName , &
                                                   Model%cRootZoneMainInputFileName, &
                                                   Model%AppGW                     , &
                                                   Model%AppUnsatZone              , &
                                                   Model%AppStream                 , &
                                                   Model%AppLake                   , &
                                                   Model%AppSWShed                 , &
                                                   Model%DiverDestinationConnector , &
                                                   Model%WellDestinationConnector  , &
                                                   Model%TimeStep                  , &
                                                   Model%NTIME                     , &
                                                   cHydTypeList                    , &
                                                   cHydFiles                       , &
                                                   iHydLocationTypeList            , &
                                                   iHydCompList                    , &
                                                   cBudgetList                     , &
                                                   cBudgetFiles                    , &
                                                   iBudgetTypeList                 , &
                                                   iBudgetCompList                 , &
                                                   iBudgetLocationTypeList         , &
                                                   cZBudgetList                    , &
                                                   cZBudgetFiles                   , &
                                                   iZBudgetTypeList                , &
                                                   iStat                           )
        IF (iStat .EQ. -1) CALL Model%Model_ForInquiry%Kill()
        CALL DATE_AND_TIME(VALUES=iTimerValues)
        CALL LogInitTime(Model%Logger, 'Inquiry cache write (PrintModelData)', iTimerStart, iTimerValues)
    END IF

    !Initialize WSA
    IF (lWSA)  &
        CALL Model%WSA%New(Model%Logger,cWSAFileName,Model%cSIMWorkingDirectory,Model%TimeStep,Model%AppGrid,Model%AppStream,iStat)

    !Clear memory
    DEALLOCATE (StrmConnectivity , LakeElems , SupplyDest , cZBudRawFileName , STAT=ErrorCode)

  END SUBROUTINE SetAllComponents


  ! -------------------------------------------------------------
  ! --- NEW MODEL (STATIC AND DYNAMIC COMPONENTS)
  ! -------------------------------------------------------------
  SUBROUTINE SetAllComponents_WithoutBinFile(Model,cProjectNameForDSS,cPPFileName,cSIMFileName,cWSAFileName,lRoutedStreams,lForInquiry,iStat)
    CLASS(ModelType),TARGET,INTENT(OUT) :: Model
    CHARACTER(LEN=*),INTENT(IN)  :: cProjectNameForDSS,cPPFileName,cSIMFileName,cWSAFileName
    LOGICAL,INTENT(IN)           :: lRoutedStreams,lForInquiry
    INTEGER,INTENT(OUT)          :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+32),PARAMETER           :: ThisProcedure = ModName // 'SetAllComponents_WithoutBinFile'
    INTEGER                                          :: MSOLVE,MXITERSP,iAdjustFlag,CACHE,NNodes,NElements,iRestartModel, &
                                                        NFaces,NLayers,NLakes,NStrmNodes,ErrorCode,indxLake,KOUT,KDEB
    REAL(8)                                          :: RELAX,STOPCSP,FACTAROU,FACTLTOU
    CHARACTER                                        :: ProjectTitles(3)*200,ProjectFileNames(nSIM_InputFiles)*1000,Text*70,cErrorMsg*300, &
                                                        PP_ProjectFileNames(nPP_InputFiles)*1000,UNITLTOU*10,UNITAROU*10
    LOGICAL                                          :: lDiversions_Defined,lNetDeepPerc_Defined,lWSA
    INTEGER,ALLOCATABLE                              :: LakeElems(:),iStrmNodeIDs(:),iLakeIDs(:),iHydLocationTypeList(:),iHydCompList(:), &
                                                        iBudgetTypeList(:),iBudgetCompList(:),iBudgetLocationTypeList(:),iZBudgetTypeList(:)
    CHARACTER(LEN=f_iFilePathLen),ALLOCATABLE        :: cHydFiles(:),cBudgetFiles(:),cZBudgetFiles(:)
    CHARACTER(LEN=f_iDataDescriptionLen),ALLOCATABLE :: cHydTypeList(:),cBudgetList(:),cZBudgetList(:)
    CHARACTER(:),ALLOCATABLE                         :: cZBudRawFileName,cPPWorkingDirectory
    COMPLEX,ALLOCATABLE                              :: StrmConnectivity(:)
    TYPE(FlowDestinationType),ALLOCATABLE            :: SupplyDest(:)

    !Initialize
    iStat = 0

    CALL Model%Logger%UseLogFileOf(DefaultLogger)   !Write model messages into the program's log file (not a separate Message.log)
    !Set the flag to check if this is for model inquiry or not
    Model%lIsForInquiry = lForInquiry

    !Directory for the Pre-processor main file
    CALL GetFileDirectory(cPPFileName,cPPWorkingDirectory)
    
    !First check if Pre-processor binary file has already been created; if so there is no need to re-process the data
    CALL PP_ReadMainControlData(cPPFileName,cPPWorkingDirectory,ProjectTitles,PP_ProjectFileNames,KOUT,KDEB,FACTLTOU,UNITLTOU,FACTAROU,UNITAROU,iStat)
    IF (iStat .EQ. -1) RETURN
    IF (DoesFileExist(PP_ProjectFileNames(PP_BinaryOutputFileID))) THEN
        CALL SetAllComponents(Model,cProjectNameForDSS,cSimFileName,cWSAFileName,lForInquiry,iStat)
        RETURN
    END IF
    
    !Set the static component without creating the binary file (v4.2 streams with WSA if a WSA file is given)
    lWSA = LEN_TRIM(cWSAFileName) .GT. 0
    CALL SetStaticComponent(Model,cPPFileName,lRoutedStreams,lPrintBinFile=.FALSE.,iStat=iStat,lWSA_Opt=lWSA)
    IF (iStat .EQ. -1) RETURN
    
    !SetStaticComponent's INTENT(OUT) reset the model, including the inquiry flag set above
    Model%lIsForInquiry = lForInquiry
    
    !Simulation working directory (Pre-processor working directory is established in the call above to set the static component)
    CALL GetFileDirectory(cSIMFileName,Model%cSIMWorkingDirectory)
    
    !If the model is instantiated for inquiry, check if it can be instantiated from a previously generated data file
    IF (lForInquiry) THEN
        IF (Model%Model_ForInquiry%IsInstantiableFromFile(Model%cSIMWorkingDirectory)) THEN
            CALL Model%Model_ForInquiry%New(DefaultLogger,Model%cSIMWorkingDirectory,Model%cGWMainInputFileName,Model%cStrmSIMMainInputFileName,Model%cRootZoneMainInputFileName,Model%TimeStep,Model%NTIME,iStat)
            IF (iStat .EQ. -1) THEN
                CALL Model%Model_ForInquiry%Kill()
                RETURN
            ELSE
                Model%lModel_ForInquiry_Defined = .TRUE.
            END IF
            
            !Stream data the simulation input files give
            CALL SetStreamData_ForInquiryFromFile(Model,iStat)
            RETURN
        END IF
    END IF
    
    !Flatten matrix and allocate relevant arrays
    CALL Model%Matrix%FlattenConnectivity(iStat)
    IF (iStat .EQ. -1) RETURN
    
    !Read simulation control data
    CALL SIM_ReadMainControlData(Model,cSIMFileName,ProjectTitles,ProjectFileNames,MSOLVE,MXITERSP,RELAX,STOPCSP,iAdjustFlag,CACHE,iRestartModel,iStat)
    IF (iStat .EQ. -1) RETURN
    
    !Output option
    IF (Model%KDEB .EQ. Sim_KDEB_PrintMessages) THEN
        CALL SetFlagToEchoProgress(f_iYesEchoProgress,iStat)
    ELSE
        CALL SetFlagToEchoProgress(f_iNoEchoProgress,iStat)
    END IF
    IF (iStat .EQ. -1) RETURN

    !Cache size
    CALL SetCacheLimit(CACHE)
    
    !Set the global variable that stores the simulation time step length for unit conversions
    CALL SetSimulationTimeStep(Model%TimeStep%DELTAT_InMinutes)
   
    !Print out the simulation control information
    IF (IsLogFileDefined()) THEN
        CALL PrintProjectTitleAndFiles(Model%Logger,ProjectTitles,ProjectFileNames)

        !Print out the supply adjustment option
        SELECT CASE (MOD(iAdjustFlag,f_iAdjustHoldDiver))
            CASE (f_iAdjustNone)
                Text = 'NOTE: NEITHER SURFACE WATER DIVERSION NOR PUMPING WERE ADJUSTED.'      
            CASE (f_iAdjustDiver)
                Text = 'NOTE: SURFACE WATER DIVERSION WAS ADJUSTED, PUMPING WAS NOT ADJUSTED.'      
            CASE (f_iAdjustPump)
                Text = 'NOTE: SURFACE WATER DIVERSION WAS NOT ADJUSTED, PUMPING WAS ADJUSTED.'      
            CASE (f_iAdjustPumpDiver)
                Text = 'NOTE: BOTH SURFACE WATER DIVERSION AND PUMPING WERE ADJUSTED.'
        END SELECT
        CALL Model%Logger%LogMessage(f_cLineFeed//Text,f_iMessage,'',f_iFILE)
        IF (iAdjustFlag .GE. f_iAdjustHoldDiver) CALL Model%Logger%LogMessage('NOTE: DIVERSIONS SHORT OF STREAM FLOW WERE HELD AT THEIR DELIVERIES WHILE PUMPING WAS ADJUSTED.',f_iMessage,'',f_iFILE)
    END IF
    

    !Set logger for components
    CALL Model%SupplyAdjust%SetLogger(DefaultLogger)
    CALL Model%IrigFracFile%SetLogger(DefaultLogger)
    CALL Model%GWZBudget%SetLogger(DefaultLogger)

    !Transport 
    CALL Model%Transport%New(lForInquiry,ProjectFileNames(SIM_TransManFILEID),Model%cSIMWorkingDirectory, Model%AppGrid,Model%Stratigraphy,Model%TimeStep,iStat)
    IF (iStat .EQ. -1) RETURN
    Model%lTransport_Defined = Model%Transport%IsTransportDefined()
    IF (Model%lTransport_Defined) THEN
        Model%lFlow_Simulated = Model%Transport%IsFlowSimulated()
        IF (.NOT. Model%lFlow_Simulated) RETURN
    ELSE
        Model%lFlow_Simulated = .TRUE.
    END IF

    !Solution scheme control data
    CALL Model%Matrix%SetLogger(Model%Logger)   !Before SetSolver, which reports bad solver settings through it
    CALL Model%Matrix%SetSolver(MSOLVE,0.01d0*Model%Convergence%Tolerance,Model%Convergence%IterMax,RELAX,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL Model%SupplyAdjust%SetMaxPumpAdjustIter(MXITERSP,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL Model%SupplyAdjust%SetTolerance(STOPCSP,iStat)  ;  IF (iStat .EQ. -1) RETURN

    !Set the supply adjustment flag
    CALL Model%SupplyAdjust%SetAdjustFlag(iAdjustFlag,iStat)
    IF (iStat .EQ. -1) RETURN

    !Precipitation data
    CALL Model%PrecipData%New(Model%Logger,ProjectFileNames(SIM_PrecipDataFileID),Model%cSIMWorkingDirectory,'precipitation data',Model%TimeStep,iStat)
    IF (iStat .EQ. -1) RETURN

    !ET data
    CALL Model%ETData%New(Model%Logger,ProjectFileNames(SIM_ETDataFileID),Model%cSIMWorkingDirectory,'ET data',Model%TimeStep,iStat,ProjectFileNames(SIM_CropCoeffFileID))
    IF (iStat .EQ. -1) RETURN
  
    !Lakes
    !Make sure lake component is defined, if it is defined in Preprocessor
    IF (Model%LakeGWConnector%IsDefined()) THEN
        IF (LEN_TRIM(ProjectFileNames(SIM_LakeDataFileID)) .EQ. 0) THEN
            CALL Model%Logger%SetLastMessage('Lake component data files must be defined when they are defined in Pre-processor!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
    END IF
    Model%LakeGWConnector%Logger => Model%Logger
    CALL Model%AppLake%New(lForInquiry,ProjectFileNames(SIM_LakeDataFileID),Model%cSIMWorkingDirectory,Model%TimeStep,Model%NTIME,Model%AppGrid,Model%LakeGWConnector,Model%PrecipData,Model%ETData,iStat)
    IF (iStat .EQ. -1) RETURN
    NLakes = Model%AppLake%GetNLakes()
    ALLOCATE (Model%LakeRunoff(NLakes) , Model%LakeReturnFlow(NLakes) , Model%LakePondDrain(NLakes) , iLakeIDs(NLakes) , STAT=ErrorCode , ERRMSG=cErrorMsg)
    IF (ErrorCode .NE. 0) THEN
        CALL Model%Logger%SetLastMessage('Error allocating memory for lake related data!'//f_cLineFeed//TRIM(cErrorMsg),f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    CALL Model%AppLake%GetLakeIDs(iLakeIDs)
    Model%LakeRunoff     = 0.0
    Model%LakeReturnFlow = 0.0
    Model%LakePondDrain  = 0.0
  
    !Streams
    !Make sure stream component is defined if it is defined in Preprocessor
    IF (Model%StrmGWConnector%IsDefined()) THEN
        IF (LEN_TRIM(ProjectFileNames(SIM_StrmDataFileID)) .EQ. 0) THEN
            CALL Model%Logger%SetLastMessage('Stream component data files must be defined when they are defined in Pre-processor!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
    END IF
    Model%StrmGWConnector%Logger => Model%Logger
    Model%StrmLakeConnector%Logger => Model%Logger
    CALL Model%AppStream%New(lForInquiry,ProjectFileNames(SIM_StrmDataFileID),Model%cSIMWorkingDirectory,Model%TimeStep,Model%NTIME,iLakeIDs,Model%AppGrid,Model%Stratigraphy,Model%ETData,Model%StrmGWConnector,Model%StrmLakeConnector,iStat)
    IF (iStat .EQ. -1) RETURN
    NStrmNodes          = Model%AppStream%GetNStrmNodes()
    lDiversions_Defined = Model%AppStream%IsDiversionsDefined()
    ALLOCATE (Model%QTRIB(NStrmNodes)       , &
              Model%QRPONDDRAIN(NStrmNodes) , &
              Model%QRTRN(NStrmNodes)       , &
              Model%QROFF(NStrmNodes)       , &
              Model%QTDRAIN(NStrmNodes)     , &
              Model%QRVET(NStrmNodes)       , &
              Model%QRVETFRAC(NStrmNodes)   , &
              iStrmNodeIDs(NStrmNodes)      , &
              STAT=ErrorCode                , &
              ERRMSG=cErrorMsg              )
    IF (ErrorCode .NE. 0) THEN
        CALL Model%Logger%SetLastMessage('Error allocating memory for stream related data!'//f_cLineFeed//TRIM(cErrorMsg),f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    CALL Model%AppStream%GetStrmNodeIDs(iStrmNodeIDs)
    Model%cStrmSimMainInputFileName = TRIM(ProjectFileNames(SIM_StrmDataFileID))
    Model%QTRIB                     = 0.0
    Model%QROFF                     = 0.0
    Model%QRTRN                     = 0.0
    Model%QRPONDDRAIN               = 0.0
    Model%QTDRAIN                   = 0.0
    Model%QRVET                     = 0.0
    Model%QRVETFRAC                 = 0.0
    
    !Groundwater
    CALL Model%AppStream%GetStrmConnectivityInGWNodes(Model%StrmGWConnector,StrmConnectivity)
    CALL Model%AppGW%New(Model%Logger,lForInquiry,ProjectFileNames(SIM_GWDataFileID),Model%cSIMWorkingDirectory,Model%AppGrid,Model%Stratigraphy,StrmConnectivity,iStrmNodeIDs,Model%StrmGWConnector,iLakeIDs,Model%LakeGWConnector,Model%TimeStep,Model%NTIME,iStat)
    IF (iStat .EQ. -1) RETURN
    NNodes    = Model%AppGrid%NNodes
    NElements = Model%AppGrid%NElements
    NFaces    = Model%AppGrid%NFaces
    NLayers   = Model%Stratigraphy%NLayers
    ALLOCATE (Model%QERELS(NElements)         , &
              Model%QPERC(NElements)          , &
              Model%QDEEPPERC(NElements)      , &
              Model%DepthToGW(NElements)      , &
              Model%SyElem(NElements)         , &
              Model%GWToRZFlows(NElements)    , &
              Model%NetElemSource(NElements)  , &
              Model%FaceFlows(NFaces,NLayers) , &
              Model%GWHeads(NNodes,NLayers)   )
    Model%QERELS      = 0.0
    Model%QPERC       = 0.0
    Model%QDEEPPERC   = 0.0
    Model%GWToRZFlows = 0.0
    Model%FaceFlows   = 0.0
    CALL Model%AppGW%GetElementDepthToGW(Model%AppGrid,Model%Stratigraphy,.TRUE.,Model%DepthToGW)
    CALL Model%AppGW%GetElementSy(Model%AppGrid,Model%Stratigraphy,iLayer=1,Sy=Model%SyElem)
    Model%cGWMainInputFileName = TRIM(ProjectFileNames(SIM_GWDataFileID))
    
    !Unsaturated zone
    CALL Model%AppUnsatZone%New(Model%Logger,lForInquiry,ProjectFileNames(SIM_UnsatZoneDataFileID),Model%cSIMWorkingDirectory,Model%AppGrid,Model%Stratigraphy,Model%TimeStep,Model%NTIME,Model%DepthToGW,iStat)
    IF (iStat .EQ. -1) RETURN
    Model%lAppUnsatZone_Defined = Model%AppUnsatZone%IsDefined()
    
    !Small watersheds
    CALL Model%AppSWShed%New(Model%Logger,lForInquiry,ProjectFileNames(SIM_SmallWatershedDataFileID),ProjectFileNames(SIM_CropCoeffFileID),Model%cSIMWorkingDirectory,Model%TimeStep,Model%NTIME,NStrmNodes,iStrmNodeIDs,Model%AppGrid,Model%Stratigraphy,Model%PrecipData,Model%ETData,iStat)
    IF (iStat .EQ. -1) RETURN
    
    !Root zone component (must be instantiated after gw and streams)
    IF (ProjectFileNames(SIM_RootZoneDataFileID) .NE. '') THEN
        CALL Model%RootZone%New(Model%Logger,lForInquiry,cProjectNameForDSS,ProjectFileNames(SIM_RootZoneDataFileID),ProjectFileNames(SIM_CropCoeffFileID),Model%cSIMWorkingDirectory,Model%AppGrid,Model%TimeStep,Model%NTIME,Model%ETData,Model%PrecipData,iStat,iStrmNodeIDs=iStrmNodeIDs,iLakeIDs=iLakeIDs)
        IF (iStat .EQ. -1) RETURN

        !Define the lake elements
        DO indxLake=1,NLakes
            CALL Model%AppLake%GetLakeElements(indxLake,LakeElems)
            CALL Model%RootZone%SetLakeElemFlag(LakeElems)
        END DO
    
        !Demand calculation location (element or subregion)
        Model%iDemandCalcLocation = Model%RootZone%GetDemandCalcLocation()
      
        !Store root zone main file name
        Model%cRootZoneMainInputFileName = TRIM(ProjectFileNames(SIM_RootZoneDataFileID))
      
    END IF
    Model%lRootZone_Defined = Model%RootZone%IsDefined()

    !Compile destination-supply connectors
    CALL Model%AppStream%GetDiversionDestination(SupplyDest)            ;  CALL Model%DiverDestinationConnector%New(Model%Logger,'Diversion',Model%iDemandCalcLocation,SupplyDest,Model%AppGrid,iStat)           ;  IF (iStat .EQ. -1) RETURN
    CALL Model%AppGW%GetPumpDestination(f_iSupply_Well,SupplyDest)      ;  CALL Model%WellDestinationConnector%New(Model%Logger,'Well',Model%iDemandCalcLocation,SupplyDest,Model%AppGrid,iStat)                 ;  IF (iStat .EQ. -1) RETURN
    CALL Model%AppGW%GetPumpDestination(f_iSupply_ElemPump,SupplyDest)  ;  CALL Model%ElemPumpDestinationConnector%New(Model%Logger,'Element pumping',Model%iDemandCalcLocation,SupplyDest,Model%AppGrid,iStat)  ;  IF (iStat .EQ. -1) RETURN

    !Irrigation fractions data file
    CALL Model%IrigFracFile%New(ProjectFileNames(SIM_IrigFracDataFileID),Model%cSIMWorkingDirectory,Model%TimeStep,iStat)
    IF (iStat .EQ. -1) RETURN

    !Automatic supply adjustment related data
    IF (.NOT. Model%lRootZone_Defined) THEN
        CALL Model%SupplyAdjust%SetAdjustFlag(f_iAdjustNone,iStat)
        IF (iStat .EQ. -1) RETURN
    ELSE
        IF (Model%AppGW%IsPumpingDefined()  .OR.  lDiversions_Defined) THEN
            CALL Model%SupplyAdjust%New(ProjectFileNames(SIM_SuppAdjSpecFileID),Model%cSIMWorkingDirectory,Model%RootZone%GetNDemandLocations(),Model%TimeStep,iStat)
            IF (iStat .EQ. -1) RETURN
        END IF
    END IF
    !Make sure the irrigation fraction and supply adjustment columns of pumping are in their files
    IF (Model%AppGW%IsPumpingDefined()) THEN
        CALL Model%AppGW%CheckSupplyColumns(MERGE(Model%IrigFracFile%GetNDataColumns(),-1,Model%IrigFracFile%GetNDataColumns().GT.0) , &
                                            MERGE(Model%SupplyAdjust%GetNColumns(),-1,Model%lRootZone_Defined)                     , &
                                            iStat)
        IF (iStat .EQ. -1) RETURN
    END IF
    Model%lDiversionAdjusted = Model%SupplyAdjust%IsDiversionAdjusted()
    Model%lPumpingAdjusted   = Model%SupplyAdjust%IsPumpingAdjusted()
    
    !ZBudget object
    cZBudRawFileName     = Model%AppGW%GetZBudgetRawFileName()
    lNetDeepPerc_Defined = Model%lRootZone_Defined .OR. Model%lAppUnsatZone_Defined
    CALL Model%GWZBudget%New(DefaultLogger                        , &
                             lForInquiry                         , &
                             cZBudRawFileName                    , &
                             Model%AppGrid                       , &
                             Model%Stratigraphy                  , &
                             Model%AppGW                         , &
                             Model%AppStream                     , &
                             Model%AppLake                       , &
                             Model%AppSWShed                     , &
                             Model%StrmGWConnector               , &
                             Model%TimeStep                      , &
                             Model%NTIME                         , &
                             lNetDeepPerc_Defined                , &
                             Model%lRootZone_Defined             , &
                             Model%lTransport_Defined , &
                             iStat                               )
    IF (iStat .EQ. -1) RETURN
    
    !Check consistency between model components
    CALL CheckModelConsistency(Model,iStat)
    IF (iStat .EQ. -1) RETURN
    
    !Convert time unit to a consistent unit
    CALL ConvertTimeUnit(Model)
    
    !If the model is being restarted, either from previous run or beginning using available restart data
    IF (iRestartModel .NE. f_iNoRestart) THEN
        IF (iRestartModel .EQ. f_iRestart) THEN
            CALL ReadRestartData(Model,.TRUE.,iStat)   !When model will be retsarted from the point that it stopped last, convert moisture contents to depths
        ELSE
            CALL ReadRestartData(Model,.FALSE.,iStat)  !When model will be started from BDT but with initial conditions from the Restart file, keep moisture content as content (they will be converted to depth when root depths are read in later)
        END IF
        IF (iStat .NE. 0) RETURN
        CALL Model%AppGW%ReprintInitialValues(Model%AppGrid,Model%Stratigraphy,ProjectFileNames(SIM_GWDataFileID),StrmConnectivity,Model%TimeStep,Model%NTIME,iStat)  
        IF (iStat .NE. 0) RETURN
        CALL Model%AdvanceState()
    END IF
    
    !If the model is instantiated for inquiry, print the model data to instantiate it faster next time 
    IF (lForInquiry) THEN
        CALL Model%GetHydrographTypeList(cHydTypeList,iHydLocationTypeList,iHydCompList,cHydFiles)
        CALL Model%GetBudget_List(cBudgetList,iBudgetTypeList,iBudgetCompList,iBudgetLocationTypeList,cBudgetFiles)
        CALL Model%GetZBudget_List(cZBudgetList,iZBudgetTypeList,cZBudgetFiles)
        CALL Model%Model_ForInquiry%PrintModelData(Model%cSIMWorkingDirectory      , &
                                                   Model%cGWMainInputFileName      , &
                                                   Model%cStrmSimMainInputFileName , &
                                                   Model%cRootZoneMainInputFileName, &
                                                   Model%AppGW                     , &
                                                   Model%AppUnsatZone              , &
                                                   Model%AppStream                 , &
                                                   Model%AppLake                   , &
                                                   Model%AppSWShed                 , &
                                                   Model%DiverDestinationConnector , &
                                                   Model%WellDestinationConnector  , &
                                                   Model%TimeStep                  , &
                                                   Model%NTIME                     , &
                                                   cHydTypeList                    , &
                                                   cHydFiles                       , &
                                                   iHydLocationTypeList            , &
                                                   iHydCompList                    , &
                                                   cBudgetList                     , &
                                                   cBudgetFiles                    , &
                                                   iBudgetTypeList                 , &
                                                   iBudgetCompList                 , &
                                                   iBudgetLocationTypeList         , &
                                                   cZBudgetList                    , &
                                                   cZBudgetFiles                   , &
                                                   iZBudgetTypeList                , &
                                                   iStat                           )
        IF (iStat .EQ. -1) CALL Model%Model_ForInquiry%Kill()
    END IF

    !Initialize WSA
    IF (lWSA  .AND.  iStat .EQ. 0)  &
        CALL Model%WSA%New(Model%Logger,cWSAFileName,Model%cSIMWorkingDirectory,Model%TimeStep,Model%AppGrid,Model%AppStream,iStat)

    !Clear memory
    DEALLOCATE (StrmConnectivity , LakeElems , SupplyDest , cZBudRawFileName , iStrmNodeIDs , STAT=ErrorCode)
    
  END SUBROUTINE SetAllComponents_WithoutBinFile

  
  ! -------------------------------------------------------------
  ! --- NEW MODEL (STATIC AND DYNAMIC COMPONENTS) WITH ALL INFO SUPPLIED BY DUMMY ARGUMENTS
  ! -------------------------------------------------------------
  SUBROUTINE SetAllComponents_WithoutBinFile_AllDataSupplied(Model,cProjectNameForDSS,cPP_WorkingDirectory,cSIM_WorkingDirectory,cProjectTitles,cPPFileNames,cSIMFileNames,PP_KOUT,PP_KDEB,PP_FACTLTOU,PP_UNITLTOU,PP_FACTAROU,PP_UNITAROU,cSimBeginDateAndTime,cSimEndDateAndTime,cUnitT,iGenRestartFile,iRestartModel,CACHE,SIM_KDEB,MSOLVE,Relax,iMaxIter,iMaxIterSupply,Toler,TolerSupply,iAdjustFlag,IsRoutedStreams,lForInquiry,iStat)
    CLASS(ModelType),TARGET     :: Model
    CHARACTER(LEN=*),INTENT(IN) :: cProjectNameForDSS,cPP_WorkingDirectory,cSIM_WorkingDirectory,cProjectTitles(3),cPPFileNames(nPP_InputFiles),cSIMFileNames(nSIM_InputFiles),PP_UNITLTOU,PP_UNITAROU,cSimBeginDateAndTime,cSimEndDateAndTime,cUnitT
    INTEGER,INTENT(IN)          :: PP_KOUT,PP_KDEB,iGenRestartFile,iRestartModel,CACHE,SIM_KDEB,MSOLVE,iMaxIter,iMaxIterSupply,iAdjustFlag
    REAL(8),INTENT(IN)          :: PP_FACTLTOU,PP_FACTAROU,Relax,Toler,TolerSupply
    LOGICAL,INTENT(IN)          :: IsRoutedStreams,lForInquiry
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+47),PARAMETER           :: ThisProcedure = ModName // 'SetAllComponents_WithoutBinFile_AllDataSupplied'
    INTEGER                                          :: NNodes,NElements,NFaces,NLayers,NLakes,NStrmNodes,ErrorCode,indxLake
    CHARACTER                                        :: Text*70,cErrorMsg*300
    LOGICAL                                          :: lDiversions_Defined,lNetDeepPerc_Defined
    INTEGER,ALLOCATABLE                              :: LakeElems(:),iStrmNodeIDs(:),iLakeIDs(:),iHydLocationTypeList(:),iHydCompList(:), &
                                                        iBudgetTypeList(:),iBudgetCompList(:),iBudgetLocationTypeList(:),iZBudgetTypeList(:)
    CHARACTER(LEN=f_iFilePathLen),ALLOCATABLE        :: cHydFiles(:),cBudgetFiles(:),cZBudgetFiles(:)
    CHARACTER(LEN=f_iDataDescriptionLen),ALLOCATABLE :: cHydTypeList(:),cBudgetList(:),cZBudgetList(:)
    CHARACTER(:),ALLOCATABLE                         :: cZBudRawFileName
    COMPLEX,ALLOCATABLE                              :: StrmConnectivity(:)
    TYPE(FlowDestinationType),ALLOCATABLE            :: SupplyDest(:)
    
    !Initialize
    iStat = 0
    
    CALL Model%Logger%UseLogFileOf(DefaultLogger)   !Write model messages into the program's log file (not a separate Message.log)
    !Set the flag to check if this is for model inquiry or not
    Model%lIsForInquiry = lForInquiry
    
    !Set working directories
    Model%cPPWorkingDirectory  = cPP_WorkingDirectory
    Model%cSIMWorkingDirectory = cSIM_WorkingDirectory
    
    !If being instantiated for inquiry, check if the inquiry model data file exists; if it does instantiate from that file
    IF (lForInquiry) THEN
        IF (Model%Model_ForInquiry%IsInstantiableFromFile(cSIM_WorkingDirectory)) THEN
            CALL Model%Model_ForInquiry%New(DefaultLogger,cSIM_WorkingDirectory,Model%cGWMainInputFileName,Model%cStrmSimMainInputFileName,Model%cRootZoneMainInputFileName,Model%TimeStep,Model%NTIME,iStat)
            IF (iStat .EQ. -1) THEN
                CALL Model%Model_ForInquiry%Kill()
            ELSE
                Model%lModel_ForInquiry_Defined = .TRUE.
                !Set the global variable that stores the simulation time step length for unit conversions
                CALL SetSimulationTimeStep(Model%TimeStep%DELTAT_InMinutes)
            END IF
            RETURN
        END IF
    END IF
    
    !Set the static component without creating the binary file
    CALL SetStaticComponent_AllDataSupplied(Model,cProjectTitles,cPPFileNames,PP_KOUT,PP_KDEB,PP_FACTLTOU,PP_UNITLTOU,PP_FACTAROU,PP_UNITAROU,IsRoutedStreams,lPrintBinFile=.FALSE.,iStat=iStat)
    IF (iStat .EQ. -1) RETURN
    
    !Flatten matrix and allocate relevant arrays
    CALL Model%Matrix%FlattenConnectivity(iStat)
    IF (iStat .EQ. -1) RETURN
    
    !Simulation time related data
    IF (.NOT. IsTimeStampValid(cSimBeginDateAndTime)) THEN
        CALL Model%Logger%SetLastMessage('Simulation beginning date and time ('//TRIM(cSimBeginDateAndTime)//') is not a valid time stamp!',f_iFatal,ThisProcedure)
        iStat = - 1
        RETURN
    END IF
    IF (.NOT. IsTimeStampValid(cSimEndDateAndTime)) THEN
        CALL Model%Logger%SetLastMessage('Simulation end date and time ('//TRIM(cSimEndDateAndTime)//') is not a valid time stamp!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    IF (.NOT. IsTimeIntervalValid(cUnitT)) THEN
        CALL Model%Logger%SetLastMessage('Simulation time interval ('//TRIM(cUnitT)//') is not recognized!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    IF (cSimBeginDateAndTime .TSGT. cSimEndDateAndTime) THEN
        CALL Model%Logger%SetLastMessage('Simulation ending date and time ('//cSimEndDateAndTime//') must be later than the simulation beginning date and time ('//cSimBeginDateAndTime//')!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    Model%TimeStep%CurrentDateAndTime = cSimBeginDateAndTime
    Model%TimeStep%TrackTime          = .TRUE.
    Model%TimeStep%Unit               = UpperCase(ADJUSTL(cUnitT))
    CALL TimeStampToJulianDateAndMinutes(cSimBeginDateAndTime,Model%JulianDate,Model%MinutesAfterMidnight)
    CALL DELTAT_To_Minutes(Model%Logger,Model%TimeStep,iStat)
    IF (iStat .EQ. -1) RETURN
    Model%NTIME                       = NPeriods(Model%TimeStep%DELTAT_InMinutes,Model%TimeStep%CurrentDateAndTime,cSimEndDateAndTime)

    !Set the global variable that stores the simulation time step length for unit conversions
    CALL SetSimulationTimeStep(Model%TimeStep%DELTAT_InMinutes)
   
    !Output option
    Model%KDEB = SIM_KDEB
    IF (Model%KDEB .EQ. Sim_KDEB_PrintMessages) THEN 
        CALL SetFlagToEchoProgress(f_iYesEchoProgress,iStat)
    ELSE
        CALL SetFlagToEchoProgress(f_iNoEchoProgress,iStat)
    END IF
    IF (iStat .EQ. -1) RETURN
    
    !Cache size
    CALL SetCacheLimit(CACHE)
    
    !Generate restart file or not
    Model%iRestartOption = iGenRestartFile
    
    !Print out the simulation control information
    IF (IsLogFileDefined()) THEN
        CALL PrintProjectTitleAndFiles(Model%Logger,cProjectTitles,cSIMFileNames)

        !Print out the supply adjustment option
        SELECT CASE (MOD(iAdjustFlag,f_iAdjustHoldDiver))
            CASE (f_iAdjustNone)
                Text = 'NOTE: NEITHER SURFACE WATER DIVERSION NOR PUMPING WERE ADJUSTED.'      
            CASE (f_iAdjustDiver)
                Text = 'NOTE: SURFACE WATER DIVERSION WAS ADJUSTED, PUMPING WAS NOT ADJUSTED.'      
            CASE (f_iAdjustPump)
                Text = 'NOTE: SURFACE WATER DIVERSION WAS NOT ADJUSTED, PUMPING WAS ADJUSTED.'      
            CASE (f_iAdjustPumpDiver)
                Text = 'NOTE: BOTH SURFACE WATER DIVERSION AND PUMPING WERE ADJUSTED.'
        END SELECT
        CALL Model%Logger%LogMessage(f_cLineFeed//Text,f_iMessage,'',f_iFILE)
        IF (iAdjustFlag .GE. f_iAdjustHoldDiver) CALL Model%Logger%LogMessage('NOTE: DIVERSIONS SHORT OF STREAM FLOW WERE HELD AT THEIR DELIVERIES WHILE PUMPING WAS ADJUSTED.',f_iMessage,'',f_iFILE)
    END IF
    

    !Set logger for components
    CALL Model%SupplyAdjust%SetLogger(DefaultLogger)
    CALL Model%IrigFracFile%SetLogger(DefaultLogger)
    CALL Model%GWZBudget%SetLogger(DefaultLogger)

    !Transport 
    CALL Model%Transport%New(lForInquiry,cSIMFileNames(SIM_TransManFILEID),Model%cSIMWorkingDirectory, Model%AppGrid,Model%Stratigraphy,Model%TimeStep,iStat)
    IF (iStat .EQ. -1) RETURN
    Model%lTransport_Defined = Model%Transport%IsTransportDefined()
    IF (Model%lTransport_Defined) THEN
        Model%lFlow_Simulated = Model%Transport%IsFlowSimulated()
        IF (.NOT. Model%lFlow_Simulated) RETURN
    ELSE
        Model%lFlow_Simulated = .TRUE.
    END IF

    !Solution scheme control data
    Model%Convergence%Tolerance = Toler
    Model%Convergence%IterMax   = iMaxIter
    CALL Model%Matrix%SetLogger(Model%Logger)   !Before SetSolver, which reports bad solver settings through it
    CALL Model%Matrix%SetSolver(MSOLVE,0.01d0*Toler,iMaxIter,RELAX,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL Model%SupplyAdjust%SetMaxPumpAdjustIter(iMaxIterSupply,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL Model%SupplyAdjust%SetTolerance(TolerSupply,iStat)  ;  IF (iStat .EQ. -1) RETURN
    
    !Set the supply adjustment flag
    CALL Model%SupplyAdjust%SetAdjustFlag(iAdjustFlag,iStat)
    IF (iStat .EQ. -1) RETURN
    
    !If restarting from the last simulation timestep it stopped  
    IF (iRestartModel .EQ. f_iRestart) THEN
        CALL ReadRestartDateAndTime(Model%Logger,TRIM(Model%cSIMWorkingDirectory),Model%NTIME,Model%TimeStep,iStat)
        IF (iStat .EQ. -1) RETURN
        Model%NTIME = NPeriods(Model%TimeStep%DELTAT_InMinutes,Model%TimeStep%CurrentDateAndTime,Model%TimeStep%EndDateAndTime)
    END IF   
       
    !Precipitation data
    CALL Model%PrecipData%New(Model%Logger,cSIMFileNames(SIM_PrecipDataFileID),Model%cSIMWorkingDirectory,'precipitation data',Model%TimeStep,iStat)
    IF (iStat .EQ. -1) RETURN

    !ET data
    CALL Model%ETData%New(Model%Logger,cSIMFileNames(SIM_ETDataFileID),Model%cSIMWorkingDirectory,'ET data',Model%TimeStep,iStat)
    IF (iStat .EQ. -1) RETURN
  
    !Lakes
    !Make sure lake component is defined, if it is defined in Preprocessor
    IF (Model%LakeGWConnector%IsDefined()) THEN
        IF (LEN_TRIM(cSIMFileNames(SIM_LakeDataFileID)) .EQ. 0) THEN
            CALL Model%Logger%SetLastMessage('Lake component data files must be defined when they are defined for Pre-processor!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
    END IF
    Model%LakeGWConnector%Logger => Model%Logger
    CALL Model%AppLake%New(lForInquiry,cSIMFileNames(SIM_LakeDataFileID),Model%cSIMWorkingDirectory,Model%TimeStep,Model%NTIME,Model%AppGrid,Model%LakeGWConnector,Model%PrecipData,Model%ETData,iStat)
    IF (iStat .EQ. -1) RETURN
    NLakes = Model%AppLake%GetNLakes()
    ALLOCATE (Model%LakeRunoff(NLakes) , Model%LakeReturnFlow(NLakes) , Model%LakePondDrain(NLakes) , iLakeIDs(NLakes) , STAT=ErrorCode , ERRMSG=cErrorMsg)
    IF (ErrorCode .NE. 0) THEN
        CALL Model%Logger%SetLastMessage('Error allocating memory for lake related data!'//f_cLineFeed//TRIM(cErrorMsg),f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    CALL Model%AppLake%GetLakeIDs(iLakeIDs)
    Model%LakeRunoff     = 0.0
    Model%LakeReturnFlow = 0.0
    Model%LakePondDrain  = 0.0
  
    !Streams
    !Make sure stream component is defined if it is defined in Preprocessor
    IF (Model%StrmGWConnector%IsDefined()) THEN
        IF (LEN_TRIM(cSIMFileNames(SIM_StrmDataFileID)) .EQ. 0) THEN
            CALL Model%Logger%SetLastMessage('Stream component data files must be defined when they are defined in Pre-processor!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
    END IF
    Model%StrmGWConnector%Logger => Model%Logger
    Model%StrmLakeConnector%Logger => Model%Logger
    CALL Model%AppStream%New(lForInquiry,cSIMFileNames(SIM_StrmDataFileID),Model%cSIMWorkingDirectory,Model%TimeStep,Model%NTIME,iLakeIDs,Model%AppGrid,Model%Stratigraphy,Model%ETData,Model%StrmGWConnector,Model%StrmLakeConnector,iStat)
    IF (iStat .EQ. -1) RETURN
    NStrmNodes          = Model%AppStream%GetNStrmNodes()
    lDiversions_Defined = Model%AppStream%IsDiversionsDefined()
    ALLOCATE (Model%QTRIB(NStrmNodes)       , &
              Model%QRPONDDRAIN(NStrmNodes) , &
              Model%QRTRN(NStrmNodes)       , &
              Model%QROFF(NStrmNodes)       , &
              Model%QTDRAIN(NStrmNodes)     , &
              Model%QRVET(NStrmNodes)       , &
              Model%QRVETFRAC(NStrmNodes)   , &
              iStrmNodeIDs(NStrmNodes)      , &
              STAT=ErrorCode                , &
              ERRMSG=cErrorMsg              )
    IF (ErrorCode .NE. 0) THEN
        CALL Model%Logger%SetLastMessage('Error allocating memory for stream related data!'//f_cLineFeed//TRIM(cErrorMsg),f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    CALL Model%AppStream%GetStrmNodeIDs(iStrmNodeIDs)
    Model%cStrmSimMainInputFileName = TRIM(cSIMFileNames(SIM_StrmDataFileID))
    Model%QTRIB                     = 0.0
    Model%QROFF                     = 0.0
    Model%QRTRN                     = 0.0
    Model%QRPONDDRAIN               = 0.0
    Model%QTDRAIN                   = 0.0
    Model%QRVET                     = 0.0
    Model%QRVETFRAC                 = 0.0
    
    !Groundwater
    CALL Model%AppStream%GetStrmConnectivityInGWNodes(Model%StrmGWConnector,StrmConnectivity)
    CALL Model%AppGW%New(Model%Logger,lForInquiry,cSIMFileNames(SIM_GWDataFileID),Model%cSIMWorkingDirectory,Model%AppGrid,Model%Stratigraphy,StrmConnectivity,iStrmNodeIDs,Model%StrmGWConnector,iLakeIDs,Model%LakeGWConnector,Model%TimeStep,Model%NTIME,iStat)
    IF (iStat .EQ. -1) RETURN
    NNodes    = Model%AppGrid%NNodes
    NElements = Model%AppGrid%NElements
    NFaces    = Model%AppGrid%NFaces
    NLayers   = Model%Stratigraphy%NLayers
    ALLOCATE (Model%QERELS(NElements)         , &
              Model%QPERC(NElements)          , &
              Model%QDEEPPERC(NElements)      , &
              Model%DepthToGW(NElements)      , &
              Model%SyElem(NElements)         , &
              Model%GWToRZFlows(NElements)    , &
              Model%NetElemSource(NElements)  , &
              Model%FaceFlows(NFaces,NLayers) , &
              Model%GWHeads(NNodes,NLayers)   )
    Model%QERELS      = 0.0
    Model%QPERC       = 0.0
    Model%QDEEPPERC   = 0.0
    Model%GWToRZFlows = 0.0
    Model%FaceFlows   = 0.0
    CALL Model%AppGW%GetElementDepthToGW(Model%AppGrid,Model%Stratigraphy,.TRUE.,Model%DepthToGW)
    CALL Model%AppGW%GetElementSy(Model%AppGrid,Model%Stratigraphy,iLayer=1,Sy=Model%SyElem)
    Model%cGWMainInputFileName = TRIM(cSIMFileNames(SIM_GWDataFileID))
    
    !Unsaturated zone
    CALL Model%AppUnsatZone%New(Model%Logger,lForInquiry,cSIMFileNames(SIM_UnsatZoneDataFileID),Model%cSIMWorkingDirectory,Model%AppGrid,Model%Stratigraphy,Model%TimeStep,Model%NTIME,Model%DepthToGW,iStat)
    IF (iStat .EQ. -1) RETURN
    Model%lAppUnsatZone_Defined = Model%AppUnsatZone%IsDefined()
    
    !Small watersheds
    CALL Model%AppSWShed%New(Model%Logger,lForInquiry,cSIMFileNames(SIM_SmallWatershedDataFileID),cSIMFileNames(SIM_CropCoeffFileID),Model%cSIMWorkingDirectory,Model%TimeStep,Model%NTIME,NStrmNodes,iStrmNodeIDs,Model%AppGrid,Model%Stratigraphy,Model%PrecipData,Model%ETData,iStat)
    IF (iStat .EQ. -1) RETURN

    !Root zone component (must be instantiated after gw and streams)
    IF (cSIMFileNames(SIM_RootZoneDataFileID) .NE. '') THEN
        CALL Model%RootZone%New(Model%Logger,lForInquiry,cProjectNameForDSS,cSIMFileNames(SIM_RootZoneDataFileID),cSimFileNames(SIM_CropCoeffFileID),Model%cSIMWorkingDirectory,Model%AppGrid,Model%TimeStep,Model%NTIME,Model%ETData,Model%PrecipData,iStat,iStrmNodeIDs=iStrmNodeIDs,iLakeIDs=iLakeIDs)
        IF (iStat .EQ. -1) RETURN
        
        !Define the lake elements
        DO indxLake=1,NLakes
            CALL Model%AppLake%GetLakeElements(indxLake,LakeElems)
            CALL Model%RootZone%SetLakeElemFlag(LakeElems)
        END DO
    
        !Demand calculation location (element or subregion)
        Model%iDemandCalcLocation = Model%RootZone%GetDemandCalcLocation()
      
        !Store root zone main file name
        Model%cRootZoneMainInputFileName = TRIM(cSIMFileNames(SIM_RootZoneDataFileID))
      
    END IF
    Model%lRootZone_Defined = Model%RootZone%IsDefined()

    !Compile destination-supply connectors
    CALL Model%AppStream%GetDiversionDestination(SupplyDest)            ;  CALL Model%DiverDestinationConnector%New(Model%Logger,'Diversion',Model%iDemandCalcLocation,SupplyDest,Model%AppGrid,iStat)           ;  IF (iStat .EQ. -1) RETURN
    CALL Model%AppGW%GetPumpDestination(f_iSupply_Well,SupplyDest)      ;  CALL Model%WellDestinationConnector%New(Model%Logger,'Well',Model%iDemandCalcLocation,SupplyDest,Model%AppGrid,iStat)                 ;  IF (iStat .EQ. -1) RETURN
    CALL Model%AppGW%GetPumpDestination(f_iSupply_ElemPump,SupplyDest)  ;  CALL Model%ElemPumpDestinationConnector%New(Model%Logger,'Element pumping',Model%iDemandCalcLocation,SupplyDest,Model%AppGrid,iStat)  ;  IF (iStat .EQ. -1) RETURN

    !Irrigation fractions data file
    CALL Model%IrigFracFile%New(cSIMFileNames(SIM_IrigFracDataFileID),Model%cSIMWorkingDirectory,Model%TimeStep,iStat)  
    IF (iStat .EQ. -1) RETURN
    
    !Automatic supply adjustment related data
    IF (.NOT. Model%lRootZone_Defined) THEN
        CALL Model%SupplyAdjust%SetAdjustFlag(f_iAdjustNone,iStat)
        IF (iStat .EQ. -1) RETURN
    ELSE
        IF (Model%AppGW%IsPumpingDefined()  .OR.  lDiversions_Defined) THEN
            CALL Model%SupplyAdjust%New(cSIMFileNames(SIM_SuppAdjSpecFileID),Model%cSIMWorkingDirectory,Model%RootZone%GetNDemandLocations(),Model%TimeStep,iStat)
            IF (iStat .EQ. -1) RETURN
        END IF
    END IF
    !Make sure the irrigation fraction and supply adjustment columns of pumping are in their files
    IF (Model%AppGW%IsPumpingDefined()) THEN
        CALL Model%AppGW%CheckSupplyColumns(MERGE(Model%IrigFracFile%GetNDataColumns(),-1,Model%IrigFracFile%GetNDataColumns().GT.0) , &
                                            MERGE(Model%SupplyAdjust%GetNColumns(),-1,Model%lRootZone_Defined)                     , &
                                            iStat)
        IF (iStat .EQ. -1) RETURN
    END IF
    Model%lDiversionAdjusted = Model%SupplyAdjust%IsDiversionAdjusted()
    Model%lPumpingAdjusted   = Model%SupplyAdjust%IsPumpingAdjusted()
    
    !ZBudget object
    cZBudRawFileName     = Model%AppGW%GetZBudgetRawFileName()
    lNetDeepPerc_Defined = Model%lRootZone_Defined .OR. Model%lAppUnsatZone_Defined
    CALL Model%GWZBudget%New(DefaultLogger                        , &
                             lForInquiry                         , &
                             cZBudRawFileName                    , &
                             Model%AppGrid                       , &
                             Model%Stratigraphy                  , &
                             Model%AppGW                         , &
                             Model%AppStream                     , &
                             Model%AppLake                       , &
                             Model%AppSWShed                     , &
                             Model%StrmGWConnector               , &
                             Model%TimeStep                      , &
                             Model%NTIME                         , &
                             lNetDeepPerc_Defined                , &
                             Model%lRootZone_Defined             , &
                             Model%lTransport_Defined , &
                             iStat                               )
    IF (iStat .EQ. -1) RETURN
    
    !Check consistency between model components
    CALL CheckModelConsistency(Model,iStat)
    IF (iStat .EQ. -1) RETURN
    
    !Convert time unit to a consistent unit
    CALL ConvertTimeUnit(Model)
    
    !If the model is being restarted, read the data from previous run
    IF (iRestartModel .NE. f_iNoRestart) THEN
        IF (iRestartModel .EQ. f_iRestart) THEN
            CALL ReadRestartData(Model,.TRUE.,iStat)   !When model will be retsarted from the point that it stopped last, convert moisture contents to depths
        ELSE
            CALL ReadRestartData(Model,.FALSE.,iStat)  !When model will be started from BDT but with initial conditions from the Restart file, keep moisture content as content (they will be converted to depth when root depths are read in later)
        END IF
        IF (iStat .NE. 0) RETURN
        CALL Model%AppGW%ReprintInitialValues(Model%AppGrid,Model%Stratigraphy,cSIMFileNames(SIM_GWDataFileID),StrmConnectivity,Model%TimeStep,Model%NTIME,iStat)  
        IF (iStat .NE. 0) RETURN
        CALL Model%AdvanceState()
    END IF
       
    !If the model is instantiated for inquiry, print the model data to instantiate it faster next time 
    IF (lForInquiry) THEN
        CALL Model%GetHydrographTypeList(cHydTypeList,iHydLocationTypeList,iHydCompList,cHydFiles)
        CALL Model%GetBudget_List(cBudgetList,iBudgetTypeList,iBudgetCompList,iBudgetLocationTypeList,cBudgetFiles)
        CALL Model%GetZBudget_List(cZBudgetList,iZBudgetTypeList,cZBudgetFiles)
        CALL Model%Model_ForInquiry%PrintModelData(Model%cSIMWorkingDirectory      , &
                                                   Model%cGWMainInputFileName      , &
                                                   Model%cStrmSimMainInputFileName , &
                                                   Model%cRootZoneMainInputFileName, &
                                                   Model%AppGW                     , &
                                                   Model%AppUnsatZone              , &
                                                   Model%AppStream                 , &
                                                   Model%AppLake                   , &
                                                   Model%AppSWShed                 , &
                                                   Model%DiverDestinationConnector , &
                                                   Model%WellDestinationConnector  , &
                                                   Model%TimeStep                  , &
                                                   Model%NTIME                     , &
                                                   cHydTypeList                    , &
                                                   cHydFiles                       , &
                                                   iHydLocationTypeList            , &
                                                   iHydCompList                    , &
                                                   cBudgetList                     , &
                                                   cBudgetFiles                    , &
                                                   iBudgetTypeList                 , &
                                                   iBudgetCompList                 , &
                                                   iBudgetLocationTypeList         , &
                                                   cZBudgetList                    , &
                                                   cZBudgetFiles                   , &
                                                   iZBudgetTypeList                , &
                                                   iStat                           )
        IF (iStat .EQ. -1) CALL Model%Model_ForInquiry%Kill()
    END IF

    !Clear memory
    DEALLOCATE (StrmConnectivity , LakeElems , SupplyDest , cZBudRawFileName , iStrmNodeIDs , STAT=ErrorCode)
    
  END SUBROUTINE SetAllComponents_WithoutBinFile_AllDataSupplied

  
  
    
! ******************************************************************
! ******************************************************************
! ******************************************************************
! ***
! *** DESTRUCTORS
! ***
! ******************************************************************
! ******************************************************************
! ******************************************************************

  ! -------------------------------------------------------------
  ! --- KILL MODEL
  ! -------------------------------------------------------------
  SUBROUTINE Kill(Model)
    CLASS(ModelType),TARGET :: Model
    
    !Local variables
    INTEGER         :: ErrorCode
    TYPE(ModelType) :: DummyData
    
    !Kill model components
    CALL Model%Model_ForInquiry%Kill()
    CALL Model%AppGrid%Kill()
    CALL Model%Stratigraphy%Kill()
    CALL Model%AppGW%Kill()
    CALL Model%AppStream%Kill()
    CALL Model%AppLake%Kill()
    CALL Model%RootZone%Kill()
    CALL Model%AppUnsatZone%Kill()
    CALL Model%AppSWShed%Kill()
    CALL Model%StrmLakeConnector%Kill()
    CALL Model%StrmGWConnector%Kill()
    CALL Model%LakeGWConnector%Kill()
    CALL Model%PrecipData%Kill()
    CALL Model%ETData%Kill()
    CALL Model%Matrix%Kill()
    CALL Model%GWZBudget%Kill()
    CALL Model%SupplyAdjust%Kill()
    CALL Model%IrigFracFile%Kill()
    CALL Model%DiverDestinationConnector%Kill()
    CALL Model%WellDestinationConnector%Kill()
    CALL Model%ElemPumpDestinationConnector%Kill()
    CALL Model%WSA%Kill()
    
    !Deallocate allocatble variables
    DEALLOCATE (Model%cPPWorkingDirectory       , &
                Model%cSIMWorkingDirectory      , &
                Model%LakeRunoff                , &
                Model%LakeReturnFlow            , &                
                Model%LakePondDrain             , &                
                Model%QTDRAIN                   , &      
                Model%QTRIB                     , &                           
                Model%QRPONDDRAIN               , &                           
                Model%QRTRN                     , &                           
                Model%QROFF                     , &                           
                Model%QRVET                     , &                           
                Model%QRVETFRAC                 , &                       
                Model%QERELS                    , &                          
                Model%QDEEPPERC                 , &                                 
                Model%QPERC                     , &                           
                Model%SyElem                    , &                          
                Model%DepthToGW                 , &                       
                Model%GWToRZFlows               , &                     
                Model%NetElemSource             , &                   
                Model%FaceFlows                 , &                     
                Model%GWHeads                   , &                       
                Model%DestAgAreas               , &                     
                Model%DestUrbAreas              , &
                STAT = ErrorCode                )
    
    !Set attributes to their default values
    SELECT TYPE (Model)
        TYPE IS (ModelType)
            Model = DummyData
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
  ! --- GET VERSION
  ! -------------------------------------------------------------
  SUBROUTINE GetVersion(cVersion)
    CHARACTER(:),ALLOCATABLE :: cVersion
    
    !Local variables
    CHARACTER :: cVersionLocal*1000
    
    cVersionLocal = 'IWFM       : ' // TRIM(IWFMVersion%GetVersion())        // f_cLineFeed // &
                    'IWFM Kernel: ' // TRIM(IWFMKernelVersion%GetVersion())                               
    
    IF (ALLOCATED(cVersion)) DEALLOCATE (cVersion)
    ALLOCATE (CHARACTER(LEN=LEN_TRIM(cVersionLocal)) :: cVersion)
    cVersion = TRIM(cVersionLocal)

  END SUBROUTINE GetVersion
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF TILE DRAIN NODES
  ! -------------------------------------------------------------
  FUNCTION GetNTileDrainNodes(Model) RESULT(NTDNodes)
    CLASS(ModelType),TARGET :: Model
    INTEGER                     :: NTDNodes
    
    IF (Model%lModel_ForInquiry_Defined) THEN
        NTDNodes = Model%Model_ForInquiry%iNTileDrains
    ELSE
        NTDNodes = Model%AppGW%GetNDrain()
    END IF
    
  END FUNCTION GetNTileDrainNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET TILE DRAIN IDS
  ! -------------------------------------------------------------
  SUBROUTINE GetTileDrainIDs(Model,IDs,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(OUT)         :: IDs(:),iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+15),PARAMETER :: ThisProcedure = ModName // 'GetTileDrainIDs'

    !The groundwater component (and its tile drains) is not instantiated for a model loaded from the inquiry data file
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Logger%SetLastMessage('Model is instantiated only partially. Tile drain IDs cannot be retrieved from a partially instantiated model.',f_iWarn,ThisProcedure)
        IDs   = 0
        iStat = -1
        RETURN
    END IF

    iStat = 0
    CALL Model%AppGW%GetTileDrainIDs(IDs)

  END SUBROUTINE GetTileDrainIDs
  
  
  ! -------------------------------------------------------------
  ! --- GET GROUNDWATER NODES CORRESPONDING TO TILE DRAINS
  ! -------------------------------------------------------------
  SUBROUTINE GetTileDrainNodes(Model,TDNodes,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,ALLOCATABLE         :: TDNodes(:)  
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+17),PARAMETER :: ThisProcedure = ModName // 'GetTileDrainNodes'
    INTEGER,ALLOCATABLE                    :: iLayers(:)
    
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Model is instantiated only partially. Groundwater nodes for tile drains cannot be retrieved from a partially instantiated model.',f_iWarn,ThisProcedure)
        ALLOCATE (TDNodes(Model%GetNTileDrainNodes()))
        TDNodes = 0
        iStat   = -1
    ELSE
        CALL Model%AppGW%GetTileDrainNodesLayers(f_iTileDrain,TDNodes,iLayers)
        iStat = 0
    END IF
    
  END SUBROUTINE GetTileDrainNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF AVAILABLE HYDROGRAPH OUTPUT TYPES 
  ! -------------------------------------------------------------
  FUNCTION GetNHydrographTypes(Model) RESULT(iNHydTypes)
    CLASS(ModelType),TARGET :: Model
    INTEGER                     :: iNHydTypes
    
    !Local variables
    INTEGER,ALLOCATABLE                              :: iHydCompList(:),iHydLocTypeList(:)
    CHARACTER(LEN=f_iDataDescriptionLen),ALLOCATABLE :: cHydTypeList(:)
    CHARACTER(LEN=f_iFilePathLen),ALLOCATABLE        :: cHydFiles(:)
    
    !If inquiry model is defined
    IF (Model%lModel_ForInquiry_Defined) THEN
        iNHydTypes = Model%Model_ForInquiry%GetNHydrographTypes()
        RETURN
    END IF 
    
    !Otherwise...
    !Get a list of hydrograph types to figure out number of hydrograh types
    CALL Model%GetHydrographTypeList(cHydTypeList,iHydLocTypeList,iHydCompList,cHydFiles)
    iNHydTypes = SIZE(iHydLocTypeList)
    
  END FUNCTION GetNHydrographTypes
  
  
  ! -------------------------------------------------------------
  ! --- GET A LIST OF AVAILABLE HYDROGRAPH OUTPUT TYPES FROM INQUIRY MODEL
  ! -------------------------------------------------------------
  SUBROUTINE GetHydrographTypeList(Model,cHydTypeList,iHydLocationTypeList,iHydCompList,cHydFileList)
    CLASS(ModelType),TARGET              :: Model
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cHydTypeList(:),cHydFileList(:)
    INTEGER,ALLOCATABLE,INTENT(OUT)          :: iHydLocationTypeList(:),iHydCompList(:)
    
    !Local variables
    INTEGER                                          :: iErrorCode,iCount,iDim,iHydLocationTypeList_Local(10),iHydCompList_Local(10)
    CHARACTER(LEN=f_iDataDescriptionLen)             :: cHydTypeList_Local(10)
    CHARACTER(LEN=f_iFilePathLen)                    :: cHydFileList_Local(10)    
    INTEGER,ALLOCATABLE                              :: iHydLocationTypeList_Work(:)
    CHARACTER(LEN=f_iDataDescriptionLen),ALLOCATABLE :: cHydTypeList_Work(:)
    CHARACTER(LEN=f_iFilePathLen),ALLOCATABLE        :: cHydFileList_Work(:)
        
    !If inquiry model is defined
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetHydrographTypeList(cHydTypeList,iHydLocationTypeList)
        ALLOCATE (cHydFileList(0))
        RETURN
    END IF  
    
    !Otherwise...
    !Initialize
    iCount = 0
    
    !Get hydrograph type list from GW component
    CALL Model%AppGW%GetHydrographTypeList(cHydTypeList_Work,iHydLocationTypeList_Work,cHydFileList_Work)
    iDim                                             = SIZE(cHydTypeList_Work)
    cHydTypeList_Local(iCount+1:iCount+iDim)         = cHydTypeList_Work
    iHydLocationTypeList_Local(iCount+1:iCount+iDim) = iHydLocationTypeList_Work
    iHydCompList_Local(iCount+1:iCount+iDim)         = f_iGWComp
    cHydFileList_Local(iCount+1:iCount+iDim)         = cHydFileList_Work
    iCount                                           = iCount + iDim
    
    !Get hydrograph type list from stream component
    CALL Model%AppStream%GetHydrographTypeList(cHydTypeList_Work,iHydLocationTypeList_Work,cHydFileList_Work)
    iDim                                             = SIZE(cHydTypeList_Work)
    cHydTypeList_Local(iCount+1:iCount+iDim)         = cHydTypeList_Work
    iHydLocationTypeList_Local(iCount+1:iCount+iDim) = iHydLocationTypeList_Work
    iHydCompList_Local(iCount+1:iCount+iDim)         = f_iStrmComp
    cHydFileList_Local(iCount+1:iCount+iDim)         = cHydFileList_Work
    iCount                                           = iCount + iDim
    
    !Store data in return variables
    DEALLOCATE (cHydTypeList , iHydLocationTypeList , iHydCompList , cHydFileList , STAT=iErrorCode)
    ALLOCATE (cHydTypeList(iCount) , iHydLocationTypeList(iCount) , iHydCompList(iCount) , cHydFileList(iCount))
    cHydTypeList         = cHydTypeList_Local(1:iCount)
    iHydLocationTypeList = iHydLocationTypeList_Local(1:iCount)
    iHydCompList         = iHydCompList_Local(1:iCount)
    cHydFileList         = cHydFileList_Local(1:iCount)
    
  END SUBROUTINE GetHydrographTypeList
  
    
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF A SPECIFIC TYPE OF HYDROGRAPHS
  ! -------------------------------------------------------------
  FUNCTION GetNHydrographs(Model,iLocationType) RESULT(NHydrographs)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iLocationType
    INTEGER                     :: NHydrographs
    
    !Proceed according to location type
    SELECT CASE (iLocationType)
        CASE (f_iLocationType_GWHeadObs)
            IF (Model%lModel_ForInquiry_Defined) THEN
                NHydrographs = Model%Model_ForInquiry%iNGWHeadObs
            ELSE
                NHydrographs = Model%AppGW%GetNHydrographs(iLocationType)
            END IF
            
          
        CASE (f_iLocationType_SubsidenceObs)
            IF (Model%lModel_ForInquiry_Defined) THEN
                NHydrographs = Model%Model_ForInquiry%iNSubsidenceObs
            ELSE
                NHydrographs = Model%AppGW%GetNHydrographs(iLocationType)
            END IF
            
          
        CASE (f_iLocationType_TileDrainObs)
            IF (Model%lModel_ForInquiry_Defined) THEN
                NHydrographs = Model%Model_ForInquiry%iNTileDrainObs
            ELSE
                NHydrographs = Model%AppGW%GetNHydrographs(iLocationType)
            END IF
            
          
        CASE (f_iLocationType_StrmHydObs)
            IF (Model%lModel_ForInquiry_Defined) THEN
                NHydrographs = Model%Model_ForInquiry%iNStrmHydObs
            ELSE
                NHydrographs = Model%AppStream%GetNHydrographs()
            END IF
            
    END SELECT 
    
  END FUNCTION GetNHydrographs
  
  
  ! -------------------------------------------------------------
  ! --- GET HYDROGRAPH IDS FOR A GIVEN TYPE OF HYDROGRAPH
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetHydrographIDs(Model,iLocationType,IDs)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(IN)          :: iLocationType
    INTEGER,INTENT(OUT)         :: IDs(:)
    
    !Retrieve data from inquiry model
    IF (Model%lModel_ForInquiry_Defined) THEN
        SELECT CASE (iLocationType)
            CASE (f_iLocationType_GWHeadObs)
                IDs = Model%Model_ForInquiry%iGWHeadObsIDs
                      
            CASE (f_iLocationType_SubsidenceObs)
                IDs = Model%Model_ForInquiry%iSubsidenceObsIDs
                
            CASE (f_iLocationType_TileDrainObs)
                IDs = Model%Model_ForInquiry%iTileDrainObsIDs
                
            CASE (f_iLocationType_StrmHydObs)
                IDs = Model%Model_ForInquiry%iStrmHydObsIDs   !The stream component is not instantiated for a model loaded from the inquiry data file
        END SELECT 
            
    !Retrieve data from full model
    ELSE
        SELECT CASE (iLocationType)
            CASE (f_iLocationType_GWHeadObs , f_iLocationType_SubsidenceObs , f_iLocationType_TileDrainObs)
                CALL Model%AppGW%GetHydrographIDs(iLocationType,IDs) 
                      
            CASE (f_iLocationType_StrmHydObs)
                CALL Model%AppStream%GetHydrographIDs(IDs)         
        END SELECT 
    END IF

  END SUBROUTINE GetHydrographIDs
  
  
  ! -------------------------------------------------------------
  ! --- GET HYDROGRAPH FOR A GIVEN HYDROGRAPH INDEX 
  ! -------------------------------------------------------------
  SUBROUTINE GetHydrograph(Model,iLocationType,iLocationIndex,iLayer,rFact_LT,rFact_VL,cBeginDate,cEndDate,cInterval,iDataUnitType,rDates,rValues,iStat)
    CLASS(ModelType),TARGET     :: Model
    CHARACTER(LEN=*),INTENT(IN)     :: cBeginDate,cEndDate,cInterval
    INTEGER,INTENT(IN)              :: iLocationType,iLocationIndex,iLayer
    REAL(8),INTENT(IN)              :: rFact_LT,rFact_VL
    REAL(8),ALLOCATABLE,INTENT(OUT) :: rDates(:),rValues(:)
    INTEGER,INTENT(OUT)             :: iDataUnitType,iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+13),PARAMETER :: ThisProcedure = ModName // 'GetHydrograph'

    !If inquiry model is defined
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetHydrograph(Model%TimeStep,Model%AppGrid%NNodes,iLocationType,iLocationIndex,iLayer,rFact_LT,rFact_VL,cBeginDate,cEndDate,cInterval,iDataUnitType,rDates,rValues,iStat)
        RETURN
    END IF

    !Otherwise...
    SELECT CASE (iLocationType)
        CASE (f_iLocationType_Node , f_iLocationType_GWHeadObs , f_iLocationType_SubsidenceObs , f_iLocationType_TileDrainObs)
            CALL Model%AppGW%GetHydrograph(Model%TimeStep,Model%AppGrid%NNodes,iLocationType,iLocationIndex,iLayer,rFact_LT,rFact_VL,cBeginDate,cEndDate,cInterval,iDataUnitType,rDates,rValues,iStat)

        CASE (f_iLocationType_StrmHydObs)
            CALL Model%AppStream%GetHydrograph(Model%TimeStep,iLocationIndex,rFact_LT,rFact_VL,cBeginDate,cEndDate,cInterval,iDataUnitType,rDates,rValues,iStat)

        !No other location type has hydrographs (before, iStat and the hydrograph were left undefined)
        CASE DEFAULT
            CALL Model%Logger%SetLastMessage('Requested hydrograph data is not part of the model output!',f_iFatal,ThisProcedure)
            iStat = -1
    END SELECT
        
  END SUBROUTINE GetHydrograph
  
  
  ! -------------------------------------------------------------
  ! --- GET X-Y COORDINATES OF A SPECIFIC TYPE OF HYDROGRAPHS
  ! -------------------------------------------------------------
  SUBROUTINE GetHydrographCoordinates(Model,iLocationType,X,Y,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iLocationType
    REAL(8),INTENT(OUT)         :: X(:),Y(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+24),PARAMETER :: ThisProcedure = ModName // 'GetHydrographCoordinates'
    
    !Is this full model or model for inquiry
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Model is instantiated only partially. Hydrograph print-out coordinates cannot be retrieved from a partially instantiated model.',f_iWarn,ThisProcedure)
        X     = 0.0
        Y     = 0.0
        iStat = -1
        RETURN
    ELSE
        iStat = 0
    END IF
    
    !Proceed according to location type
    SELECT CASE (iLocationType)
        CASE (f_iLocationType_GWHeadObs , f_iLocationType_SubsidenceObs , f_iLocationType_TileDrainObs)
            CALL Model%AppGW%GetHydrographCoordinates(iLocationType,Model%AppGrid%X,Model%AppGrid%Y,X,Y)
          
        CASE (f_iLocationType_StrmHydObs)
            CALL Model%AppStream%GetHydrographCoordinates(Model%StrmGWConnector,Model%AppGrid%X,Model%AppGrid%Y,X,Y)
            
    END SELECT 
    
  END SUBROUTINE GetHydrographCoordinates
  
  
  ! -------------------------------------------------------------
  ! --- GET SIMULATION TIME RELATED DATA FROM Model OBJECT
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetTimeSpecs(Model,TimeStep,nTime)
    CLASS(ModelType),TARGET,INTENT(IN)    :: Model
    TYPE(TimeStepType),INTENT(OUT) :: TimeStep
    INTEGER,INTENT(OUT)            :: nTime
    
    TimeStep = Model%TimeStep
    nTime    = Model%NTIME

  END SUBROUTINE GetTimeSpecs
  
  
  ! -------------------------------------------------------------
  ! --- GET CURRENT SIMULATION DATE AND TIME
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetCurrentDateAndTime(Model,cCurrentDateAndTime)
    CLASS(ModelType),TARGET,INTENT(IN)  :: Model
    CHARACTER(LEN=*),INTENT(OUT) :: cCurrentDateAndTime
    
    cCurrentDateAndTime = Model%TimeStep%CurrentDateAndTime

  END SUBROUTINE GetCurrentDateAndTime
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF AVAILABLE BUDGET OUTPUTS
  ! -------------------------------------------------------------
  FUNCTION GetBudget_N(Model) RESULT(iNBudgets)
    CLASS(ModelType),TARGET :: Model
    INTEGER                     :: iNBudgets
    
    !Local variables
    INTEGER,ALLOCATABLE                              :: iBudgetTypeList(:),iBudgetCompList(:),iBudgetLocationTypeList(:)
    CHARACTER(LEN=f_iDataDescriptionLen),ALLOCATABLE :: cBudgetList(:)
    CHARACTER(LEN=f_iFilePathLen),ALLOCATABLE        :: cFilesDummy(:)
    
    !If inquiry model is defined
    IF (Model%lModel_ForInquiry_Defined) THEN
        iNBudgets = Model%Model_ForInquiry%GetBudget_N()
        
    !Otherwise...
    ELSE
        CALL Model%GetBudget_List(cBudgetList,iBudgetTypeList,iBudgetCompList,iBudgetLocationTypeList,cFilesDummy)
        iNBudgets = SIZE(cBudgetList)        
    END IF    
    
  END FUNCTION GetBudget_N
    
  
  ! -------------------------------------------------------------
  ! --- GET THE LIST OF AVAILABLE BUDGET OUTPUTS 
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_List(Model,cBudgetList,iBudgetTypeList,iBudgetCompList,iBudgetLocationTypeList,cBudgetFiles)
    CLASS(ModelType),TARGET               :: Model
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT)  :: cBudgetList(:)
    INTEGER,ALLOCATABLE,INTENT(OUT)           :: iBudgetTypeList(:),iBudgetCompList(:),iBudgetLocationTypeList(:)
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT)  :: cBudgetFiles(:)
    
    !Local variables
    INTEGER                                          :: iCount,iDim,iTypeList(20),iCompList(20),iLocationTypeList(20)
    CHARACTER(LEN=f_iFilePathLen)                    :: cFiles(20)
    CHARACTER(LEN=f_iDataDescriptionLen)             :: cDescriptions(20)
    INTEGER,ALLOCATABLE                              :: iBudgetTypeList_Local(:),iBudgetLocationTypeList_Local(:)
    CHARACTER(LEN=f_iDataDescriptionLen),ALLOCATABLE :: cBudgetDescriptions_Local(:)
    CHARACTER(LEN=f_iFilePathLen),ALLOCATABLE        :: cBudgetFiles_Local(:)
    
    !If inquiry model is defined
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetBudget_List(cBudgetList,iBudgetTypeList,iBudgetCompList,iBudgetLocationTypeList)
        RETURN 
    END IF

    !Otherwise...
    !Initialize
    iCount = 0
    
    !Budget list for gw
    CALL Model%AppGW%GetBudget_List(iBudgetTypeList_Local,iBudgetLocationTypeList_Local,cBudgetDescriptions_Local,cBudgetFiles_Local)
    iDim = SIZE(iBudgetTypeList_Local)
    IF (iDim .GT. 0) THEN
        iTypeList(iCount+1:iCount+iDim)         = iBudgetTypeList_Local
        iCompList(iCount+1:iCount+iDim)         = f_iGWComp
        iLocationTypeList(iCount+1:iCount+iDim) = iBudgetLocationTypeList_Local
        cFiles(iCount+1:iCount+iDim)            = cBudgetFiles_Local
        cDescriptions(iCount+1:iCount+iDim)     = cBudgetDescriptions_Local
        iCount                                  = iCount + iDim
    END IF
    
    !Budget list for streams
    CALL Model%AppStream%GetBudget_List(iBudgetTypeList_Local,iBudgetLocationTypeList_Local,cBudgetDescriptions_Local,cBudgetFiles_Local)
    iDim = SIZE(iBudgetTypeList_Local)
    IF (iDim .GT. 0) THEN
        iTypeList(iCount+1:iCount+iDim)         = iBudgetTypeList_Local
        iCompList(iCount+1:iCount+iDim)         = f_iStrmComp
        iLocationTypeList(iCount+1:iCount+iDim) = iBudgetLocationTypeList_Local
        cFiles(iCount+1:iCount+iDim)            = cBudgetFiles_Local
        cDescriptions(iCount+1:iCount+iDim)     = cBudgetDescriptions_Local
        iCount                                  = iCount + iDim
    END IF
    
    !Budget list for root zone
    CALL Model%RootZone%GetBudget_List(iBudgetTypeList_Local,iBudgetLocationTypeList_Local,cBudgetDescriptions_Local,cBudgetFiles_Local)
    iDim = SIZE(iBudgetTypeList_Local)
    IF (iDim .GT. 0) THEN
        iTypeList(iCount+1:iCount+iDim)         = iBudgetTypeList_Local
        iCompList(iCount+1:iCount+iDim)         = f_iRootZoneComp
        iLocationTypeList(iCount+1:iCount+iDim) = iBudgetLocationTypeList_Local
        cFiles(iCount+1:iCount+iDim)            = cBudgetFiles_Local
        cDescriptions(iCount+1:iCount+iDim)     = cBudgetDescriptions_Local
        iCount                                  = iCount + iDim
    END IF
    
    !Budget list for unsaturated zone
    CALL Model%AppUnsatZone%GetBudget_List(iBudgetTypeList_Local,iBudgetLocationTypeList_Local,cBudgetDescriptions_Local,cBudgetFiles_Local)
    iDim = SIZE(iBudgetTypeList_Local)
    IF (iDim .GT. 0) THEN
        iTypeList(iCount+1:iCount+iDim)         = iBudgetTypeList_Local
        iCompList(iCount+1:iCount+iDim)         = f_iUnsatZoneComp
        iLocationTypeList(iCount+1:iCount+iDim) = iBudgetLocationTypeList_Local
        cFiles(iCount+1:iCount+iDim)            = cBudgetFiles_Local
        cDescriptions(iCount+1:iCount+iDim)     = cBudgetDescriptions_Local
        iCount                                  = iCount + iDim
    END IF
    
    !Budget list for lakes
    CALL Model%AppLake%GetBudget_List(iBudgetTypeList_Local,iBudgetLocationTypeList_Local,cBudgetDescriptions_Local,cBudgetFiles_Local)
    iDim = SIZE(iBudgetTypeList_Local)
    IF (iDim .GT. 0) THEN
        iTypeList(iCount+1:iCount+iDim)         = iBudgetTypeList_Local
        iCompList(iCount+1:iCount+iDim)         = f_iLakeComp
        iLocationTypeList(iCount+1:iCount+iDim) = iBudgetLocationTypeList_Local
        cFiles(iCount+1:iCount+iDim)            = cBudgetFiles_Local
        cDescriptions(iCount+1:iCount+iDim)     = cBudgetDescriptions_Local
        iCount                                  = iCount + iDim
    END IF
    
    !Budget list for small watersheds
    CALL Model%AppSWShed%GetBudget_List(iBudgetTypeList_Local,iBudgetLocationTypeList_Local,cBudgetDescriptions_Local,cBudgetFiles_Local)
    iDim = SIZE(iBudgetTypeList_Local)
    IF (iDim .GT. 0) THEN
        iTypeList(iCount+1:iCount+iDim)         = iBudgetTypeList_Local
        iCompList(iCount+1:iCount+iDim)         = f_iSWShedComp
        iLocationTypeList(iCount+1:iCount+iDim) = iBudgetLocationTypeList_Local
        cFiles(iCount+1:iCount+iDim)            = cBudgetFiles_Local
        cDescriptions(iCount+1:iCount+iDim)     = cBudgetDescriptions_Local
        iCount                                  = iCount + iDim
    END IF

    !Store information in return arguments
    ALLOCATE (iBudgetTypeList(iCount) , iBudgetCompList(iCount) , iBudgetLocationTypeList(iCount) , cBudgetList(iCount) , cBudgetFiles(iCount))
    iBudgetTypeList         = iTypeList(1:iCount)
    iBudgetCompList         = iCompList(1:iCount)
    iBudgetLocationTypeList = iLocationTypeList(1:iCount) 
    cBudgetList             = cDescriptions(1:iCount)
    cBudgetFiles            = cFiles(1:iCount)

  END SUBROUTINE GetBudget_List
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF COLUMNS (EXCLUDING TIME COLUMN) FOR A BUDGET FROM THE INQUIRY MODEL
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_NColumns(Model,iBudgetType,iLocationIndex,iNCols,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iBudgetType,iLocationIndex
    INTEGER,INTENT(OUT)         :: iNCols,iStat
    
    !If inquiry model is defined
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetBudget_NColumns(iBudgetType,iLocationIndex,iNCols,iStat)
        RETURN
    END IF

    !Otherwise...
    !Call the appropriate component to retrieve number of columns
    SELECT CASE (iBudgetType)
        !GW Budget
        CASE (f_iBudgetType_GW)
            CALL Model%AppGW%GetBudget_NColumns(iLocationIndex,iNCols,iStat)
            
        !Budgets for streams
        CASE (f_iBudgetType_StrmNode , f_iBudgetType_StrmReach , f_iBudgetType_DiverDetail)
            CALL Model%AppStream%GetBudget_NColumns(iBudgetType,iLocationIndex,iNCols,iStat)
        
        !Budgets for root zone
        CASE (f_iBudgetType_RootZone , f_iBudgetType_LWU , f_iBudgetType_NonPondedCrop_RZ , f_iBudgetType_NonPondedCrop_LWU  , f_iBudgetType_PondedCrop_RZ , f_iBudgetType_PondedCrop_LWU)
            CALL Model%RootZone%GetBudget_NColumns(iBudgetType,iLocationIndex,iNCols,iStat)
        
        !Unsaturated zone budget
        CASE (f_iBudgetType_UnsatZone)
            CALL Model%AppUnsatZone%GetBudget_NColumns(iLocationIndex,iNCols,iStat)
        
        !Lake budget
        CASE (f_iBudgetType_Lake)
            CALL Model%AppLake%GetBudget_NColumns(iLocationIndex,iNCols,iStat)
        
        !Budget list for small watersheds
        CASE (f_iBudgetType_SWShed)
            CALL Model%AppSWShed%GetBudget_NColumns(iLocationIndex,iNCols,iStat)


        !Budget types the model does not have (before, iStat and the results were left undefined)
        CASE DEFAULT
            iNCols = 0
            CALL Model%Logger%SetLastMessage('Specified budget is not part of the model output!',f_iFatal,ModName//'GetBudget_NColumns')
            iStat = -1
    END SELECT
       
  END SUBROUTINE GetBudget_NColumns
  
  
  ! -------------------------------------------------------------
  ! --- GET BUDGET COLUMN TITLES FOR A BUDGET
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_ColumnTitles(Model,iBudgetType,iLocationIndex,cUnitLT,cUnitAR,cUnitVL,cColTitles,iStat)
    CLASS(ModelType),TARGET              :: Model
    INTEGER,INTENT(IN)                       :: iBudgetType,iLocationIndex
    CHARACTER(LEN=*),INTENT(IN)              :: cUnitLT,cUnitAR,cUnitVL
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cColTitles(:)
    INTEGER,INTENT(OUT)                      :: iStat
    
    !If inquiry model is defined
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetBudget_ColumnTitles(iBudgetType,iLocationIndex,cUnitLT,cUnitAR,cUnitVL,cColTitles,iStat)
        RETURN
    END IF
    
    !Otherwise...
    !Call the appropriate component to retrieve number of columns
    SELECT CASE (iBudgetType)
        !GW Budget
        CASE (f_iBudgetType_GW)
            CALL Model%AppGW%GetBudget_ColumnTitles(iLocationIndex,cUnitLT,cUnitAR,cUnitVL,cColTitles,iStat)
            
        !Budgets for streams
        CASE (f_iBudgetType_StrmNode , f_iBudgetType_StrmReach , f_iBudgetType_DiverDetail)
            CALL Model%AppStream%GetBudget_ColumnTitles(iBudgetType,iLocationIndex,cUnitLT,cUnitAR,cUnitVL,cColTitles,iStat)
        
        !Budgets for root zone
        CASE (f_iBudgetType_RootZone , f_iBudgetType_LWU , f_iBudgetType_NonPondedCrop_RZ , f_iBudgetType_NonPondedCrop_LWU  , f_iBudgetType_PondedCrop_RZ , f_iBudgetType_PondedCrop_LWU)
            CALL Model%RootZone%GetBudget_ColumnTitles(iBudgetType,iLocationIndex,cUnitLT,cUnitAR,cUnitVL,cColTitles,iStat)
        
        !Unsaturated zone budget
        CASE (f_iBudgetType_UnsatZone)
            CALL Model%AppUnsatZone%GetBudget_ColumnTitles(iLocationIndex,cUnitLT,cUnitAR,cUnitVL,cColTitles,iStat)
        
        !Lake budget
        CASE (f_iBudgetType_Lake)
            CALL Model%AppLake%GetBudget_ColumnTitles(iLocationIndex,cUnitLT,cUnitAR,cUnitVL,cColTitles,iStat)
        
        !Budget list for small watersheds
        CASE (f_iBudgetType_SWShed)
            CALL Model%AppSWShed%GetBudget_ColumnTitles(iLocationIndex,cUnitLT,cUnitAR,cUnitVL,cColTitles,iStat)


        !Budget types the model does not have (before, iStat and the results were left undefined)
        CASE DEFAULT
            CALL Model%Logger%SetLastMessage('Specified budget is not part of the model output!',f_iFatal,ModName//'GetBudget_ColumnTitles')
            iStat = -1
    END SELECT
        
  END SUBROUTINE GetBudget_ColumnTitles
  
  
  ! -------------------------------------------------------------
  ! --- WHOLE WATER (OR CALENDAR) YEARS IN A PERIOD, FOR ANNUAL AND MONTHLY AVERAGE BUDGET VALUES
  ! -------------------------------------------------------------
  SUBROUTINE GetWholeYears(Model,cBeginDate,cEndDate,lForCalendarYear,cYearStart,cAdjustedBeginDate,cAdjustedEndDate)
    CLASS(ModelType),INTENT(IN)                   :: Model
    CHARACTER(LEN=*),INTENT(IN)                   :: cBeginDate,cEndDate
    LOGICAL,INTENT(IN)                            :: lForCalendarYear
    CHARACTER(LEN=f_iTimeStampLength),INTENT(OUT) :: cYearStart          !Start of the first whole year (e.g. 09/30/1990_24:00)
    CHARACTER(LEN=f_iTimeStampLength),INTENT(OUT) :: cAdjustedBeginDate  !End of the first simulation time step in that year
    CHARACTER(LEN=f_iTimeStampLength),INTENT(OUT) :: cAdjustedEndDate    !End of the last whole year (e.g. 09/30/1995_24:00)
    
    !Local variables
    INTEGER                           :: iDay,iMonth,iYear,iJulianDate
    CHARACTER(LEN=f_iTimeStampLength) :: cBeginDate_Local,cEndDate_Local,cSimBeginDate
    
    !Simulation period: it ends at the simulation ending date; the current date is its beginning only
    !until the model is simulated (a model loaded for simulation can be queried after its run)
    cSimBeginDate = IncrementTimeStamp(Model%TimeStep%EndDateAndTime,Model%TimeStep%DeltaT_InMinutes,-Model%NTIME)
    
    !First year starts in the month (Oct, or Jan for calendar years) of the beginning date or after it
    IF (cBeginDate .TSLT. cSimBeginDate) THEN
        cBeginDate_Local = cSimBeginDate
    ELSE
        cBeginDate_Local = cBeginDate
    END IF
    iMonth = ExtractMonth(cBeginDate_Local)
    iYear  = ExtractYear(cBeginDate_Local)
    IF (lForCalendarYear) THEN
        IF (iMonth .NE. 1) iYear = iYear + 1
        iDay   = 31
        iMonth = 12
        iYear  = iYear - 1
    ELSE
        IF (iMonth .GT. 10) iYear = iYear + 1
        iDay   = 30
        iMonth = 9
    END IF
    CALL DayMonthYearToJulianDate(iDay,iMonth,iYear,iJulianDate)
    iJulianDate = iJulianDate + 1  !Add 1 because above procedure returns Julian date for 1 day before what we want
    cYearStart  = JulianDateAndMinutesToTimeStamp(iJulianDate,0)
    
    !The first output time stamp of the year is the end of its first time step (10/31 for a monthly model, 10/01 for a daily one);
    !if the period starts later in that month, the first whole year is the next one
    cAdjustedBeginDate = IncrementTimeStamp(cYearStart,Model%TimeStep%DeltaT_InMinutes,1)
    IF (cAdjustedBeginDate .TSLT. cBeginDate_Local) THEN
        CALL DayMonthYearToJulianDate(iDay,iMonth,iYear+1,iJulianDate)
        cYearStart         = JulianDateAndMinutesToTimeStamp(iJulianDate+1,0)
        cAdjustedBeginDate = IncrementTimeStamp(cYearStart,Model%TimeStep%DeltaT_InMinutes,1)
    END IF
    
    !Last year ends in Sep (Dec for calendar years) of the ending date or before it
    cEndDate_Local = Model%TimeStep%EndDateAndTime
    IF (.NOT. (cEndDate .TSGT. cEndDate_Local)) cEndDate_Local = cEndDate
    iMonth = ExtractMonth(cEndDate_Local)
    iYear  = ExtractYear(cEndDate_Local)
    IF (lForCalendarYear) THEN
        iDay = 31
        IF (iMonth .NE. 12) THEN
            iYear  = iYear - 1
            iMonth = 12
        END IF
    ELSE
        iDay = 30
        IF (iMonth .NE. 9) THEN
            IF (iMonth .LT. 9) iYear = iYear - 1
            iMonth = 9
        END IF
    END IF
    CALL DayMonthYearToJulianDate(iDay,iMonth,iYear,iJulianDate)
    iJulianDate      = iJulianDate + 1  !Add 1 because above procedure returns Julian date for 1 day before what we want
    cAdjustedEndDate = JulianDateAndMinutesToTimeStamp(iJulianDate,0)
    
  END SUBROUTINE GetWholeYears


  ! -------------------------------------------------------------
  ! --- GET AVERAGE MONTHLY BUDGET OUTPUTS FROM A BUDGET FILE FOR A SELECTED LOCATION
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_MonthlyAverageFlows(Model,iBudgetType,iLocationIndex,iLUType,iSWShedBudType,cBeginDate,cEndDate,rFactVL,rFlows,rSDFlows,cFlowNames,iStat)
    CLASS(ModelType),TARGET              :: Model
    INTEGER,INTENT(IN)                       :: iBudgetType,iLocationIndex,iLUType,iSWShedBudType
    CHARACTER(LEN=*),INTENT(IN)              :: cBeginDate,cEndDate
    REAL(8),INTENT(IN)                       :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)          :: rFlows(:,:),rSDFlows(:,:)     !Flows are return in (column,month) format
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cFlowNames(:)
    INTEGER,INTENT(OUT)                      :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+29) :: ThisProcedure = ModName // 'GetBudget_MonthlyAverageFlows'
    INTEGER                      :: iNCols,iNYears,indxTime,indxCol,iErrorCode,iDay,iMonth,iYear,iJulianDate, &
                                    iDeltaT_InMinutes
    REAL(8)                      :: rDummy,rDiff  
    CHARACTER                    :: cBeginDate_Local*(f_iTimeStampLength),cEndDate_Local*(f_iTimeStampLength)    , &
                                    cAdjustedBeginDate*(f_iTimeStampLength),cYearStart*(f_iTimeStampLength),cAdjustedEndDate*(f_iTimeStampLength)
    REAL(8),ALLOCATABLE          :: rFlowsWork(:,:)
    
    !Whole water (or calendar) years in the requested period
    CALL GetWholeYears(Model,cBeginDate,cEndDate,.FALSE.,cYearStart,cAdjustedBeginDate,cAdjustedEndDate)
    
    !Make sure we have at least 1 year to process
    CALL CTimeStep_To_RTimeStep('1MON',rDummy,iDeltaT_InMinutes,iStat)
    IF (NPeriods(iDeltaT_InMinutes,cYearStart,cAdjustedEndDate) .LT. 12) THEN
                    CALL Model%Logger%SetLastMessage('At least 1 year of simulation period must be selected to obtain monthly average Budget flows!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF   
    
    !If inquiry model is defined
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetBudget_MonthlyAverageFlows(iBudgetType,iLocationIndex,iLUType,iSWShedBudType,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlows,rSDFlows,cFlowNames,iStat)
        RETURN
    END IF
    
    !Otherwise...
    !Get monthly flows from the appropriate component 
    SELECT CASE (iBudgetType)
        !GW Budget
        CASE (f_iBudgetType_GW)
            CALL Model%AppGW%GetBudget_MonthlyFlows(iLocationIndex,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlowsWork,cFlowNames,iStat)
            
        !Budgets for streams
        CASE (f_iBudgetType_StrmNode , f_iBudgetType_StrmReach , f_iBudgetType_DiverDetail)
            CALL Model%AppStream%GetBudget_MonthlyFlows(iBudgetType,iLocationIndex,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlowsWork,cFlowNames,iStat)
        
        !Budgets for root zone
        CASE (f_iBudgetType_RootZone , f_iBudgetType_LWU , f_iBudgetType_NonPondedCrop_RZ , f_iBudgetType_NonPondedCrop_LWU  , f_iBudgetType_PondedCrop_RZ , f_iBudgetType_PondedCrop_LWU)
            CALL Model%RootZone%GetBudget_MonthlyFlows(iBudgetType,iLUType,iLocationIndex,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlowsWork,cFlowNames,iStat)
        
        !Unsaturated zone budget
        CASE (f_iBudgetType_UnsatZone)
            CALL Model%AppUnsatZone%GetBudget_MonthlyFlows(iLocationIndex,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlowsWork,cFlowNames,iStat)
        
        !Lake budget
        CASE (f_iBudgetType_Lake)
            CALL Model%AppLake%GetBudget_MonthlyFlows(iLocationIndex,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlowsWork,cFlowNames,iStat)
        
        !Budget list for small watersheds
        CASE (f_iBudgetType_SWShed)
            CALL Model%AppSWShed%GetBudget_MonthlyFlows(iSWShedBudType,iLocationIndex,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlowsWork,cFlowNames,iStat)


        !Budget types the model does not have (before, iStat and the results were left undefined)
        CASE DEFAULT
            CALL Model%Logger%SetLastMessage('Specified budget is not part of the model output!',f_iFatal,ModName//'GetBudget_MonthlyAverageFlows')
            iStat = -1
    END SELECT
    IF (iStat .NE. 0) RETURN
        
    !Compute average flows
    iNCols = SIZE(cFlowNames)
    ALLOCATE (rFlows(iNCols,12))
    rFlows  = 0.0
    iMonth  = 1
    iNYears = 0
    DO indxTime=1,SIZE(rFlowsWork,DIM=2)
        DO indxCol=1,iNCols
            rFlows(indxCol,iMonth) = rFlows(indxCol,iMonth) + rFlowsWork(indxCol,indxTime)
        END DO
        iMonth = iMonth + 1
        IF (iMonth .EQ. 13) THEN
            iMonth  = 1
            iNYears = iNYears + 1
        END IF
    END DO
    rFlows = rFlows / REAL(iNYears , 8)
    
    !Compute error bounds
    ALLOCATE (rSDFlows(iNCols,12))
    rSDFlows = 0.0
    iMonth   = 1
    DO indxTime=1,SIZE(rFlowsWork,DIM=2)
        DO indxCol=1,iNCols
            rDiff                    = rFlowsWork(indxCol,indxTime) - rFlows(indxCol,iMonth) 
            rSDFlows(indxCol,iMonth) = rSDFlows(indxCol,iMonth) + rDiff * rDiff
        END DO
        iMonth = iMonth + 1
        IF (iMonth .EQ. 13) iMonth = 1
    END DO
    rSDFlows = SQRT(rSDFlows / REAL(iNYears , 8))
    
    !Clear memory
    DEALLOCATE (rFlowsWork , STAT=iErrorCode)
           
  END SUBROUTINE GetBudget_MonthlyAverageFlows
  
    
  ! -------------------------------------------------------------
  ! --- GET ANNUAL BUDGET OUTPUTS FROM A BUDGET FILE FOR A SELECTED LOCATION
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_AnnualFlows(Model,iBudgetType,iLocationIndex,iLUType,iSWShedBudType,cBeginDate,cEndDate,lForCalendarYear,rFactVL,rFlows,cFlowNames,iOutputYears,iStat)
    CLASS(ModelType),TARGET              :: Model
    INTEGER,INTENT(IN)                       :: iBudgetType,iLocationIndex,iLUType,iSWShedBudType
    CHARACTER(LEN=*),INTENT(IN)              :: cBeginDate,cEndDate
    LOGICAL,INTENT(IN)                       :: lForCalendarYear
    REAL(8),INTENT(IN)                       :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)          :: rFlows(:,:)    !rFlows is in (column,month) format
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cFlowNames(:)
    INTEGER,ALLOCATABLE,INTENT(OUT)          :: iOutputYears(:)
    INTEGER,INTENT(OUT)                      :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+21) :: ThisProcedure = ModName // 'GetBudget_AnnualFlows'
    INTEGER                      :: indx,iDay,iMonth,iYear,iJulianDate,iDELTAT_InMinutes,iNCols,indxTime,     &
                                    iNYears,iYearBegin,iYearEnd,iErrorCode
    CHARACTER                    :: cBeginDate_Local*(f_iTimeStampLength),cEndDate_Local*(f_iTimeStampLength),    &
                                    cAdjustedBeginDate*(f_iTimeStampLength),cYearStart*(f_iTimeStampLength),cAdjustedEndDate*(f_iTimeStampLength)
    REAL(8)                      :: rDummy
    REAL(8),ALLOCATABLE          :: rFlowsWork(:,:)
    
    !Whole water (or calendar) years in the requested period
    CALL GetWholeYears(Model,cBeginDate,cEndDate,lForCalendarYear,cYearStart,cAdjustedBeginDate,cAdjustedEndDate)
    
    !Make sure we have at least 1 year to process
    CALL CTimeStep_To_RTimeStep('1YEAR',rDummy,iDELTAT_InMinutes,iStat)
    IF (NPeriods(iDELTAT_InMinutes,cYearStart,cAdjustedEndDate) .LT. 1) THEN
        IF (lForCalendarYear) THEN
                            CALL Model%Logger%SetLastMessage('At least 1 calendar year of simulation period must be selected to obtain annual budget flows!',f_iFatal,ThisProcedure)
        ELSE
                            CALL Model%Logger%SetLastMessage('At least 1 water year of simulation period must be selected to obtain annual budget flows!',f_iFatal,ThisProcedure)
        END IF
        iStat = -1
        RETURN
    END IF   
    
    !Compile water years for output
    IF (lForCalendarYear) THEN
        iYearBegin = ExtractYear(cAdjustedBeginDate)
    ELSE
        iYearBegin = ExtractYear(cAdjustedBeginDate) + 1
    END IF
    iYearEnd = ExtractYear(cAdjustedEndDate)
    iNYears  = iYearEnd - iYearBegin + 1
    ALLOCATE (iOutputYears(iNYears))
    iOutputYears = [(indx,indx=iYearBegin,iYearEnd)]

    !If inquiry model is defined
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetBudget_AnnualFlows(iBudgetType,iLocationIndex,iLUType,iSWShedBudType,iNYears,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlows,cFlowNames,iStat)
        RETURN
    END IF
    
    !Otherwise...         
    !Retrieve monthly data from the appropriate component 
    SELECT CASE (iBudgetType)
        !GW Budget
        CASE (f_iBudgetType_GW)
            CALL Model%AppGW%GetBudget_MonthlyFlows(iLocationIndex,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlowsWork,cFlowNames,iStat)
            
        !Budgets for streams
        CASE (f_iBudgetType_StrmNode , f_iBudgetType_StrmReach , f_iBudgetType_DiverDetail)
            CALL Model%AppStream%GetBudget_MonthlyFlows(iBudgetType,iLocationIndex,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlowsWork,cFlowNames,iStat)
        
        !Budgets for root zone; these ones are retrieved directly as annual flows to avoid double-counting LWU flow terms during accumulation
        CASE (f_iBudgetType_RootZone , f_iBudgetType_LWU , f_iBudgetType_NonPondedCrop_RZ , f_iBudgetType_NonPondedCrop_LWU  , f_iBudgetType_PondedCrop_RZ , f_iBudgetType_PondedCrop_LWU)
            CALL Model%RootZone%GetBudget_AnnualFlows(iBudgetType,iLUType,iLocationIndex,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlows,cFlowNames,iStat)
            RETURN
            
        !Unsaturated zone budget
        CASE (f_iBudgetType_UnsatZone)
            CALL Model%AppUnsatZone%GetBudget_MonthlyFlows(iLocationIndex,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlowsWork,cFlowNames,iStat)
        
        !Lake budget
        CASE (f_iBudgetType_Lake)
            CALL Model%AppLake%GetBudget_MonthlyFlows(iLocationIndex,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlowsWork,cFlowNames,iStat)
        
        !Budget list for small watersheds
        CASE (f_iBudgetType_SWShed)
            CALL Model%AppSWShed%GetBudget_MonthlyFlows(iSWShedBudType,iLocationIndex,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlowsWork,cFlowNames,iStat)


        !Budget types the model does not have (before, iStat and the results were left undefined)
        CASE DEFAULT
            CALL Model%Logger%SetLastMessage('Specified budget is not part of the model output!',f_iFatal,ModName//'GetBudget_AnnualFlows')
            iStat = -1
    END SELECT
    IF (iStat .NE. 0) RETURN
    
    !Compute annual flows
    iNCols = SIZE(cFlowNames)
    ALLOCATE (rFlows(iNCols,iNYears))
    rFlows = 0.0
    iMonth = 1
    iYear  = 1
    DO indxTime=1,SIZE(rFlowsWork,DIM=2)
        rFlows(:,iYear) = rFlows(:,iYear) + rFlowsWork(:,indxTime)
        iMonth          = iMonth + 1
        IF (iMonth .GT. 12) THEN
            iMonth = 1
            iYear  = iYear + 1
        END IF
    END DO
    
    !Clear memory 
    DEALLOCATE (rFlowsWork , STAT=iErrorCode)

  END SUBROUTINE GetBudget_AnnualFlows
  
  
  ! -------------------------------------------------------------
  ! --- GET BUDGET TIME SERIES DATA FROM A BUDGET FILE FOR A SELECTED LOCATION AND SELECTED COLUMNS
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_TSData(Model,iBudgetType,iLocationIndex,iCols,cBeginDate,cEndDate,cInterval,rFactLT,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,inActualOutput,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iBudgetType,iLocationIndex,iCols(:)
    CHARACTER(LEN=*),INTENT(IN) :: cBeginDate,cEndDate,cInterval
    REAL(8),INTENT(IN)          :: rFactLT,rFactAR,rFactVL
    REAL(8),INTENT(OUT)         :: rOutputDates(:),rOutputValues(:,:)    !rOutputValues is in (timestep,column) format
    INTEGER,INTENT(OUT)         :: iDataTypes(:),inActualOutput,iStat
    
    !If inquiry model is defined
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetBudget_TSData(iBudgetType      , &
                                                     iLocationIndex   , &
                                                     iCols            , &
                                                     cBeginDate       , &
                                                     cEndDate         , &
                                                     cInterval        , &
                                                     rFactLT          , &
                                                     rFactAR          , &
                                                     rFactVL          , &
                                                     rOutputDates     , &
                                                     rOutputValues    , &
                                                     iDataTypes       , &
                                                     inActualOutput   , &
                                                     iStat            )
        RETURN
    END IF
    
    !Otherwise...
    !Retrieve timeseries data from the appropriate component 
    SELECT CASE (iBudgetType)
        !GW Budget
        CASE (f_iBudgetType_GW)
            CALL Model%AppGW%GetBudget_TSData(iLocationIndex,iCols,cBeginDate,cEndDate,cInterval,rFactLT,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,iNActualOutput,iStat)
            
        !Budgets for streams
        CASE (f_iBudgetType_StrmNode , f_iBudgetType_StrmReach , f_iBudgetType_DiverDetail)
            CALL Model%AppStream%GetBudget_TSData(iBudgetType,iLocationIndex,iCols,cBeginDate,cEndDate,cInterval,rFactLT,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,iNActualOutput,iStat)
        
        !Budgets for root zone
        CASE (f_iBudgetType_RootZone , f_iBudgetType_LWU , f_iBudgetType_NonPondedCrop_RZ , f_iBudgetType_NonPondedCrop_LWU  , f_iBudgetType_PondedCrop_RZ , f_iBudgetType_PondedCrop_LWU)
            CALL Model%RootZone%GetBudget_TSData(iBudgetType,iLocationIndex,iCols,cBeginDate,cEndDate,cInterval,rFactLT,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,iNActualOutput,iStat)
        
        !Unsaturated zone budget
        CASE (f_iBudgetType_UnsatZone)
            CALL Model%AppUnsatZone%GetBudget_TSData(iLocationIndex,iCols,cBeginDate,cEndDate,cInterval,rFactLT,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,iNActualOutput,iStat)
        
        !Lake budget
        CASE (f_iBudgetType_Lake)
            CALL Model%AppLake%GetBudget_TSData(iLocationIndex,iCols,cBeginDate,cEndDate,cInterval,rFactLT,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,iNActualOutput,iStat)
        
        !Small watershed budget
        CASE (f_iBudgetType_SWShed)
            CALL Model%AppSWShed%GetBudget_TSData(iLocationIndex,iCols,cBeginDate,cEndDate,cInterval,rFactLT,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,iNActualOutput,iStat)


        !Budget types the model does not have (before, iStat and the results were left undefined)
        CASE DEFAULT
            inActualOutput = 0
            CALL Model%Logger%SetLastMessage('Specified budget is not part of the model output!',f_iFatal,ModName//'GetBudget_TSData')
            iStat = -1
    END SELECT    
    
  END SUBROUTINE GetBudget_TSData
  
  
  ! -------------------------------------------------------------
  ! --- GET CUMULATIVE GW STORAGE CHANGE FROM BUDGET FILE
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_CumGWStorChange(Model,iSubregionIndex,cBeginDate,cEndDate,cInterval,rFactVL,rOutputDates,rCumGWStorChange,iStat)
    CLASS(ModelType),TARGET     :: Model
    INTEGER,INTENT(IN)              :: iSubregionIndex
    CHARACTER(LEN=*),INTENT(IN)     :: cBeginDate,cEndDate,cInterval
    REAL(8),INTENT(IN)              :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT) :: rOutputDates(:),rCumGWStorChange(:)    
    INTEGER,INTENT(OUT)             :: iStat
    
    !If inquiry model is defined
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetBudget_CumGWStorChange(iSubregionIndex,cBeginDate,cEndDate,cInterval,rFactVL,rOutputDates,rCumGWStorChange,iStat)
        RETURN
    END IF
    
    !Otherwise...
    !Get the data
    CALL Model%AppGW%GetBudget_CumGWStorChange(iSubregionIndex,cBeginDate,cEndDate,cInterval,rFactVL,rOutputDates,rCumGWStorChange,iStat)

  END SUBROUTINE GetBudget_CumGWStorChange
  
  
  ! -------------------------------------------------------------
  ! --- GET ANNUAL CUMULATIVE GW STORAGE CHANGE FROM BUDGET FILE
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_AnnualCumGWStorChange(Model,iSubregionIndex,cBeginDate,cEndDate,lForCalendarYear,rFactVL,rCumGWStorChange,iOutputYears,iStat)
    CLASS(ModelType),TARGET     :: Model
    INTEGER,INTENT(IN)              :: iSubregionIndex
    CHARACTER(LEN=*),INTENT(IN)     :: cBeginDate,cEndDate
    LOGICAL,INTENT(IN)              :: lForCalendarYear
    REAL(8),INTENT(IN)              :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT) :: rCumGWStorChange(:)  
    INTEGER,ALLOCATABLE,INTENT(OUT) :: iOutputYears(:)
    INTEGER,INTENT(OUT)             :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+31)      :: ThisProcedure = ModName // 'GetBudget_AnnualCumGWStorChange'
    INTEGER                           :: iDay,iMonth,iYear,iJulianDate,iDeltaT_InMinutes,iYearBegin,iYearEnd,iNYears,indx,iErrorCode  
    REAL(8)                           :: rDummy
    CHARACTER(LEN=f_iTimeStampLength) :: cBeginDate_Local,cEndDate_Local,cAdjustedBeginDate,cAdjustedEndDate,cYearStart
    REAL(8),ALLOCATABLE               :: rDates(:)

    !Whole water (or calendar) years in the requested period
    CALL GetWholeYears(Model,cBeginDate,cEndDate,lForCalendarYear,cYearStart,cAdjustedBeginDate,cAdjustedEndDate)
    
    !Make sure we have at least 1 year to process
    CALL CTimeStep_To_RTimeStep('1YEAR',rDummy,iDELTAT_InMinutes,iStat)
    IF (NPeriods(iDELTAT_InMinutes,cYearStart,cAdjustedEndDate) .LT. 1) THEN
        IF (lForCalendarYear) THEN
                            CALL Model%Logger%SetLastMessage('At least 1 calendar year of simulation period must be selected to obtain annual cumulative change in groundwater storage!',f_iFatal,ThisProcedure)
        ELSE
                            CALL Model%Logger%SetLastMessage('At least 1 water year of simulation period must be selected to obtain annual cumulative change in groundwater storage!',f_iFatal,ThisProcedure)
        END IF      
        iStat = -1
        RETURN
    END IF   
    
    !Compile water years for output
    IF (lForCalendarYear) THEN
        iYearBegin = ExtractYear(cAdjustedBeginDate)
    ELSE
        iYearBegin = ExtractYear(cAdjustedBeginDate) + 1
    END IF
    iYearEnd = ExtractYear(cAdjustedEndDate)
    iNYears  = iYearEnd - iYearBegin + 1
    ALLOCATE (iOutputYears(iNYears+1))
    iOutputYears = [(indx,indx=iYearBegin-1,iYearEnd)]

    !If inquiry model is defined
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetBudget_AnnualCumGWStorChange(iSubregionIndex,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rCumGWStorChange,iStat)
        RETURN
    END IF
    
    !Otherwise...
    !Get the data
    CALL Model%AppGW%GetBudget_CumGWStorChange(iSubregionIndex,cAdjustedBeginDate,cAdjustedEndDate,'1YEAR',rFactVL,rDates,rCumGWStorChange,iStat)
    
    !Clear memory
    DEALLOCATE (rDates , STAT=iErrorCode)
    
  END SUBROUTINE GetBudget_AnnualCumGWStorChange
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF AVAILABLE ZBUDGET OUTPUTS
  ! -------------------------------------------------------------
  FUNCTION GetZBudget_N(Model) RESULT(iNZBudgets)
    CLASS(ModelType),TARGET :: Model
    INTEGER                     :: iNZBudgets
    
    !Local variables
    INTEGER                                          :: iErrorCode
    INTEGER,ALLOCATABLE                              :: iZBudgetTypeList(:)
    CHARACTER(LEN=f_iFilePathLen),ALLOCATABLE        :: cFilesDummy(:)
    CHARACTER(LEN=f_iDataDescriptionLen),ALLOCATABLE :: cZBudgetList(:)

    !If inquiry model is defined
    IF (Model%lModel_ForInquiry_Defined) THEN
        iNZBudgets = Model%Model_ForInquiry%GetZBudget_N()
        RETURN
    END IF 
    
    !Otherwise...
    !Compile the Z-Budget list
    CALL Model%GetZBudget_List(cZBudgetList,iZBudgetTypeList,cFilesDummy)
    
    !Number of Z-Budgets
    iNZBudgets = SIZE(cZBudgetList)
    
    !Clear memory
    DEALLOCATE (iZBudgetTypeList , cZBudgetList , cFilesDummy , STAT=iErrorCode)
    
  END FUNCTION GetZBudget_N
    
  
  ! -------------------------------------------------------------
  ! --- GET THE LIST OF AVAILABLE ZBUDGET OUTPUTS 
  ! -------------------------------------------------------------
  SUBROUTINE GetZBudget_List(Model,cZBudgetList,iZBudgetTypeList,cZBudgetFiles)
    CLASS(ModelType),TARGET              :: Model
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cZBudgetList(:)
    INTEGER,ALLOCATABLE,INTENT(OUT)          :: iZBudgetTypeList(:)
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cZBudgetFiles(:)
    
    !Local variables
    INTEGER                                          :: iCount,iTypeList(10),iDim
    CHARACTER(LEN=f_iFilePathLen)                    :: cFiles(10)  
    CHARACTER(LEN=f_iDataDescriptionLen)             :: cDescriptions(10)
    INTEGER,ALLOCATABLE                              :: iZBudgetTypeList_Local(:)
    CHARACTER(LEN=f_iDataDescriptionLen),ALLOCATABLE :: cZBudgetDescriptions_Local(:)
    CHARACTER(LEN=f_iFilePathLen),ALLOCATABLE        :: cZBudgetFiles_Local(:)
    
    !If retreived from inquiry model
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetZBudget_List(cZBudgetList,iZBudgetTypeList)
        RETURN
    END IF
    
    !Otherwise...
    !Initialize
    iCount = 0
    
    !GW ZBudget
    CALL Model%GWZBudget%GetZBudget_List(iZBudgetTypeList_Local,cZBudgetDescriptions_Local,cZBudgetFiles_Local)
    iDim = SIZE(iZBudgetTypeList_Local)
    IF (iDim .GT. 0) THEN
        iTypeList(iCount+1:iCount+iDim)     = iZBudgetTypeList_Local
        cFiles(iCount+1:iCount+iDim)        = cZBudgetFiles_Local
        cDescriptions(iCount+1:iCount+iDim) = cZBudgetDescriptions_Local
        iCount                              = iCount + iDim
    END IF
    
    !Root zone Z-Budgets
    CALL Model%RootZone%GetZBudget_List(iZBudgetTypeList_Local,cZBudgetDescriptions_Local,cZBudgetFiles_Local)
    iDim = SIZE(iZBudgetTypeList_Local)
    IF (iDim .GT. 0) THEN
        iTypeList(iCount+1:iCount+iDim)     = iZBudgetTypeList_Local
        cFiles(iCount+1:iCount+iDim)        = cZBudgetFiles_Local
        cDescriptions(iCount+1:iCount+iDim) = cZBudgetDescriptions_Local
        iCount                              = iCount + iDim
    END IF
    
    !Unsaturated zone Z-Budget
    CALL Model%AppUnsatZone%GetZBudget_List(iZBudgetTypeList_Local,cZBudgetDescriptions_Local,cZBudgetFiles_Local)
    iDim = SIZE(iZBudgetTypeList_Local)
    IF (iDim .GT. 0) THEN
        iTypeList(iCount+1:iCount+iDim)     = iZBudgetTypeList_Local
        cFiles(iCount+1:iCount+iDim)        = cZBudgetFiles_Local
        cDescriptions(iCount+1:iCount+iDim) = cZBudgetDescriptions_Local
        iCount                              = iCount + iDim
    END IF
    
    !Store information in return arguments
    ALLOCATE (iZBudgetTypeList(iCount) , cZBudgetList(iCount) , cZBudgetFiles(iCount))
    iZBudgetTypeList = iTypeList(1:iCount)
    cZBudgetList     = cDescriptions(1:iCount)
    cZBudgetFiles    = cFiles(1:iCount)
    
  END SUBROUTINE GetZBudget_List


  ! -------------------------------------------------------------
  ! --- CHECK THAT A ZBUDGET IS PART OF THE MODEL OUTPUT (E.G. ROOT ZONE v4.0 WRITES NO ZBUDGET)
  ! -------------------------------------------------------------
  SUBROUTINE CheckZBudgetIsDefined(Model,iZBudgetType,cProcedure,iStat)
    CLASS(ModelType),TARGET     :: Model
    INTEGER,INTENT(IN)          :: iZBudgetType
    CHARACTER(LEN=*),INTENT(IN) :: cProcedure
    INTEGER,INTENT(OUT)         :: iStat

    !Local variables
    INTEGER,ALLOCATABLE                              :: iZBudgetTypeList(:)
    CHARACTER(LEN=f_iFilePathLen),ALLOCATABLE        :: cZBudgetFiles(:)
    CHARACTER(LEN=f_iDataDescriptionLen),ALLOCATABLE :: cZBudgetList(:)

    !Initialize
    iStat = 0

    CALL Model%GetZBudget_List(cZBudgetList,iZBudgetTypeList,cZBudgetFiles)
    IF (.NOT. ANY(iZBudgetTypeList .EQ. iZBudgetType)) THEN
        CALL Model%Logger%SetLastMessage('Specified zone budget type is not found as part of the model output!',f_iFatal,cProcedure)
        iStat = -1
    END IF

  END SUBROUTINE CheckZBudgetIsDefined

  
  ! -------------------------------------------------------------
  ! --- GET THE NUMBER OF COLUMNS (EXCLUDING TIME COLUMN) FOR A ZBUDGET FOR A GIVEN ZONE
  ! -------------------------------------------------------------
  SUBROUTINE GetZBudget_NColumns(Model,iZBudgetType,iZoneID,iZExtent,iElems,iLayers,iZoneIDs,iNCols,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iZBudgetType,iZoneID,iZExtent,iElems(:),iLayers(:),iZoneIDs(:)
    INTEGER,INTENT(OUT)         :: iNCols,iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+19)   :: ThisProcedure = ModName // 'GetZBudget_NColumns'
    CHARACTER(LEN=200),ALLOCATABLE :: cColTitles(:)

    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetZBudget_NColumns(iZBudgetType,iZoneID,iZExtent,iElems,iLayers,iZoneIDs,iNCols,iStat)
        RETURN
    ENDIF

    !Otherwise...
    iNCols = 0
    !The Z-Budget must be part of the model output
    CALL CheckZBudgetIsDefined(Model,iZBudgetType,ThisProcedure,iStat)  ;  IF (iStat .NE. 0) RETURN

    !Call the appropriate component to retrieve number of columns
    SELECT CASE (iZBudgetType)
        !GW Z-Budget
        CASE (f_iZBudgetType_GW)
            CALL Model%GWZBudget%GetNColumns(iZoneID,iZExtent,iElems,iLayers,iZoneIDs,iNCols,iStat)
            
        !Land&Water Use, Root Zone and Unsaturated Zone Z-Budgets: as many columns as the
        !column titles (the titles come from the Z-Budget file, which can hold columns the
        !components' own counts leave out, e.g. the unsaturated zone's discrepancy)
        CASE (f_iZBudgetType_LWU , f_iZBudgetType_RootZone , f_iZBudgetType_UnsatZone)
            CALL Model%GetZBudget_ColumnTitles(iZBudgetType,iZoneID,iZExtent,iElems,iLayers,iZoneIDs,'area units','volume units',cColTitles,iStat)
            iNCols = 0
            IF (ALLOCATED(cColTitles)) iNCols = SIZE(cColTitles)

        CASE DEFAULT
            iNCols = 0
            iStat  = 0
    END SELECT
        
  END SUBROUTINE GetZBudget_NColumns
  
  
  ! -------------------------------------------------------------
  ! --- GET ZBUDGET COLUMN TITLES FOR A ZBUDGET AND A ZONE FROM THE FULL MODEL
  ! -------------------------------------------------------------
  SUBROUTINE GetZBudget_ColumnTitles(Model,iZBudgetType,iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cUnitAR,cUnitVL,cColTitles,iStat)
    CLASS(ModelType),TARGET              :: Model
    INTEGER,INTENT(IN)                       :: iZBudgetType,iZoneID,iZExtent,iElems(:),iLayers(:),iZoneIDs(:)
    CHARACTER(LEN=*),INTENT(IN)              :: cUnitAR,cUnitVL
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cColTitles(:)
    INTEGER,INTENT(OUT)                      :: iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+23) :: ThisProcedure = ModName // 'GetZBudget_ColumnTitles'

    !If inquiry model is defined
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetZBudget_ColumnTitles(iZBudgetType,iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cUnitAR,cUnitVL,cColTitles,iStat)
        RETURN
    END IF

    !Otherwise...
    !The Z-Budget must be part of the model output
    CALL CheckZBudgetIsDefined(Model,iZBudgetType,ThisProcedure,iStat)  ;  IF (iStat .NE. 0) RETURN

    !Call the appropriate component to retrieve column titles
    SELECT CASE (iZBudgetType)
        !GW Z-Budget
        CASE (f_iZBudgetType_GW)
            CALL Model%GWZBudget%GetColumnTitles(iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cUnitAR,cUnitVL,cColTitles,iStat)
            
        !Land&Water Use and Root Zone Z-Budgets
        CASE (f_iZBudgetType_LWU , f_iZBudgetType_RootZone)
            CALL Model%RootZone%GetZBudget_ColumnTitles(iZBudgetType,cUnitAR,cUnitVL,cColTitles,iStat)
            
        !Unsaturated Zone Z-Budget
        CASE (f_iZBudgetType_UnsatZone)    
            CALL Model%AppUnsatZone%GetZBudget_ColumnTitles(iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cUnitAR,cUnitVL,cColTitles,iStat)
    END SELECT
    
  END SUBROUTINE GetZBudget_ColumnTitles
  
  
  ! -------------------------------------------------------------
  ! --- GET FULL MONTHLY AVERAGE ZONE BUDGET FROM A ZBUDGET FILE FOR A SELECTED ZONE 
  ! -------------------------------------------------------------
  SUBROUTINE GetZBudget_MonthlyAverageFlows(Model,iZBudgetType,iZoneID,iLUType,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate,cEndDate,rFactVL,rFlows,rSDFlows,cFlowNames,iStat)
    CLASS(ModelType),TARGET       :: Model
    INTEGER,INTENT(IN)                       :: iZBudgetType,iZoneID,iLUType,iZExtent,iElems(:),iLayers(:),iZoneIDs(:)
    CHARACTER(LEN=*),INTENT(IN)              :: cBeginDate,cEndDate
    REAL(8),INTENT(IN)                       :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)          :: rFlows(:,:),rSDFlows(:,:)    !Flows are returned in (column,month) format
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cFlowNames(:)
    INTEGER,INTENT(OUT)                      :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+30) :: ThisProcedure = ModName // 'GetZBudget_MonthlyAverageFlows'
    INTEGER                      :: iDay,iMonth,iYear,iJulianDate,iDELTAT_InMinutes,iNCols, &
                                    iNTime,indxTime,indxCol
    REAL(8)                      :: rDummy,rNYears,rDiff
    CHARACTER                    :: cAdjustedBeginDate*(f_iTimeStampLength),cYearStart*(f_iTimeStampLength),cAdjustedEndDate*(f_iTimeStampLength),cBeginDate_Local*(f_iTimeStampLength), &
                                    cEndDate_Local*(f_iTimeStampLength)
    REAL(8),ALLOCATABLE          :: rFlows_Work(:,:)

    !Make sure ZBudget data can be averaged monthly
    IF (TRIM(UpperCase(Model%TimeStep%Unit)) .EQ. '1YEAR') THEN
                    CALL Model%Logger%SetLastMessage('ZBudget flow information cannot be averaged to monthly interval for a model with simulation timestep of 1YEAR!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    
    !Whole water (or calendar) years in the requested period
    CALL GetWholeYears(Model,cBeginDate,cEndDate,.FALSE.,cYearStart,cAdjustedBeginDate,cAdjustedEndDate)
    
    !Make sure we have at least 1 year to process
    CALL CTimeStep_To_RTimeStep('1MON',rDummy,iDELTAT_InMinutes,iStat)
    IF (NPeriods(iDELTAT_InMinutes,cYearStart,cAdjustedEndDate) .LT. 12) THEN
                    CALL Model%Logger%SetLastMessage('At least 1 year of simulation period must be selected to obtain monthly average ZBudget flows!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF   
    
    !If inquiry model is defined
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetZBudget_MonthlyAverageFlows(iZBudgetType,iZoneID,iLUType,iZExtent,iElems,iLayers,iZoneIDs,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlows,rSDFlows,cFlowNames,iStat)
        RETURN
    END IF

    !Otherwise...
    !The Z-Budget must be part of the model output
    CALL CheckZBudgetIsDefined(Model,iZBudgetType,ThisProcedure,iStat)  ;  IF (iStat .NE. 0) RETURN

    !Get the inflow/outflow columns depending on the ZBudget 
    SELECT CASE (iZBudgetType)
        !Process groundwater ZBudget
        CASE (f_iZBudgetType_GW)
            CALL Model%GWZBudget%GetMonthlyFlows(iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlows_Work,cFlowNames,iStat)
            
        !Process root zone ZBudgets
        CASE (f_iZBudgetType_LWU , f_iZBudgetType_RootZone)  
            CALL Model%RootZone%GetZBudget_MonthlyFlows(iZBudgetType,iLUType,iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlows_Work,cFlowNames,iStat)
            
        !Process unsat zone ZBudget
        CASE (f_iZBudgetType_UnsatZone)
            CALL Model%AppUnsatZone%GetZBudget_MonthlyFlows(iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlows_Work,cFlowNames,iStat)
    END SELECT
        
    !Accumulate monthly values
    iNCols = SIZE(rFlows_Work,DIM=1)
    iNTime = SIZE(rFlows_Work,DIM=2)
    ALLOCATE (rFlows(iNCols,12))
    rFlows = 0.0
    iMonth = 1
    DO indxTime=1,iNTime
        DO indxCol=1,iNCols
            rFlows(indxCol,iMonth) = rFlows(indxCol,iMonth) + rFlows_Work(indxCol,indxTime)
        END DO
        iMonth = iMonth + 1
        IF (iMonth .EQ. 13) iMonth = 1
    END DO 
    
    !Calculate monthly average
    rNYears = REAL(iNTime/12 , 8) 
    rFlows  = rFlows / rNYears
    
    !Calculate plus/minus standard deviation flows
    ALLOCATE (rSDFlows(iNCols,12))
    rSDFlows = 0.0
    iMonth   = 1
    DO indxTime=1,iNTime
        DO indxCol=1,iNCols
            rDiff                    = rFlows_Work(indxCol,indxTime) - rFlows(indxCol,iMonth)
            rSDFlows(indxCol,iMonth) = rSDFlows(indxCol,iMonth) + rDiff * rDiff
        END DO
        iMonth = iMonth + 1
        IF (iMonth .EQ. 13) iMonth = 1
    END DO 
    rSDFlows = SQRT(rSDFlows / rNYears)

  END SUBROUTINE GetZBudget_MonthlyAverageFlows
  
  
  ! -------------------------------------------------------------
  ! --- GET ANNUAL ZONE BUDGET FLOWS FROM A ZBUDGET FILE FOR A SELECTED ZONE 
  ! -------------------------------------------------------------
  SUBROUTINE GetZBudget_AnnualFlows(Model,iZBudgetType,iZoneID,iLUType,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate,cEndDate,lForCalendarYear,rFactVL,rFlows,cFlowNames,iOutputYears,iStat)
    CLASS(ModelType),TARGET       :: Model
    INTEGER,INTENT(IN)                       :: iZBudgetType,iZoneID,iLUType,iZExtent,iElems(:),iLayers(:),iZoneIDs(:)
    CHARACTER(LEN=*),INTENT(IN)              :: cBeginDate,cEndDate
    LOGICAL,INTENT(IN)                       :: lForCalendarYear
    REAL(8),INTENT(IN)                       :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)          :: rFlows(:,:)  !rFlows is in (column,year) format
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cFlowNames(:)
    INTEGER,ALLOCATABLE,INTENT(OUT)          :: iOutputYears(:)
    INTEGER,INTENT(OUT)                      :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+22) :: ThisProcedure = ModName // 'GetZBudget_AnnualFlows'
    INTEGER                      :: iDay,iMonth,iYear,iJulianDate,iDELTAT_InMinutes,iYearBegin,iYearEnd,iNYears, &
                                    indx,iNCols,indxTime,iErrorCode
    REAL(8)                      :: rDummy
    CHARACTER                    :: cAdjustedBeginDate*(f_iTimeStampLength),cYearStart*(f_iTimeStampLength),cAdjustedEndDate*(f_iTimeStampLength),cBeginDate_Local*(f_iTimeStampLength), &
                                    cEndDate_Local*(f_iTimeStampLength)
    REAL(8),ALLOCATABLE          :: rFlows_Work(:,:)
    
    !Whole water (or calendar) years in the requested period
    CALL GetWholeYears(Model,cBeginDate,cEndDate,lForCalendarYear,cYearStart,cAdjustedBeginDate,cAdjustedEndDate)
    
    !Make sure we have at least 1 year to process
    CALL CTimeStep_To_RTimeStep('1YEAR',rDummy,iDELTAT_InMinutes,iStat)
    IF (NPeriods(iDELTAT_InMinutes,cYearStart,cAdjustedEndDate) .LT. 1) THEN
        IF (lForCalendarYear) THEN
                            CALL Model%Logger%SetLastMessage('At least 1 calendar year of simulation period must be selected to obtain annual ZBudget flows!',f_iFatal,ThisProcedure)
        ELSE
                            CALL Model%Logger%SetLastMessage('At least 1 water year of simulation period must be selected to obtain annual ZBudget flows!',f_iFatal,ThisProcedure)
        END IF
        iStat = -1
        RETURN
    END IF 
    
    !Compile output years
    IF (lForCalendarYear) THEN
        iYearBegin = ExtractYear(cAdjustedBeginDate)
    ELSE
        iYearBegin = ExtractYear(cAdjustedBeginDate) + 1
    END IF
    iYearEnd   = ExtractYear(cAdjustedEndDate)
    iNYears    = iYearEnd - iYearBegin + 1
    ALLOCATE (iOutputYears(iNYears))
    iOutputYears = [(indx,indx=iYearBegin,iYearEnd)]
    
    !If the data is being retrieved from inquiry model
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetZBudget_AnnualFlows(iZBudgetType,iZoneID,iLUType,iNYears,iZExtent,iElems,iLayers,iZoneIDs,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlows,cFlowNames,iStat)
        RETURN
    END IF

    !Otherwise...
    !The Z-Budget must be part of the model output
    CALL CheckZBudgetIsDefined(Model,iZBudgetType,ThisProcedure,iStat)  ;  IF (iStat .NE. 0) RETURN

    !Get the inflow/outflow columns depending on the ZBudget 
    SELECT CASE (iZBudgetType)
        !Process groundwater ZBudget
        CASE (f_iZBudgetType_GW)
            CALL Model%GWZBudget%GetMonthlyFlows(iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlows_Work,cFlowNames,iStat)
            
        !Process root zone ZBudgets
        CASE (f_iZBudgetType_LWU , f_iZBudgetType_RootZone)  
            CALL Model%RootZone%GetZBudget_AnnualFlows(iZBudgetType,iLUType,iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlows,cFlowNames,iStat)
            RETURN
            
        !Process unsat zone ZBudget
        CASE (f_iZBudgetType_UnsatZone)
            CALL Model%AppUnsatZone%GetZBudget_MonthlyFlows(iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rFlows_Work,cFlowNames,iStat)
    END SELECT
    IF (iStat .NE. 0) RETURN
    
    !Compute annual flows
    iNCols = SIZE(cFlowNames)
    ALLOCATE (rFlows(iNCols,iNYears))
    rFlows = 0.0
    iMonth = 1
    iYear  = 1
    DO indxTime=1,SIZE(rFlows_Work,DIM=2)
        rFlows(:,iYear) = rFlows(:,iYear) + rFlows_Work(:,indxTime)
        iMonth          = iMonth + 1
        IF (iMonth .GT. 12) THEN
            iMonth = 1
            iYear  = iYear + 1
        END IF
    END DO
    
    !Clear memory
    DEALLOCATE (rFlows_Work , STAT=iErrorCode)

  END SUBROUTINE GetZBudget_AnnualFlows
  
  
  ! -------------------------------------------------------------
  ! --- GET ZONE BUDGET TIME SERIES DATA FROM A ZBUDGET FILE FOR A SELECTED ZONE AND SELECTED COLUMNS
  ! -------------------------------------------------------------
  SUBROUTINE GetZBudget_TSData(Model,iZBudgetType,iZoneID,iCols,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate,cEndDate,cInterval,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,inActualOutput,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)                 :: iZBudgetType,iZoneID,iCols(:),iZExtent,iElems(:),iLayers(:),iZoneIDs(:)
    CHARACTER(LEN=*),INTENT(IN)        :: cBeginDate,cEndDate,cInterval
    REAL(8),INTENT(IN)                 :: rFactAR,rFactVL
    REAL(8),INTENT(OUT)                :: rOutputDates(:),rOutputValues(:,:)    !rOutputValues is in (timestep,column) format
    INTEGER,INTENT(OUT)                :: iDataTypes(:),inActualOutput,iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+17) :: ThisProcedure = ModName // 'GetZBudget_TSData'

    !If inquiry model is defined
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetZBudget_TSData(iZBudgetType    , &
                                                      iZoneID         , &
                                                      iCols           , &
                                                      iZExtent        , &
                                                      iElems          , &
                                                      iLayers         , &
                                                      iZoneIDs        , &
                                                      cBeginDate      , &
                                                      cEndDate        , &
                                                      cInterval       , &
                                                      rFactAR         , &
                                                      rFactVL         , &
                                                      rOutputDates    , &
                                                      rOutputValues   , &
                                                      iDataTypes      , &
                                                      inActualOutput  , &
                                                      iStat           )
        RETURN
    END IF

    !Otherwise...
    inActualOutput = 0
    !The Z-Budget must be part of the model output
    CALL CheckZBudgetIsDefined(Model,iZBudgetType,ThisProcedure,iStat)  ;  IF (iStat .NE. 0) RETURN

    !Retrieve data
    SELECT CASE(iZBudgetType)
        CASE (f_iZBudgetType_GW)
            CALL Model%GWZBudget%GetTSData(iZoneID,iCols,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate,cEndDate,cInterval,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,inActualOutput,iStat)
            
        CASE (f_iZBudgetType_LWU , f_iZBudgetType_RootZone)
            CALL Model%RootZone%GetZBudget_TSData(iZBudgetType,iZoneID,iCols,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate,cEndDate,cInterval,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,inActualOutput,iStat)
            
        CASE (f_iZBudgetType_UnsatZone)
            CALL Model%AppUnsatZone%GetZBudget_TSData(iZoneID,iCols,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate,cEndDate,cInterval,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,inActualOutput,iStat)
        END SELECT

  END SUBROUTINE GetZBudget_TSData
  
  
  ! -------------------------------------------------------------
  ! --- GET CUMULATIVE GW STORAGE CHANGE FROM Z-BUDGET FILE 
  ! -------------------------------------------------------------
  SUBROUTINE GetZBudget_CumGWStorChange(Model,iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate,cEndDate,cOutputInterval,rFactVL,rOutputDates,rCumStorChange,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)                 :: iZoneID,iZExtent,iElems(:),iLayers(:),iZoneIDs(:)
    CHARACTER(LEN=*),INTENT(IN)        :: cBeginDate,cEndDate,cOutputInterval
    REAL(8),INTENT(IN)                 :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)    :: rOutputDates(:),rCumStorChange(:)    
    INTEGER,INTENT(OUT)                :: iStat
    
    !If inquiry model is defined
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetZBudget_CumGWStorChange(iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate,cEndDate,cOutputInterval,rFactVL,rOutputDates,rCumStorChange,iStat)
        RETURN
    END IF
    
    !Otherwise...
    !Retrieve data
    CALL Model%GWZBudget%GetCumGWStorChange(iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate,cEndDate,cOutputInterval,rFactVL,rOutputDates,rCumStorChange,iStat)
     
  END SUBROUTINE GetZBudget_CumGWStorChange
  
  
  ! -------------------------------------------------------------
  ! --- GET ANNUAL CUMULATIVE GW STORAGE CHANGE FROM Z-BUDGET FILE 
  ! -------------------------------------------------------------
  SUBROUTINE GetZBudget_AnnualCumGWStorChange(Model,iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate,cEndDate,lForCalendarYear,rFactVL,rCumStorChange,iOutputYears,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)                 :: iZoneID,iZExtent,iElems(:),iLayers(:),iZoneIDs(:)
    CHARACTER(LEN=*),INTENT(IN)        :: cBeginDate,cEndDate
    LOGICAL,INTENT(IN)                 :: lForCalendarYear
    REAL(8),INTENT(IN)                 :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)    :: rCumStorChange(:) 
    INTEGER,ALLOCATABLE,INTENT(OUT)    :: iOutputYears(:)
    INTEGER,INTENT(OUT)                :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+32)      :: ThisProcedure = ModName // 'GetZBudget_AnnualCumGWStorChange'
    INTEGER                           :: iDay,iMonth,iYear,iJulianDate,iDELTAT_InMinutes,iYearBegin,iYearEnd,iNYears,indx
    CHARACTER(LEN=f_iTimeStampLength) :: cBeginDate_Local,cEndDate_Local,cAdjustedBeginDate,cAdjustedEndDate,cYearStart
    REAL(8)                           :: rDummy
    REAL(8),ALLOCATABLE               :: rDates(:)
    
    !Whole water (or calendar) years in the requested period
    CALL GetWholeYears(Model,cBeginDate,cEndDate,lForCalendarYear,cYearStart,cAdjustedBeginDate,cAdjustedEndDate)
    
    !Make sure we have at least 1 year to process
    CALL CTimeStep_To_RTimeStep('1YEAR',rDummy,iDELTAT_InMinutes,iStat)
    IF (NPeriods(iDELTAT_InMinutes,cYearStart,cAdjustedEndDate) .LT. 1) THEN
        IF (lForCalendarYear) THEN
                            CALL Model%Logger%SetLastMessage('At least 1 calendar year of simulation period must be selected to obtain annual cumulative change in groundwater storage!',f_iFatal,ThisProcedure)
        ELSE
                            CALL Model%Logger%SetLastMessage('At least 1 water year of simulation period must be selected to obtain annual cumulative change in groundwater storage!',f_iFatal,ThisProcedure)
        END IF      
        iStat = -1
        RETURN
    END IF   
    
    !Compile water years for output
    IF (lForCalendarYear) THEN
        iYearBegin = ExtractYear(cAdjustedBeginDate)
    ELSE
        iYearBegin = ExtractYear(cAdjustedBeginDate) + 1
    END IF
    iYearEnd = ExtractYear(cAdjustedEndDate)
    iNYears  = iYearEnd - iYearBegin + 1
    ALLOCATE (iOutputYears(iNYears+1))
    iOutputYears = [(indx,indx=iYearBegin-1,iYearEnd)]

    !If inquiry model is defined
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetZBudget_AnnualCumGWStorChange(iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cAdjustedBeginDate,cAdjustedEndDate,rFactVL,rCumStorChange,iStat)
        RETURN
    END IF
    
    !Otherwise...
    !Retrieve data
    CALL Model%GWZBudget%GetCumGWStorChange(iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cAdjustedBeginDate,cAdjustedEndDate,'1YEAR',rFactVL,rDates,rCumStorChange,iStat)
     
  END SUBROUTINE GetZBudget_AnnualCumGWStorChange
  
  
  ! -------------------------------------------------------------
  ! --- GET NAME LIST FOR A SELECTED LOCATION TYPE
  ! -------------------------------------------------------------
  SUBROUTINE GetNames(Model,iLocationType,cNamesList,iStat)
    CLASS(ModelType),TARGET  :: Model
    INTEGER,INTENT(IN)           :: iLocationType
    CHARACTER(LEN=*),INTENT(OUT) :: cNamesList(:)
    INTEGER,INTENT(OUT)          :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+8),PARAMETER :: ThisProcedure = ModName // 'GetNames'
    
    !Initialize
    cNamesList = ''
    iStat      = 0
    
    !If model for inquiry is defined
    IF (Model%lModel_ForInquiry_Defined) THEN
        !Proceed based on location type
        SELECT CASE (iLocationType)
            CASE (f_iLocationType_Subregion)     
                cNamesList = Model%AppGrid%AppSubregion%Name
                
            CASE (f_iLocationType_GWHeadObs     , &
                  f_iLocationType_SubsidenceObs , &
                  f_iLocationType_TileDrainObs  , &
                  f_iLocationType_StrmReach     , &
                  f_iLocationType_StrmHydObs    , &
                  f_iLocationType_StrmNodeBud   , &
                  f_iLocationType_Bypass        , &
                  f_iLocationType_Diversion     , &
                  f_iLocationType_Lake          ) 
                CALL Model%Model_ForInquiry%GetNames(iLocationType,cNamesList)
        END SELECT
   
    !Otherwise
    ELSE
        !Proceed based on location type
        SELECT CASE (iLocationType)
            CASE (f_iLocationType_Subregion)     
                cNamesList = Model%AppGrid%AppSubregion%Name
                
            CASE (f_iLocationType_GWHeadObs)
                CALL Model%AppGW%GetNames(f_iLocationType_GWHeadObs,cNamesList)
                
            CASE (f_iLocationType_SubsidenceObs)
                CALL Model%AppGW%GetNames(f_iLocationType_SubsidenceObs,cNamesList)
                
            CASE (f_iLocationType_StrmReach , f_iLocationType_StrmHydObs , f_iLocationType_StrmNodeBud , f_iLocationType_Bypass , f_iLocationType_Diversion) 
                CALL Model%AppStream%GetNames(iLocationType,cNamesList)
    
            CASE (f_iLocationType_Lake)
                CALL Model%AppLake%GetNames(cNamesList)
                
            CASE (f_iLocationType_TileDrainObs)
                CALL Model%AppGW%GetNames(f_iLocationType_TileDrainObs,cNamesList)
        END SELECT
    END IF
    
  END SUBROUTINE GetNames
  
  
  ! -------------------------------------------------------------
  ! --- GET GW STORAGE (AND ITS DERIVATIVE, IF DESIRED) AT A NODE AND LAYER
  ! -------------------------------------------------------------
  SUBROUTINE GetGWStorage_ForNodeLayer(Model,iNode,iLayer,rNodalStor,rdNodalStor)
    CLASS(ModelType),INTENT(IN)  :: Model
    INTEGER,INTENT(IN)           :: iNode,iLayer
    REAL(8),INTENT(OUT)          :: rNodalStor
    REAL(8),OPTIONAL,INTENT(OUT) :: rdNodalStor
    
    CALL Model%AppGW%GetStorage_ForNodeLayer(Model%Stratigraphy,iNode,iLayer,rNodalStor,rdNodalStor)

  END SUBROUTINE GetGWStorage_ForNodeLayer
  
  
  ! -------------------------------------------------------------
  ! --- GET GW BOUNDARY FLOW AT A NODE AND LAYER FOR A SPECIFIED B.C. TYPE AND INDEX
  ! --- Note: Thsi metod is used by Simulation_MM
  ! -------------------------------------------------------------
  FUNCTION GetGWBoundaryFlow_ForNodeLayerIndex(Model,iBCType,iNode,iLayer,iIndex) RESULT(rBCFlow)
    CLASS(ModelType),INTENT(IN) :: Model
    INTEGER,INTENT(IN)          :: iBCType,iNode,iLayer,iIndex
    REAL(8)                     :: rBCFlow
    
    rBCFlow = Model%AppGW%GetBoundaryFlowAtNodeLayerIndex(iBCType,iNode,iLayer,iIndex)

  END FUNCTION GetGWBoundaryFlow_ForNodeLayerIndex
  
  
  ! -------------------------------------------------------------
  ! --- GET GW BOUNDARY FLOW AT A NODE AND LAYER FOR A SPECIFIED B.C. TYPE
  ! -------------------------------------------------------------
  FUNCTION GetGWBoundaryFlow_ForNodeLayer(Model,iBCType,iNode,iLayer) RESULT(rBCFlow)
    CLASS(ModelType),INTENT(IN) :: Model
    INTEGER,INTENT(IN)          :: iBCType,iNode,iLayer
    REAL(8)                     :: rBCFlow
    
    rBCFlow = Model%AppGW%GetBoundaryFlowAtNodeLayer(iBCType,iNode,iLayer)

  END FUNCTION GetGWBoundaryFlow_ForNodeLayer
  
  
  ! -------------------------------------------------------------
  ! --- GET ALL GW HEADS FOR A LAYER FOR POST-PROCESSING
  ! -------------------------------------------------------------
  SUBROUTINE GetGWHeads_ForALayer(Model,iLayer,cOutputBeginDateAndTime,cOutputEndDateAndTime,rFact_LT,rOutputDates,rGWHeads,iStat)
    CLASS(ModelType),TARGET     :: Model
    INTEGER,INTENT(IN)          :: iLayer
    CHARACTER(LEN=*),INTENT(IN) :: cOutputBeginDateAndTime,cOutputEndDateAndTime
    REAL(8),INTENT(IN)          :: rFact_LT
    REAL(8),INTENT(OUT)         :: rOutputDates(:),rGWHeads(:,:)  !rGWHeads in (node,time) format
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+20) :: ThisProcedure = ModName // 'GetGWHeads_ForALayer'
   
    !Make sure that model is instantiated for inquiry
    IF (.NOT. Model%lIsForInquiry) THEN
                    CALL Model%Logger%SetLastMessage('Model data can be queried only if the model is instantiated for inquiry!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetGWHeads_ForALayer(Model%AppGrid%NNodes,Model%Stratigraphy%NLayers,iLayer,Model%TimeStep,cOutputBeginDateAndTime,cOutputEndDateAndTime,rFact_LT,rOutputDates,rGWHeads,iStat)
    ELSE
        CALL Model%AppGW%GetGWHeads_ForALayer(Model%AppGrid%NNodes,Model%Stratigraphy%NLayers,iLayer,Model%TimeStep,cOutputBeginDateAndTime,cOutputEndDateAndTime,rFact_LT,rOutputDates,rGWHeads,iStat)
    END IF
    
  END SUBROUTINE GetGWHeads_ForALayer
  
  
  ! -------------------------------------------------------------
  ! --- GET INITIAL GW HEADS
  ! -------------------------------------------------------------
  SUBROUTINE GetGWHeadsIC(Model,rGWHeadsIC,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT) :: rGWHeadsIC(:,:)
    INTEGER,INTENT(OUT) :: iStat
    
    !Local variables
    INTEGER :: iNodeIDs(Model%AppGrid%NNodes)
    
    !Retrieve node IDs
    CALL Model%AppGrid%GetNodeIDs(iNodeIDs)
    
    !Retrieve initial gw heads
    CALL Model%AppGW%GetGWHeadsIC(Model%Logger,Model%cGWMainInputFileName,iNodeIDs,Model%Stratigraphy,rGWHeadsIC,iStat)
    
  END SUBROUTINE GetGWHeadsIC
  
  
  ! -------------------------------------------------------------
  ! --- GET AppGrid
  ! -------------------------------------------------------------
  SUBROUTINE GetAppGrid(Model,AppGrid)
    CLASS(ModelType),TARGET   :: Model
    TYPE(AppGridType),INTENT(OUT) :: AppGrid

    AppGrid = Model%AppGrid

  END SUBROUTINE GetAppGrid
  
  
  ! -------------------------------------------------------------
  ! --- GET NODE IDs
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetNodeIDs(Model,IDs)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(OUT)         :: IDs(Model%AppGrid%NNodes)
    
    IDs = Model%AppGrid%AppNode%ID
    
  END SUBROUTINE GetNodeIDs
  
  
  ! -------------------------------------------------------------
  ! --- GET NODE COORDINATES
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetNodeXY(Model,X,Y)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    REAL(8),INTENT(OUT)         :: X(Model%AppGrid%NNodes),Y(Model%AppGrid%NNodes)
    
    X = Model%AppGrid%X
    Y = Model%AppGrid%Y
    
  END SUBROUTINE GetNodeXY
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF NODES
  ! -------------------------------------------------------------
  PURE FUNCTION GetNNodes(Model) RESULT(NNodes)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER                     :: NNodes
    
    NNodes = Model%AppGrid%NNodes

  END FUNCTION GetNNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET BOUNDARY LENGTH ASSOCIATED WITH BOUNDARY NODE
  ! -------------------------------------------------------------
  PURE FUNCTION GetBoundaryLengthAtNode(Model,iNode) RESULT(rLength)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(IN)          :: iNode  !This is the node index, not ID
    REAL(8)                     :: rLength
    
    rLength = Model%AppGrid%GetBoundaryLengthAtNode(iNode)

  END FUNCTION GetBoundaryLengthAtNode
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF ELEMENTS
  ! -------------------------------------------------------------
  PURE FUNCTION GetNElements(Model) RESULT(NElem)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER                     :: NElem
    
    NElem = Model%AppGrid%NElements
    
  END FUNCTION GetNElements
  
  
  ! -------------------------------------------------------------
  ! --- GET ELEMENT IDs
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetElementIDs(Model,IDs)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(OUT)         :: IDs(Model%AppGrid%NElements)
    
    IDs = Model%AppGrid%AppElement%ID
    
  END SUBROUTINE GetElementIDs
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF LAYERS
  ! -------------------------------------------------------------
  PURE FUNCTION GetNLayers(Model) RESULT(NLayers)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER                     :: NLayers
    
    NLayers = Model%Stratigraphy%GetNLayers()
    
  END FUNCTION GetNLayers


  ! -------------------------------------------------------------
  ! --- GET NUMBER OF SUBREGIONS
  ! -------------------------------------------------------------
  PURE FUNCTION GetNSubregions(Model) RESULT(NSubregions)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER                     :: NSubregions
    
    NSubregions = Model%AppGrid%NSubregions
    
  END FUNCTION GetNSubregions
  
  
  ! -------------------------------------------------------------
  ! --- GET SUBREGION IDs
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetSubregionIDs(Model,IDs)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(OUT)         :: IDs(Model%AppGrid%NSubregions)
    
    IDs = Model%AppGrid%AppSubregion%ID
    
  END SUBROUTINE GetSubregionIDs
  
  
  ! -------------------------------------------------------------
  ! --- GET NAME OF A SUBREGION
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetSubregionName(Model,iRegion,cName) 
    CLASS(ModelType),TARGET,INTENT(IN)  :: Model
    INTEGER,INTENT(IN)           :: iRegion
    CHARACTER(LEN=*),INTENT(OUT) :: cName
    
    cName = Model%AppGrid%AppSubregion(iRegion)%Name
    
  END SUBROUTINE GetSubregionName
  
  
  ! -------------------------------------------------------------
  ! --- GET ELEMENT SUBREGIONS
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetElemSubregions(Model,ElemSubregions)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(OUT)         :: ElemSubregions(:)
    
    ElemSubregions = Model%AppGrid%AppElement%Subregion
    
  END SUBROUTINE GetElemSubregions
  
  
  ! -------------------------------------------------------------
  ! --- GET STRATIGRAPHY AT X-Y COORDINATE
  ! -------------------------------------------------------------
  SUBROUTINE GetStratigraphy_AtXYCoordinate(Model,rX,rY,rGSElev,rTopElevs,rBottomElevs,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(IN)          :: rX,rY
    REAL(8),INTENT(OUT)         :: rGSElev,rTopElevs(:),rBottomElevs(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    CALL Model%Stratigraphy%GetStratigraphy_AtXYCoordinate(Model%AppGrid,rX,rY,rGSElev,rTopElevs,rBottomElevs,iStat)
    
  END SUBROUTINE GetStratigraphy_AtXYCoordinate
  
  
  ! -------------------------------------------------------------
  ! --- GET GROUND SURFACE ELEVATION 
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetGSElev(Model,rGSElev)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    REAL(8),INTENT(OUT)         :: rGSElev(:)
    
    CALL Model%Stratigraphy%GetGSElev(rGSElev)
    
  END SUBROUTINE GetGSElev
  
  
  ! -------------------------------------------------------------
  ! --- GET ELEVATIONS OF AQUIFER TOPS 
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetAquiferTopElev(Model,rTopElev)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    REAL(8),INTENT(OUT)         :: rTopElev(:,:)
    
    CALL Model%Stratigraphy%GetAquiferTopElev(rTopElev)
    
  END SUBROUTINE GetAquiferTopElev


  ! -------------------------------------------------------------
  ! --- GET ELEVATIONS OF AQUIFER BOTTOMS 
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetAquiferBottomElev(Model,rBottomElev)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    REAL(8),INTENT(OUT)         :: rBottomElev(:,:)
    
    CALL Model%Stratigraphy%GetAquiferBottomElev(rBottomElev)
    
  END SUBROUTINE GetAquiferBottomElev

  
  ! -------------------------------------------------------------
  ! --- GET AQUITARD VERTICAL HYDRAULIC CONDUCTIVITIES
  ! -------------------------------------------------------------
  SUBROUTINE GetAquitardVerticalK(Model,rKv,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: rKv(:,:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Is this full model or model for inquiry
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%AppGW%GetAquitardKv_FromFile(Model%Logger                , &
                                                Model%cGWMainInputFileName , &
                                                Model%cSIMWorkingDirectory , &
                                                Model%AppGrid              , &
                                                Model%Stratigraphy         , &
                                                Model%TimeStep             , &
                                                rKv                        , &
                                                iStat                      )
        RETURN
    END IF
        
    iStat = 0
    CALL Model%AppGW%GetAquitardKv(rKv)
    
  END SUBROUTINE GetAquitardVerticalK
  
  
  ! -------------------------------------------------------------
  ! --- GET AQUIFER VERTICAL HYDRAULIC CONDUCTIVITIES
  ! -------------------------------------------------------------
  SUBROUTINE GetAquiferVerticalK(Model,rKv,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: rKv(:,:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Is this full model or model for inquiry
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%AppGW%GetAquiferKv_FromFile(Model%Logger                , &
                                               Model%cGWMainInputFileName , &
                                               Model%cSIMWorkingDirectory , &
                                               Model%AppGrid              , &
                                               Model%Stratigraphy         , &
                                               Model%TimeStep             , &
                                               rKv                        , &
                                               iStat                      )
        RETURN
    END IF
        
    iStat = 0
    CALL Model%AppGW%GetAquiferKv(rKv)
    
  END SUBROUTINE GetAquiferVerticalK
  
  
  ! -------------------------------------------------------------
  ! --- GET AQUIFER HORIZONTAL HYDRAULIC CONDUCTIVITIES
  ! -------------------------------------------------------------
  SUBROUTINE GetAquiferHorizontalK(Model,rKh,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: rKh(:,:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Is this full model or model for inquiry
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%AppGW%GetAquiferKh_FromFile(Model%Logger                , &
                                               Model%cGWMainInputFileName , &
                                               Model%cSIMWorkingDirectory , &
                                               Model%AppGrid              , &
                                               Model%Stratigraphy         , &
                                               Model%TimeStep             , &
                                               rKh                        , &
                                               iStat                      )
        RETURN
    END IF
     
    iStat = 0
    CALL Model%AppGW%GetAquiferKh(rKh)
    
  END SUBROUTINE GetAquiferHorizontalK
  
  
  ! -------------------------------------------------------------
  ! --- GET AQUIFER SPECIFIC YIELD
  ! -------------------------------------------------------------
  SUBROUTINE GetAquiferSy(Model,rSy,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: rSy(:,:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Is this full model or model for inquiry
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%AppGW%GetAquiferSy_FromFile(Model%Logger                , &
                                               Model%cGWMainInputFileName , &
                                               Model%cSIMWorkingDirectory , &
                                               Model%AppGrid              , &
                                               Model%Stratigraphy         , &
                                               Model%TimeStep             , &
                                               rSy                        , &
                                               iStat                      )
        RETURN
    END IF
        
    iStat = 0
    CALL Model%AppGW%GetAquiferSy(Model%AppGrid,rSy)
    
  END SUBROUTINE GetAquiferSy
  
  
  ! -------------------------------------------------------------
  ! --- GET AQUIFER STORAGE COEFFICIENT (AFTER MULTIPLYING SPECIFIC STORAGE WITH AQUIFER THICKNESS)
  ! -------------------------------------------------------------
  SUBROUTINE GetAquiferSs(Model,rSs,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: rSs(:,:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Is this full model or model for inquiry
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%AppGW%GetAquiferSs_FromFile(Model%Logger                , &
                                               Model%cGWMainInputFileName , &
                                               Model%cSIMWorkingDirectory , &
                                               Model%AppGrid              , &
                                               Model%Stratigraphy         , &
                                               Model%TimeStep             , &
                                               rSs                         , &
                                               iStat                      )
        RETURN
     END IF
        
    iStat = 0
    CALL Model%AppGW%GetAquiferSs(Model%AppGrid,rSs)
    
  END SUBROUTINE GetAquiferSs
  
  
  ! -------------------------------------------------------------
  ! --- GET ALL AQUIFER PARAMETRERS IN ONE SHOT
  ! -------------------------------------------------------------
  SUBROUTINE GetAquiferParameters(Model,rKh,rAquiferKv,rAquitardKv,rSy,rSs,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: rKh(:,:),rAquiferKv(:,:),rAquitardKv(:,:),rSy(:,:),rSs(:,:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Is this full model or model for inquiry
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%AppGW%GetAquiferParameters_FromFile(Model%Logger                , &
                                                       Model%cGWMainInputFileName , &
                                                       Model%cSIMWorkingDirectory , &
                                                       Model%AppGrid              , &
                                                       Model%Stratigraphy         , &
                                                       Model%TimeStep             , &
                                                       rKh                        , &
                                                       rAquiferKv                 , &
                                                       rAquitardKv                , &
                                                       rSs                        , &
                                                       rSy                        , &
                                                       iStat                      )
        RETURN
    END IF
        
    iStat = 0
    CALL Model%AppGW%GetAquiferKh(rKh)
    CALL Model%AppGW%GetAquiferKv(rAquiferKv)
    CALL Model%AppGW%GetAquitardKv(rAquitardKv)
    CALL Model%AppGW%GetAquiferSy(Model%AppGrid,rSy)
    CALL Model%AppGW%GetAquiferSs(Model%AppGrid,rSs)
    
  END SUBROUTINE GetAquiferParameters
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF PARAMETRIC GRIDS USED FOR GW 
  ! -------------------------------------------------------------
  SUBROUTINE GetGWNParametricGrids(Model,iNParamGrids,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(OUT) :: iNParamGrids,iStat
    
    !Retrieve number of gw parametric grids
    CALL Model%AppGW%GetGWNParametricGrids(Model%cGWMainInputFileName,iNParamGrids,iStat)
    
  END SUBROUTINE GetGWNParametricGrids
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF PARAMETRIC NODES FOR A PARAMETRIC GRID USED FOR GW 
  ! -------------------------------------------------------------
  SUBROUTINE GetGWNParametricNodes(Model,iParamGridID,iNParamGridNodes,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)  :: iParamGridID
    INTEGER,INTENT(OUT) :: iNParamGridNodes,iStat
    
    !Retrieve number of gw parametric nodes for the parametric grid
    CALL Model%AppGW%GetGWNParametricNodes(Model%cGWMainInputFileName,iParamGridID,iNParamGridNodes,iStat)
    
  END SUBROUTINE GetGWNParametricNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF PARAMETRIC ELEMENTS FOR A PARAMETRIC GRID USED FOR GW 
  ! -------------------------------------------------------------
  SUBROUTINE GetGWNParametricElements(Model,iParamGridID,iNParamGridElements,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)  :: iParamGridID
    INTEGER,INTENT(OUT) :: iNParamGridElements,iStat
    
    !Retrieve number of gw parametric elements for the parametric grid
    CALL Model%AppGW%GetGWNParametricElements(Model%cGWMainInputFileName,iParamGridID,iNParamGridElements,iStat)
    
  END SUBROUTINE GetGWNParametricElements
  
  
  ! -------------------------------------------------------------
  ! --- GET PARAMETRIC NODE COORDINATES FOR A PARAMETRIC GRID USED FOR GW 
  ! -------------------------------------------------------------
  SUBROUTINE GetGWParametricNodeXY(Model,iParamGridID,rX,rY,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)  :: iParamGridID
    REAL(8),INTENT(OUT) :: rX(:),rY(:)
    INTEGER,INTENT(OUT) :: iStat
    
    !Local variables
    INTEGER :: iNLayers
    
    !Number of aquifer layers
    iNLayers = Model%Stratigraphy%GetNLayers()
    
    !Retrieve gw parametric node coordinates
    CALL Model%AppGW%GetGWParametricNodeXY(Model%cGWMainInputFileName,iParamGridID,iNLayers,rX,rY,iStat)
    
  END SUBROUTINE GetGWParametricNodeXY
  
  
  ! -------------------------------------------------------------
  ! --- GET VERTICES OF A SPECIFIED PARAMETRIC ELEMENT FOR A PARAMETRIC GRID USED FOR GW 
  ! -------------------------------------------------------------
  SUBROUTINE GetGWParametricElementConfigData(Model,iParamGridID,iParamElemID,iVertices,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)  :: iParamGridID,iParamElemID
    INTEGER,INTENT(OUT) :: iVertices(4),iStat
    
    !Retrieve vertices of parameteric element
    CALL Model%AppGW%GetGWParametricElementConfigData(Model%cGWMainInputFileName,iParamGridID,iParamElemID,iVertices,iStat)
    
  END SUBROUTINE GetGWParametricElementConfigData
  
  
  ! -------------------------------------------------------------
  ! --- GET PARAMETERIC AQUIFER PARAMETERS FOR A PARAMETRIC GRID  
  ! -------------------------------------------------------------
  SUBROUTINE GetGWParametricAquiferParameters(Model,iParamGridID,rKh,rAquiferKv,rAquitardKv,rSy,rSs,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)  :: iParamGridID
    REAL(8),INTENT(OUT) :: rKh(:,:),rAquiferKv(:,:),rAquitardKv(:,:),rSy(:,:),rSs(:,:)
    INTEGER,INTENT(OUT) :: iStat
    
    !Retrieve aquifer parameters
    CALL Model%AppGW%GetGWParametricAquiferParameters(Model%cGWMainInputFileName,iParamGridID,rKh,rAquiferKv,rAquitardKv,rSy,rSs,iStat)
    
  END SUBROUTINE GetGWParametricAquiferParameters
  
  
  ! -------------------------------------------------------------
  ! --- GET GROUNDWATER BOUNDARY CONDITION FLAGS
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetGWBCFlags(iSpFlowBCID,iSpHeadBCID,iGHBCID,iConstrainedGHBCID)
    INTEGER,INTENT(OUT) :: iSpFlowBCID,iSpHeadBCID,iGHBCID,iConstrainedGHBCID
    
    iSpFlowBCID        = f_iSpFlowBCID
    iSPHeadBCID        = f_iSpHeadBCID                              
    iGHBCID            = f_iGHBCID                                 
    iConstrainedGHBCID = f_iConstrainedGHBCID
    
  END SUBROUTINE GetGWBCFlags
  
  
  ! -------------------------------------------------------------
  ! --- GET ALL GW HEADS AT (node,Layer) COMBINATION
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetGWHeads_All(Model,lPrevious,Heads)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    LOGICAL,INTENT(IN)          :: lPrevious
    REAL(8),INTENT(OUT)         :: Heads(:,:)
    
    CALL Model%AppGW%GetHeads_All(lPrevious,Heads)
    
  END SUBROUTINE GetGWHeads_All
  
  
  ! -------------------------------------------------------------
  ! --- GET GW HEAD A NODE AND LAYER
  ! -------------------------------------------------------------
  PURE FUNCTION GetGWHead_AtOneNodeLayer(Model,iGWNode,iLayer,lPrevious) RESULT(Head)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(IN)          :: iGWNode,iLayer
    LOGICAL,INTENT(IN)          :: lPrevious
    REAL(8)                     :: Head
    
    Head = Model%AppGW%GetHead_AtOneNodeLayer(iGWNode,iLayer,lPrevious)
    
  END FUNCTION GetGWHead_AtOneNodeLayer
  
  
  ! -------------------------------------------------------------
  ! --- GET ALL SUBSIDENCE AT (node,Layer) COMBINATION
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetSubsidence_All(Model,Subs)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    REAL(8),INTENT(OUT)         :: Subs(:,:)
    
    CALL Model%AppGW%GetSubsidence_All(Subs)
    
  END SUBROUTINE GetSubsidence_All
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF WELLS 
  ! -------------------------------------------------------------
  PURE FUNCTION GetNWells(Model) RESULT(N)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER                     :: N
    
    IF (Model%lModel_ForInquiry_Defined) THEN
        N = Model%Model_ForInquiry%GetNLocations(f_iLocationType_Well)
    ELSE
        N = Model%AppGW%GetNWells()
    END IF
    
  END FUNCTION GetNWells
  
   
  ! -------------------------------------------------------------
  ! --- GET WELL IDs
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetWellIDs(Model,IDs)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(OUT)         :: IDs(:)
    
    !Local variables
    INTEGER,ALLOCATABLE :: iWellIDs(:)
    
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetLocationIDs(0,f_iLocationType_Well,iWellIDs)
        IDs = iWellIDs
    ELSE
        CALL Model%AppGW%GetWellIDs(IDs)
    END IF
    
  END SUBROUTINE GetWellIDs
  
   
  ! -------------------------------------------------------------
  ! --- GET WELL COORDINATES
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetWellCoordinates(Model,rX,rY)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    REAL(8),INTENT(OUT)         :: rX(:),rY(:)
    
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetWellCoordinates(rX,rY)
    ELSE
        CALL Model%AppGW%GetWellCoordinates(rX,rY)
    END IF
    
  END SUBROUTINE GetWellCoordinates
  
   
  ! -------------------------------------------------------------
  ! --- GET ALL WELL PERFORATION TOP AND BOTTOM ELEVATIONS
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetWellPerfTopBottom(Model,rTop,rBottom)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    REAL(8),INTENT(OUT)         :: rTop(:),rBottom(:)
    
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetWellPerfTopBottom(rTop,rBottom)
    ELSE
        CALL Model%AppGW%GetWellPerfTopBottom(rTop,rBottom)
    END IF
    
  END SUBROUTINE GetWellPerfTopBottom
  
   
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF ELEMENTS SERVED BY A WELL
  ! -------------------------------------------------------------
  FUNCTION GetWellNElems(Model,iWell) RESULT(iNElems)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iWell
    INTEGER                     :: iNElems
    
    !Local variables
    INTEGER,ALLOCATABLE :: iElems(:)
    
    IF (Model%lModel_ForInquiry_Defined) THEN
        iNElems = Model%Model_ForInquiry%GetWellNElems(iWell)
    ELSE
        CALL Model%WellDestinationConnector%GetServedElemList(iWell,iElems)
        iNElems = SIZE(iElems)
    END IF
    
  END FUNCTION GetWellNElems


  ! -------------------------------------------------------------
  ! --- GET INDICES OF ELEMENTS SERVED BY A WELL
  ! -------------------------------------------------------------
  SUBROUTINE GetWellElems(Model,iWell,iElems)
    CLASS(ModelType),TARGET     :: Model
    INTEGER,INTENT(IN)              :: iWell
    INTEGER,ALLOCATABLE,INTENT(OUT) :: iElems(:)
    
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetWellElems(iWell,iElems)
    ELSE
        CALL Model%WellDestinationConnector%GetServedElemList(iWell,iElems)
    END IF
    
  END SUBROUTINE GetWellElems


  ! -------------------------------------------------------------
  ! --- GET NUMBER OF ELEMENT PUMPING 
  ! -------------------------------------------------------------
  PURE FUNCTION GetNElemPumps(Model) RESULT(N)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER                     :: N
    
    IF (Model%lModel_ForInquiry_Defined) THEN
        N = Model%Model_ForInquiry%GetNLocations(f_iLocationType_ElemPump)
    ELSE 
        N = Model%AppGW%GetNElemPumps() 
    END IF
    
  END FUNCTION GetNElemPumps
  
   
  ! -------------------------------------------------------------
  ! --- GET ELEMENT PUMPING IDs
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetElemPumpIDs(Model,IDs)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(OUT)         :: IDs(:)
    
    !Local variables
    INTEGER,ALLOCATABLE :: iElemPumpIDs(:)
    
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetLocationIDs(0,f_iLocationType_ElemPump,iElemPumpIDs)
        IDs = iElemPumpIDs
    ELSE
        CALL Model%AppGW%GetElemPumpIDs(IDs)
    END IF
    
  END SUBROUTINE GetElemPumpIDs
  
   
  ! -------------------------------------------------------------
  ! --- GET PUMPING AT ALL WELLS OR ELEMENT PUMPS FOR THE CURRENT TIME STEP
  ! --- lRequired = .TRUE.:  pumping required after supply adjustment, as
  ! ---                      specified in a pumping data file (negative for
  ! ---                      pumping, positive for recharge)
  ! --- lRequired = .FALSE.: actual pumping, after reductions for
  ! ---                      insufficient water in the aquifer
  ! -------------------------------------------------------------
  SUBROUTINE GetPumping(Model,iPumpType,lRequired,rPumping,iStat)
    CLASS(ModelType),TARGET            :: Model
    INTEGER,INTENT(IN)                 :: iPumpType
    LOGICAL,INTENT(IN)                 :: lRequired
    REAL(8),ALLOCATABLE,INTENT(OUT)    :: rPumping(:)
    INTEGER,INTENT(OUT)                :: iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+10) :: ThisProcedure = ModName // 'GetPumping'

    iStat = 0
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Logger%SetLastMessage('Pumping is only available from a model instantiated for simulation!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    IF (iPumpType.NE.f_iPump_Well  .AND.  iPumpType.NE.f_iPump_ElemPump) THEN
        CALL Model%Logger%SetLastMessage('Pumping type must be a well or an element pump!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF

    IF (lRequired) THEN
        CALL Model%AppGW%GetPumpRequired(iPumpType,rPumping)
    ELSE
        CALL Model%AppGW%GetPumpActual(iPumpType,rPumping)
    END IF

  END SUBROUTINE GetPumping
  
   
  ! -------------------------------------------------------------
  ! --- GET ACTUAL NODAL PUMPING
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetNodalGWPumping_Actual(Model,NodalPumpActual)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    REAL(8),INTENT(OUT)         :: NodalPumpActual(:,:)
    
    CALL Model%AppGW%GetNodalPumpActual(NodalPumpActual)
    
  END SUBROUTINE GetNodalGWPumping_Actual
  
  
  ! -------------------------------------------------------------
  ! --- GET REQUIRED NODAL PUMPING
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetNodalGWPumping_Required(Model,NodalPumpRequired)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    REAL(8),INTENT(OUT)         :: NodalPumpRequired(:,:)
    
    CALL Model%AppGW%GetNodalPumpRequired(NodalPumpRequired)
    
  END SUBROUTINE GetNodalGWPumping_Required


  ! -------------------------------------------------------------
  ! --- GET THE GROUNDWATER HEADS OF THE LAST SPLIT OF PUMPING AMONG ELEMENT NODES
  ! --- IN THE CURRENT TIME STEP (iFlag = 0 if they were the start-of-step heads, 1 otherwise)
  ! -------------------------------------------------------------
  SUBROUTINE GetPumpDistHeads(Model,iFlag,rHeads,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(OUT)     :: iFlag
    REAL(8),INTENT(OUT)     :: rHeads(:,:)
    INTEGER,INTENT(OUT)     :: iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+16) :: ThisProcedure = ModName // 'GetPumpDistHeads'

    iStat = 0
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Logger%SetLastMessage('Heads used to split pumping are only available from a model instantiated for simulation!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    IF (SIZE(rHeads,DIM=1).NE.Model%AppGrid%NNodes  .OR.  SIZE(rHeads,DIM=2).NE.Model%Stratigraphy%NLayers) THEN
        CALL Model%Logger%SetLastMessage('Array for the heads used to split pumping must have a row for each node and a column for each layer!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    CALL Model%AppGW%GetPumpDistHeads(iFlag,rHeads,iStat)

  END SUBROUTINE GetPumpDistHeads
  
  
  ! -------------------------------------------------------------
  ! --- GET PERCOLATION FLOW FOR EACH SMALL WATERSHEDS
  ! -------------------------------------------------------------
  SUBROUTINE GetSWShedPercolationFlows(Model,PercFlows)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: PercFlows(:)
    
    CALL Model%AppSWShed%GetPercFlow_ForAllSmallWatersheds(PercFlows)
    
  END SUBROUTINE GetSWShedPercolationFlows
  
  
  ! -------------------------------------------------------------
  ! --- GET PERCOLATION FOR ONE SMALL WATERSHED (PERC WITHIN THE SMALL WATERSHED)
  ! -------------------------------------------------------------
  PURE FUNCTION GetSWShedRootZonePercolation_ForOneSWShed(Model,iSWShed) RESULT(Perc)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(IN)          :: iSWShed
    REAL(8)                     :: Perc
    
    Perc = Model%AppSWShed%GetRootZonePerc_ForOneSmallWatershed(iSWShed)
    
  END FUNCTION GetSWShedRootZonePercolation_ForOneSWShed
  
  
  ! -------------------------------------------------------------
  ! --- GET ELEMENT NODES
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetElementConfigData(Model,iElem,Nodes)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(IN)          :: iElem
    INTEGER,INTENT(OUT)         :: Nodes(4)
    
    Nodes = Model%AppGrid%Vertex(:,iElem)
    
  END SUBROUTINE GetElementConfigData


  ! -------------------------------------------------------------
  ! --- GET ELEMENT AREAS
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetElementAreas(Model,Areas)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    REAL(8),INTENT(OUT)         :: Areas(Model%AppGrid%NElements)
    
    Areas = Model%AppGrid%AppElement%Area
    
  END SUBROUTINE GetElementAreas


  ! -------------------------------------------------------------
  ! --- GET AppStream
  ! -------------------------------------------------------------
  SUBROUTINE GetAppStream(Model,AppStream)
    CLASS(ModelType),TARGET     :: Model
    TYPE(AppStreamType),INTENT(OUT) :: AppStream
    
    AppStream = Model%AppStream
    
  END SUBROUTINE GetAppStream
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM NODE IDS
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetStrmNodeIDs(Model,IDs)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(OUT)         :: IDs(:)
    
    CALL Model%AppStream%GetStrmNodeIDs(IDs)
    
  END SUBROUTINE GetStrmNodeIDs


  ! -------------------------------------------------------------
  ! --- GET NUMBER OF STREAM NODES
  ! -------------------------------------------------------------
  PURE FUNCTION GetNStrmNodes(Model) RESULT(NStrmNodes)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER                     :: NStrmNodes
    
    NStrmNodes = Model%AppStream%GetNStrmNodes()
    
  END FUNCTION GetNStrmNodes

  
  ! -------------------------------------------------------------
  ! --- GET STREAM REACH IDS
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetStrmReachIDs(Model,IDs)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(OUT)         :: IDs(:)
    
    CALL Model%AppStream%GetReachIDs(IDs)
    
  END SUBROUTINE GetStrmReachIDs


  ! -------------------------------------------------------------
  ! --- GET REACHES FOR SOME STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetReaches_ForStrmNodes(Model,iStrmNodes,iReaches,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iStrmNodes(:)
    INTEGER,INTENT(OUT)         :: iReaches(:),iStat
    
    CALL Model%AppStream%GetReaches_ForStrmNodes(iStrmNodes,iReaches,iStat)
    
  END SUBROUTINE GetReaches_ForStrmNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF STREAM NODES DRAINING INTO A NODE
  ! -------------------------------------------------------------
  FUNCTION GetStrmNUpstrmNodes(Model,iStrmNode) RESULT(iNNodes)
     CLASS(ModelType),TARGET :: Model
     INTEGER,INTENT(IN)          :: iStrmNode
     INTEGER                     :: iNNodes
     
     iNNodes = Model%AppStream%GetNUpstrmNodes(iStrmNode)
     
  END FUNCTION GetStrmNUpstrmNodes
     
     
  ! -------------------------------------------------------------
  ! --- GET STREAM NODE INDICES FLOWING INTO ANOTHER NODE 
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmUpstrmNodes(Model,iStrmNode,iUpstrmNodes)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iStrmNode
    INTEGER,ALLOCATABLE         :: iUpstrmNodes(:)
    
    CALL Model%AppStream%GetUpstrmNodes(iStrmNode,iUpstrmNodes)
    
  END SUBROUTINE GetStrmUpstrmNodes
  
  
  ! -------------------------------------------------------------
  ! --- CHECK IF STREAM NODE 1 IS UPSTREAM OF STREAM NODE 2, CONSIDERING THE ENTIRE NETWORK
  ! -------------------------------------------------------------
  SUBROUTINE IsStrmUpstreamNode(Model,iStrmNode1,iStrmNode2,lUpstrm,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iStrmNode1,iStrmNode2
    LOGICAL,INTENT(OUT)         :: lUpstrm
    INTEGER,INTENT(OUT)         :: iStat
    
    IF (iStrmNode1.EQ.0  .OR. iStrmNode2.EQ.0) THEN
        lUpstrm = .FALSE.
        iStat   = 0
        RETURN
    END IF
    
    CALL Model%AppStream%IsUpstreamNode(iStrmNode1,iStrmNode2,.FALSE.,lUpstrm,iStat)
    
  END SUBROUTINE IsStrmUpstreamNode
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF REACHES IMMEDIATELY UPSTREAM OF A GIVEN REACH
  ! -------------------------------------------------------------
  FUNCTION GetReachNUpstrmReaches(Model,iReach) RESULT(iNReaches)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iReach
    INTEGER                     :: iNReaches
    
    !Get number of reaches upstream
    iNReaches = Model%AppStream%GetReachNUpstrmReaches(iReach)
    
  END FUNCTION GetReachNUpstrmReaches
  
  
  ! -------------------------------------------------------------
  ! --- GET REACHES IMMEDIATELY UPSTREAM OF A GIVEN REACH
  ! -------------------------------------------------------------
  SUBROUTINE GetReachUpstrmReaches(Model,iReach,iUpstrmReaches)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iReach
    INTEGER,ALLOCATABLE         :: iUpstrmReaches(:)
    
    CALL Model%AppStream%GetReachUpstrmReaches(iReach,iUpstrmReaches)

  END SUBROUTINE GetReachUpstrmReaches
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF STREAM REACHES
  ! -------------------------------------------------------------
  PURE FUNCTION GetNReaches(Model) RESULT(NReach)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER                     :: NReach
    
    NReach = Model%AppStream%GetNReaches()
    
  END FUNCTION GetNReaches


  ! -------------------------------------------------------------
  ! --- GET NUMBER OF DATA POINTS IN STREAM RATING TABLE FOR A STREAM NODE
  ! -------------------------------------------------------------
  PURE FUNCTION GetNRatingTablePoints(Model,iStrmNode) RESULT(N)
    CLASS(MOdelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(IN)          :: iStrmNode
    INTEGER                     :: N
    
    N = Model%AppStream%GetNRatingTablePoints(iStrmNode)
    
  END FUNCTION GetNRatingTablePoints


  ! -------------------------------------------------------------
  ! --- GET ALL REACH UPSTREAM NODES
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetReachUpstrmNodes(Model,iNodes)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(OUT)         :: iNodes(:)
    
    !Local variables
    INTEGER :: indxReach
    
    DO indxReach=1,SIZE(iNodes)
      iNodes(indxReach) = Model%AppStream%GetReachUpstrmNode(indxReach)
    END DO
        
  END SUBROUTINE GetReachUpstrmNodes


  ! -------------------------------------------------------------
  ! --- GET ALL REACH DOWNSTREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetReachDownstrmNodes(Model,iNodes)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(OUT)         :: iNodes(:)
    
    !Local variables
    INTEGER :: indxReach
    
    DO indxReach=1,SIZE(iNodes)
      iNodes(indxReach) = Model%AppStream%GetReachDownstrmNode(indxReach)
    END DO
    
  END SUBROUTINE GetReachDownstrmNodes


  ! -------------------------------------------------------------
  ! --- GET ALL REACH OUTFLOW DESTINATIONS
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetReachOutflowDest(Model,iDest)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(OUT)         :: iDest(:)
    
    !Local variables
    INTEGER :: indxReach
    
    DO indxReach=1,SIZE(iDest)
      iDest(indxReach) = Model%AppStream%GetReachOutflowDest(indxReach)
    END DO
        
  END SUBROUTINE GetReachOutflowDest


  ! -------------------------------------------------------------
  ! --- GET ALL REACH OUTFLOW DESTINATION TYPES
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetReachOutflowDestTypes(Model,iDestType)
    CLASS(MOdelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(OUT)         :: iDestType(:)
    
    !Local variables
    INTEGER :: indxReach
    
    DO indxReach=1,SIZE(iDestType)
      iDestType(indxReach) = Model%AppStream%GetReachOutflowDestType(indxReach)
    END DO
        
  END SUBROUTINE GetReachOutflowDestTypes


  ! -------------------------------------------------------------
  ! --- GET NUMBER OF NODES IN A REACH GIVEN BY ITS INDEX
  ! -------------------------------------------------------------
  PURE FUNCTION GetReachNNodes(Model,iReach) RESULT(iReachNNodes)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(IN)          :: iReach
    INTEGER                     :: iReachNNodes
    
    iReachNNodes = Model%AppStream%GetReachNNodes(iReach)

  END FUNCTION GetReachNNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF DIVERSIONS
  ! -------------------------------------------------------------
  FUNCTION GetNDiversions(Model) RESULT(iNDiver)
    CLASS(ModelType),TARGET :: Model
    INTEGER                     :: iNDiver
    
    IF (Model%lModel_ForInquiry_Defined) THEN
        iNDiver = Model%Model_ForInquiry%GetNLocations(f_iLocationType_Diversion)
    ELSE
        iNDiver = Model%AppStream%GetNDiver()
    END IF

  END FUNCTION GetNDiversions
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM DIVERSION IDS
  ! -------------------------------------------------------------
  SUBROUTINE GetDiversionIDs(Model,IDs)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(OUT)         :: IDs(:)
    
    !Local variables
    INTEGER             :: iDummy
    INTEGER,ALLOCATABLE :: IDs_Local(:)
    
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetLocationIDs(iDummy,f_iLocationType_Diversion,IDs_Local)
        IDs = IDs_Local
    ELSE
        CALL Model%AppStream%GetDiversionIDs(IDs)
    END IF
    
  END SUBROUTINE GetDiversionIDs


  ! -------------------------------------------------------------
  ! --- GET NUMBER OF BYPASSES
  ! -------------------------------------------------------------
  SUBROUTINE GetNBypasses(Model,iNBypass,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(OUT)         :: iNBypass,iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+12),PARAMETER :: ThisProcedure = ModName // 'GetNBypasses'
    
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Model is instantiated only partially. Number of bypasses cannot be retrieved from a partially instantiated model.',f_iWarn,ThisProcedure)
        iNBypass = 0
        iStat    = -1
    ELSE
        iNBypass = Model%AppStream%GetNBypass()
        iStat    = 0
    END IF

  END SUBROUTINE GetNBypasses
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM BYPASS IDS
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetBypassIDs(Model,IDs)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(OUT)         :: IDs(:)
    
    CALL Model%AppStream%GetBypassIDs(IDs)
    
  END SUBROUTINE GetBypassIDs


  ! -------------------------------------------------------------
  ! --- GET BYPASS/DIVERSION ORIGIN AND DESTINATION DATA
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetBypassDiversionOriginDestData(Model,lIsBypass,iBypassOrDiver,iNodeExport,iDestType,iDest)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    LOGICAL,INTENT(IN)          :: lIsBypass
    INTEGER,INTENT(IN)          :: iBypassOrDiver
    INTEGER,INTENT(OUT)         :: iNodeExport,iDestType,iDest
    
    CALL Model%AppStream%GetBypassDiverOriginDestData(lIsBypass,iBypassOrDiver,iNodeExport,iDestType,iDest)
    
  END SUBROUTINE GetBypassDiversionOriginDestData
  

  ! -------------------------------------------------------------
  ! --- GET FLOW RECEIVED FROM A BYPASS (AFTER RECOVERABLE AND NON-RECOVERABLE LOSSES ARE TAKEN OUT)
  ! -------------------------------------------------------------
  PURE FUNCTION GetBypassReceived_FromABypass(Model,iBypass) RESULT(rFlow)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(IN)          :: iBypass
    REAL(8)                     :: rFlow
    
    rFlow = Model%AppStream%GetBypassReceived_FromABypass(iBypass)
    
  END FUNCTION GetBypassReceived_FromABypass
  
  
  ! -------------------------------------------------------------
  ! --- GET BYPASS OUTFLOWS FOR ALL BYPASSES
  ! -------------------------------------------------------------
  SUBROUTINE GetBypassOutflows(Model,rOutflows)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: rOutflows(:)
    
    CALL Model%AppStream%GetBypassOutflows(rOutflows)
    
  END SUBROUTINE GetBypassOutflows
  
    
  ! -------------------------------------------------------------
  ! --- GET BYPASS RECOVERABLE LOSS FACTOR
  ! -------------------------------------------------------------
  FUNCTION GetBypassRecoverableLossFactor(Model,iBypass) RESULT(rFactor)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iBypass
    REAL(8)                     :: rFactor
    
    rFactor = Model%AppStream%GetBypassRecoverableLossFactor(iBypass)
    
  END FUNCTION GetBypassRecoverableLossFactor
  
  
  ! -------------------------------------------------------------
  ! --- GET BYPASS NON-RECOVERABLE LOSS FACTOR
  ! -------------------------------------------------------------
  FUNCTION GetBypassNonRecoverableLossFactor(Model,iBypass) RESULT(rFactor)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iBypass
    REAL(8)                     :: rFactor
    
    rFactor = Model%AppStream%GetBypassNonRecoverableLossFactor(iBypass)
    
  END FUNCTION GetBypassNonRecoverableLossFactor
  
  
  ! -------------------------------------------------------------
  ! --- GET GROUNDWATER NODES FOR EACH STREAM NODE AT A REACH
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetReachGWNodes(Model,iReach,NNodes,iGWNodes)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(IN)          :: iReach,NNodes
    INTEGER,INTENT(OUT)         :: iGWNodes(NNodes)
    
    !Local variables
    INTEGER :: iUpstrmNode,iDownstrmNode,indxNode,iCount
    
    !Initialize
    iUpstrmNode   = Model%AppStream%GetReachUpstrmNode(iReach)
    iDownstrmNode = Model%AppStream%GetReachDownstrmNode(iReach)
    iCount        = 0
    
    iGWNodes      = 0
    
    !Get the corresponding gw nodes (no more than the caller has room for; without streams the reach is 0 to 0)
    DO indxNode=iUpstrmNode,MIN(iDownstrmNode,iUpstrmNode+NNodes-1)
      iCount           = iCount + 1
      iGWNodes(iCount) = Model%StrmGWConnector%GetGWNode(indxNode)
    END DO
    
  END SUBROUTINE GetReachGWNodes


  ! -------------------------------------------------------------
  ! --- GET STREAM NODES FOR A GIVEN REACH 
  ! -------------------------------------------------------------
  SUBROUTINE GetReachStrmNodes(Model,iReach,iStrmNodes,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iReach
    INTEGER,ALLOCATABLE         :: iStrmNodes(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    CALL Model%AppStream%GetReachStrmNodes(iReach,iStrmNodes,iStat) 
    
  END SUBROUTINE GetReachStrmNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM BOTTOM ELEVATIONS
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmBottomElevs(Model,rElevs,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: rElevs(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    CALL Model%AppStream%GetBottomElevations(Model%lModel_ForInquiry_Defined,rElevs,iStat)
    
  END SUBROUTINE GetStrmBottomElevs
  

  ! -------------------------------------------------------------
  ! --- GET STREAM STAGES
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmStages(Model,rStages,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: rStages(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    CALL Model%AppStream%GetStages(Model%lModel_ForInquiry_Defined,rStages,iStat)
    
  END SUBROUTINE GetStrmStages
  

  ! -------------------------------------------------------------
  ! --- GET STREAM FLOWS
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmFlows(Model,rFlows)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: rFlows(:)
    
    CALL Model%AppStream%GetFlows(rFlows)
    
  END SUBROUTINE GetStrmFlows
  

  ! -------------------------------------------------------------
  ! --- GET STREAM FLOW AT A NODE
  ! -------------------------------------------------------------
  PURE FUNCTION GetStrmFlow(Model,iStrmNode) RESULT(rFlow)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(IN)          :: iStrmNode 
    REAL(8)                     :: rFlow
    
    rFlow = Model%AppStream%GetFlow(iStrmNode)
    
  END FUNCTION GetStrmFlow
  

  ! -------------------------------------------------------------
  ! --- GET STREAM INFLOWS AT A GIVEN SET OF INFLOW INDICES
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetStrmInflows_AtSomeInflows(Model,iInflows,rInflows)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(IN)          :: iInflows(:) 
    REAL(8),INTENT(OUT)         :: rInflows(:)
    
    CALL Model%AppStream%GetInflows_AtSomeInflows(iInflows,rInflows)
    
  END SUBROUTINE GetStrmInflows_AtSomeInflows
  

  ! -------------------------------------------------------------
  ! --- GET STREAM INFLOWS AT A SET OF NODES
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetStrmInflows_AtSomeNodes(Model,iStrmNodes,rInflows)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(IN)          :: iStrmNodes(:) 
    REAL(8),INTENT(OUT)         :: rInflows(:)
    
    CALL Model%AppStream%GetInflows_AtSomeNodes(iStrmNodes,rInflows)
    
  END SUBROUTINE GetStrmInflows_AtSomeNodes
  

  ! -------------------------------------------------------------
  ! --- GET STREAM INFLOW AT A NODE
  ! -------------------------------------------------------------
  PURE FUNCTION GetStrmInflow_AtANode(Model,iStrmNode) RESULT(rInflow)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(IN)          :: iStrmNode 
    REAL(8)                     :: rInflow
    
    rInflow = Model%AppStream%GetInflow_AtANode(iStrmNode)
    
  END FUNCTION GetStrmInflow_AtANode
  

  ! -------------------------------------------------------------
  ! --- GET NUMBER OF STREAM INFLOWS
  ! -------------------------------------------------------------
  PURE FUNCTION GetStrmNInflows(Model) RESULT(iNInflows)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER                     :: iNInflows
    
    iNInflows = Model%AppStream%GetNInflows()
    
  END FUNCTION GetStrmNInflows
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM INFLOW NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmInflowNodes(Model,iNodes)
    CLASS(ModelType),TARGET :: Model
    INTEGER,ALLOCATABLE         :: iNodes(:)
    
    CALL Model%AppStream%GetInflowNodes(iNodes)
    
  END SUBROUTINE GetStrmInflowNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM INFLOW IDs
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmInflowIDs(Model,IDs)
    CLASS(ModelType),TARGET :: Model
    INTEGER,ALLOCATABLE         :: IDs(:)
    
    CALL Model%AppStream%GetInflowIDs(IDs)
    
  END SUBROUTINE GetStrmInflowIDs
  
  
  ! -------------------------------------------------------------
  ! --- GET TRIBUTARY INFLOWS AT ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmTributaryInflows(Model,rQTRIB,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: rQTRIB(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+23),PARAMETER :: ThisProcedure = ModName // 'GetStrmTributaryInflows'
    
    !Initialize
    iStat = 0
    
    !Make sure it is not Model_ForInquiry
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Stream tributary inflows cannot be retrieved from the model when it is instantiated for inquiry!',f_iWarn,ThisProcedure)
        rQTRIB = 0.0
        iStat  = -1
        RETURN
    END IF
    
    rQTRIB = Model%QTRIB
    
  END SUBROUTINE GetStrmTributaryInflows
  
  
  ! -------------------------------------------------------------
  ! --- GET RAINFALL RUNOFF AT ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmRainfallRunoff(Model,rQROFF,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: rQROFF(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+21),PARAMETER :: ThisProcedure = ModName // 'GetStrmRainfallRunoff'
    
    !Initialize
    iStat = 0
    
    !Make sure it is not Model_ForInquiry
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Rainfall runoff into stream nodes cannot be retrieved from the model when it is instantiated for inquiry!',f_iWarn,ThisProcedure)
        rQROFF = 0.0
        iStat  = -1
        RETURN
    END IF
    
    rQROFF = Model%QROFF
    
  END SUBROUTINE GetStrmRainfallRunoff
  
  
  ! -------------------------------------------------------------
  ! --- GET RETURN FLOW AT ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmReturnFlows(Model,rQRTRN,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: rQRTRN(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+18),PARAMETER :: ThisProcedure = ModName // 'GetStrmReturnFlows'
    
    !Initialize
    iStat = 0
    
    !Make sure it is not Model_ForInquiry
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Return flow into stream nodes cannot be retrieved from the model when it is instantiated for inquiry!',f_iWarn,ThisProcedure)
        rQRTRN = 0.0
        iStat  = -1
        RETURN
    END IF
    
    rQRTRN = Model%QRTRN
    
  END SUBROUTINE GetStrmReturnFlows
  
  
  ! -------------------------------------------------------------
  ! --- GET POND DRAINS INTO ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmPondDrains(Model,rQRPONDDRAIN,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: rQRPONDDRAIN(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+17),PARAMETER :: ThisProcedure = ModName // 'GetStrmPondDrains'
    
    !Initialize
    iStat = 0
    
    !Make sure it is not Model_ForInquiry
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Pond drains into stream nodes cannot be retrieved from the model when it is instantiated for inquiry!',f_iWarn,ThisProcedure)
        rQRPONDDRAIN = 0.0
        iStat        = -1
        RETURN
    END IF
    
    rQRPONDDRAIN = Model%QRPONDDRAIN
    
  END SUBROUTINE GetStrmPondDrains
  
  
  ! -------------------------------------------------------------
  ! --- GET TILE DRAINS INTO ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmTileDrains(Model,rQDRAIN,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: rQDRAIN(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+17),PARAMETER :: ThisProcedure = ModName // 'GetStrmTileDrains'
    
    !Initialize
    iStat = 0
    
    !Make sure it is not Model_ForInquiry
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Tile drains into stream nodes cannot be retrieved from the model when it is instantiated for inquiry!',f_iWarn,ThisProcedure)
        rQDRAIN = 0.0
        iStat   = -1
        RETURN
    END IF
    
    rQDRAIN = Model%QTDRAIN
    
  END SUBROUTINE GetStrmTileDrains
  
  
  ! -------------------------------------------------------------
  ! --- GET RIPARIAN ET FROM ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmRiparianETs(Model,rQRVET,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: rQRVET(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+18),PARAMETER :: ThisProcedure = ModName // 'GetStrmRiparianETs'
    
    !Initialize
    iStat = 0
    
    !Make sure it is not Model_ForInquiry
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Riparian ET from stream nodes cannot be retrieved from the model when it is instantiated for inquiry!',f_iWarn,ThisProcedure)
        rQRVET = 0.0
        iStat  = -1
        RETURN
    END IF
    
    CALL Model%RootZone%GetActualRiparianET_AtStrmNodes(rQRVET)
    
  END SUBROUTINE GetStrmRiparianETs
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM SURFACE EVAPORATION FROM ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmEvap(Model,rStrmEvap,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: rStrmEvap(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+11) :: ThisProcedure = ModName // 'GetStrmEvap'
    
    !Initialize
    iStat = 0
    
    !Make sure it is not Model_ForInquiry
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Stream surface evaporation cannot be retrieved from the model when it is instantiated for inquiry!',f_iWarn,ThisProcedure)
        rStrmEvap = 0.0
        iStat     = -1
        RETURN
    END IF
    
    CALL Model%AppStream%GetStrmEvap(rStrmEvap)
    
  END SUBROUTINE GetStrmEvap
  
  
  ! -------------------------------------------------------------
  ! --- GET GAIN FROM GROUNDWATER AT ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmGainFromGW(Model,rGainFromGW,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: rGainFromGW(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+17),PARAMETER :: ThisProcedure = ModName // 'GetStrmGainFromGW'
    REAL(8)                                :: QSWGW(SIZE(rGainFromGW))
    
    !Initialize
    iStat = 0
    
    !Make sure it is not Model_ForInquiry
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Gain from groundwater at stream nodes cannot be retrieved from the model when it is instantiated for inquiry!',f_iWarn,ThisProcedure)
        rGainFromGW = 0.0
        iStat       = -1
        RETURN
    END IF
    
    !Stream-aquifer interaction
    !(+: flow from stream to groundwater, so multiply with - to make it gain from gw)
    CALL Model%StrmGWConnector%GetFlowAtAllStrmNodes(.TRUE.,QSWGW)  !Inside model area
    rGainFromGW = -QSWGW
    CALL Model%StrmGWConnector%GetFlowAtAllStrmNodes(.FALSE.,QSWGW) !Outside model area
    rGainFromGW = rGainFromGW - QSWGW
    
  END SUBROUTINE GetStrmGainFromGW
  
  
  ! -------------------------------------------------------------
  ! --- GET INFLOWS FROM LAKES AT ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmGainFromLakes(Model,rGainFromLake,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: rGainFromLake(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+20),PARAMETER :: ThisProcedure = ModName // 'GetStrmGainFromLakes'
    INTEGER                                :: indxNode
    
    !Initialize
    iStat = 0
    
    !Make sure it is not Model_ForInquiry
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Gain from lakes at stream nodes cannot be retrieved from the model when it is instantiated for inquiry!',f_iWarn,ThisProcedure)
        rGainFromLake = 0.0
        iStat         = -1
        RETURN
    END IF

    !Inflows from lakes
    DO indxNode=1,SIZE(rGainFromLake)
        rGainFromLake(indxNode) = Model%StrmLakeConnector%GetFlow(f_iLakeToStrmFlow,indxNode)
    END DO

  END SUBROUTINE GetStrmGainFromLakes
  
  
  ! -------------------------------------------------------------
  ! --- GET NET BYPASS INFLOWS AT ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmNetBypassInflows(Model,rBPInflows,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: rBPInflows(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+23),PARAMETER :: ThisProcedure = ModName // 'GetStrmNetBypassInflows'
    
    !Initialize
    iStat = 0
    
    !Make sure it is not Model_ForInquiry
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Net bypass inflows at stream nodes cannot be retrieved from the model when it is instantiated for inquiry!',f_iWarn,ThisProcedure)
        rBPInflows = 0.0
        iStat      = -1
        RETURN
    END IF

    !Net inflows from bypasses
    CALL Model%AppStream%GetNetBypassInflows(rBPINflows)

  END SUBROUTINE GetStrmNetBypassInflows
  
  
  ! -------------------------------------------------------------
  ! --- GET BYPASS INFLOWS AT ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmBypassInflows(Model,rBPInflows,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: rBPInflows(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+20),PARAMETER :: ThisProcedure = ModName // 'GetStrmBypassInflows'
    
    !Initialize
    iStat = 0
    
    !Make sure it is not Model_ForInquiry
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Bypass inflows at stream nodes cannot be retrieved from the model when it is instantiated for inquiry!',f_iWarn,ThisProcedure)
        rBPInflows = 0.0
        iStat      = -1
        RETURN
    END IF

    !Net inflows from bypasses
    CALL Model%AppStream%GetStrmBypassInflows(rBPINflows)

  END SUBROUTINE GetStrmBypassInflows
  
  
  ! -------------------------------------------------------------
  ! --- GET REQUIRED DIVERSIONS AT SOME DIVERSIONS
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmRequiredDiversions_AtSomeDiversions(Model,iDivs,rDivs,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iDivs(:)
    REAL(8),INTENT(OUT)         :: rDivs(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+42),PARAMETER :: ThisProcedure = ModName // 'GetStrmRequiredDiversions_AtSomeDiversions'
    
    !Initialize
    iStat = 0
    
    !Make sure it is not Model_ForInquiry
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Required diversions cannot be retrieved from the model when it is instantiated for inquiry!',f_iWarn,ThisProcedure)
        rDivs = 0.0
        iStat = -1
        RETURN
    END IF

    !Retrieve info
    CALL Model%AppStream%GetRequiredDiversions_AtSomeDiversions(iDivs,rDivs,iStat)

  END SUBROUTINE GetStrmRequiredDiversions_AtSomeDiversions


  ! -------------------------------------------------------------
  ! --- GET THE VALUES OF ALL COLUMNS OF THE DIVERSION DATA FILE FOR THE CURRENT TIME STEP
  ! --- (as used by the model: in model units per simulation time step)
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmDiversionDataValues(Model,rValues,iStat)
    CLASS(ModelType),TARGET         :: Model
    REAL(8),ALLOCATABLE,INTENT(OUT) :: rValues(:)
    INTEGER,INTENT(OUT)             :: iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+26),PARAMETER :: ThisProcedure = ModName // 'GetStrmDiversionDataValues'

    iStat = 0
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Logger%SetLastMessage('Diversion data values are only available from a model instantiated for simulation!',f_iFatal,ThisProcedure)
        ALLOCATE (rValues(0))
        iStat = -1
        RETURN
    END IF
    CALL Model%AppStream%GetDiversionDataValues(rValues)

  END SUBROUTINE GetStrmDiversionDataValues
  
  
  ! -------------------------------------------------------------
  ! --- GET ACTUAL DIVERSIONS AT SOME DIVERSIONS
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmActualDiversions_AtSomeDiversions(Model,iDivs,rDivs,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iDivs(:)
    REAL(8),INTENT(OUT)         :: rDivs(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+40),PARAMETER :: ThisProcedure = ModName // 'GetStrmActualDiversions_AtSomeDiversions'
    
    !Initialize
    iStat = 0
    
    !Make sure it is not Model_ForInquiry
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Actual diversions cannot be retrieved from the model when it is instantiated for inquiry!',f_iWarn,ThisProcedure)
        rDivs = 0.0
        iStat = -1
        RETURN
    END IF

    !Retrieve info
    CALL Model%AppStream%GetActualDiversions_AtSomeDiversions(iDivs,rDivs,iStat)

  END SUBROUTINE GetStrmActualDiversions_AtSomeDiversions
  
  
  ! -------------------------------------------------------------
  ! --- GET DELIVERY RELATED TO A STREAM DIVERSION
  ! -------------------------------------------------------------
  PURE FUNCTION GetStrmDiversionDelivery(Model,iDiver) RESULT(rDeli)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(IN)          :: iDiver
    REAL(8)                     :: rDeli
    
    rDeli = Model%AppStream%GetDeliveryAtDiversion(iDiver)
    
  END FUNCTION GetStrmDiversionDelivery
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM NODE INDICES FOR A GIVEN SET OF DIVERSION INDICES
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmDiversionsExportNodes(Model,iDivList,iStrmNodeList)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iDivList(:)
    INTEGER,INTENT(OUT)         :: iStrmNodeList(:)
    
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetDiversionsExportNodes(iDivList,iStrmNodeList)
    ELSE
        CALL Model%AppStream%GetDiversionsExportNodes(iDivList,iStrmNodeList)
    END IF
    
  END SUBROUTINE GetStrmDiversionsExportNodes


  ! -------------------------------------------------------------
  ! --- GET NUMBER OF ELEMENTS SERVED BY A DIVERSION
  ! -------------------------------------------------------------
  FUNCTION GetStrmDiversionNElems(Model,iDiv) RESULT(iNElems)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iDiv
    INTEGER                     :: iNElems
    
    !Local variables
    INTEGER,ALLOCATABLE :: iElems(:)
    
    IF (Model%lModel_ForInquiry_Defined) THEN
        iNElems = Model%Model_ForInquiry%GetStrmDiversionNElems(iDiv)
    ELSE
        CALL Model%DiverDestinationConnector%GetServedElemList(iDiv,iElems)
        iNElems = SIZE(iElems)
    END IF
    
  END FUNCTION GetStrmDiversionNElems


  ! -------------------------------------------------------------
  ! --- GET INDICES OF ELEMENTS SERVED BY A DIVERSION
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmDiversionElems(Model,iDiv,iElems)
    CLASS(ModelType),TARGET     :: Model
    INTEGER,INTENT(IN)              :: iDiv
    INTEGER,ALLOCATABLE,INTENT(OUT) :: iElems(:)
    
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Model_ForInquiry%GetStrmDiversionElems(iDiv,iElems)
    ELSE
        CALL Model%DiverDestinationConnector%GetServedElemList(iDiv,iElems)
    END IF
    
  END SUBROUTINE GetStrmDiversionElems


  ! -------------------------------------------------------------
  ! --- GET RETURN FLOW LOCATION(S) GENERTAED OVER A SPECIFIED LAND USE FOR A STREAM DIVERSION
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmDiversionReturnLocations(Model,iLUType,iDiv,iNLocations,iLocations,iLocationTypes,iStat)
    CLASS(ModelType),TARGET     :: Model
    INTEGER,INTENT(IN)              :: iLUType,iDiv
    INTEGER,INTENT(OUT)             :: iNLocations
    INTEGER,ALLOCATABLE,INTENT(OUT) :: iLocations(:),iLocationTypes(:)
    INTEGER,INTENT(OUT)             :: iStat 
    
    !Local variables
    CHARACTER(LEN=ModNameLen+31),PARAMETER :: ThisProcedure = ModName // 'GetStrmDiversionReturnLocations'
    INTEGER                                :: iNElements,iElem,iRegion
    INTEGER,ALLOCATABLE                    :: iReturnDests(:),iReturnDestTypes(:)
    TYPE(FlowDestinationType),ALLOCATABLE  :: DivDests(:)
    
    !Initialize
    iStat      = 0
    iNElements = Model%AppGrid%GetNElements()
    
    !If only partial model is instantiated for inquiry, return an error
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Model is instantiated only partially. Return flow destinations for diversions cannot be retrieved from a partially instantiated model.',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    
    !Allocate memory for element surface water destinations and types
    ALLOCATE (iReturnDests(iNElements) , iReturnDestTypes(iNElements))
    
    !Get surface water destinations and destination types for each element
    CALL Model%RootZone%GetSurfaceFlowDestinations(iLUType,iNElements,iReturnDests)  
    CALL Model%RootZone%GetSurfaceFlowDestinationTypes(iLUType,iNElements,iReturnDestTypes)
    
    !Get destination types for all diversions
    CALL Model%AppStream%GetDiversionDestination(DivDests)
    
    !Process based on destination type
    SELECT CASE (DivDests(iDiv)%iDestType)
        !Diversion goes to a single element
        CASE (f_iFlowDest_Element)
            iNLocations       = 1
            ALLOCATE (iLocations(iNLocations) , iLocationTypes(iNLocations))
            iElem             = DivDests(iDiv)%iDest
            iLocations(1)     = iReturnDests(iElem)
            iLocationTypes(1) = iReturnDestTypes(iElem)
            
        !Diversion goes to a subregion
        CASE (f_iFlowDest_Subregion)
            iRegion        = DivDests(iDiv)%iDest
            iNLocations    = Model%AppGrid%AppSubregion(iRegion)%NRegionElements
            ALLOCATE (iLocations(iNLocations) , iLocationTypes(iNLocations))
            iLocations     = iReturnDests(Model%AppGrid%AppSubregion(iRegion)%RegionElements)
            iLocationTypes = iReturnDestTypes(Model%AppGrid%AppSubregion(iRegion)%RegionElements)
            
        !Diversion goes to a group of elements
        CASE (f_iFlowDest_ElementSet)
            iNLocations    = DivDests(iDiv)%iDestElems%NElems
            ALLOCATE (iLocations(iNLocations) , iLocationTypes(iNLocations))
            iLocations     = iReturnDests(DivDests(iDiv)%iDestElems%iElems)
            iLocationTypes = iReturnDestTypes(DivDests(iDiv)%iDestElems%iElems)
            
        !Otherwise, do nothing
        CASE DEFAULT    
    END SELECT
    
  END SUBROUTINE GetStrmDiversionReturnLocations
  
  
  ! -------------------------------------------------------------
  ! --- GET RECAHRGE ZONE FOR A STREAM DIVERSION
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmDiversionRechargeZone(Model,iDiv,iElems,rFracs,iStat)
    CLASS(ModelType),TARGET     :: Model
    INTEGER,INTENT(IN)              :: iDiv
    INTEGER,ALLOCATABLE,INTENT(OUT) :: iElems(:)
    REAL(8),ALLOCATABLE,INTENT(OUT) :: rFracs(:)
    INTEGER,INTENT(OUT)             :: iStat
    
    !Local variables
    INTEGER :: iElemIDs(Model%AppGrid%GetNElements())
    
    CALL Model%AppGrid%GetElementIDs(iElemIDs)
    
    CALL Model%AppStream%GetDiversionRechargeZone(Model%cStrmSimMainInputFileName,Model%cSIMWorkingDirectory,iElemIDs,iDiv,iElems,rFracs,iStat)
    
  END SUBROUTINE GetStrmDiversionRechargeZone
  
    
  ! -------------------------------------------------------------
  ! --- GET STREAM RATING TABLE
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmRatingTable(Model,iStrmNode,NPoints,Stage,Flow)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iStrmNode,NPoints
    REAL(8),INTENT(OUT)         :: Stage(NPoints),Flow(NPoints)
    
    CALL Model%AppStream%GetStageFlowRatingTable(iStrmNode,Stage,Flow)
    
  END SUBROUTINE GetStrmRatingTable
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM SEEPAGE TO GROUNDWATER AT A GIVEN STREAM NODE
  ! -------------------------------------------------------------
  FUNCTION GetStrmSeepToGW_AtOneNode(Model,iStrmNode,iInsideModel) RESULT(Seepage)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iStrmNode,iInsideModel
    REAL(8)                     :: Seepage
    
    IF (iInsideModel .EQ. 1) THEN
        Seepage = Model%StrmGWConnector%GetFlowAtSomeStrmNodes(iStrmNode,iStrmNode,lInsideModel=.TRUE.)
    ELSE
        Seepage = Model%StrmGWConnector%GetFlowAtSomeStrmNodes(iStrmNode,iStrmNode,lInsideModel=.FALSE.)
    END IF
    
  END FUNCTION GetStrmSeepToGW_AtOneNode
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM HEAD AT A GIVEN STREAM NODE
  ! -------------------------------------------------------------
  PURE FUNCTION GetStrmHead_AtOneNode(Model,iStrmNode,lPrevious) RESULT(Head)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(IN)          :: iStrmNode
    LOGICAL,INTENT(IN)          :: lPrevious
    REAL(8)                     :: Head
    
    Head = Model%AppStream%GetHead_AtOneNode(iStrmNode,lPrevious)
    
  END FUNCTION GetStrmHead_AtOneNode
  
  
  ! -------------------------------------------------------------
  ! --- RETRIEVE WSA AT EACH STREAM NODE
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmWSAs(Model,rWSAs,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT) :: rWSAs(:)
    INTEGER,INTENT(OUT) :: iStat
    
    !Local variables
    INTEGER :: iNodes(SIZE(rWSAs)),indx
    
    !Initialize
    iStat  = 0
    iNodes = [(indx,indx=1,SIZE(iNodes))]
    
    CALL Model%AppStream%GetWSAs_AtSomeNodes(iNodes,rWSAs)
    
  END SUBROUTINE GetStrmWSAs
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF LAKES
  ! -------------------------------------------------------------
  PURE FUNCTION GetNLakes(Model) RESULT(NLakes)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER                     :: NLakes
    
    NLakes = Model%AppLake%GetNLakes()
    
  END FUNCTION GetNLakes
  
  
  ! -------------------------------------------------------------
  ! --- GET LAKE IDs
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetLakeIDs(Model,IDs)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(OUT)         :: IDs(:)
    
    CALL Model%AppLake%GetLakeIDs(IDs)
    
  END SUBROUTINE GetLakeIDs
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF ELEMENTS IN A LAKE
  ! -------------------------------------------------------------
  PURE FUNCTION GetNElementsInLake(Model,iLake) RESULT(NElements)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(IN)          :: iLake
    INTEGER                     :: NElements
    
    NElements = Model%AppLake%GetNElementsInLake(iLake)
    
  END FUNCTION GetNElementsInLake
  
  
  ! -------------------------------------------------------------
  ! --- GET ELEMENTS IN A LAKE
  ! -------------------------------------------------------------
  SUBROUTINE GetElementsInLake(Model,iLake,NElems,Elems)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iLake,NElems
    INTEGER,INTENT(OUT)         :: Elems(NElems)
    
    !Local variables
    INTEGER             :: ErrorCode
    INTEGER,ALLOCATABLE :: Elems_Local(:)
    
    !Get lake elements
    CALL Model%AppLake%GetLakeElements(iLake,Elems_Local)
    Elems = Elems_Local
    
    !Clear memeory
    DEALLOCATE (Elems_Local , STAT=ErrorCode)
    
  END SUBROUTINE GetElementsInLake
  
  
  ! -------------------------------------------------------------
  ! --- GET ALL LAKE ELEMENTS
  ! -------------------------------------------------------------
  SUBROUTINE GetAllLakeElements(Model,Elems)
    CLASS(ModelType),TARGET :: Model
    INTEGER,ALLOCATABLE         :: Elems(:)
    
    CALL Model%AppLake%GetAllLakeElements(Elems)
    
  END SUBROUTINE GetAllLakeElements
  
  
  ! -------------------------------------------------------------
  ! --- GET AVERAGE AG. PUMPING-WEIGHTED DEPTH-TO-GW AT SPECIFIED ZONES DEFINED BY SETS OF ELEMENTS 
  ! -------------------------------------------------------------
  SUBROUTINE GetZoneAgPumpingAverageDepthToGW(Model,iElems,iElemZones,rAveDepthToGW,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iElems(:),iElemZones(:)
    REAL(8),INTENT(OUT)         :: rAveDepthToGW(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+32),PARAMETER :: ThisProcedure = ModName // 'GetZoneAgPumpingAverageDepthToGW'
    INTEGER                                :: indx,iZone,iLoc,iElem
    REAL(8)                                :: rElemAgAreas(Model%AppGrid%NElements),rZoneElemAgAreas(SIZE(iElems)),rZoneAgAreas(SIZE(rAveDepthToGW))
    INTEGER,ALLOCATABLE                    :: iZoneList(:)
    
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Model is instantiated only partially. Average depth to groundwater cannot be retrieved from a partially instantiated model.',f_iWarn,ThisProcedure)
        rAveDepthToGW = 0.0
        iStat         = -1
        RETURN
    ELSE
        iStat = 0
    END IF
    
    !Element ag areas
    CALL Model%RootZone%GetElementAgAreas(rElemAgAreas)
    
    !Ag areas listed for zones
    rZoneElemAgAreas = rElemAgAreas(iElems)
    
    !Compile the zone list
    CALL GetUniqueArrayComponents(iElemZones,iZoneList)
    CALL ShellSort(iZoneList)
    
    !Compute zone ag areas
    rZoneAgAreas = 0.0
    DO indx=1,SIZE(iElems)
        iZone              = iElemZones(indx)
        iLoc               = LocateInList(iZone,iZoneList)
        iElem              = iElems(indx)
        rZoneAgAreas(iLoc) = rZoneAgAreas(iLoc) + rElemAgAreas(iElem)
    END DO
    
    !Compute ag-pumping-averaged depth-to-gw
    CALL Model%AppGW%GetZoneAgPumpingAverageDepthToGW(Model%AppGrid,Model%Stratigraphy,iElems,iElemZones,iZoneList,rZoneElemAgAreas,rZoneAgAreas,rAveDepthToGW)
    
  END SUBROUTINE GetZoneAgPumpingAverageDepthToGW
  
  
  ! -------------------------------------------------------------
  ! --- GET AVERAGE AG. PUMPING-WEIGHTED DEPTH-TO-GW AT EACH SUBREGION
  ! -------------------------------------------------------------
  SUBROUTINE GetSubregionAgPumpingAverageDepthToGW(Model,AveDepthToGW,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT)         :: AveDepthToGW(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+37),PARAMETER :: ThisProcedure = ModName // 'GetSubregionAgPumpingAverageDepthToGW'
    REAL(8)                                :: ElemAgAreas(Model%AppGrid%NElements), RegionAgAreas(Model%AppGrid%NSubregions+1)   !Subregions and their total
    
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Model is instantiated only partially. Average depth to groundwater cannot be retrieved from a partially instantiated model.',f_iWarn,ThisProcedure)
        AveDepthToGW = 0.0
        iStat        = -1
        RETURN
    ELSE
        iStat = 0
    END IF
    
    !Element ag areas
    CALL Model%RootZone%GetElementAgAreas(ElemAgAreas)
    
    !Subregional ag areas
    CALL Model%RootZone%GetSubregionAgAreas(Model%AppGrid,RegionAgAreas)
    
    CALL Model%AppGW%GetSubregionAgPumpingAverageDepthToGW(Model%AppGrid,Model%Stratigraphy,ElemAgAreas,RegionAgAreas,AveDepthToGW)
    
  END SUBROUTINE GetSubregionAgPumpingAverageDepthToGW
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF AG CROPS
  ! -------------------------------------------------------------
  SUBROUTINE GetNAgCrops(Model,NCrops,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(OUT)         :: NCrops,iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+11),PARAMETER :: ThisProcedure = ModName // 'GetNAgCrops'
    
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Model is instantiated only partially. Number of ag. crops cannot be retrieved from a partially instantiated model.',f_iWarn,ThisProcedure)
        NCrops = 0
        iStat = -1
    ELSE
        NCrops = Model%RootZone%GetNAgCrops()
        iStat = 0
    END IF
    
  END SUBROUTINE GetNAgCrops
  
  
  ! -------------------------------------------------------------
  ! --- GET MAXIMUM AND MINIMUM NET RETURN FLOW FRACTIONS USED DURING THE ENTIRE SIMULATION PERIOD
  ! -------------------------------------------------------------
  SUBROUTINE GetMaxAndMinNetReturnFlowFrac(Model,rMaxFrac,rMinFrac,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(OUT) :: rMaxFrac,rMinFrac
    INTEGER,INTENT(OUT) :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+29),PARAMETER :: ThisProcedure = ModName // 'GetMaxAndMinNetReturnFlowFrac'
    
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Model is instantiated only partially. MAximum and minimum return flow fractions cannot be retrieved from a partially instantiated model.',f_iWarn,ThisProcedure)
        rMaxFrac = 1.0
        rMinFrac = 0.0
        iStat    = -1
    ELSE
        CALL Model%RootZone%GetMaxAndMinNetReturnFlowFrac(Model%TimeStep,rMaxFrac,rMinFrac,iStat)
    END IF
    
  END SUBROUTINE GetMaxAndMinNetReturnFlowFrac
  
  
  ! -------------------------------------------------------------
  ! --- GET FLAG TO CHECK IF A SUPPLY IS SERVING AG, URBAN OR BOTH
  ! -------------------------------------------------------------
  SUBROUTINE GetSupplyPurpose(Model,iSupplyType,iSupplies,iAgOrUrban,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iSupplyType,iSupplies(:)
    INTEGER,INTENT(OUT)         :: iAgOrUrban(:),iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+16),PARAMETER :: ThisProcedure = ModName // 'GetSupplyPurpose'

    !Supply specifications are not read for a model loaded from the inquiry data file
    IF (Model%lModel_ForInquiry_Defined) THEN
        CALL Model%Logger%SetLastMessage('Model is instantiated only partially. Supply purposes cannot be retrieved from a partially instantiated model.',f_iWarn,ThisProcedure)
        iAgOrUrban = 0
        iStat      = -1
        RETURN
    END IF

    iStat = 0
    SELECT CASE (iSupplyType)
        CASE (f_iSupply_Diversion)
            CALL Model%AppStream%GetDiversionPurpose(iSupplies,iAgOrUrban,iStat)
            
        CASE (f_iSupply_Well)
            CALL Model%AppGW%GetPumpPurpose(f_iPump_Well,iSupplies,iAgOrUrban,iStat)
            
        CASE (f_iSupply_ElemPump)
            CALL Model%AppGW%GetPumpPurpose(f_iPump_ElemPump,iSupplies,iAgOrUrban,iStat)
    END SELECT
        
  END SUBROUTINE GetSupplyPurpose
  
    
  ! -------------------------------------------------------------
  ! --- GET SUPPLY REQUIREMENT AT SPECIFIED LOCATIONS
  ! -------------------------------------------------------------
  SUBROUTINE GetSupplyRequirement(Model,iLocationTypeID,iLocationList,iSupplyFor,rFactor,rSupplyReq,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iLocationTypeID,iLocationList(:),iSupplyFor
    REAL(8),INTENT(IN)          :: rFactor
    REAL(8),INTENT(OUT)         :: rSupplyReq(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+20),PARAMETER :: ThisProcedure = ModName // 'GetSupplyRequirement'
    
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Model is instantiated only partially. Water supply requirement cannot be retrieved from a partially instantiated model.',f_iWarn,ThisProcedure)
        rSupplyReq = 0.0
        iStat      = -1
    ELSE
        CALL Model%RootZone%GetWaterDemand(Model%AppGrid,iLocationTypeID,iLocationList,iSupplyFor,rSupplyReq,iStat)  ;  IF (iStat .EQ. -1) RETURN
        rSupplyReq = rSupplyReq * rFactor
        iStat      = 0
    END IF
    
  END SUBROUTINE GetSupplyRequirement
  
  
  ! -------------------------------------------------------------
  ! --- GET WATER SUPPLY SHORTAGE FOR SELECTED SUPPLIES AT ORIGIN INCLUDING ANY LOSSES BEFORE ITS DELIVERY LOCATION
  ! -------------------------------------------------------------
  SUBROUTINE GetSupplyShortAtOrigin_ForSomeSupplies(Model,iSupplyType,iSupplyList,iSupplyFor,rFactor,rSupplyShort,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iSupplyType,iSupplyList(:),iSupplyFor
    REAL(8),INTENT(IN)          :: rFactor
    REAL(8),INTENT(OUT)         :: rSupplyShort(:)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+38),PARAMETER :: ThisProcedure = ModName // 'GetSupplyShortAtOrigin_ForSomeSupplies'
    REAL(8)                                :: rSupplyShortAtDest(SIZE(iSupplyList))
    
    IF (Model%lModel_ForInquiry_Defined) THEN
                    CALL Model%Logger%SetLastMessage('Model is instantiated only partially. Water supply shortage cannot be retrieved from a partially instantiated model.',f_iWarn,ThisProcedure)
        rSupplyShort = 0.0
        iStat        = -1
    ELSE
        SELECT CASE (iSupplyType)
            CASE (f_iSupply_Diversion)
               CALL Model%RootZone%GetSupplyShortAtDestination_ForSomeSupplies(Model%AppGrid,iSupplyList,iSupplyFor,Model%DiverDestinationConnector,rSupplyShortAtDest)
               CALL Model%AppStream%GetDiversionsForDeliveries(iSupplyList,rSupplyShortAtDest,rSupplyShort)

            CASE (f_iSupply_ElemPump)
               CALL Model%RootZone%GetSupplyShortAtDestination_ForSomeSupplies(Model%AppGrid,iSupplyList,iSupplyFor,Model%ElemPumpDestinationConnector,rSupplyShort)
               
            CASE (f_iSupply_Well)
               CALL Model%RootZone%GetSupplyShortAtDestination_ForSomeSupplies(Model%AppGrid,iSupplyList,iSupplyFor,Model%WellDestinationConnector,rSupplyShort)
        END SELECT
        rSupplyShort = rSupplyShort * rFactor
        iStat        = 0
    END IF
    
  END SUBROUTINE GetSupplyShortAtOrigin_ForSomeSupplies
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF LOCATIONS, GIVEN LOCATION TYPE
  ! -------------------------------------------------------------
  FUNCTION GetNLocations(Model,iLocationType) RESULT(iNLocations)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iLocationType
    INTEGER                     :: iNLocations
    
    IF (Model%lModel_ForInquiry_Defined) THEN
        SELECT CASE (iLocationType)
            CASE (f_iLocationType_Node)
                iNLocations = Model%AppGrid%GetNNodes()
            
            CASE (f_iLocationType_Element)
                iNLocations = Model%AppGrid%GetNElements()
            
            CASE (f_iLocationType_Zone)
                !Do nothing; calling code should have this info since zones are defined outside of Model
                iNLocations = 0
                
            CASE (f_iLocationType_Subregion)
                iNLocations = Model%AppGrid%GetNSubregions()
                
            CASE (f_iLocationType_Lake)
                iNLocations = Model%AppLake%GetNLakes()
                
            CASE (f_iLocationType_StrmNode)
                iNLocations = Model%AppStream%GetNStrmNodes()
                
            CASE (f_iLocationType_StrmReach)
                iNLocations = Model%AppStream%GetNReaches()
                
            CASE (f_iLocationType_Diversion      , &
                  f_iLocationType_SmallWatershed , &
                  f_iLocationType_GWHeadObs      , &
                  f_iLocationType_StrmHydObs     , &
                  f_iLocationType_SubsidenceObs  , &
                  f_iLocationType_TileDrainObs   , &
                  f_iLocationType_StrmNodeBud    )
                iNLocations = Model%Model_ForInquiry%GetNLocations(iLocationType)
                
            CASE DEFAULT
                !Location type that is not listed by the model
                iNLocations = 0
                
        END SELECT

    ELSE
        SELECT CASE (iLocationType)
            CASE (f_iLocationType_Node)
                iNLocations = Model%AppGrid%NNodes
        
            CASE (f_iLocationType_Element)
                iNLocations = Model%AppGrid%NElements
        
            CASE (f_iLocationType_Zone)
                !Do nothing; calling code should have this info since zones are defined outside of Model
                iNLocations = 0
                
            CASE (f_iLocationType_Subregion)
                iNLocations = Model%AppGrid%NSubregions
                
            CASE (f_iLocationType_Lake)
                iNLocations = Model%AppLake%GetNLakes()
                
            CASE (f_iLocationType_StrmNode)
                iNLocations = Model%AppStream%GetNStrmNodes()
                
            CASE (f_iLocationType_StrmReach)
                iNLocations = Model%AppStream%GetNReaches()
                
            CASE (f_iLocationType_Diversion)
                iNLocations = Model%AppStream%GetNDiver()
                
            CASE (f_iLocationType_SmallWatershed)
                iNLocations = Model%AppSWShed%GetNSmallWatersheds()
                
            CASE (f_iLocationType_GWHeadObs , f_iLocationType_SubsidenceObs , f_iLocationType_TileDrainObs)
                iNLocations = Model%AppGW%GetNHydrographs(iLocationType)
                
            CASE (f_iLocationType_StrmHydObs)
                iNLocations = Model%AppStream%GetNHydrographs()
                
            CASE (f_iLocationType_StrmNodeBud)
                iNLocations = Model%AppStream%GetNStrmNodes_WithBudget()
                
            CASE DEFAULT
                !Location type that is not listed by the model
                iNLocations = 0
                
        END SELECT
    END IF
    
  END FUNCTION GetNLocations
  
  
  ! -------------------------------------------------------------
  ! --- GET LOCATION IDs, GIVEN LOCATION TYPE, FROM INQUIRY MODEL
  ! -------------------------------------------------------------
  SUBROUTINE GetLocationIDs(Model,iLocationType,iLocationIDs)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)          :: iLocationType
    INTEGER,ALLOCATABLE         :: iLocationIDs(:)
    
    IF (Model%lModel_ForInquiry_Defined) THEN
        SELECT CASE (iLocationType)
            CASE (f_iLocationType_Node)
                ALLOCATE(iLocationIDs(Model%AppGrid%GetNNodes()))
                CALL Model%AppGrid%GetNodeIDs(iLocationIDs)
        
            CASE (f_iLocationType_Element)
                ALLOCATE(iLocationIDs(Model%AppGrid%GetNElements()))
                CALL Model%AppGrid%GetElementIDs(iLocationIDs)
        
            CASE (f_iLocationType_Zone)
                !Do nothing; calling code should have this info since zones are defined outside of Model
                ALLOCATE (iLocationIDs(0))
                
            CASE (f_iLocationType_Subregion)
                ALLOCATE(iLocationIDs(Model%AppGrid%GetNSubregions()))
                CALL Model%AppGrid%GetSubregionIDs(iLocationIDs)
                
            CASE (f_iLocationType_Lake)
                ALLOCATE(iLocationIDs(Model%AppLake%GetNLakes()))
                CALL Model%AppLake%GetLakeIDs(iLocationIDs)
                
            CASE (f_iLocationType_StrmNode)
                ALLOCATE(iLocationIDs(Model%AppStream%GetNStrmNodes()))
                CALL Model%AppStream%GetStrmNodeIDs(iLocationIDs)
                
            CASE (f_iLocationType_StrmReach      , &
                  f_iLocationType_Diversion      , &
                  f_iLocationType_SmallWatershed , &
                  f_iLocationType_GWHeadObs      , &
                  f_iLocationType_StrmHydObs     , &
                  f_iLocationType_SubsidenceObs  , &
                  f_iLocationType_TileDrainObs   , &
                  f_iLocationType_StrmNodeBud    )
                CALL Model%Model_ForInquiry%GetLocationIDs(Model%AppStream%GetNReaches(),iLocationType,iLocationIDs)
                
            CASE DEFAULT
                !Location type that is not listed by the model
                ALLOCATE (iLocationIDs(0))
                
        END SELECT
    
    ELSE
        SELECT CASE (iLocationType)
            CASE (f_iLocationType_Node)
                ALLOCATE(iLocationIDs(Model%AppGrid%GetNNodes()))
                CALL Model%AppGrid%GetNodeIDs(iLocationIDs)
        
            CASE (f_iLocationType_Element)
                ALLOCATE(iLocationIDs(Model%AppGrid%GetNElements()))
                CALL Model%AppGrid%GetElementIDs(iLocationIDs)
        
            CASE (f_iLocationType_Zone)
                !Do nothing; calling code should have this info since zones are defined outside of Model
                ALLOCATE (iLocationIDs(0))
                
            CASE (f_iLocationType_Subregion)
                ALLOCATE(iLocationIDs(Model%AppGrid%GetNSubregions()))
                CALL Model%AppGrid%GetSubregionIDs(iLocationIDs)
                
            CASE (f_iLocationType_Lake)
                ALLOCATE(iLocationIDs(Model%AppLake%GetNLakes()))
                CALL Model%AppLake%GetLakeIDs(iLocationIDs)
                
            CASE (f_iLocationType_StrmNode)
                ALLOCATE(iLocationIDs(Model%AppStream%GetNStrmNodes()))
                CALL Model%AppStream%GetStrmNodeIDs(iLocationIDs)
                
            CASE (f_iLocationType_StrmReach)      
                ALLOCATE(iLocationIDs(Model%AppStream%GetNReaches()))
                CALL Model%AppStream%GetReachIDs(iLocationIDs)
                
            CASE (f_iLocationType_Diversion)
                ALLOCATE(iLocationIDs(Model%AppStream%GetNDiver()))
                CALL Model%AppStream%GetDiversionIDs(iLocationIDs)
                
            CASE (f_iLocationType_SmallWatershed)
                ALLOCATE(iLocationIDs(Model%AppSWShed%GetNSmallWatersheds()))
                CALL Model%AppSWShed%GetSmallWatershedIDs(iLocationIDs)
                
            CASE (f_iLocationType_GWHeadObs,f_iLocationType_SubsidenceObs,f_iLocationType_TileDrainObs)
                ALLOCATE(iLocationIDs(Model%AppGW%GetNHydrographs(iLocationType)))
                CALL Model%AppGW%GetHydrographIDs(iLocationType,iLocationIDs)
                
            CASE (f_iLocationType_StrmHydObs)
                ALLOCATE(iLocationIDs(Model%AppStream%GetNHydrographs()))
                CALL Model%AppStream%GetHydrographIDs(iLocationIDs)
                
            CASE (f_iLocationType_StrmNodeBud)
                CALL Model%AppStream%GetStrmNodeIDs_WithBudget(iLocationIDs)
                
            CASE DEFAULT
                !Location type that is not listed by the model
                ALLOCATE (iLocationIDs(0))
                
        END SELECT
    END IF
    
  END SUBROUTINE GetLocationIDs
  
      
  ! -------------------------------------------------------------
  ! --- GET FUTURE WATER DEMANDS FOR A DIVERSION AT A SPECIFIED DATE
  ! --- NOTE: This must be called after ReadTSData procedure
  ! ---       for consistent operation because the TS files  
  ! ---       are rewound back to where they were after  
  ! ---       ReadTSData method was called. 
  ! -------------------------------------------------------------
  SUBROUTINE GetFutureWaterDemand_ForDiversion(Model,iDiversion,cDemandDate,rDemand,iStat)
    CLASS(ModelType),TARGET     :: Model
    INTEGER,INTENT(IN)          :: iDiversion
    CHARACTER(LEN=*),INTENT(IN) :: cDemandDate
    REAL(8),INTENT(OUT)         :: rDemand
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+33),PARAMETER :: ThisProcedure = ModName // 'GetFutureWaterDemand_ForDiversion'
    INTEGER                                :: iForAgOrUrban(Model%AppStream%GetNDiver()),iDivID,iElem,iCount,indxElem,indxDiv,indx
    REAL(8)                                :: rDemand_AtDestination,rDemandArray(1)
    REAL(8),TARGET                         :: rElemAgDemands(Model%AppGrid%NElements),rElemUrbDemands(Model%AppGrid%NElements),rElemAgUrbDemands(Model%AppGrid%NElements)
    INTEGER,ALLOCATABLE                    :: iElemList(:),iDivIDs(:)
    REAL(8),POINTER                        :: pElemDemands(:)
    
    !Retrieve element level future water demands
    CALL Model%RootZone%GetFutureWaterDemands(Model%AppGrid,Model%TimeStep,Model%PrecipData,Model%ETData,cDemandDate,rElemAgDemands,rElemUrbDemands,iStat)
    IF (iStat .NE. 0) THEN
        ALLOCATE (iDivIDs(Model%AppStream%GetNDiver()))
        CALL Model%AppStream%GetDiversionIDs(iDivIDs)
        iDivID = iDivIDs(iDiversion)
        MessageArray(1) = 'Error in retrieving future demand for diversion '// TRIM(IntToText(iDivID)) // '!'
        MessageArray(2) = 'Future demands for '//TRIM(cDemandDate)//' have not been computed!'
                    CALL Model%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
        RETURN
    END IF
    
    !List of elements served by diversion (with demands computed by subregion, as in root zone v5.0, every
    ! destination is a subregion: the diversion serves all of its elements)
    IF (Model%DiverDestinationConnector%SupplyToDestination(iDiversion)%iDestType .EQ. f_iFlowDest_Subregion) THEN
        ASSOCIATE (pDest => Model%DiverDestinationConnector%SupplyToDestination(iDiversion))
            ALLOCATE (iElemList(SUM(Model%AppGrid%AppSubregion(pDest%iDests)%NRegionElements)))
            iCount = 0
            DO indx=1,pDest%nDest
                ASSOCIATE (pRegion => Model%AppGrid%AppSubregion(pDest%iDests(indx)))
                    iElemList(iCount+1:iCount+pRegion%NRegionElements) = pRegion%RegionElements
                    iCount                                             = iCount + pRegion%NRegionElements
                END ASSOCIATE
            END DO
        END ASSOCIATE
    ELSE
        CALL Model%DiverDestinationConnector%GetServedElemList(iDiversion,iElemList)
    END IF
    IF (SIZE(iElemList) .EQ. 0) THEN
        rDemand = 0.0
        RETURN
    END IF
    
    !Diversion purpose to figure out if ag or urban demands are to be aggregated
    CALL Model%AppStream%GetDiversionPurpose([(indx,indx=1,Model%AppStream%GetNDiver())],iForAgOrUrban,iStat)  
    IF (iStat .NE. 0) RETURN
    IF (iForAgOrUrban(iDiversion) .EQ. 10) THEN
        pElemDemands => rElemAgDemands
    ELSE IF (iForAgOrUrban(iDiversion) .EQ. 01) THEN
        pElemDemands => rElemUrbDemands
    ELSE
        rElemAgUrbDemands =  rElemAgDemands + rElemUrbDemands
        pElemDemands      => rElemAgUrbDemands
    END IF
    
    !Loop over listed supplies and compile demand at destination
    rDemand_AtDestination = 0.0
    ASSOCIATE (pSupplyToDest => Model%DiverDestinationConnector%SupplyToDestination )
        DO indxElem=1,SIZE(iElemList)
            iElem = iElemList(indxElem)
            
            !Count the diversions serving this element
            iCount = 1
            DO indxDiv=1,Model%AppStream%GetNDiver()
                IF (indxDiv .EQ. iDiversion) CYCLE
                IF (iForAgOrUrban(indxDiv) .NE. iForAgOrUrban(iDiversion)) CYCLE
                SELECT CASE (pSupplyToDest(indxDiv)%iDestType)
                    CASE (f_iFlowDest_Element)
                        IF (LocateInList(iElem,pSupplyToDest(indxDiv)%iDests) .GT. 0) iCount = iCount + 1
                    CASE (f_iFlowDest_Subregion)
                        IF (LocateInList(Model%AppGrid%AppElement(iElem)%Subregion,pSupplyToDest(indxDiv)%iDests) .GT. 0) iCount = iCount + 1
                END SELECT
            END DO
            
            !Assume supply shortage is served equally by all listed supplies serving the destination
            rDemand_AtDestination = rDemand_AtDestination + pElemDemands(iElem) / REAL(iCount,8)
        END DO
        
    END ASSOCIATE
    
    !Convert demand at destination to demand at diversion point
    CALL Model%AppStream%GetDiversionsForDeliveries([iDiversion],[rDemand_AtDestination],rDemandArray)
    rDemand = rDemandArray(1)

  END SUBROUTINE GetFutureWaterDemand_ForDiversion
       
  
  ! -------------------------------------------------------------
  ! --- GET AREAS OF A SPECIFIED LAND USE FOR ALL ELEMENTS FOR A RANGE OF TIME
  ! --- Note: This method is intended to be called outside of a Simulation run
  ! -------------------------------------------------------------
  SUBROUTINE GetLandUseAreasForTimePeriod(Model,cBeginDate,cEndDate,iLUType,iLU,rFactArea,rLUAreas,iStat)
    CLASS(ModelType),TARGET     :: Model
    CHARACTER(LEN=*),INTENT(IN)     :: cBeginDate,cEndDate
    INTEGER,INTENT(IN)              :: iLUType,iLU
    REAL(8),INTENT(IN)              :: rFactArea
    REAL(8),ALLOCATABLE,INTENT(OUT) :: rLUAreas(:,:)  !For each (element,time)
    INTEGER,INTENT(OUT)             :: iStat
    
    !Local variables
    INTEGER :: iNPeriods
    
    !Calculate number of timesteps between BeginDate and EndDate
    iNPeriods = NPeriods(Model%TimeStep%DELTAT_InMinutes,cBeginDate,cEndDate) + 1
    
    !Allocate memory for return array
    ALLOCATE (rLUAreas(Model%AppGrid%GetNElements(),iNPeriods))

    !The land use area files are open during a simulation and, for some root zone versions, in a model
    !loaded for inquiry: read the areas through the open files then (the files are left as the simulation
    !had them), and open the files to read them otherwise
    IF (.NOT. Model%lIsForInquiry  .OR.  Model%RootZone%KeepsLandUseFilesOpenForInquiry()) THEN
        CALL Model%RootZone%GetLandUseAreasForTimePeriod(cBeginDate     , &
                                                         cEndDate       , &
                                                         Model%TimeStep , &
                                                         Model%AppGrid  , &
                                                         iLUType        , &
                                                         iLU            , &
                                                         rLUAreas       , &
                                                         iStat          )
    ELSE
        CALL Model%RootZone%GetLandUseAreasForTimePeriod(Model%cRootZoneMainInputFileName , &
                                                         Model%cSIMWorkingDirectory       , &
                                                         cBeginDate                       , &
                                                         cEndDate                         , &
                                                         Model%TimeStep                   , &
                                                         Model%AppGrid                    , &
                                                         iLUType                          , &
                                                         iLU                              , &
                                                         rLUAreas                         , &
                                                         iStat                            , &
                                                         Model%Logger                     )
    END IF
    rLUAreas = rLUAreas * rFactArea
    
  END SUBROUTINE GetLandUseAreasForTimePeriod
  
  
  
  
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
  ! --- SET MAXIMUM SUPPLY ADJUSTMENT ITERATIONS
  ! -------------------------------------------------------------
  SUBROUTINE SetSupplyAdjustmentMaxIters(Model,iMaxIters,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)  :: iMaxIters
    INTEGER,INTENT(OUT) :: iStat
    
    CALL Model%SupplyAdjust%SetMaxPumpAdjustIter(iMaxIters,iStat)  
   
  END SUBROUTINE SetSupplyAdjustmentMaxIters
  
  
  ! -------------------------------------------------------------
  ! --- SET SUPPLY ADJUSTMENT TOLERANCE
  ! -------------------------------------------------------------
  SUBROUTINE SetSupplyAdjustmentTolerance(Model,rToler,iStat)
    CLASS(ModelType),TARGET :: Model
    REAL(8),INTENT(IN)  :: rToler
    INTEGER,INTENT(OUT) :: iStat
    
    CALL Model%SupplyAdjust%SetTolerance(rToler,iStat)
   
  END SUBROUTINE SetSupplyAdjustmentTolerance
  
  
  ! -------------------------------------------------------------
  ! --- SET STREAM DIVERSION READ
  ! -------------------------------------------------------------
  SUBROUTINE SetStreamDiversionRead(Model,iDiver,rDiversion)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN) :: iDiver
    REAL(8),INTENT(IN) :: rDiversion
    
    CALL Model%AppStream%SetDiversionRead(iDiver,rDiversion) 
    
  END SUBROUTINE SetStreamDiversionRead
  
  
  ! -------------------------------------------------------------
  ! --- SET GW BOUNDARY CONDITION NODES
  ! -------------------------------------------------------------
  SUBROUTINE SetGWBCNodes(Model,iNodes,iLayers,iBCType,lUpdateGWZBudget,iStat,iTSCols,iTSColsMaxBCFlow,rConductances,rConstrainingBCHeads)
    CLASS(ModelType),TARGET     :: Model
    INTEGER,INTENT(IN)          :: iNodes(:),iLayers(:),iBCType
    LOGICAL,INTENT(IN)          :: lUpdateGWZBudget     !Flag to update the GWZBudget output file; if RemoveGWBCNodes and SetGWBCNodes are called multiple times, we don't want to update the ZGWZBudget everytime
    INTEGER,INTENT(OUT)         :: iStat
    INTEGER,OPTIONAL,INTENT(IN) :: iTSCols(:),iTSColsMaxBCFlow(:)
    REAL(8),OPTIONAL,INTENT(IN) :: rConductances(:),rConstrainingBCHeads(:)
    
    !Local variables
    CHARACTER(:),ALLOCATABLE :: cOutFileName
    LOGICAL                  :: lDeepPerc_Defined
    
    CALL Model%AppGW%SetBCNodes(iNodes,iLayers,iBCType,iStat,iTSCols,iTSColsMaxBCFlow,rConductances,rConstrainingBCHeads) 
    IF (iStat .EQ. -1) RETURN
    
    !Update GWZBudget if necessary
    IF (lUpdateGWZBudget) THEN
        IF (Model%GWZBudget%IsOutFileDefined()) THEN
            CALL Model%GWZBudget%GetOutFileName(cOutFileName)
            lDeepPerc_Defined = Model%lRootZone_Defined .OR. Model%lAppUnsatZone_Defined
            CALL Model%GWZBudget%Kill()
            CALL Model%GWZBudget%New(DefaultLogger                        , &
                                     .FALSE.                             , &
                                     cOutFileName                        , &
                                     Model%AppGrid                       , &
                                     Model%Stratigraphy                  , &
                                     Model%AppGW                         , &
                                     Model%AppStream                     , &
                                     Model%AppLake                       , &
                                     Model%AppSWShed                     , &
                                     Model%StrmGWConnector               , &
                                     Model%TimeStep                      , &
                                     Model%NTIME                         , &
                                     lDeepPerc_Defined                   , &
                                     Model%lRootZone_Defined             , &
                                     Model%lTransport_Defined , &
                                     iStat                               )
        END IF
    END IF
    
  END SUBROUTINE SetGWBCNodes
  
  
  ! -------------------------------------------------------------
  ! --- SET GW BOUNDARY CONDITION
  ! -------------------------------------------------------------
  SUBROUTINE SetGWBC(Model,iNode,iLayer,iBCType,iStat,iBCIndex,rFlow,rHead,rMaxBCFlow,rConductance,rConstrainingHeadBC)
    CLASS(ModelType),TARGET     :: Model
    INTEGER,INTENT(IN)          :: iNode,iLayer,iBCType
    INTEGER,INTENT(OUT)         :: iStat
    INTEGER,OPTIONAL,INTENT(IN) :: iBCIndex
    REAL(8),OPTIONAL,INTENT(IN) :: rFlow,rHead,rMaxBCFlow,rConductance,rConstrainingHeadBC
    
    CALL Model%AppGW%SetBC(iNode,iLayer,iBCType,Model%AppGrid%AppNode%ID,iStat,iBCIndex,rFlow,rHead,rMaxBCFlow,rConductance,rConstrainingHeadBC) 
    
  END SUBROUTINE SetGWBC
  
  
  ! -------------------------------------------------------------
  ! --- SET STREAM FLOW
  ! -------------------------------------------------------------
  SUBROUTINE SetStreamFlow(Model,iStrmNode,rFlow,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)  :: iStrmNode
    REAL(8),INTENT(IN)  :: rFlow
    INTEGER,INTENT(OUT) :: iStat
    
    CALL Model%AppStream%SetStreamFlow(iStrmNode,rFlow,iStat)
    
  END SUBROUTINE SetStreamFlow
  
  
  ! -------------------------------------------------------------
  ! --- SET STREAM INFLOW AT A NODE
  ! -------------------------------------------------------------
  SUBROUTINE SetStreamInflow(Model,iStrmNode,rFlow,lAdd,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)  :: iStrmNode
    REAL(8),INTENT(IN)  :: rFlow
    LOGICAL,INTENT(IN)  :: lAdd
    INTEGER,INTENT(OUT) :: iStat
    
    CALL Model%AppStream%SetStreamInflow(iStrmNode,rFlow,lAdd,iStat)
    
  END SUBROUTINE SetStreamInflow
  
  
  ! -------------------------------------------------------------
  ! --- SET BYPASS ORIGINATING FLOW AS WELL AS OTHER RELATED FLOWS
  ! -------------------------------------------------------------
  SUBROUTINE SetBypassFlows_AtABypass(Model,iBypass,rOriginatingFlow)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN) :: iBypass
    REAL(8),INTENT(IN) :: rOriginatingFlow
    
    CALL Model%AppStream%SetBypassFlows_AtABypass(iBypass,rOriginatingFlow) 
    
  END SUBROUTINE SetBypassFlows_AtABypass

  
  
  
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
  ! --- READ IN PRE-PROCESSOR MAIN CONTROL DATA
  ! -------------------------------------------------------------
  SUBROUTINE PP_ReadMainControlData(cPPFileName,cWorkingDirectory,ProjectTitles,ProjectFileNames,KOUT,KDEB,FACTLTOU,UNITLTOU,FACTAROU,UNITAROU,iStat)
    CHARACTER(LEN=*),INTENT(IN)  :: cPPFileName,cWorkingDirectory
    CHARACTER(LEN=*),INTENT(OUT) :: ProjectTitles(:),ProjectFileNames(:),UNITLTOU,UNITAROU
    INTEGER,INTENT(OUT)          :: KOUT,KDEB,iStat
    REAL(8),INTENT(OUT)          :: FACTLTOU,FACTAROU

    !Local variables
    INTEGER                  :: indx
    CHARACTER(LEN=500)       :: ALine
    CHARACTER(:),ALLOCATABLE :: cAbsPathFileName
    TYPE(GenericFileType)    :: MainControlFile
    
    !Initialize
    iStat = 0
    
    !Initialize main control file
    CALL MainControlFile%New(FileName=cPPFileName,InputFile=.TRUE.,Descriptor='Pre-processor main control input',FileType='TXT',iStat=iStat)
    IF (iStat .EQ. -1) RETURN

    !Read in the project title
    DO indx=1,SIZE(ProjectTitles)
        CALL MainControlFile%ReadData(ProjectTitles(indx),iStat)  
        IF (iStat .EQ. -1) RETURN 
    END DO
    CALL CleanSpecialCharacters(ProjectTitles)

    !Read in file names and initialize the files
    DO indx=1,nPP_InputFiles
      CALL MainControlFile%ReadData(ProjectFileNames(indx),iStat)  ;  IF (iStat .EQ. -1) RETURN
      CALL CleanSpecialCharacters(ProjectFileNames(indx))
      ProjectFileNames(indx) = ADJUSTL(StripTextUntilCharacter(ProjectFileNames(indx),f_cInlineCommentChar))
      !Convert project file names to absolute path names
      CALL EstablishAbsolutePathFileName(ProjectFileNames(indx),cWorkingDirectory,cAbsPathFileName)
      ProjectFileNames(indx) = cAbsPathFileName
    END DO

    !Read output options
    CALL MainControlFile%ReadData(KOUT,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL MainControlFile%ReadData(KDEB,iStat)  ;  IF (iStat .EQ. -1) RETURN

    !Conversion factors and units for output 
    CALL MainControlFile%ReadData(FACTLTOU,iStat)  ;  IF (iStat .EQ. -1) RETURN 
    CALL MainControlFile%ReadData(ALine,iStat)  ;  IF (iStat .EQ. -1) RETURN  ;  CALL CleanSpecialCharacters(ALine)
    UNITLTOU=ADJUSTL(StripTextUntilCharacter(ALine,f_cInlineCommentChar))
    CALL MainControlFile%ReadData(FACTAROU,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL MainControlFile%ReadData(ALine,iStat)  ;  IF (iStat .EQ. -1) RETURN  ;  CALL CleanSpecialCharacters(ALine)
    UNITAROU=ADJUSTL(StripTextUntilCharacter(ALine,f_cInlineCommentChar))
    
    !Close main control file
    CALL MainControlFile%Kill()

  END SUBROUTINE PP_ReadMainControlData
  
  
  ! -------------------------------------------------------------
  ! --- READ IN SIMULATION MAIN CONTROL DATA
  ! -------------------------------------------------------------
  SUBROUTINE SIM_ReadMainControlData(Model,cSimFileName,ProjectTitles,ProjectFileNames,MSOLVE,MXITERSP,RELAX,STOPCSP,iAdjustFlag,CACHE,iRestartModel,iStat)
    CLASS(ModelType),TARGET               :: Model
    CHARACTER(LEN=*),INTENT(IN)           :: cSimFileName
    CHARACTER(LEN=*),INTENT(OUT)          :: ProjectTitles(:),ProjectFileNames(:)
    INTEGER,INTENT(OUT)                   :: CACHE,MSOLVE,MXITERSP,iAdjustFlag,iRestartModel
    REAL(8),INTENT(OUT)                   :: RELAX,STOPCSP
    INTEGER,INTENT(OUT)                   :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+23),PARAMETER :: ThisProcedure = ModName // 'SIM_ReadMainControlData'
    INTEGER                                :: indx,iLineCount,iErrorCode,iAtLine
    CHARACTER                              :: cALine*1000
    CHARACTER(:),ALLOCATABLE               :: cAbsPathFileName
    CHARACTER(LEN=50),ALLOCATABLE          :: cDummyArray(:)
    TYPE(GenericFileType)                  :: MainControlFile
    
    !Initialize
    iStat = 0

    !Open main control file
    CALL MainControlFile%New(FileName=cSimFileName,InputFile=.TRUE.,Descriptor='Simulation main control input',FileType='TXT',iStat=iStat)
    IF (iStat .EQ. -1) RETURN
  
    !Read in the project title
    DO indx=1,SIZE(ProjectTitles)
       CALL MainControlFile%ReadData(ProjectTitles(indx),iStat)  
       IF (iStat .EQ. -1) RETURN 
    END DO

    !BACWARD COMPATIBILITY: Check if there are 11, 12 or 13 lines of entries for filenames
    CALL MainControlFile%ReadData(cDummyArray,iStat)  ;  IF (iStat .NE. 0) RETURN
    iLineCount = SIZE(cDummyArray)
    CALL MainControlFile%BackspaceFile(iLineCount)
    
    !Read in file names and initialize the files
    ProjectFileNames = ''
    DO indx=1,iLineCount
        CALL MainControlFile%ReadData(ProjectFileNames(indx),iStat)  ;  IF (iStat .EQ. -1) RETURN
        CALL CleanSpecialCharacters(ProjectFileNames(indx))
        ProjectFileNames(indx) = ADJUSTL(StripTextUntilCharacter(ProjectFileNames(indx),f_cInlineCommentChar))
        !Convert project file names to absolute path names
        CALL EstablishAbsolutePathFileName(ProjectFileNames(indx),Model%cSIMWorkingDirectory,cAbsPathFileName)
        ProjectFileNames(indx) = cAbsPathFileName
    END DO
    
    !Make sure pre-processor binary and groundwater data files are specified
    IF (ProjectFileNames(SIM_BinaryInputFileID) .EQ. '') THEN
        CALL Model%Logger%SetLastMessage('File name for binary data generated by Pre-processor must be specified!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    IF (ProjectFileNames(SIM_GWDataFileID) .EQ. '') THEN
        CALL Model%Logger%SetLastMessage('Groundwater component main data file name must be specified!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    
    !Read in data related to model simulation period and time tracking options
    !Simulation begin date and time
    CALL MainControlFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN 
    CALL CleanSpecialCharacters(cALine)
    cALine = ADJUSTL(cALine)
    cALine = cALine(1:f_iTimeStampLength)
    IF (IsTimeStampValid(cALine)) THEN
        Model%TimeStep%CurrentDateAndTime = StripTimeStamp(cALine)
        CALL TimeStampToJulianDateAndMinutes(Model%TimeStep%CurrentDateAndTime,Model%JulianDate,Model%MinutesAfterMidnight)
        Model%TimeStep%TrackTime          = .TRUE.
    END IF
    
    !Is the model being restarted?
    CALL MainControlFile%ReadData(iRestartModel,iStat)  ;  IF (iStat .EQ. -1) RETURN
    IF (iRestartModel.NE.f_iRestart .AND. iRestartModel.NE.f_iNoRestart .AND. iRestartModel.NE.f_iRestart_BDT) THEN
        CALL Model%Logger%SetLastMessage('Invalid value for RESTART',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF

    !Based on the time tracking option, read in the relevant data
    SELECT CASE (Model%TimeStep%TrackTime)
      !Simulation date and time is tracked
      CASE (.TRUE.)
        !Get UNITT
        CALL MainControlFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN
        CALL CleanSpecialCharacters(cALine)
        Model%TimeStep%Unit = UpperCase(ADJUSTL(StripTextUntilCharacter(cALine,f_cInlineCommentChar)))
        !Based on UNITT, compute DELTAT in terms of minutes
        CALL DELTAT_To_Minutes(Model%Logger,Model%TimeStep,iStat)
        IF (iStat .EQ. -1) RETURN
        !Get the ending date and time       
        CALL MainControlFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN
        CALL CleanSpecialCharacters(cALine)
        cALine = ADJUSTL(cALine)
        cALine = cALine(1:f_iTimeStampLength)
        IF (IsTimeStampValid(cALine)) THEN
          Model%TimeStep%EndDateAndTime = StripTimeStamp(cALine)
        ELSE
          CALL Model%Logger%SetLastMessage('Simulation ending time should be in MM/DD/YYYY_hh:mm format!',f_iFatal,ThisProcedure)
          iStat = -1
          RETURN
        END IF
        !Compute the number of time steps in the simulation period
        Model%NTIME = NPeriods(Model%TimeStep%DELTAT_InMinutes,Model%TimeStep%CurrentDateAndTime,Model%TimeStep%EndDateAndTime)
        !Ending time cannot be less than begiining date
        IF (Model%NTIME .LE. 0) THEN
            CALL Model%Logger%SetLastMessage('Simulation ending date and time ('//Model%TimeStep%EndDateAndTime//') must be later than the simulation beginning date and time ('//Model%TimeStep%CurrentDateAndTime//')!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        !Recalculate ending date in case ending time is not properly alligned with respect to time step length
        Model%TimeStep%EndDateAndTime = IncrementTimeStamp(Model%TimeStep%CurrentDateAndTime,Model%TimeStep%DELTAT_InMinutes,Model%NTIME)
        
      !Simulation date and time is NOT tracked
      CASE (.FALSE.)
        !Set the simulation beginning time (a time stamp that is not in MM/DD/YYYY_hh:mm format ends up here too)
        READ (cALine,*,IOSTAT=iErrorCode) Model%TimeStep%CurrentTime
        IF (iErrorCode .NE. 0) THEN
            CALL Model%Logger%SetLastMessage('Simulation beginning date and time ('//TRIM(cALine)//') must be in MM/DD/YYYY_hh:mm format, or a number if dates are not tracked!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        !Get DELTAT
        CALL MainControlFile%ReadData(Model%TimeStep%DeltaT,iStat)  ;  IF (iStat .EQ. -1) RETURN
        !Unit of DELTAT
        CALL MainControlFile%ReadData(cALine,iStat)  ;  IF (iStat .EQ. -1) RETURN
        Model%TimeStep%Unit=ADJUSTL(StripTextUntilCharacter(cALine,f_cInlineCommentChar))
        !Get the ending time
        CALL MainControlFile%ReadData(Model%TimeStep%EndTime,iStat)  ;  IF (iStat .EQ. -1) RETURN     
        !Compute the number of time steps in the simulation period
        Model%NTIME = NPeriods(Model%TimeStep%DeltaT,Model%TimeStep%CurrentTime,Model%TimeStep%EndTime)
        !Ending time cannot be less than begiining date
        IF (Model%NTIME .LE. 0) THEN
            CALL Model%Logger%SetLastMessage('Simulation ending time must be later than the simulation beginning time!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        !Recalculate ending date in case ending time is not properly alligned with respect to time step length
        Model%TimeStep%EndTime = Model%TimeStep%CurrentTime + Model%NTIME*Model%TimeStep%DeltaT
        
    END SELECT
      
    !Read output related data
    CALL MainControlFile%ReadData(Model%iRestartOption,iStat)  ;  IF (iStat .EQ. -1) RETURN  !Restart option 
    CALL MainControlFile%ReadData(Model%KDEB,iStat)  ;  IF (iStat .EQ. -1) RETURN   !Output option
    CALL MainControlFile%ReadData(CACHE,iStat)  ;  IF (iStat .EQ. -1) RETURN  !Cache size
          
    !BACKWARD COMPATIBILITY: Check if there are 6 or 7 lines of entries for Solution Scheme Control Data
    !But, read until the end of file in case users have commented out one or two input lines
    iAtLine    = MainControlFile%GetLineNumber()
    iLineCount = 0
    DO
        CALL MainControlFile%ReadData(cALine,iErrorCode)
        IF (iErrorCode .NE. 0) EXIT
        iLineCount = iLineCount + 1
    END DO
    CALL MainControlFile%GoToLine(iAtLine,iStat)  ;  IF (iStat .NE. 0) RETURN
    iLineCount = iLineCount - 1   !Subtract 1 because last line is the supply adjustment flag which we are not concerned for backward compatibility check

    
    !Solution scheme control data
    IF (iLineCount .EQ. 6) THEN  !Flow tolerance is not specified
        CALL MainControlFile%ReadData(MSOLVE,iStat)                            ;  IF (iStat .NE. 0) RETURN  
        CALL MainControlFile%ReadData(RELAX,iStat)                             ;  IF (iStat .NE. 0) RETURN   
        CALL MainControlFile%ReadData(Model%Convergence%IterMax,iStat)         ;  IF (iStat .NE. 0) RETURN    
        CALL MainControlFile%ReadData(MXITERSP,iStat)                          ;  IF (iStat .NE. 0) RETURN 
        CALL MainControlFile%ReadData(Model%Convergence%Tolerance,iStat)       ;  IF (iStat .NE. 0) RETURN
        CALL MainControlFile%ReadData(STOPCSP,iStat)                           ;  IF (iStat .NE. 0) RETURN
    ELSE      !Flow tolerance is specified                                                                 
        CALL MainControlFile%ReadData(MSOLVE,iStat)                            ;  IF (iStat .NE. 0) RETURN  
        CALL MainControlFile%ReadData(RELAX,iStat)                             ;  IF (iStat .NE. 0) RETURN   
        CALL MainControlFile%ReadData(Model%Convergence%IterMax,iStat)         ;  IF (iStat .NE. 0) RETURN    
        CALL MainControlFile%ReadData(MXITERSP,iStat)                          ;  IF (iStat .NE. 0) RETURN 
        CALL MainControlFile%ReadData(Model%Convergence%Tolerance,iStat)       ;  IF (iStat .NE. 0) RETURN
        CALL MainControlFile%ReadData(cALine,iStat)                            ;  IF (iStat .NE. 0) RETURN
            CALL CleanSpecialCharacters(cALine)  
            cALine = ADJUSTL(StripTextUntilCharacter(cALine,f_cInlineCommentChar))
            IF (LEN_TRIM(cALine) .GT. 0) READ(cALine,*) Model%Convergence%rVolumeTolerance
        CALL MainControlFile%ReadData(STOPCSP,iStat)                           ;  IF (iStat .NE. 0) RETURN
    END IF

    !Water budget control options
    CALL MainControlFile%ReadData(iAdjustFlag,iStat)  ;  IF (iStat .EQ. -1) RETURN
    
    !If restarting from the last simulation timestep it stopped  
    IF (iRestartModel .EQ. f_iRestart) THEN
        CALL ReadRestartDateAndTime(Model%Logger,TRIM(Model%cSIMWorkingDirectory),Model%NTIME,Model%TimeStep,iStat)
        IF (iStat .EQ. -1) RETURN
        Model%NTIME = NPeriods(Model%TimeStep%DELTAT_InMinutes,Model%TimeStep%CurrentDateAndTime,Model%TimeStep%EndDateAndTime)
    END IF
    
    !Close file
    CALL MainControlFile%Kill()

  END SUBROUTINE SIM_ReadMainControlData
  
  
  ! -------------------------------------------------------------
  ! --- READ IN ONLY THE RESTART DATE AND TIME
  ! -------------------------------------------------------------
  SUBROUTINE ReadRestartDateAndTime(Logger,cSimDir,NTIME,TimeStep,iStat)
    TYPE(MessageLoggerType),TARGET,INTENT(INOUT) :: Logger
    CHARACTER(LEN=*),INTENT(IN) :: cSimDir
    INTEGER,INTENT(IN)          :: NTIME
    TYPE(TimeStepType)          :: TimeStep
    INTEGER,INTENT(OUT)         :: iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+22),PARAMETER :: ThisProcedure = ModName // 'ReadRestartDateAndTime'
    INTEGER                                :: ErrorCode
    TYPE(GenericFileType)                  :: InputFile
    CHARACTER(LEN=f_iTimeStampLength)      :: EndDateAndTime,BeginDateAndTime
    CHARACTER(:),ALLOCATABLE               :: cAbsPathFileName

    !Initialize
    iStat = 0

    !Check if restart dta file exists, if not return
    CALL EstablishAbsolutePathFileName('IW_Restart.bin',cSIMDir,cAbsPathFileName)
    OPEN (FILE=NativePathName(cAbsPathFileName), UNIT=1111, STATUS='OLD' , IOSTAT=ErrorCode)
    IF (ErrorCode .NE. 0) THEN
        CLOSE (1111,IOSTAT=ErrorCode)
        RETURN
    ELSE
        CLOSE (1111)
    END IF

    !Original simulation begin and end date and time
    BeginDateAndTime = TimeStep%CurrentDateAndTime
    EndDateAndTime   = IncrementTimeStamp(TimeStep%CurrentDateAndTime,TimeStep%DeltaT_InMinutes,NTIME)

    !Open output file
    CALL InputFile%New(FileName=cAbsPathFileName,InputFile=.TRUE.,IsTSFile=.FALSE.,Descriptor='Model restart file',FileType='BIN',iStat=iStat)
    IF (iStat .EQ. -1) RETURN

    !Restart simulation date and time
    CALL InputFile%ReadData(TimeStep%CurrentTime,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL InputFile%ReadData(TimeStep%CurrentTimeStep,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL InputFile%ReadData(TimeStep%CurrentDateAndTime,iStat)  ;  IF (iStat .EQ. -1) RETURN

    !Make sure that Restart file points to a date that is between the simulation period
    IF ((TimeStep%CurrentDateAndTime .TSLT. BeginDateAndTime)   .OR.   (TimeStep%CurrentDateAndTime .TSGE. EndDateAndTime)) THEN
        CALL Logger%SetLastMessage('Restart file points to a date and time that is outside the simulation period (' // TimeStep%CurrentDateAndTime // ')!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF

    !Close file
    CALL InputFile%Kill()

  END SUBROUTINE ReadRestartDateAndTime

  
  ! -------------------------------------------------------------
  ! --- READ IN RESTART DATA
  ! -------------------------------------------------------------
  SUBROUTINE ReadRestartData(Model,lConvertMoistToDepth,iStat)
    TYPE(ModelType)     :: Model
    LOGICAL,INTENT(IN)  :: lConvertMoistToDepth
    INTEGER,INTENT(OUT) :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+15),PARAMETER :: ThisProcedure = ModName // 'ReadRestartData'
    INTEGER                                :: ErrorCode, RestartTimeStep
    TYPE(GenericFileType)                  :: InputFile
    CHARACTER(LEN=f_iTimeStampLength)      :: EndDateAndTime, BeginDateAndTime, RestartDateAndTime
    CHARACTER(:),ALLOCATABLE               :: cAbsPathFileName
    REAL(8)                                :: RestartTime
    INTEGER(KIND=8)                        :: iPos,iFileSize,iFooterSize
    CHARACTER(LEN=LEN(cRestartMoistDepthsTag)) :: cTag
    INTEGER                                :: iFooter(iRestartFooterNInt),iModel(iRestartFooterNInt),indx
    CHARACTER(LEN=20),PARAMETER            :: cFooterItems(iRestartFooterNInt) = ['format version      ','groundwater nodes   ', &
                                                                                  'layers              ','elements            ', &
                                                                                  'stream nodes        ','lakes               ', &
                                                                                  'small watersheds    ','root zone/unsat zone']

    !Initialize
    iStat = 0

    !Check if restart data file exists, if not return
    CALL EstablishAbsolutePathFileName('IW_Restart.bin',Model%cSIMWorkingDirectory,cAbsPathFileName)
    OPEN (FILE=NativePathName(cAbsPathFileName), UNIT=1111, STATUS='OLD' , IOSTAT=ErrorCode)
    IF (ErrorCode .NE. 0) THEN
                    CALL Model%Logger%LogMessage('Cannot find the restart data file!'//f_cLineFeed//'Running the model from the beginning of simulation period.',f_iInfo,ThisProcedure)
        CLOSE (1111,IOSTAT=ErrorCode)
        RETURN
    ELSE
        CLOSE (1111)
    END IF
    
    !Original simulation begin and end date and time
    BeginDateAndTime = Model%TimeStep%CurrentDateAndTime
    EndDateAndTime   = IncrementTimeStamp(Model%TimeStep%CurrentDateAndTime,Model%TimeStep%DeltaT_InMinutes,Model%NTIME)
    
    !Open output file
    CALL InputFile%New(FileName=cAbsPathFileName,InputFile=.TRUE.,IsTSFile=.FALSE.,Descriptor='Model restart file',FileType='BIN',iStat=iStat)
    IF (iStat .EQ. -1) RETURN
    
    !Footer, if the file has one (files from official IWFM and earlier fork versions do not):
    !the format version and model dimensions must be the ones this program writes for this model
    INQUIRE (FILE=NativePathName(cAbsPathFileName),SIZE=iFileSize)
    iFooterSize = LEN(cRestartFooterTag) + iRestartFooterNInt*STORAGE_SIZE(iFooter(1))/8
    IF (iFileSize .GE. iFooterSize) THEN
        CALL InputFile%ReadData(cTag,iStat,iPos=iFileSize-iFooterSize+1)  ;  IF (iStat .EQ. -1) RETURN
        IF (cTag .EQ. cRestartFooterTag) THEN
            DO indx=1,iRestartFooterNInt
                CALL InputFile%ReadData(iFooter(indx),iStat)  ;  IF (iStat .EQ. -1) RETURN
            END DO
            iModel = RestartFooterValues(Model)
            IF (iFooter(1) .GT. iRestartFormatVersion) THEN
                CALL Model%Logger%SetLastMessage('The restart file IW_Restart.bin has format version '//TRIM(IntToText(iFooter(1)))//', which this program cannot read (it reads up to version '//TRIM(IntToText(iRestartFormatVersion))//')!',f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF
            DO indx=2,iRestartFooterNInt
                IF (iFooter(indx) .NE. iModel(indx)) THEN
                    CALL Model%Logger%SetLastMessage('The restart file IW_Restart.bin was written for a different model: '//TRIM(cFooterItems(indx))//' '//TRIM(IntToText(iFooter(indx)))//' in the file, '//TRIM(IntToText(iModel(indx)))//' in this model!',f_iFatal,ThisProcedure)
                    iStat = -1
                    RETURN
                END IF
            END DO
        END IF
    END IF
    
    !Save Restart simulation date and time (from the start of the file)
    CALL InputFile%ReadData(RestartTime,iStat,iPos=1_8)  ;  IF (iStat .EQ. -1) RETURN
    CALL InputFile%ReadData(RestartTimeStep,iStat)  ;  IF (iStat .EQ. -1) RETURN  
    CALL InputFile%ReadData(RestartDateAndTime,iStat)  ;  IF (iStat .EQ. -1) RETURN
    
    !Make sure that Restart file points to a date that is between the simulation period
    IF ((Model%TimeStep%CurrentDateAndTime .TSLT. BeginDateAndTime)   .OR.   (Model%TimeStep%CurrentDateAndTime .TSGE. EndDateAndTime)) THEN
                    CALL Model%Logger%SetLastMessage('Restart file points to a date and time that is outside the simulation period (' // Model%TimeStep%CurrentDateAndTime // ')!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    
    !Inform user
            CALL Model%Logger%LogMessage('Restarting model from '//TRIM(Model%TimeStep%CurrentDateAndTime)//'!',f_iMessage,'')
    
    !Groundwater 
    CALL Model%AppGW%ReadRestartData(InputFile,iStat)  ;  IF (iStat .EQ. -1) RETURN
    
    !Lakes
    IF (Model%AppLake%IsDefined()) THEN
        CALL Model%AppLake%ReadRestartData(InputFile,iStat)  
        IF (iStat .EQ. -1) RETURN
    END IF
    
    !Streams
    IF (Model%AppStream%IsDefined()) THEN
        CALL Model%AppStream%ReadRestartData(InputFile,iStat)  
        IF (iStat .EQ. -1) RETURN
    END IF
    
    !Small watersheds
    IF (Model%AppSWShed%IsDefined()) THEN
        CALL Model%AppSWShed%ReadRestartData(InputFile,iStat)  
        IF (iStat .EQ. -1) RETURN
    END IF
    
    !Root zone 
    IF (Model%lRootZone_Defined) THEN
        CALL Model%RootZone%ReadRestartData(InputFile,lConvertMoistToDepth,iStat)  
        IF (iStat .EQ. -1) RETURN
    END IF
    
    !Unsaturated zone
    IF (Model%lAppUnsatZone_Defined) THEN
        CALL Model%AppUnsatZone%ReadRestartData(InputFile,iStat)
        IF (iStat .EQ. -1) RETURN
    END IF

    !Root zone moisture depths, if the file has them (see PrintRestartData), when the
    !run continues from the restart time; a run that starts over keeps the contents
    IF (Model%lRootZone_Defined .AND. lConvertMoistToDepth) THEN
        CALL InputFile%GetPositionInFile(iPos)
        INQUIRE (FILE=NativePathName(cAbsPathFileName),SIZE=iFileSize)
        IF (iPos .GT. 0  .AND.  iPos+LEN(cTag)-1 .LE. iFileSize) THEN
            CALL InputFile%ReadData(cTag,iStat)  ;  IF (iStat .EQ. -1) RETURN
            IF (cTag .EQ. cRestartMoistDepthsTag) THEN
                CALL Model%RootZone%ReadRestartMoistDepths(InputFile,iStat)
                IF (iStat .EQ. -1) RETURN
            END IF
        END IF
    END IF

    !Close file
    CALL InputFile%Kill()

  END SUBROUTINE ReadRestartData

  
  
  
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
  ! --- PRINT SIMULATION RESULTS
  ! -------------------------------------------------------------
  SUBROUTINE PrintResults(Model,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(OUT) :: iStat
    
    !Local variables
    INTEGER :: NSubregions,BndFaceLayers(Model%AppGrid%NBoundaryFaces),indxLayer
    REAL(8) :: RRecvLoss(Model%AppGrid%NSubregions)                                        , &
               RSWShedIn(Model%AppGrid%NSubregions+1)                                      , &
               SWShedBndFaceFlows(Model%AppGrid%NBoundaryFaces,Model%Stratigraphy%NLayers) , &
               rGWReturnFlowsIntoStrmNodes(Model%AppStream%GetNStrmNodes())                , &
               rGWReturnFlowsIntoLakes(Model%AppLake%GetNLakes())
    
    !Return if Flow is not simulated (i.e. only Transport is simulated with previously simulated flow results)
    IF (.NOT. Model%lFlow_Simulated) THEN
        iStat = 0
        RETURN
    END IF
    
    !Initialize
    iStat = 0
    
    !Retrieve GW return flows into stream nodes and lakes
    CALL Model%AppGW%GetGWReturnFlowsIntoStrmNodesAndLakes(rGWReturnFlowsIntoStrmNodes,rGWReturnFlowsIntoLakes)
    
    !Print ANN input variables
    CALL Model%WSA%PrintResults(Model%lEndOfSimulation,Model%TimeStep,Model%AppStream)
    
    !Get data from root zone to pass it to other components 
    IF (Model%lRootZone_Defined) THEN
        CALL Model%RootZone%GetElementPerc(Model%AppGrid%AppElement%Subregion,Model%QPERC)
        CALL Model%RootZone%GetActualRiparianET_AtStrmNodes(Model%QRVET)
    END IF
  
    !Print out GW Z-Budget data and related results (this must be done first because face flows are also calculated here)
    IF (Model%GWZBudget%IsComputed()) &
        CALL Model%GWZBudget%PrintResults(Model%AppGrid         , &
                                          Model%Stratigraphy    , &
                                          Model%AppStream       , &
                                          Model%AppGW           , &
                                          Model%AppSWShed       , &
                                          Model%StrmGWConnector , &
                                          Model%LakeGWConnector , &
                                          Model%QDEEPPERC       , &
                                          Model%GWToRZFlows     , &
                                          Model%TimeStep        , &
                                          Model%FaceFlows       )
    
    !Print out results for groundwater and related components 
    NSubregions              = Model%AppGrid%NSubregions
    RRecvLoss                = Model%AppStream%GetSubregionalRecvLosses(Model%AppGrid)
    RSWShedIn(1:NSubregions) = Model%AppSWShed%GetSubregionalGWInflows(Model%AppGrid)
    RSWShedIn(NSubregions+1) = SUM(RSWShedIn(1:NSubregions))
    IF (Model%AppGW%IsFaceFlowOutputDefined()) THEN
        DO indxLayer=1,Model%Stratigraphy%NLayers
            BndFaceLayers = indxLayer
            CALL Model%AppSWShed%GetBoundaryFlowAtFaceLayer(Model%AppGrid,Model%AppGrid%BoundaryFaceList,BndFaceLayers,SWShedBndFaceFlows(:,indxLayer))
        END DO
    END IF
    CALL Model%AppGW%PrintResults(Model%TimeStep,Model%lEndOfSimulation,Model%AppGrid,Model%Stratigraphy,Model%QPERC,Model%QDEEPPERC,RRecvLoss,Model%FaceFlows,SWShedBndFaceFlows,RSWShedIn,Model%GWToRZFlows,Model%StrmGWConnector,Model%LakeGWConnector)
    
    !Print out root zone results
    CALL Model%RootZone%PrintResults(Model%AppGrid,Model%ETData,Model%TimeStep,Model%lEndOfSimulation)
    
    !Print out unsaturated zone results
    CALL Model%AppUnsatZone%PrintResults(Model%AppGrid,Model%TimeStep,Model%lEndOfSimulation,Model%QPERC)
    
    !Print out stream simulation results 
    CALL Model%AppStream%PrintResults(Model%TimeStep,Model%lEndOfSimulation,rGWReturnFlowsIntoStrmNodes,Model%QTRIB,Model%QROFF,Model%QRTRN,Model%QRPONDDRAIN,Model%QTDRAIN,Model%QRVET,Model%StrmGWConnector,Model%StrmLakeConnector)

    !Print out lake simulation results 
    CALL Model%AppLake%PrintResults(Model%TimeStep,Model%lEndOfSimulation,rGWReturnFlowsIntoLakes,Model%LakeRunoff,Model%LakeReturnFlow,Model%LakePondDrain,Model%LakeGWConnector,Model%StrmLakeConnector)

    !Print out small watersheds simulation results 
    CALL Model%AppSWShed%PrintResults(Model%TimeStep,Model%lEndOfSimulation)
    
    !Print restart file, if asked for; last, because printing the root zone budget updates its end-of-step regional storage
    IF (Model%iRestartOption .EQ. f_iRestart) THEN
        CALL PrintRestartData(Model,iStat)
        IF (iStat .NE. 0) RETURN
    END IF
    
  END SUBROUTINE PrintResults
  
  
  ! -------------------------------------------------------------
  ! --- PRINT PROJECT TITLE AND FILES AS READ FROM THE MAIN FILE
  ! -------------------------------------------------------------
  SUBROUTINE PrintProjectTitleAndFiles(Logger,ProjectTitles,ProjectFileNames)
    TYPE(MessageLoggerType),TARGET,INTENT(INOUT) :: Logger
    CHARACTER(LEN=*),INTENT(IN) :: ProjectTitles(:),ProjectFileNames(:)

    !Local variables
    CHARACTER(LEN=130),PARAMETER :: StarLine = REPEAT('*',130)
    CHARACTER                    :: TextToPrint*250,RDATE*30,RTIME*30
    INTEGER                      :: indx

    !Write the title of the run
    CALL Logger%LogMessage(StarLine,f_iMessage,'',f_iFILE)
    DO indx=1,SIZE(ProjectTitles)
        CALL Logger%LogMessage(REPEAT(' ',20)//ProjectTitles(indx),f_iMessage,'',f_iFILE)
    END DO
    CALL Logger%LogMessage(StarLine,f_iMessage,'',f_iFILE)

    !Get the current date and time, and display
    CALL DATE_AND_TIME(DATE=RDATE,TIME=RTIME)
    CALL Logger%LogMessage(f_cLineFeed,f_iMessage,'',f_iFILE)
    CALL Logger%LogMessage(' THIS RUN IS MADE ON '//                       &
                    RDATE(5:6)//'/'//RDATE(7:8)//'/'//RDATE(1:4)//  &
                    ' AT '                                      //  &
                    RTIME(1:2)//':'//RTIME(3:4)//':'//RTIME(5:6),f_iMessage,'',f_iFILE)

    !Display the files being used for the run
    CALL Logger%LogMessage(f_cLineFeed,f_iMessage,'',f_iFILE)
    CALL Logger%LogMessage(' THE FOLLOWING FILES ARE USED IN THIS SIMULATION:',f_iMessage,'',f_iFILE)
    DO indx=1,SIZE(ProjectFileNames)
        IF (ProjectFileNames(indx) .EQ. '') THEN
            WRITE (TextToPrint,'(2X,A2)') IntToText(indx)
        ELSE
            WRITE (TextToPrint,'(2X,A2,5X,A)') IntToText(indx),TRIM(ProjectFileNames(indx))
        END IF
        CALL Logger%LogMessage(TextToPrint,f_iMessage,'',f_iFILE)
    END DO

  END SUBROUTINE PrintProjectTitleAndFiles

  
  ! -------------------------------------------------------------
  ! --- PRINT OUT PRE-PROCESSED DATA TO PRE-PROCESSOR BINARY OUTPUT FILE
  ! -------------------------------------------------------------
  SUBROUTINE PrintData_To_PPBinaryOutputFile(Model,BinaryOutputFile,iStat)
    TYPE(ModelType),TARGET :: Model
    TYPE(GenericFileType)      :: BinaryOutputFile 
    INTEGER,INTENT(OUT)        :: iStat
    
    !Initialize
    iStat = 0
  
    !Write data to binary file
    CALL Model%Logger%EchoProgress('Writing the binary data...')
    
    !Grid data
    CALL Model%AppGrid%WritePreProcessedData(BinaryOutputFile)
    
    !Stratigraphy data
    CALL Model%Stratigraphy%WritePreProcessedData(BinaryOutputFile)
    
    !Stream-lake interaction data 
    CALL Model%StrmLakeConnector%WritePreprocesssedData(BinaryOutputFile)

    !Stream-gw interaction data
    CALL Model%StrmGWConnector%WritePreprocessedData(BinaryOutputFile)
    
    !Lake-gw interaction data
    CALL Model%LakeGWConnector%WritePreprocessedData(BinaryOutputFile)
    
    !Lakes 
    CALL Model%AppLake%WritePreprocessedData(BinaryOutputFile)
    
    !Streams 
    CALL Model%AppStream%WritePreprocessedData(BinaryOutputFile)
    
    !Matrix data
    CALL Model%Matrix%WritePreprocessedData(BinaryOutputFile,iStat)        
    
  END SUBROUTINE PrintData_To_PPBinaryOutputFile
  
  
  ! -------------------------------------------------------------
  ! --- PRINT OUT PRE-PROCESSED DATA TO PRE-PROCESSOR STANDARD OUTPUT FILE
  ! -------------------------------------------------------------
  SUBROUTINE PrintData_To_PPStandardOutputFile(Model,KOUT,KDEB,FACTLTOU,UNITLTOU,FACTAROU,UNITAROU,iStat)
    TYPE(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)                :: KOUT,KDEB
    REAL(8),INTENT(IN)                :: FACTLTOU,FACTAROU
    CHARACTER(LEN=*),INTENT(IN)       :: UNITLTOU,UNITAROU
    INTEGER,INTENT(OUT)               :: iStat
    
    !Local variables
    INTEGER             :: indxRegion,NNodes,indxNode,indxLayer,NLayers,indxElem,NElements,iGWNodeIDs(Model%AppGrid%NNodes), &
                           iElemIDs(Model%AppGrid%NElements)
    LOGICAL             :: TitlePrinted
    CHARACTER           :: ALine*5000,cFormat*100
    INTEGER,ALLOCATABLE :: ActiveLAyerAbove(:),ActiveLayerBelow(:),AllNodes(:),iActiveNode(:)
    LOGICAL,POINTER     :: pActiveNode(:)
    INTEGER,POINTER     :: pConnectedNode(:)
    
    !Initialize
    iStat      = 0
    NNodes     = Model%AppGrid%NNodes
    NElements  = Model%AppGrid%NElements
    NLayers    = Model%Stratigraphy%NLayers
    iGWNodeIDs = Model%AppGrid%AppNode%ID
    iElemIDs   = Model%AppGrid%AppElement%ID
  
    !Write data to standard output file
    TitlePrinted = .FALSE.
    CALL Model%Logger%LogMessage('',f_iMessage,'',f_iFILE)
    DO indxRegion=1,Model%AppGrid%NSubregions
        WRITE (ALine,'(A,I3,F12.2,2X,A)') ' REGION = ',Model%AppGrid%AppSubregion(indxRegion)%ID,Model%AppGrid%AppSubregion(indxRegion)%Area*FACTAROU,UNITAROU
        CALL Model%Logger%LogMessage(TRIM(ALine),f_iMessage,'',f_iFILE)
    END DO
    WRITE (ALine,'(A,F12.2,2X,A)')   '       TOTAL ',SUM(Model%AppGrid%AppSubregion%Area)*FACTAROU,UNITAROU ; CALL Model%Logger%LogMessage(TRIM(ALine),f_iMessage,'',f_iFILE)
    CALL Model%Logger%LogMessage('',f_iMessage,'',f_iFILE)
    CALL Model%Logger%LogMessage(' NO. OF NODES                             ( ND): '//TRIM(IntToText(NNodes)),f_iMessage,'',f_iFILE)
    CALL Model%Logger%LogMessage(' NO. OF TRIANGULAR ELEMENTS               (NET): '//TRIM(IntToText(Model%AppGrid%GetNTriElements())),f_iMessage,'',f_iFILE)
    CALL Model%Logger%LogMessage(' NO. OF QUADRILATERAL ELEMENTS            (NEQ): '//TRIM(IntToText(Model%AppGrid%GetNQuadElements())),f_iMessage,'',f_iFILE)
    CALL Model%Logger%LogMessage(' NO. OF TOTAL ELEMENTS                    ( NE): '//TRIM(IntToText(Model%AppGrid%NElements)),f_iMessage,'',f_iFILE)
    CALL Model%Logger%LogMessage(' NO. OF LAYERS                            ( NL): '//TRIM(IntToText(Model%Stratigraphy%NLayers)),f_iMessage,'',f_iFILE)
    CALL Model%Logger%LogMessage(' NO. OF NON-ZERO ENTRIES OF COEFF. MATRIX ( NJ): '//TRIM(IntToText(Model%Matrix%GetConnectivitySize())),f_iMessage,'',f_iFILE)
  
    !Identify effective nodes that are not connected to surrounding nodes
    ALLOCATE (ActiveLayerAbove(NNodes) , ActiveLayerBelow(NNodes) , AllNodes(NNodes))
    AllNodes = [(indxNode,indxNode=1,NNodes)]
    DO indxLayer=1,NLayers
        pActiveNode      => Model%Stratigraphy%ActiveNode(:,indxLayer)
        ActiveLayerAbove =  Model%Stratigraphy%GetActiveLayerAbove(AllNodes,indxLayer)
        ActiveLayerBelow =  Model%Stratigraphy%GetActiveLayerBelow(AllNodes,indxLayer)
        DO indxNode=1,NNodes
            IF (ActiveLayerAbove(indxNode).LE.0  .AND.  ActiveLayerBelow(indxNode).LE.0) THEN
                pConnectedNode => Model%AppGrid%AppNode(indxNode)%ConnectedNode
                IF (ALL(.NOT. pActiveNode(pConnectedNode))) THEN
                    IF (.NOT. TitlePrinted) THEN
                        CALL Model%Logger%LogMessage('',f_iMessage,'',f_iFILE)
                        CALL Model%Logger%LogMessage('***** WARNING ******',f_iMessage,'',f_iFILE)
                        CALL Model%Logger%LogMessage('ACTIVE NODES NOT CONNECTED TO SURROUNDING NODES',f_iMessage,'',f_iFILE)
                        CALL Model%Logger%LogMessage('       LAYER'//'    NODE',f_iMessage,'',f_iFILE)
                        TitlePrinted = .TRUE.
                    END IF
                    WRITE (ALine,'(2I10)') indxLayer,iGWNodeIDs(indxNode)
                    CALL Model%Logger%LogMessage(TRIM(ALine),f_iMessage,'',f_iFILE)
                END IF
            END IF
        END DO
    END DO

    !If desired, print stratigraphic and geometric data
    IF (KOUT .EQ. 1) THEN
        !Node coordinates and associated area
        CALL Model%Logger%LogMessage(f_cLineFeed,f_iMessage,'',f_iFILE)
        WRITE (ALine,'(2X,A7,13X,A1,13X,A1,6X,A5,A,A1)') 'NODE','X','Y','AREA(',TRIM(UNITAROU),')'
        CALL Model%Logger%LogMessage(TRIM(ALine),f_iMessage,'',f_iFILE)
        DO indxNode=1,NNodes
            WRITE (ALine,'(2X,I7,2X,F12.2,2X,F12.2,2X,F12.2)') iGWNodeIDs(indxNode),Model%AppGrid%X(indxNode)*FACTLTOU,Model%AppGrid%Y(indxNode)*FACTLTOU,Model%AppGrid%AppNode(indxNode)%Area*FACTAROU
            CALL Model%Logger%LogMessage(TRIM(ALine),f_iMessage,'',f_iFILE)
        END DO

        !Elements, surrounding nodes, element areas and boundary nodes
        CALL Model%Logger%LogMessage(f_cLineFeed,f_iMessage,'',f_iFILE)
        WRITE (ALine,'(2X,A9,16X,A5,17X,A5,A,A1)') 'ELEMENT','NODES','AREA(',TRIM(UNITAROU),')'
        CALL Model%Logger%LogMessage(TRIM(ALine),f_iMessage,'',f_iFILE)
        DO indxElem=1,NElements
            IF (Model%AppGrid%NVertex(indxElem) .EQ. 4) THEN
                WRITE (ALine,'(3X,I7,4(2X,I7),F12.2)') iElemIDs(indxElem),iGWNodeIDs(Model%AppGrid%Vertex(:,indxElem)),Model%AppGrid%AppElement(indxElem)%Area*FACTAROU 
            ELSE
                WRITE (ALine,'(3X,I7,4(2X,I7),F12.2)') iElemIDs(indxElem),iGWNodeIDs(Model%AppGrid%Vertex(1:3,indxElem)),0,Model%AppGrid%AppElement(indxElem)%Area*FACTAROU 
            END IF
            CALL Model%Logger%LogMessage(TRIM(ALine),f_iMessage,'',f_iFILE)
        END DO

        !Stratigraphic data
        ALLOCATE (iActiveNode(NLayers))
        CALL Model%Logger%LogMessage(f_cLineFeed,f_iMessage,'',f_iFILE)
        WRITE (ALine,'(4X,A50,A,A5)') '*** TOP AND BOTTOM ELEVATIONS OF AQUIFER LAYERS (',TRIM(UNITLTOU),') ***'       ; CALL Model%Logger%LogMessage(TRIM(ALine),f_iMessage,'',f_iFILE)          
        cFormat = '(3X,A4,2X,A10,' // TRIM(IntToText(NLayers)) // '(10X,A6,I2,11X))'
        WRITE (ALine,TRIM(cFormat)) 'NODE','GRND.SURF.',('LAYER ',indxLayer,indxLayer=1,NLayers)  ; CALL Model%Logger%LogMessage(TRIM(ALine),f_iMessage,'',f_iFILE)    
        cFormat = '(19X,' // TRIM(IntToText(NLayers)) // '(2X,A3,8X,A3,5X,A6,2X))'
        WRITE (ALine,TRIM(cFormat)) ('IUD','TOP','BOTTOM',indxLayer=1,NLayers)                    ; CALL Model%Logger%LogMessage(TRIM(ALine),f_iMessage,'',f_iFILE) 
        cFormat = '(I7, 2X, F10.2,' // TRIM(IntToText(NLayers)) // '(2X,I3,2X,F9.2,2X,F9.2,2X))'
        DO indxNode=1,NNodes
            iActiveNode = 1
            WHERE (.NOT. Model%Stratigraphy%ActiveNode(indxNode,:)) iActiveNode = -99
            WRITE (ALine,TRIM(cFormat))                                                      &
                         iGWNodeIDs(indxNode),Model%Stratigraphy%GSElev(indxNode)*FACTLTOU , &
                         (iActiveNode(indxLayer)                                           , &
                         Model%Stratigraphy%TopElev(indxNode,indxLayer)*FACTLTOU           , &
                         Model%Stratigraphy%BottomElev(indxNode,indxLayer)*FACTLTOU ,indxLayer=1,NLayers)
            CALL Model%Logger%LogMessage(TRIM(ALine),f_iMessage,'',f_iFILE)
        END DO

        !Stream nodes and characteristics
        CALL Model%Logger%LogMessage(f_cLineFeed,f_iMessage,'',f_iFILE)
        CALL Model%AppStream%WriteDataToTextFile(iGWNodeIDs,UNITLTOU,FACTLTOU,Model%Stratigraphy,Model%StrmGWConnector,iStat)
        IF (iStat .EQ. -1) RETURN

    END IF

    ! ***** IF DESIRED, PRINT CONNECTING NODES 
    IF (KDEB .EQ. PP_KDEB_PrintFEStiffness) THEN
        !Connecting nodes
        CALL Model%Logger%LogMessage(f_cLineFeed,f_iMessage,'',f_iFILE)
        WRITE (ALine,'(2X,A4,3X,A18,3X,A16,3X,A20)') 'NODE','# OF ACTIVE LAYERS','TOP ACTIVE LAYER','SURROUNDING GW NODES'
        CALL Model%Logger%LogMessage(TRIM(ALine),f_iMessage,'',f_iFILE)
        DO indxNode=1,NNodes
            WRITE (ALine,'(I6,3X,I18,3X,I16,3X,20I6)') iGWNodeIDs(indxNode)                                    , &
                                                       Model%Stratigraphy%GetNActiveLayers(indxNode)           , &
                                                       Model%Stratigraphy%GetTopActiveLayer(indxNode)          , &
                                                       iGWNodeIDs(Model%AppGrid%AppNode(indxNode)%ConnectedNode)
            CALL Model%Logger%LogMessage(TRIM(ALine),f_iMessage,'',f_iFILE)
        END DO
    
        !Non-zero components of stiffness matrix
        CALL Model%Logger%LogMessage(f_cLineFeed,f_iMessage,'',f_iFILE)
        WRITE (ALine,'(2X,A7,15X,A25)') 'ELEMENT','ELEMENT MATRIX COMPONENTS'
        CALL Model%Logger%LogMessage(TRIM(ALine),f_iMessage,'',f_iFILE)
        DO indxElem=1,NElements
            WRITE (ALine,'(I7,4X,6F10.2)') iElemIDs(indxElem),Model%AppGrid%AppElement(indxElem)%Integral_DELShpI_DELShpJ
            CALL Model%Logger%LogMessage(TRIM(ALine),f_iMessage,'',f_iFILE)
        END DO
    END IF

  END SUBROUTINE PrintData_To_PPStandardOutputFile
  
  
  ! -------------------------------------------------------------
  ! --- SUBROUTINE THAT PRINTS OUT COMPONENT VERSION NUMBERS
  ! -------------------------------------------------------------
  SUBROUTINE PrintVersionNumbers()

    !Local variables
    CHARACTER(:),ALLOCATABLE :: cVersionNumbers

    CALL GetVersion(cVersionNumbers)

    MessageArray(1) = f_cLineFeed // 'VERSION NUMBERS FOR IWFM AND ITS COMPONENTS:' // f_cLineFeed
    MessageArray(2) = cVersionNumbers

    CALL DefaultLogger%LogMessage(MessageArray(1:2),f_iMessage,'',iDestination=f_iSCREEN)

  END SUBROUTINE PrintVersionNumbers
  
  
  ! -------------------------------------------------------------
  ! --- PRINT OUT RESTART DATA
  ! -------------------------------------------------------------
  SUBROUTINE PrintRestartData(Model,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    TYPE(GenericFileType) :: OutputFile
    INTEGER               :: iFooter(iRestartFooterNInt),indx
    
    !Initialize
    iStat = 0
    
    !Open output file
    CALL OutputFile%New(FileName=Model%cSIMWorkingDirectory//'IW_Restart.bin',InputFile=.FALSE.,IsTSFile=.FALSE.,Descriptor='Model restart file',FileType='BIN',iStat=iStat)
    IF (iStat .EQ. -1) RETURN
    
    !Simulation date and time
    CALL OutputFile%WriteData(Model%TimeStep%CurrentTime)
    CALL OutputFile%WriteData(Model%TimeStep%CurrentTimeStep)
    CALL OutputFile%WriteData(Model%TimeStep%CurrentDateAndTime)
    
    !Groundwater 
    CALL Model%AppGW%PrintRestartData(OutputFile)
    
    !Lakes
    IF (Model%AppLake%IsDefined()) CALL Model%AppLake%PrintRestartData(OutputFile)
    
    !Streams
    IF (Model%AppStream%IsDefined()) CALL Model%AppStream%PrintRestartData(OutputFile)
    
    !Small watersheds
    IF (Model%AppSWShed%IsDefined()) CALL Model%AppSWShed%PrintRestartData(OutputFile)
    
    !Root zone 
    IF (Model%lRootZone_Defined) CALL Model%RootZone%PrintRestartData(OutputFile)
    
    !Unsaturated zone
    IF (Model%lAppUnsatZone_Defined) CALL Model%AppUnsatZone%PrintRestartData(OutputFile)

    !Root zone moisture depths: the root zone data above hold moisture contents, which
    !a continued run multiplies back by the root depths, sometimes off in the last bit.
    !These restore the depths exactly; programs that do not know them stop reading before
    !them (official IWFM reads such a file, and this program reads one without them).
    IF (Model%lRootZone_Defined) THEN
        CALL OutputFile%WriteData(cRestartMoistDepthsTag)
        CALL Model%RootZone%PrintRestartMoistDepths(OutputFile)
    END IF
    
    !Footer: format version and the model dimensions, checked when the file is read
    !(at a fixed offset from the end, so programs that do not know it never reach it)
    iFooter = RestartFooterValues(Model)
    CALL OutputFile%WriteData(cRestartFooterTag)
    DO indx=1,iRestartFooterNInt
        CALL OutputFile%WriteData(iFooter(indx))
    END DO

    !Close file
    CALL OutputFile%Kill()

  END SUBROUTINE PrintRestartData
  
  
  ! -------------------------------------------------------------
  ! --- VALUES IN THE RESTART FILE FOOTER: FORMAT VERSION AND MODEL DIMENSIONS
  ! -------------------------------------------------------------
  FUNCTION RestartFooterValues(Model) RESULT(iValues)
    CLASS(ModelType),INTENT(IN) :: Model
    INTEGER                     :: iValues(iRestartFooterNInt)
    
    iValues(1) = iRestartFormatVersion
    iValues(2) = Model%AppGrid%NNodes
    iValues(3) = Model%Stratigraphy%NLayers
    iValues(4) = Model%AppGrid%NElements
    iValues(5) = 0  ;  IF (Model%AppStream%IsDefined()) iValues(5) = Model%AppStream%GetNStrmNodes()
    iValues(6) = 0  ;  IF (Model%AppLake%IsDefined())   iValues(6) = Model%AppLake%GetNLakes()
    iValues(7) = 0  ;  IF (Model%AppSWShed%IsDefined()) iValues(7) = Model%AppSWShed%GetNSmallWatersheds()
    iValues(8) = 0
    IF (Model%lRootZone_Defined)     iValues(8) = iValues(8) + 1
    IF (Model%lAppUnsatZone_Defined) iValues(8) = iValues(8) + 2
    
  END FUNCTION RestartFooterValues
  
  
  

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
  ! --- READ TIME-SERIES DATA 
  ! -------------------------------------------------------------
  SUBROUTINE ReadTSData(Model,iStat,RegionLUAreas,iDiversionsOW,rDiversionsOW,iStrmInflowsOW,rStrmInflowsOW,iBypassesOW,rBypassesOW)
    CLASS(ModelType),TARGET     :: Model
    INTEGER,INTENT(OUT)         :: iStat
    REAL(8),OPTIONAL,INTENT(IN) :: RegionLUAreas(:,:)                                          !Should come in (subregion,land use) format; can come in with zero dimension
    INTEGER,OPTIONAL,INTENT(IN) :: iDiversionsOW(:),iStrmInflowsOW(:),iBypassesOW(:)           !Can come in with zero dimension
    REAL(8),OPTIONAL,INTENT(IN) :: rDiversionsOW(:),rStrmInflowsOW(:),rBypassesOW(:)           !Can come in with zero dimension
    
    !Local variables
    TYPE(TimeStepType)  :: TimeStep
    INTEGER,ALLOCATABLE :: iDiversionsOW_Local(:),iStrmInflowsOW_Local(:),iBypassesOW_Local(:) 
    REAL(8),ALLOCATABLE :: rDiversionsOW_Local(:),rStrmInflowsOW_Local(:),rBypassesOW_Local(:)  
    
    !Return if flow is not simulated (i.e. only Transport is simulated with previously simulated flow values)
    IF (.NOT. Model%lFlow_Simulated) THEN
    iStat    = 0
        RETURN
    END IF
    
    !Initialize
    TimeStep = Model%TimeStep
    
    !Read  WSA-related time series variables
    CALL Model%WSA%ReadTSData(Model%TimeStep,iStat)
    IF (iStat .NE. 0) RETURN
    
    !Rainfall data
    CALL Model%PrecipData%ReadTSData(TimeStep,.TRUE.,iStat)   
    IF (iStat .EQ. -1) RETURN
  
    !ET data
    CALL Model%ETData%ReadTSData(TimeStep,.TRUE.,iStat)   
    IF (iStat .EQ. -1) RETURN
  
    !Small watersheds
    CALL Model%AppSWShed%ReadTSData(Model%PrecipData , Model%ETData)

    !Lakes
    CALL Model%AppLake%ReadTSData(TimeStep , Model%ETData , Model%PrecipData , iStat)  
    IF (iStat .EQ. -1) RETURN
  
    !Root zone 
    IF (PRESENT(RegionLUAreas)) THEN
        IF (SIZE(RegionLUAreas) .GT. 0) THEN
            CALL Model%RootZone%ReadTSData(Model%AppGrid , TimeStep , Model%PrecipData , Model%ETData , iStat , RegionLUAreas=RegionLUAreas)
        ELSE
            CALL Model%RootZone%ReadTSData(Model%AppGrid , TimeStep , Model%PrecipData , Model%ETData , iStat)
        END IF
    ELSE
        CALL Model%RootZone%ReadTSData(Model%AppGrid , TimeStep , Model%PrecipData , Model%ETData , iStat)
    END IF
    IF (iStat .EQ. -1) RETURN
    !Retrieve demand areas
    IF (Model%RootZone%IsLandUseUpdated()) THEN
        CALL Model%RootZone%GetDemandAgAreas(Model%DestAgAreas)
        CALL Model%RootZone%GetDemandUrbanAreas(Model%DestUrbAreas)
    END IF    
    !Adjust pumpage distribution based on land use area
    IF (Model%RootZone%IsLandUseUpdated()) THEN
        IF (Model%AppGW%IsPumpingDefined()) THEN
            CALL Model%AppGW%UpdatePumpDistFactors(Model%WellDestinationConnector     , &
                                                   Model%ElemPumpDestinationConnector , &
                                                   Model%AppGrid                      , &
                                                   Model%iDemandCalcLocation          , &
                                                   Model%DestAgAreas                  , &
                                                   Model%DestUrbAreas                 )
        END IF
    END IF
  
    !Groundwater 
    CALL Model%AppGW%ReadTSData(Model%AppGrid , Model%Stratigraphy , Model%lPumpingAdjusted , TimeStep , iStat)
    IF (iStat .EQ. -1) RETURN

    !Irrigation fractions
    CALL Model%IrigFracFile%ReadTSData(Model%AppStream , Model%lDiversionAdjusted , Model%AppGW , Model%lPumpingAdjusted , TimeStep , iStat)
    IF (iStat .EQ. -1) RETURN

    !Supply adjustment specifications data 
    CALL Model%SupplyAdjust%ReadTSData(TimeStep,iStat)
    IF (iStat .EQ. -1) RETURN

    !Streams
    IF (PRESENT(rDiversionsOW)) THEN
        ALLOCATE (iDiversionsOW_Local(SIZE(rDiversionsOW)) , rDiversionsOW_Local(SIZE(rDiversionsOW)))
        iDiversionsOW_Local = iDiversionsOW
        rDiversionsOW_Local = rDiversionsOW
    ELSE
        ALLOCATE (iDiversionsOW_Local(0) , rDiversionsOW_Local(0))
    END IF
    IF (PRESENT(rStrmInflowsOW)) THEN
        ALLOCATE (iStrmInflowsOW_Local(SIZE(rStrmInflowsOW)) , rStrmInflowsOW_Local(SIZE(rStrmInflowsOW)))
        iStrmInflowsOW_Local = iStrmInflowsOW
        rStrmInflowsOW_Local = rStrmInflowsOW
    ELSE
        ALLOCATE (iStrmInflowsOW_Local(0) , rStrmInflowsOW_Local(0))
    END IF
    IF (PRESENT(rBypassesOW)) THEN
        ALLOCATE (iBypassesOW_Local(SIZE(rBypassesOW)) , rBypassesOW_Local(SIZE(rBypassesOW)))
        iBypassesOW_Local = iBypassesOW
        rBypassesOW_Local = rBypassesOW
    ELSE
        ALLOCATE (iBypassesOW_Local(0) , rBypassesOW_Local(0))
    END IF
    CALL Model%AppStream%ReadTSData(Model%lDiversionAdjusted,TimeStep,iDiversionsOW_Local,rDiversionsOW_Local,iStrmInflowsOW_Local,rStrmInflowsOW_Local,iBypassesOW_Local,rBypassesOW_Local,Model%StrmLakeConnector,iStat)

  END SUBROUTINE ReadTSData
  
  
  ! -------------------------------------------------------------
  ! --- CHECK CONSISTENCY BETWEEN MODEL COMPONENTS
  ! -------------------------------------------------------------
  SUBROUTINE CheckModelConsistency(Model,iStat)
    TYPE(ModelType),TARGET :: Model
    INTEGER,INTENT(OUT)        :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+21),PARAMETER :: ThisProcedure = ModName // 'CheckModelConsistency'
    INTEGER                                :: NLakes,NStrmNodes
    LOGICAL                                :: lAppLake_Defined
    
    !Initialize
    iStat            = 0
    lAppLake_Defined = Model%AppLake%IsDefined()
    NLakes           = Model%AppLake%GetNLakes()
    NStrmNodes       = Model%AppStream%GetNStrmNodes()
    
    !If AppLake and RootZone are defined, Precip and ET data must also be defined
    IF (lAppLake_Defined .OR. Model%lRootZone_Defined) THEN
        IF (.NOT. Model%PrecipData%IsDefined()) THEN
            MessageArray(1) = 'Precipitation data must be specified when root zone and'
            MessageArray(2) = 'land surface flow processes or lakes are simulated!'
            CALL Model%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        IF (.NOT. Model%ETData%IsDefined()) THEN
            MessageArray(1) = 'Evapotranspiration data must be specified when root zone'
            MessageArray(2) = 'and land surface flow processes or lakes are simulated!'
            CALL Model%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
    END IF
  
    !Root zone must be defined and irrigation fractions data file must be specified if any pumping goes to model domain
    IF (Model%AppGW%IsPumpingToModelDomain()) THEN
        !Check for root zone component
        IF (.NOT. Model%lRootZone_Defined) THEN
            MessageArray(1) = 'Root zone component must be defined when pumping is defined and goes to'
            MessageArray(2) = 'model domain!' 
            CALL Model%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        !Check for irrigation fractions file
        IF (Model%IrigFracFile%File%iGetFileType() .EQ. f_iUNKNOWN) THEN
            MessageArray(1) = 'Irrigation fractions data file must be specified when pumping'
            MessageArray(2) = ' is delivered within the model domain.'
            CALL Model%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
    END IF
  
    !Root zone must be defined and irrigation fractions data file must be specified if any diversion goes to model domain
    IF (Model%AppStream%IsDiversionToModelDomain()) THEN
        !Check for root zone component
        IF (.NOT. Model%lRootZone_Defined) THEN
            MessageArray(1) = 'Root zone component must be defined when diversions are defined'
            MessageArray(2) = 'and they are used within the model domain!' 
            CALL Model%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        !Check for irrigation fractions file
        IF (Model%IrigFracFile%File%iGetFileType() .EQ. f_iUNKNOWN) THEN
            MessageArray(1) = 'Irrigation fractions data file must be specified when diversions'
            MessageArray(2) = ' are delivered within the model domain.'
            CALL Model%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
    END IF
    
    !Root zone must be defined if unsaturated zone is being modeled
    IF (Model%lAppUnsatZone_Defined) THEN
        IF (.NOT. Model%lRootZone_Defined) THEN
            CALL Model%Logger%SetLastMessage('Root zone must be simulated if unsaturated zone is simulated!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
    END IF
  
    !If no pumping or diversions are defined, supply adjustment must be turned off just in case
    IF ((.NOT.Model%AppGW%IsPumpingDefined()  .AND.  .NOT.Model%AppStream%IsDiversionsDefined())              &
                                              .OR.                                                            &
        (.NOT.Model%AppGW%IsPumpingToModelDomain()  .AND.  .NOT.Model%AppStream%IsDiversionToModelDomain()))  &
            CALL Model%SupplyAdjust%SetAdjustFlag(f_iAdjustNone,iStat)
            IF (iStat .EQ. -1) RETURN
  
  END SUBROUTINE CheckModelConsistency
  
  
  ! -------------------------------------------------------------
  ! --- CONVERT DELTAT TO MINUTES
  ! -------------------------------------------------------------
  SUBROUTINE DELTAT_To_Minutes(Logger,TimeStep,iStat)
    TYPE(MessageLoggerType),TARGET,INTENT(INOUT) :: Logger
    TYPE(TimeStepType)  :: TimeStep
    INTEGER,INTENT(OUT) :: iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+17),PARAMETER :: ThisProcedure = ModNAme // 'DELTAT_To_Minutes'
    INTEGER                                :: indx,TimeStepIndex

    !Initialize
    iStat = 0

    !Make sure that UNITT entry is a recognized time step
    TimeStepIndex = 0
    DO indx=1,SIZE(f_cRecognizedIntervals)
        IF (VERIFY(TRIM(UpperCase(TimeStep%Unit)),f_cRecognizedIntervals(indx)) .EQ. 0) THEN
            TimeStepIndex = indx
            EXIT
        END IF
    END DO
    IF (TimeStepIndex .EQ. 0) THEN
        CALL Logger%SetLastMessage('UNITT is not a recognized time step',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF

    !Convert time step to Julian date increment "in terms of minutes"
    TimeStep%DELTAT_InMinutes = f_iRecognizedIntervals_InMinutes(indx)

    !DELTAT is always 1.0 since the unit already includes the time length
    TimeStep%DeltaT = 1.0

  END SUBROUTINE DELTAT_To_Minutes


  ! -------------------------------------------------------------
  ! --- CONVERT STREAM FLOWS TO HEADS
  ! -------------------------------------------------------------
  SUBROUTINE ConvertStreamFlowsToHeads(Model)
    CLASS(ModelType),TARGET :: Model
    
    CALL Model%AppStream%ConvertFlowToElev()                       
    
  END SUBROUTINE ConvertStreamFlowsToHeads
  
  
  ! -------------------------------------------------------------
  ! --- SET STREAM DATA THE SIMULATION INPUT FILES GIVE FOR THE MODEL FOR INQUIRY
  ! --- BUILT FROM ITS DATA FILE
  ! -------------------------------------------------------------
  SUBROUTINE SetStreamData_ForInquiryFromFile(Model,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(OUT)     :: iStat
    
    !Reach routing order with the bypasses, and stream inflow IDs and nodes, from the inquiry data file
    CALL Model%AppStream%SetInquiryDataFromFile(Model%Model_ForInquiry%iBypassOutReachIDs , &
                                                Model%Model_ForInquiry%iBypassInReachIDs  , &
                                                Model%Model_ForInquiry%iInflowIDs         , &
                                                Model%Model_ForInquiry%iInflowNodes       , &
                                                iStat                                     )
    IF (iStat .NE. 0) RETURN
    
    !Stream rating tables in the simulation time unit, as the model built from the input files has them
    CALL Model%AppStream%ConvertTimeUnit(Model%TimeStep%Unit)
    
  END SUBROUTINE SetStreamData_ForInquiryFromFile
  
  
  ! -------------------------------------------------------------
  ! --- MAKE TIME UNITS IN ALL COMPONENTS CONSISTENT
  ! -------------------------------------------------------------
  SUBROUTINE ConvertTimeUnit(Model)
    CLASS(ModelType),TARGET :: Model
    
    CALL Model%AppStream%ConvertTimeUnit(Model%TimeStep%Unit)                       !Streams
    CALL Model%StrmGWConnector%ConvertTimeUnit(Model%TimeStep%Unit)                 !Stream-gw connector
    CALL Model%AppLake%ConvertTimeUnit(Model%TimeStep%Unit)                         !Lakes
    CALL Model%LakeGWConnector%ConvertTimeUnit(Model%TimeStep%Unit)                 !Lake-gw connector
    CALL Model%RootZone%ConvertTimeUnit(Model%TimeStep%Unit)                        !Root zone    
    CALL Model%AppGW%ConvertTimeUnit(Model%TimeStep%Unit)                           !Groundwater and related components
    CALL Model%AppSWShed%ConvertTimeUnit(Model%TimeStep%Unit)                       !Small watersheds
    CALL Model%AppUnsatZone%ConvertTimeUnit(Model%TimeStep%Unit)                    !Unsaturated zone
    
  END SUBROUTINE ConvertTimeUnit
  
  
  ! -------------------------------------------------------------
  ! --- ADVANCE TIME IN SIMULATION
  ! -------------------------------------------------------------
  SUBROUTINE AdvanceTime(Model)
    CLASS(ModelType),TARGET :: Model

    !Local variables
    CHARACTER(LEN=10) :: CharCurrentTime

    !Advance time for Transport component
    CALL Model%Transport%AdvanceTime()
    
    !Increment the time step counter and check if end-of-simulation reached
    Model%TimeStep%CurrentTimeStep = Model%TimeStep%CurrentTimeStep + 1

    !Increment simulation time
    SELECT CASE (Model%TimeStep%TrackTime)
        !Time is NOT tracked
        CASE (.FALSE.)
            Model%TimeStep%CurrentTime = Model%TimeStep%CurrentTime + Model%TimeStep%DeltaT
            WRITE (CharCurrentTime,'(F10.2)') Model%TimeStep%CurrentTime
            WRITE (MessageArray(1),'(4A,1X,A)') '*   TIME STEP ',TRIM(IntToText(Model%TimeStep%CurrentTimeStep)),' AT ',TRIM(ADJUSTL(CharCurrentTime)),TRIM(ADJUSTL(Model%TimeStep%Unit))
            IF (Model%KDEB .NE. Sim_KDEB_NoPrintTimeStep) THEN
                                    CALL Model%Logger%LogMessage(MessageArray(1),f_iMessage,'',Destination=f_iSCREEN)
            END IF
            MessageArray(1) = f_cLineFeed//REPEAT('-',50)//f_cLineFeed//TRIM(MessageArray(1))//f_cLineFeed//REPEAT('-',50)
                            CALL Model%Logger%LogMessage(MessageArray(1),f_iMessage,'',Destination=f_iFILE)
            !Times add up DeltaT step by step: allow for round-off (e.g. ten steps of 0.1 add up to 0.9999999999999999, not 1.0)
            IF (Model%TimeStep%CurrentTime .GE. Model%TimeStep%EndTime - 0.5D0*Model%TimeStep%DeltaT) Model%lEndOfSimulation = .TRUE.
        
        !Time is tracked
        CASE (.TRUE.)
            Model%TimeStep%CurrentDateAndTime = IncrementTimeStamp(Model%TimeStep%CurrentDateAndTime,Model%TimeStep%DELTAT_InMinutes)
            CALL TimeStampToJulianDateAndMinutes(Model%TimeStep%CurrentDateAndTime,Model%JulianDate,Model%MinutesAfterMidnight)
            WRITE (MessageArray(1),'(A)') '*   TIME STEP '//TRIM(IntToText(Model%TimeStep%CurrentTimeStep))//' AT '//TRIM(Model%TimeStep%CurrentDateAndTime)
            IF (Model%KDEB .NE. Sim_KDEB_NoPrintTimeStep) THEN
                                    CALL Model%Logger%LogMessage(MessageArray(1),f_iMessage,'',Destination=f_iSCREEN)
            END IF
            MessageArray(1) = f_cLineFeed//REPEAT('-',50)//f_cLineFeed//TRIM(MessageArray(1))//f_cLineFeed//REPEAT('-',50)
            CALL Model%Logger%LogMessage(MessageArray(1),f_iMessage,'',Destination=f_iFILE)
            IF (Model%lTransport_Defined) THEN
                IF (Model%lFlow_Simulated) THEN
            IF (Model%TimeStep%CurrentDateAndTime .EQ. Model%TimeStep%EndDateAndTime) Model%lEndOfSimulation = .TRUE.
                ELSE
                    Model%lEndOfSimulation = Model%Transport%IsEndOfSimulation()
                END IF
            ELSE
                IF (Model%TimeStep%CurrentDateAndTime .EQ. Model%TimeStep%EndDateAndTime) Model%lEndOfSimulation = .TRUE.
            END IF
    END SELECT

  END SUBROUTINE AdvanceTime
  
  
  ! -------------------------------------------------------------
  ! --- SIMULATE THE ENTIRE PERIOD
  ! -------------------------------------------------------------
  SUBROUTINE SimulateAll(Model,iDummy,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)  :: iDummy   !Dummy argument to differentiate the procedure interface from that of SimulateForOneTimeStep
    INTEGER,INTENT(OUT) :: iStat
    
    DO 
       CALL Model%AdvanceTime()
       
       CALL Model%ReadTSData(iStat)  ;  IF (iStat .EQ. -1) RETURN
       
       CALL Model%SimulateOneTimeStep(iStat)  ;  IF (iStat .EQ. -1) RETURN
       
       CALL Model%PrintResults(iStat)  ;  IF (iStat .EQ. -1) RETURN
       
        CALL Model%AdvanceState()  
        
        CALL Model%SimulateTransportOneTimeStep(iStat)  ;  IF (iStat .EQ. -1) RETURN
          
       IF (Model%IsEndOfSimulation()) EXIT
       
    END DO

  END SUBROUTINE SimulateAll
  
  
  ! -------------------------------------------------------------
  ! --- SIMULATE MULTIPLE TIME STEPS
  ! -------------------------------------------------------------
  SUBROUTINE SimulateForAnInterval(Model,cPeriod,iStat)
    CLASS(ModelType),TARGET     :: Model
    CHARACTER(LEN=*),INTENT(IN) :: cPeriod
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+21),PARAMETER :: ThisProcedure = ModName // 'SimulateForAnInterval'
    CHARACTER(LEN=f_iTimeStampLength)      :: EndingDateAndTime
    INTEGER                                :: Period_InMinutes,TimeStepIndex,nTimeSteps,indx,indxTime
    
    !Initialize
    iStat = 0
    
    !Calculate number of time step in the period
    SELECT CASE (Model%TimeStep%TrackTime)
        !Simulation date and time is tracked
        CASE (.TRUE.)
            !Make sure cPeriod is recognized and convert it to minutes
            TimeStepIndex = 0
            DO indx=1,SIZE(f_cRecognizedIntervals)
                IF (VERIFY(TRIM(UpperCase(cPeriod)),f_cRecognizedIntervals(indx)) .EQ. 0) THEN
                    TimeStepIndex = indx
                    EXIT
                END IF
            END DO
            IF (TimeStepIndex .EQ. 0) THEN
                                    CALL Model%Logger%SetLastMessage('Time interval to simulate multiple timesteps is not a recognized time step',f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF
            Period_InMinutes = f_iRecognizedIntervals_InMinutes(indx)

            !Make sure that simulation period is larger than or equal to simulation timestep
            IF (Period_InMinutes .LT. Model%TimeStep%DeltaT_InMinutes) THEN
                MessageArray(1) = 'Time interval to simulate multiple timesteps must be greater than or equal to the model simulation timestep!'
                MessageArray(2) = 'Time interval to simulate multiple timesteps = ' // ADJUSTL(TRIM(UpperCase(cPeriod)))
                MessageArray(3) = 'Model simulation timestep                    = ' // ADJUSTL(TRIM(UpperCase(Model%TimeStep%Unit)))
                                    CALL Model%Logger%SetLastMessage(MessageArray(1:3),f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF
            
            !Compute ending time stamp and number of timesteps for this interval
            EndingDateAndTime = IncrementTimeStamp(Model%TimeStep%CurrentDateAndTime,Period_InMinutes,NumberOfIntervals=1)
            nTimeSteps        = NPeriods(Model%TimeStep%DELTAT_InMinutes,Model%TimeStep%CurrentDateAndTime,EndingDateAndTime)

        !Simulation date and time is NOT tracked
        CASE (.FALSE.)
                            CALL Model%Logger%SetLastMessage('SimulateForAPeriod method is only supported for time-tracking simulations!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
    END SELECT
        
    !Simulate for the interval
    DO indxTime=1,nTimeSteps
        !Advance time step
        CALL Model%AdvanceTime()
        
        !Read time series input data
        CALL Model%ReadTSData(iStat)  ;  IF (iStat .EQ. -1) RETURN
                    
        !Simulate
        CALL Model%SimulateOneTimeStep(iStat)  ;  IF (iStat .EQ. -1) RETURN
    
        !Print out simulation results
        CALL Model%PrintResults(iStat)  ;  IF (iStat .EQ. -1) RETURN
                                       
        !Advance state of the system
        CALL Model%AdvanceState()

        !Simulate transport
        CALL Model%SimulateTransportOneTimeStep(iStat)  ;  IF (iStat .EQ. -1) RETURN
        
       !Exit the do-loop if it is end of simulation; i.e. last time step
        IF (Model%IsEndOfSimulation()) EXIT      

    END DO
    
  END SUBROUTINE SimulateForAnInterval
  
  
  ! -------------------------------------------------------------
  ! --- SIMULATE A SINGLE TIME STEP FOR FLOW
  ! -------------------------------------------------------------
  SUBROUTINE SimulateOneTimeStep(Model,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(OUT) :: iStat
    
    !Local variables
    INTEGER                  :: ITERX,NStrmNodes,NLakes,ITERX_BT,iWSAStrmNodes(Model%WSA%GetNWSA())
    LOGICAL                  :: lEndIteration,lBackTrack
    REAL(8)                  :: AgDemand(Model%RootZone%GetNDemandLocations()),UrbDemand(Model%RootZone%GetNDemandLocations()),RHSL2_BT,          &
                                rWSAStrmFlows(Model%WSA%GetNWSA()),rStrmWSAs(Model%AppStream%GetNStrmNodes()),rElemPerc(Model%AppGrid%NElements), &
                                rGWReturnFlowIntoStrmNodes(Model%AppStream%GetNStrmNodes()),rGWReturnFlowIntoLakes(Model%AppLake%GetNLakes())
    INTEGER,SAVE,ALLOCATABLE :: iStrmNodeIDs(:),iLakeIDs(:),iGWNodeIDs(:)
    
    !Return if Flow is not simulated (i.e. only Transport is simulated with previously simulated flow results)
    IF (.NOT. Model%lFlow_Simulated) THEN
    iStat      = 0
        RETURN
    END IF
    
    !Initialize
    NStrmNodes = Model%AppStream%GetNStrmNodes()
    NLakes     = Model%AppLake%GetNLakes()
    
    !Retreive stream node, lake and gw node IDs
    IF (.NOT. ALLOCATED(iStrmNodeIDs)) THEN
        ALLOCATE (iStrmNodeIDs(NStrmNodes)              , &
                  iLakeIDs(NLakes)                      , &
                  iGWNodeIDs(Model%AppGrid%GetNNodes()) )
        CALL Model%AppStream%GetStrmNodeIDs(iStrmNodeIDs)
        CALL Model%AppLake%GetLakeIDs(iLakeIDs)
        CALL Model%AppGrid%GetNodeIDs(iGWNodeIDs)
    END IF
    
    !Compute depth to gw if needed
    IF (Model%lAppUnsatZone_Defined  .OR.  Model%lRootZone_Defined)   &
        CALL Model%AppGW%GetElementDepthToGW(Model%AppGrid , Model%Stratigraphy , .TRUE. , Model%DepthToGW)
    
    !Compute boundary conditions from small watersheds
    CALL Model%AppSWShed%Simulate(Model%TimeStep,iStat)
    IF (iStat .EQ. -1) RETURN
    CALL Model%AppSWShed%GetStreamInflows(Model%QTRIB)

    !Compute root zone related terms
    IF (Model%lRootZone_Defined) THEN
        !Groundwater inflow into root zone
        CALL Model%RootZone%ComputeGWInflow(Model%DepthToGW , Model%SyElem)
        
        !Water demand
        CALL Model%RootZone%ComputeWaterDemand(Model%AppGrid , Model%TimeStep , Model%ETData,iStat)
        IF (iStat .EQ. -1) RETURN
    
        !Based on demand, set the supply-to-destination distribution ratios
        CALL Model%RootZone%GetWaterDemand(f_iLandUse_Ag,AgDemand)
        CALL Model%RootZone%GetWaterDemand(f_iLandUse_Urb,UrbDemand)
        CALL Model%DiverDestinationConnector%InitSupplyToAgUrbanFracs(AgDemand,Model%DestAgAreas,UrbDemand,Model%DestUrbAreas)
        CALL Model%WellDestinationConnector%InitSupplyToAgUrbanFracs(AgDemand,Model%DestAgAreas,UrbDemand,Model%DestUrbAreas)
        CALL Model%ElemPumpDestinationConnector%InitSupplyToAgUrbanFracs(AgDemand,Model%DestAgAreas,UrbDemand,Model%DestUrbAreas)
    END IF
    
    !Start the iteration of supply adjustment
    !----------------------------------------
    Supply_Adjustment_Loop:  &
    DO 
        !For supply adjustment option, restore the groundwater and stream heads to those at the beginning of the time step
        IF (Model%SupplyAdjust%IsAdjust()) THEN
            WRITE (MessageArray(1),'(A,14X,A,1X,A,I6,1X,A)') f_cLineFeed,REPEAT('*',3),'SUPPLY ADJUSTMENT ITERATION:',Model%SupplyAdjust%GetAdjustIter(),REPEAT('*',3)
                            CALL Model%Logger%LogMessage(MessageArray(1),f_iMessage,'',Destination=f_iFILE)
        END IF

        !Zero out WSAs
        CALL Model%WSA%ZeroOut()

        !Start the Newton-Raphson iterative solution of the physical system
        ITERX_BT   = 0
        ITERX      = 0
        lBackTrack = .FALSE.
        WRITE (MessageArray(1),'(3X,A)')       '          HEAD                                               VOLUMETRIC'
        WRITE (MessageArray(2),'(3X,2A,3X,A)') 'ITER      CONVERGENCE      MAX.DIFF       VARIABLE           CONVERGENCE',f_cLineFeed,REPEAT('-',73)
                    CALL Model%Logger%LogMessage(MessageArray(1:2),f_iMessage,'',iDestination=f_iFILE)
        Newton_Raphson_Loop:  &
        DO
            CALL Model%Matrix%ResetToZero()
            IF (.NOT. lBackTrack) ITERX = ITERX + 1
      
! ***** GET GW HEAD VALUES TO BE USED IN DIFFERENT COMPONENTS
            CALL Model%AppGW%GetHeads_All(lPrevious=.FALSE. , Heads=Model%GWHeads)

! ***** GET GW RETURN FLOWS INTO STREAM NODES AND LAKES
            CALL Model%AppGW%GetGWReturnFlowsIntoStrmNodesAndLakes(rGWReturnFlowIntoStrmNodes,rGWReturnFlowIntoLakes)

! ***** UPDATE MATRIX RHS FOR SMALL WATERSHEDS
            CALL Model%AppSWShed%UpdateRHS(Model%AppGrid%NNodes , Model%Matrix)
      
! ***** SIMULATE STREAMS AND UPDATE MATRIX COEFF AND RHS ACCORDINGLY
            CALL Model%RootZone%GetFlowsToStreams(Model%AppGrid , Model%QROFF , Model%QRTRN , Model%QRPONDDRAIN , Model%QRVET)
            CALL Model%AppGW%GetTileDrainFlowsToStreams(Model%QTDRAIN)
            IF (Model%WSA%IsHistoricalRun()) THEN
                CALL Model%WSA%GetStrmNodes(iWSAStrmNodes)
                CALL Model%WSA%GetSpecifiedStrmFlows(rWSAStrmFlows)
                CALL Model%AppStream%Simulate(Model%GWHeads,rGWReturnFlowIntoStrmNodes,Model%QROFF,Model%QRTRN,Model%QRPONDDRAIN,Model%QTRIB,Model%QTDRAIN,Model%QRVET,Model%ETData,Model%QRVETFRAC,Model%StrmGWConnector,Model%StrmLakeConnector,Model%Matrix,iStrmFlowNodes=iWSAStrmNodes,rStrmFlows=rWSAStrmFlows)
            ELSE
                CALL Model%WSA%GetWSAs_AtAllNodes(rStrmWSAs)
                CALL Model%AppStream%Simulate(Model%GWHeads,rGWReturnFlowIntoStrmNodes,Model%QROFF,Model%QRTRN,Model%QRPONDDRAIN,Model%QTRIB,Model%QTDRAIN,Model%QRVET,Model%ETData,Model%QRVETFRAC,Model%StrmGWConnector,Model%StrmLakeConnector,Model%Matrix,rWSA=rStrmWSAs)
            END IF
                     
            IF (Model%lRootZone_Defined) THEN      
! ***** COMPUTE THE ACTUAL WATER SUPPLY TO AGRICULTURAL AND URBAN LANDS
                CALL Supply(Model%AppGrid,Model%AppGW,Model%AppStream,Model%DiverDestinationConnector,Model%WellDestinationConnector,Model%ElemPumpDestinationConnector,Model%RootZone,Model%Logger)

! ***** SIMULATE ROOT ZONE AND LAND SURFACE FLOW PROCESSES
                CALL Model%RootZone%SetActualRiparianET_AtStrmNodes(Model%QRVETFRAC)
                CALL Model%RootZone%Simulate(Model%AppGrid,Model%TimeStep,Model%ETData,iStat)
                IF (iStat .EQ. -1) RETURN
            END IF
            
! ***** SIMULATE UNSATURATED ZONE AND COMPUTE NET DEEP PERC
            CALL Model%RootZone%GetElementPerc(Model%AppGrid%AppElement%Subregion,rElemPerc)
            IF (Model%lAppUnsatZone_Defined) THEN
                CALL Model%AppUnsatZone%Simulate(rElemPerc,Model%DepthToGW,Model%AppGrid,iStat)
                IF (iStat .EQ. -1) RETURN
                Model%QDEEPPERC = Model%AppUnsatZone%GetDeepPerc(Model%AppGrid%NElements)
            ELSE
                IF (Model%lRootZone_Defined) Model%QDEEPPERC = rElemPerc
            END IF

! ***** SIMULATE APPLICATION LAKES AND UPDATE MATRIX COEFF AND RHS ACCORDINGLY
            CALL Model%RootZone%GetFlowsToLakes(Model%AppGrid,Model%LakeRunoff,Model%LakeReturnFlow,Model%LakePondDrain)
            CALL Model%LakeGWConnector%Simulate(Model%AppLake%GetElevs(NLakes)  , &
                                                Model%GWHeads                   , &
                                                Model%Stratigraphy%GSElev       , &
                                                Model%Matrix                    )
            CALL Model%AppLake%Simulate(Model%Stratigraphy%GSElev  , &
                                        Model%GWHeads              , &
                                        rGWReturnFlowIntoLakes     , &
                                        Model%LakeRunoff           , &
                                        Model%LakeReturnFlow       , &
                                        Model%LakePondDrain        , &
                                        Model%LakeGWConnector      , &
                                        Model%StrmLakeConnector    , &
                                        Model%Matrix               )

! **** CONTRIBUTION OF AQUIFER TO MATRIX EQUATION
            !Element level recoverable losses
            IF (NStrmNodes .GT. 0) Model%QERELS = Model%AppStream%GetElemRecvLosses(Model%AppGrid%NElements,f_iAllRecvLoss)
            !Element level gw inflow into root zone
            IF (Model%lRootZone_Defined) Model%GWToRZFlows = Model%RootZone%GetElementGWInflows(Model%AppGrid%NElements)
            !Element level net source to top active aquifer layer
            Model%NetElemSource = Model%QERELS + Model%QDEEPPERC - Model%GWToRZFlows
            CALL Model%AppGW%Simulate(Model%AppGrid                             , &
                                      Model%Stratigraphy                        , &
                                      Model%NetElemSource                       , &
                                      Model%Matrix                              )
            

! ***** CALCULATE WSAs
            CALL Model%WSA%Calculate(Model%QROFF           , &
                                     Model%QRTRN           , &
                                     Model%QRPONDDRAIN     , &
                                     Model%QTRIB           , &
                                     Model%QERELS          , &
                                     Model%QDEEPPERC       , &
                                     Model%TimeStep        , &
                                     Model%AppGrid         , &
                                     Model%RootZone        , &
                                     Model%AppStream       , &
                                     Model%AppGW           , &
                                     Model%StrmGWConnector , &
                                     iStat                 )
            IF (iStat .NE. 0) RETURN
      
! ***** BACTRACKING IF NECESSARY
            !IF (ITERX .GT. 15) THEN
            !    CALL BackTrack(ITERX,ITERX_BT,RHSL2_BT,Model%AppStream,Model%AppLake,Model%AppGW,Model%Matrix,lBackTrack)
            !    IF (lBackTrack) CYCLE
            !END IF
                     
! ***** SOLVE THE SET OF EQUATION
            IF (ITERX .EQ. 1) THEN
                              CALL Model%Logger%EchoProgress('Solving set of equations')
            END IF
            CALL Model%Matrix%Solve(ITERX,iStrmNodeIDs,iLakeIDs,iGWNodeIDs,iStat)
            IF (iStat .EQ. -1) RETURN

! ***** CHECK CONVERGENCE OF ITERATIVE SOLUTION METHODS
            CALL Convergence(ITERX,Model,lEndIteration,iStat)
            IF (iStat .EQ. -1) RETURN
            IF (lEndIteration) EXIT
        END DO Newton_Raphson_Loop
      

! ***** ADJUST SUPPLY TO MEET THE DEMAND
        CALL Model%SupplyAdjust%Adjust(Model%AppGrid                      , &
                                       Model%RootZone                     , &
                                       Model%AppGW                        , &
                                       Model%AppStream                    , &
                                       Model%DiverDestinationConnector    , &
                                       Model%WellDestinationConnector     , &
                                       Model%ElemPumpDestinationConnector )
        !Exit the supply adjustment loop if it is not necessary to iterate
        IF (.NOT. Model%SupplyAdjust%IsAdjust()) EXIT
        
        !Before moving to the next supply iteration make sure actual pumping supply is equal to required supply and redistribute pumping to nodes
        CALL Model%AppGW%ResetActualPumping(Model%AppGrid,Model%Stratigraphy)
        
    END DO Supply_Adjustment_Loop
    
  
! *************************************************************************
! ***** CHECK IF ALL SUPPLY TO MEET DEMAND GOES TO MODELED DESTINATIONS
! *************************************************************************
    CALL Model%AppStream%CheckSupplyDestinationConnection(Model%DiverDestinationConnector , iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL Model%AppGW%CheckSupplyDestinationConnection(Model%WellDestinationConnector , Model%ElemPumpDestinationConnector , iStat)  ;  IF (iStat .EQ. -1) RETURN
  

! *************************************************************************
! ***** UPDATE COMPONENT STORAGES
! *************************************************************************
    CALL Model%AppUnsatZone%UpdateStorage(Model%AppGrid)
    CALL Model%AppGW%UpdateStorage(Model%AppGrid , Model%Stratigraphy)


! *************************************************************************
! ***** RESET THE STATE OF THE SUPPLY ADJUSTMENT OBJECT
! ***** NOTE: This is necessarry if the Simulate method is called more than 
! ***** once for a given timestep such as in a multi-model run that iterates 
! ***** between models.    
! *************************************************************************
    CALL Model%SupplyAdjust%ResetState()
    
  END SUBROUTINE SimulateOneTimeStep
    
    
  ! -------------------------------------------------------------
  ! --- SIMULATE A SINGLE TIME STEP FOR TRANSPORT
  ! -------------------------------------------------------------
  SUBROUTINE SimulateTransportOneTimeStep(Model,iStat)
    CLASS(ModelType),INTENT(INOUT) :: Model
    INTEGER,INTENT(OUT)            :: iStat
    
    !Return if Transport is not simulated
    IF (.NOT. Model%lTransport_Defined) THEN
        iStat = 0
        RETURN
    END IF
    
    !Simulate and print results for Transport for one time step
    CALL Model%Transport%ReadTSData(Model%AppGrid, Model%Stratigraphy, Model%TimeStep, iStat)
    IF (iStat .EQ. -1) RETURN
    
    CALL Model%Transport%SimulateOneTimeStep( Model%AppGW,  Model%AppGrid, Model%Stratigraphy, Model%TimeStep, iStat)  
    IF (iStat .EQ. -1) RETURN
        
    CALL Model%Transport%PrintResults(Model%AppGW, Model%AppGrid, Model%Stratigraphy, Model%TimeStep, iStat)
   
  END SUBROUTINE SimulateTransportOneTimeStep
    
    
  ! -------------------------------------------------------------
  ! --- BACKTRACKING
  ! -------------------------------------------------------------
  SUBROUTINE BackTrack(ITERX,ITERX_BT,RHSL2_BT,AppStream,AppLake,AppGW,Matrix,lBackTrack)
    INTEGER,INTENT(IN)          :: ITERX
    INTEGER                     :: ITERX_BT
    REAL(8)                     :: RHSL2_BT
    TYPE(AppStreamType)         :: AppStream
    TYPE(AppLakeType)           :: AppLake
    TYPE(AppGWType)             :: AppGW
    TYPE(MatrixType),INTENT(IN) :: Matrix
    LOGICAL,INTENT(OUT)         :: lBackTrack
    
    !Local variables
    INTEGER,PARAMETER :: iMaxBTIter = 5
    REAL(8),PARAMETER :: rBTParam   = 0.75
    INTEGER           :: iCompRowStart,iCompRowEnd,iPrintIter
    REAL(8)           :: HDelta_BT(SIZE(Matrix%HDelta)),RHSL2,rFactor
    
    !Compute RHS L2
    RHSL2 = Matrix%GetRHSL2()
    
    !If we have been doing BT iterations and RHS L2 is increasing, quit BT
    IF (ITERX_BT .GT. 0) THEN
        IF (RHSL2 .GT. RHSL2_BT) THEN
            !!Print RHS_L2
            !WRITE (MessageArray(1),'(12X,I6,55X,G13.6)') ITERX_BT+1,RHSL2
            !CALL Model%Logger%LogMessage(MessageArray(1),f_iMessage,'',Destination=FILE)
            lBackTrack = .FALSE.
            ITERX_BT   = 0
            RETURN
        END IF
    END IF
    
    !Is L2 norm of RHS less than the previous iteration's?
    IF (RHSL2 .GT. 1.1d0*Matrix%RHSL2(ITERX-1)) THEN
        IF (ITERX_BT .LT. iMaxBTIter) THEN
            !Calculate backtracking HDelta
            rFactor   = (rBTParam-1d0) * rBTParam**ITERX_BT
            HDelta_BT =  rFactor* Matrix%HDelta
            
            !Update stream surface elevation
            CALL Matrix%GetCompRowIndices(f_iStrmComp,iCompRowStart,iCompRowEnd)
            CALL AppStream%UpdateHeads(HDelta_BT(iCompRowStart:iCompRowEnd))
            
            !Update lake elevation
            CALL Matrix%GetCompRowIndices(f_iLakeComp,iCompRowStart,iCompRowEnd)
            CALL AppLake%UpdateHeads(HDelta_BT(iCompRowStart:iCompRowEnd))
            
            !Update groundwater heads
            CALL Matrix%GetCompRowIndices(f_iGWComp,iCompRowStart,iCompRowEnd)
            CALL AppGW%UpdateHeads(HDelta_BT(iCompRowStart:iCompRowEnd))

            !Update backtracking flags
            lBackTrack = .TRUE.
            ITERX_BT   = ITERX_BT + 1
            iPrintIter = ITERX_BT
            RHSL2_BT   = RHSL2
            
        ELSE
            lBackTrack = .FALSE.
            ITERX_BT   = 0
            iPrintIter = iMaxBTIter + 1
        END IF
        
        !!Print RHS_L2
        !WRITE (MessageArray(1),'(12X,I6,55X,G13.6)') iPrintIter,RHSL2
        !CALL Model%Logger%LogMessage(MessageArray(1),f_iMessage,'',Destination=FILE)
    ELSE
        !!Print RHS_L2
        !IF (ITERX_BT .GT. 0) THEN
        !    WRITE (MessageArray(1),'(12X,I6,55X,G13.6)') ITERX_BT+1,RHSL2
        !    CALL Model%Logger%LogMessage(MessageArray(1),f_iMessage,'',Destination=FILE)
        !END IF
        lBackTrack = .FALSE.
        ITERX_BT   = 0
    END IF
    
  END SUBROUTINE BackTrack
    

  ! -------------------------------------------------------------
  ! --- CHECK CONVERGENCE OF NEWTON_RAPHSON ITERATION
  ! -------------------------------------------------------------
  SUBROUTINE Convergence(ITERX,Model,lEndIteration,iStat)
    INTEGER,INTENT(IN)  :: ITERX
    TYPE(ModelType)     :: Model
    LOGICAL,INTENT(OUT) :: lEndIteration
    INTEGER,INTENT(OUT) :: iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+11),PARAMETER :: ThisProcedure = ModName // 'Convergence'
    INTEGER                                :: NStrmNodes,NNodes,NLayers,NLakes,indxLayer,indxS,       &
                                              indxL,iCompRowStart,iCompRowEnd,NODEMAX,iNodeMax_Local, &
                                              iNodeMax_CompID,iNode,iLayer,iStrmNodeID,iLakeID
    REAL(8)                                :: DIFF_L2,DELTAT,Factor,DIFFMAX,rS
    CHARACTER(LEN=11)                      :: cNodeMax*15
    CHARACTER(:),ALLOCATABLE               :: cCompName

    ASSOCIATE (pConvergeData => Model%Convergence  , &
               pAppGrid      => Model%AppGrid      , &
               pStratigraphy => Model%Stratigraphy , &
               pAppStream    => Model%AppStream    , &
               pAppLake      => Model%AppLake      , &
               pAppGW        => Model%AppGW        , &
               pMatrix       => Model%Matrix       , &
               pTimeStep     => Model%TimeStep     )   
        !Initialize 
        iStat         = 0
        DELTAT        = pTimeStep%DeltaT
        NNodes        = pAppGrid%NNodes
        NLayers       = pStratigraphy%NLayers
        NStrmNodes    = pAppStream%GetNStrmNodes()
        NLakes        = pAppLake%GetNLakes()
        lEndIteration = .TRUE.
        
        !Compute L2-norm and find maximum difference in a single fused pass
        !Avoids separate MAXLOC + SUM array traversals and bad ifx MAXLOC codegen
        BLOCK
          INTEGER :: iConv, nConv
          REAL(8) :: valConv, absConv, sum_sq, max_abs
          nConv = SIZE(pMatrix%HDelta)
          sum_sq = 0.0D0
          max_abs = 0.0D0
          NODEMAX = 1
          DO iConv = 1, nConv
            valConv = pMatrix%HDelta(iConv)
            sum_sq = sum_sq + valConv * valConv
            absConv = ABS(valConv)
            IF (absConv > max_abs) THEN
              max_abs = absConv
              NODEMAX = iConv
            END IF
          END DO
          DIFF_L2 = SQRT(sum_sq)
        END BLOCK
        IF (DIFF_L2 .NE. 0D0) THEN
            DIFFMAX = pMatrix%HDelta(NODEMAX)
            CALL pMatrix%GlobalNode_To_LocalNode(NODEMAX,iNodeMax_CompID,iNodeMax_Local)
        ELSE
            NODEMAX         = 0
            DIFFMAX         = 0D0
            iNodeMax_CompID = 0
            iNodeMax_Local  = 0
        END IF
        
        !If convergence in the newton-raphson iteration is achieved, skip to the reporting
        IF (DIFF_L2 .LE. pConvergeData%Tolerance) THEN
            IF (DIFF_L2 .EQ. 0.0) GOTO 100
            IF (ITERX .GT. 1) THEN
                IF (pMatrix%RHSL2(ITERX)/pMatrix%RHSL2(1) .LT. pConvergeData%rVolumeTolerance) GOTO 100
            ELSE
                GOTO 100
            END IF
        END IF
        
        !Compute Cooley's damping factor based on his 1983 paper
        IF (ITERX .EQ. 1) THEN
            pConvergeData%rCooleyFactor = 1.0
        ELSE
            IF (pConvergeData%DIFFMAX_OLD .EQ. 0.0) THEN
                rS = 1.0
            ELSE
                rS = DIFFMAX / (pConvergeData%rCooleyFactor * pConvergeData%DIFFMAX_OLD)
            END IF
            IF (rS .LT. -1.0) THEN
                pConvergeData%rCooleyFactor = 0.5d0 / ABS(rS)
            ELSE
                pConvergeData%rCooleyFactor = (3d0 + rS) / (3d0 + ABS(rS))
            END IF
        END IF
        
        !Compute damping factor computed heuristically based on previous experience 
        Factor = 1.0
        IF (ITERX .EQ. 1) THEN
            pConvergeData%iCount_DampingFactor = 0
            
        ELSEIF (ITERX .GT. 160) THEN
            Factor = 0.03125D0
            
        ELSE IF (ITERX .GT. 30) THEN
            IF (DIFF_L2 .GT. 2.0*pConvergeData%DIFF_L2_OLD) THEN
                pConvergeData%iCount_DampingFactor = pConvergeData%iCount_DampingFactor + 1
            ELSE
                IF (pMatrix%RHSL2(ITERX) .LT. pMatrix%RHSL2(ITERX-1)) THEN
                    IF (pMatrix%RHSL2(ITERX-1) .LT. pMatrix%RHSL2(ITERX-2)) THEN
                        pConvergeData%iCount_DampingFactor = MAX(pConvergeData%iCount_DampingFactor-1 , 0)
                    END IF
                END IF
            END IF
            
            ! add damping for oscillation
            IF (pConvergeData%NODEMAX_OLD .EQ. NODEMAX) THEN
                IF (pConvergeData%DIFFMAX_OLD*DIFFMAX .LT. 0.0) THEN
                   IF (MAX(ABS(pConvergeData%DIFF_L2_OLD/DIFF_L2 ),ABS(DIFF_L2/pConvergeData%DIFF_L2_OLD )) .LT. 1.3) THEN
                       pConvergeData%iCount_DampingFactor = pConvergeData%iCount_DampingFactor + 1
                   END IF
                END IF
            END IF
                     
            Factor = MAX(0.5**(pConvergeData%iCount_DampingFactor/10) * 0.5  ,  9.765625D-4)       
        
        ELSE
            IF (DIFF_L2 .GT. 2.0d0*pConvergeData%DIFF_L2_OLD) THEN
                Factor = MIN(1.0 , MAX(pConvergeData%Tolerance/DIFF_L2 ,0.1))
                
            ELSEIF (pConvergeData%NODEMAX_OLD .EQ. NODEMAX) THEN
                IF (pConvergeData%DIFFMAX_OLD*DIFFMAX .LT. 0.0) THEN
                    IF (MAX(ABS(pConvergeData%DIFF_L2_OLD/DIFF_L2 ),ABS(DIFF_L2/pConvergeData%DIFF_L2_OLD )) .LT. 1.3) THEN
                        Factor = 0.5D0
                    END IF
                END IF  
            ELSEIF (pMatrix%RHSL2(ITERX) .GT. pMatrix%RHSL2(ITERX-1)) THEN    
                Factor = 1D0 / (1D0+1D-3*(pMatrix%RHSL2(ITERX)/MAX(pMatrix%RHSL2(1),pMatrix%RHSL2(ITERX-1))))
            END IF       
        END IF
        
        !Apply damping factor, if needed
        Factor = MIN(Factor , pConvergeData%rCooleyFactor)
        IF (Factor .LT. 1.0) pMatrix%HDelta = pMatrix%HDelta * Factor
        
        !Store convergence data
        pConvergeData%DIFF_L2_OLD = DIFF_L2
        pConvergeData%DIFFMAX_OLD = DIFFMAX
        pConvergeData%NODEMAX_OLD = NODEMAX
        
        !Update stream surface elevation
        CALL pMatrix%GetCompRowIndices(f_iStrmComp,iCompRowStart,iCompRowEnd)
        CALL pAppStream%UpdateHeads(pMatrix%HDelta(iCompRowStart:iCompRowEnd))
        
        !Update lake elevation
        CALL pMatrix%GetCompRowIndices(f_iLakeComp,iCompRowStart,iCompRowEnd)
        CALL pAppLake%UpdateHeads(pMatrix%HDelta(iCompRowStart:iCompRowEnd))
        
        !Update groundwater heads
        CALL pMatrix%GetCompRowIndices(f_iGWComp,iCompRowStart,iCompRowEnd)
        CALL pAppGW%UpdateHeads(pMatrix%HDelta(iCompRowStart:iCompRowEnd))
        
        !Check if desired convergence is achieved
        IF (ITERX .LT. pConvergeData%IterMax) THEN
            lEndIteration = .FALSE.
        ELSE
            CALL pMatrix%GlobalNode_To_LocalNode(NODEMAX,iNodeMax_CompID,iNodeMax_Local)
            CALL pMatrix%GetMaxHDeltaNode_CompID(NODEMAX,cCompName)
            MessageArray(1) = 'Desired convergence at '//TRIM(cCompName)//' node was not achieved.'
            SELECT CASE (iNodeMax_CompID)
                CASE (f_iStrmComp)
                    NODEMAX         = pAppStream%GetStrmNodeID(iNodeMax_Local)
                    MessageArray(2) = TRIM(cCompName)//' node = '//TRIM(IntTotext(NODEMAX))
                CASE (f_iLakeComp)
                    NODEMAX         = pAppLake%GetLakeID(iNodeMax_Local)
                    MessageArray(2) = TRIM(cCompName)//' node = '//TRIM(IntTotext(NODEMAX))
                CASE (f_iGWComp)
                    DO indxLayer=1,NLayers
                        indxS = (indxLayer-1)*NNodes + 1
                        indxL = indxLayer*NNodes
                        IF (iNodeMax_Local.GE.indxS  .AND.  iNodeMax_Local.LE.indxL) THEN
                            NODEMAX         = pAppGrid%AppNode(iNodeMax_Local-indxS+1)%ID
                            MessageArray(2) = TRIM(cCompName)//' node = '//TRIM(IntTotext(NODEMAX))//', Layer = '//TRIM(IntToText(indxLayer))
                            EXIT
                        END IF
                    END DO
            END SELECT
            WRITE (MessageArray(3),'(A,G10.3)') 'Difference = ',-DIFFMAX
                            CALL Model%Logger%SetLastMessage(MessageArray(1:3),f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        
        
100     CONTINUE
        
        
        cNodeMax = ''
        IF (iNodeMax_Local .EQ. 0) THEN
            cNodeMax = '0'
        ELSE
            SELECT CASE (iNodeMax_CompID)
                CASE (f_iStrmComp)
                    iStrmNodeID = pAppStream%GetStrmNodeID(iNodeMax_Local)
                    cNodeMax    = 'ST_' // TRIM(IntToText(iStrmNodeID))
                CASE (f_iLakeComp)
                    iLakeID = pAppLake%GetLakeID(iNodeMax_Local)
                    cNodeMax = 'LK_' // TRIM(IntToText(iLakeID))
                CASE (f_iGWComp)
                    CALL Discretization_GetNodeLayer(NNodes,iNodeMax_Local,iNode,iLayer)
                    cNodeMax = 'GW_' // TRIM(IntToText(pAppGrid%AppNode(iNode)%ID)) // '_(L' // TRIM(IntToText(iLayer)) // ')'
            END SELECT
        END IF
        
        WRITE (MessageArray(1),'(1X,I6,4X,G13.6,4X,G13.6,4X,A15,2X,G13.6)') ITERX,DIFF_L2,-DIFFMAX,cNodeMax,pMatrix%RHSL2(ITERX)/pMatrix%RHSL2(1)
        !WRITE (MessageArray(1),'(1X,I6,4X,G13.6,4X,G13.6,4X,A15)') ITERX,DIFF_L2,-DIFFMAX,cNodeMax
                    CALL Model%Logger%LogMessage(MessageArray(1),f_iMessage,'',Destination=f_iFILE)
    END ASSOCIATE
    
  END SUBROUTINE Convergence
    
    
  ! -------------------------------------------------------------
  ! --- CHECK IF FLOW SIMULATION IS DEFINED
  ! -------------------------------------------------------------
  PURE FUNCTION IsFlowSimulated(Model) RESULT(lDefined)    
    CLASS(ModelType),INTENT(IN) :: Model
    LOGICAL                     :: lDefined
    
    lDefined = Model%lFlow_Simulated
    
  END FUNCTION IsFlowSimulated
  
    
  ! -------------------------------------------------------------
  ! --- CHECK IF END OF SIMULATION
  ! -------------------------------------------------------------
  PURE FUNCTION IsEndOfSimulation(Model) RESULT(lEndOfSimulation)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    LOGICAL                     :: lEndOfSimulation
    
    lEndOfSimulation = Model%lEndOfSimulation
    
  END FUNCTION IsEndOfSimulation
    
    
  ! -------------------------------------------------------------
  ! --- ADVANCE MODEL STATE IN TIME
  ! -------------------------------------------------------------
  SUBROUTINE AdvanceState(Model)
    CLASS(ModelType),TARGET :: Model
 
    !If flow is not simulated, return
    IF (.NOT. Model%lFlow_Simulated) RETURN
    
    CALL Model%AppGW%AdvanceState(Model%Stratigraphy)
    CALL Model%RootZone%AdvanceState()
    CALL Model%AppStream%AdvanceState()
    CALL Model%AppLake%AdvanceState()
    CALL Model%AppSWShed%AdvanceState()
    CALL Model%AppUnsatZone%AdvanceState()

  END SUBROUTINE AdvanceState

  
  ! -------------------------------------------------------------
  ! --- DELETE MODEL INQUIRY DATA FILE
  ! -------------------------------------------------------------
  SUBROUTINE DeleteModelInquiryDataFile(cSIMWorkingDirectory)
    CHARACTER(LEN=*),INTENT(IN) :: cSIMWorkingDirectory
    
    !Local variables
    TYPE(Model_ForInquiry_Type) :: DummyModel
    
    CALL DummyModel%DeleteDataFile(cSIMWorkingDirectory)
    
  END SUBROUTINE DeleteModelInquiryDataFile    
    
    
  ! -------------------------------------------------------------
  ! --- CEHCK IF A NODE IS BOUNDARY NODE
  ! -------------------------------------------------------------
  PURE FUNCTION IsBoundaryNode(Model,iNode) RESULT(lBoundaryNode)
    CLASS(ModelType),TARGET,INTENT(IN) :: Model
    INTEGER,INTENT(IN)          :: iNode  !This is the index of the node, not the ID
    LOGICAL                     :: lBoundaryNode
    
    lBoundaryNode = Model%AppGrid%IsBoundaryNode(iNode)

  END FUNCTION IsBoundaryNode
  
  
  ! -------------------------------------------------------------
  ! --- REMOVE ALL GW BOUNDARY CONDITIONS AT A NODE, LAYER
  ! -------------------------------------------------------------
  SUBROUTINE RemoveGWBC(Model,iNodes,iLayers,lUpdateGWZBudget,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(IN)  :: iNodes(:),iLayers(:)
    LOGICAL,INTENT(IN)  :: lUpdateGWZBudget
    INTEGER,INTENT(OUT) :: iStat
    
    !Local variables
    CHARACTER(:),ALLOCATABLE :: cOutFileName
    LOGICAL                  :: lDeepPerc_Defined
    
    CALL Model%AppGW%RemoveBC(iNodes,iLayers,iStat) 
    IF (iStat .EQ. -1) RETURN
    
    !Update GWZBudget if necessary
    IF (lUpdateGWZBudget) THEN
        IF (Model%GWZBudget%IsOutFileDefined()) THEN
            CALL Model%GWZBudget%GetOutFileName(cOutFileName)
            lDeepPerc_Defined = Model%lRootZone_Defined .OR. Model%lAppUnsatZone_Defined
            CALL Model%GWZBudget%Kill()
            CALL Model%GWZBudget%New(DefaultLogger                        , &
                                     .FALSE.                             , &
                                     cOutFileName                        , &
                                     Model%AppGrid                       , &
                                     Model%Stratigraphy                  , &
                                     Model%AppGW                         , &
                                     Model%AppStream                     , &
                                     Model%AppLake                       , &
                                     Model%AppSWShed                     , &
                                     Model%StrmGWConnector               , &
                                     Model%TimeStep                      , &
                                     Model%NTIME                         , &
                                     lDeepPerc_Defined                   , &
                                     Model%lRootZone_Defined             , &
                                     Model%lTransport_Defined , &
                                     iStat                               )
        END IF
    END IF
  END SUBROUTINE RemoveGWBC
  
  
  ! -------------------------------------------------------------
  ! --- ADD STREAM BYPASS
  ! -------------------------------------------------------------
  SUBROUTINE AddBypass(Model,ID,iNode_Exp,iColBypass,cName,rFracRecvLoss,rFracNonRecvLoss,iNRechargeElems,iRechargeElems,rRechargeFractions,iDestType,iDest,iStat)
    CLASS(ModelType),TARGET     :: Model
    INTEGER,INTENT(IN)          :: ID,iNode_Exp,iColBypass,iNRechargeElems,iRechargeElems(iNRechargeElems),iDestType,iDest
    CHARACTER(LEN=*),INTENT(IN) :: cName
    REAL(8),INTENT(IN)          :: rFracRecvLoss,rFracNonRecvLoss,rRechargeFractions(iNRechargeElems)
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(:),ALLOCATABLE :: cOutFileName
    LOGICAL                  :: lDeepPerc_Defined

    !Add the bypass
    CALL Model%AppStream%AddBypass(ID,iNode_Exp,iColBypass,cName,rFracRecvLoss,rFracNonRecvLoss,iNRechargeElems,iRechargeElems,rRechargeFractions,iDestType,iDest,Model%StrmLakeConnector,iStat)
    IF (iStat .EQ. -1) RETURN
    
    !Update GWZBudget if necessary
    IF (Model%GWZBudget%IsOutFileDefined()) THEN
        CALL Model%GWZBudget%GetOutFileName(cOutFileName)
        lDeepPerc_Defined = Model%lRootZone_Defined .OR. Model%lAppUnsatZone_Defined
        CALL Model%GWZBudget%Kill()
        CALL Model%GWZBudget%New(DefaultLogger                        , &
                                 .FALSE.                             , &
                                 cOutFileName                        , &
                                 Model%AppGrid                       , &
                                 Model%Stratigraphy                  , &
                                 Model%AppGW                         , &
                                 Model%AppStream                     , &
                                 Model%AppLake                       , &
                                 Model%AppSWShed                     , &
                                 Model%StrmGWConnector               , &
                                 Model%TimeStep                      , &
                                 Model%NTIME                         , &
                                 lDeepPerc_Defined                   , &
                                 Model%lRootZone_Defined             , &
                                 Model%lTransport_Defined , &
                                 iStat                               )
    END IF

  END SUBROUTINE AddBypass


  ! -------------------------------------------------------------
  ! --- TURN SUPPLY ADJUSTMENT ON/OFF
  ! -------------------------------------------------------------
  SUBROUTINE TurnSupplyAdjustOnOff(Model,lDivAdjustOn,lPumpAdjustOn,iStat)
    CLASS(ModelType),TARGET :: Model
    LOGICAL,INTENT(IN)  :: lDivAdjustOn,lPumpAdjustOn
    INTEGER,INTENT(OUT) :: iStat
    
    !Local variables
    INTEGER :: iAdjust
    
    !Diversions
    Model%lDiversionAdjusted = lDivAdjustOn
    IF (lDivAdjustOn) THEN
                    CALL Model%Logger%LogMessage(f_cLineFeed//'ADJUSTMENT OF DIVERSIONS IS TURNED ON!',f_iMessage,'',f_iFILE)
    ELSE
                    CALL Model%Logger%LogMessage(f_cLineFeed//'ADJUSTMENT OF DIVERSIONS IS TURNED OFF!',f_iMessage,'',f_iFILE)
    END IF
    
    !Pumping
    Model%lPumpingAdjusted = lPumpAdjustOn
    IF (lPumpAdjustOn) THEN
                    CALL Model%Logger%LogMessage(f_cLineFeed//'ADJUSTMENT OF PUMPING IS TURNED ON!',f_iMessage,'',f_iFILE)
    ELSE
                    CALL Model%Logger%LogMessage(f_cLineFeed//'ADJUSTMENT OF PUMPING IS TURNED OFF!',f_iMessage,'',f_iFILE)
    END IF
    
    !Also update SupplyAdjust object
    IF (lDivAdjustOn) THEN
        IF (lPumpAdjustOn) THEN
            iAdjust = f_iAdjustPumpDiver
        ELSE
            iAdjust = f_iAdjustDiver
        END IF
    ELSE
        IF (lPumpAdjustOn) THEN
            iAdjust = f_iAdjustPump
        ELSE
            iAdjust = f_iAdjustNone
        END IF
    END IF
    
    !Keep holding diversions (KOPTDV 110 or 111) while pumping is adjusted
    IF (lPumpAdjustOn  .AND.  Model%SupplyAdjust%IsHoldRequested()) iAdjust = iAdjust + f_iAdjustHoldDiver
    CALL Model%SupplyAdjust%SetAdjustFlag(iAdjust,iStat)
    
  END SUBROUTINE TurnSupplyAdjustOnOff
    
    
  ! -------------------------------------------------------------
  ! --- RESTORE PUMPING TO READ VALUES
  ! -------------------------------------------------------------
  SUBROUTINE RestorePumpingToReadValues(Model,iStat)
    CLASS(ModelType),TARGET :: Model
    INTEGER,INTENT(OUT) :: iStat
    
    iStat = 0
    
    CALL Model%AppGW%RestorePumpingToReadValues(Model%AppGrid,Model%Stratigraphy)
    
  END SUBROUTINE RestorePumpingToReadValues
    
    
  ! -------------------------------------------------------------
  ! --- COMPUTE FUTURE WATER DEMANDS UNTIL A FUTURE DATE
  ! --- NOTE: This must be called after ReadTSData procedure
  ! ---       for consistent operation because the TS files  
  ! ---       are rewound back to where they were after  
  ! ---       ReadTSData method was called. 
  ! -------------------------------------------------------------
  SUBROUTINE ComputeFutureWaterDemands(Model,cEndComputeDate,iStat)
    CLASS(ModelType),TARGET     :: Model
    CHARACTER(LEN=*),INTENT(IN) :: cEndComputeDate
    INTEGER,INTENT(OUT)         :: iStat
    
    !Compute
    IF (Model%lIsForInquiry) THEN
        iStat = 0
    ELSE
        CALL Model%RootZone%ComputeFutureWaterDemands(Model%AppGrid,Model%TimeStep,Model%PrecipData,Model%ETData,cEndComputeDate,iStat)
    END IF
    
  END SUBROUTINE ComputeFutureWaterDemands
    
    
  ! -------------------------------------------------------------
  ! --- CHECK ENGINE VERSION NUMBER STORED IN PreProcessor BIN FILE AND THE SIMULATION
  ! -------------------------------------------------------------
  FUNCTION CheckEngineVersion(Logger,PPBinFile) RESULT(iStat)
    TYPE(MessageLoggerType),TARGET,INTENT(INOUT) :: Logger
    TYPE(GenericFileType) :: PPBinFile
    INTEGER               :: iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+18) :: ThisProcedure = ModName // 'CheckEngineVersion'
    INTEGER                      :: iLen
    CHARACTER(:),ALLOCATABLE     :: cVersionRead,cVersionCurrent

    !Initialize
    iStat = 0

    !Compare versions
    CALL PPBinFile%ReadData(iLen,iStat)  ;  IF (iStat .EQ. -1) RETURN
    ALLOCATE (CHARACTER(LEN=iLen) :: cVersionRead)
    CALL PPBinFile%ReadData(cVersionRead,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL GetVersion(cVersionCurrent)
    IF (cVersionCurrent .NE. cVersionRead) THEN
        MessageArray(1) = 'Engine version numbers from Preprocessor and Simulation (or IWFM DLL) do not match!'
        MessageArray(2) = 'Make sure that Preprocessor and Simulation executables (or IWFM DLL) are from the same'
        MessageArray(3) = 'IWFM engine distribution to avoid any errors in reading the Preprocessor binary file.'
        CALL Logger%SetLastMessage(MessageArray(1:3),f_iFatal,ThisProcedure)
        iStat = -1
    END IF

  END FUNCTION CheckEngineVersion
    
    
  ! -------------------------------------------------------------
  ! --- RHS VECTOR CALCULATOR
  ! -------------------------------------------------------------
  SUBROUTINE RHSFunction(Model,rHeads,rRHS,iStat)
    CLASS(ModelType),TARGET,INTENT(INOUT) :: Model
    REAL(8),INTENT(IN)             :: rHeads(:)
    REAL(8),INTENT(OUT)            :: rRHS(:)
    INTEGER,INTENT(OUT)            :: iStat 
    
    !Local variables
    INTEGER :: iCompRowStart_Strm,iCompRowEnd_Strm,iCompRowStart_Lake,iCompRowEnd_Lake,iCompRowStart_GW,iCompRowEnd_GW, &
               iNStrmNodes,iNLakes,iWSAStrmNodes(Model%WSA%GetNWSA())
    REAL(8) :: rWSAStrmFlows(Model%WSA%GetNWSA()),rStrmWSAs(Model%AppStream%GetNStrmNodes()),                   &
               rElemPerc(Model%AppGrid%NElements),rStrmHeads(Model%AppStream%GetNStrmNodes()),                  &
               rLakeHeads(Model%AppLake%GetNLakes()),rGWHeads(Model%AppGrid%NNodes,Model%Stratigraphy%NLayers), &
               rGWReturnFlowIntoStrmNodes(Model%AppStream%GetNStrmNodes()),                                     &
               rGWReturnFlowIntoLakes(Model%AppLake%GetNLakes()) 
    
    !Initialize
    iNStrmNodes = Model%AppStream%GetNStrmNodes()
    iNLakes     = Model%AppLake%GetNLakes()
    
    !Retrieve heads to restore them back later
    CALL Model%AppStream%GetHeads(rStrmHeads)
    rLakeHeads = Model%AppLake%GetElevs(iNLakes)
    CALL Model%AppGW%GetHeads_All(.FALSE.,rGWHeads)
    
    !Function call counter
    Model%iNRHSFunctionCalls = Model%iNRHSFunctionCalls + 1
    
    !Zero out RHS
    CALL Model%Matrix%ResetRHSToZero()
    
    !Set stream heads
    IF (Model%AppStream%IsDefined()) THEN
        CALL Model%Matrix%GetCompRowIndices(f_iStrmComp,iCompRowStart_Strm,iCompRowEnd_Strm)
        CALL Model%AppStream%SetHeads(rHeads(iCompRowStart_Strm:iCompRowEnd_Strm))
    END IF
    
    !Set lake elevations
    IF (Model%AppLake%IsDefined()) THEN
        CALL Model%Matrix%GetCompRowIndices(f_iLakeComp,iCompRowStart_Lake,iCompRowEnd_Lake)
!        CALL Model%AppLake%SetHeads(rHeads(iCompRowStart_Lake:iCompRowEnd_Lake))
    END IF
    
    !Set gw heads
    CALL Model%Matrix%GetCompRowIndices(f_iGWComp,iCompRowStart_GW,iCompRowEnd_GW)
    CALL Model%AppGW%SetHeads(rHeads(iCompRowStart_GW:iCompRowEnd_GW))
    
! ***** GET GW HEAD VALUES TO BE USED IN DIFFERENT COMPONENTS
    CALL Model%AppGW%GetHeads_All(lPrevious=.FALSE. , Heads=Model%GWHeads)

! ***** GET GW RETURN FLOWS INTO STREAM NODES AND LAKES
    CALL Model%AppGW%GetGWReturnFlowsIntoStrmNodesAndLakes(rGWReturnFlowIntoStrmNodes,rGWReturnFlowIntoLakes)

! ***** UPDATE MATRIX RHS FOR SMALL WATERSHEDS
    CALL Model%AppSWShed%UpdateRHS(Model%AppGrid%NNodes , Model%Matrix)
      
! ***** SIMULATE STREAMS AND UPDATE RHS ACCORDINGLY
    CALL Model%RootZone%GetFlowsToStreams(Model%AppGrid , Model%QROFF , Model%QRTRN , Model%QRPONDDRAIN , Model%QRVET)
    CALL Model%AppGW%GetTileDrainFlowsToStreams(Model%QTDRAIN)
    IF (Model%WSA%IsHistoricalRun()) THEN
        CALL Model%WSA%GetStrmNodes(iWSAStrmNodes)
        CALL Model%WSA%GetSpecifiedStrmFlows(rWSAStrmFlows)
        CALL Model%AppStream%ComputeRHS(Model%GWHeads,rGWReturnFlowIntoStrmNodes,Model%QROFF,Model%QRTRN,Model%QRPONDDRAIN,Model%QTRIB,Model%QTDRAIN,Model%QRVET,Model%ETData,Model%QRVETFRAC,Model%StrmGWConnector,Model%StrmLakeConnector,Model%Matrix,iStrmFlowNodes=iWSAStrmNodes,rStrmFlows=rWSAStrmFlows)
    ELSE
        CALL Model%WSA%GetWSAs_AtAllNodes(rStrmWSAs)
        CALL Model%AppStream%ComputeRHS(Model%GWHeads,rGWReturnFlowIntoStrmNodes,Model%QROFF,Model%QRTRN,Model%QRPONDDRAIN,Model%QTRIB,Model%QTDRAIN,Model%QRVET,Model%ETData,Model%QRVETFRAC,Model%StrmGWConnector,Model%StrmLakeConnector,Model%Matrix,rWSA=rStrmWSAs)
    END IF
                     
    IF (Model%lRootZone_Defined) THEN      
! ***** COMPUTE THE ACTUAL WATER SUPPLY TO AGRICULTURAL AND URBAN LANDS
        CALL Supply(Model%AppGrid,Model%AppGW,Model%AppStream,Model%DiverDestinationConnector,Model%WellDestinationConnector,Model%ElemPumpDestinationConnector,Model%RootZone,Model%Logger)

! ***** SIMULATE ROOT ZONE AND LAND SURFACE FLOW PROCESSES
        CALL Model%RootZone%SetActualRiparianET_AtStrmNodes(Model%QRVETFRAC)
        CALL Model%RootZone%Simulate(Model%AppGrid,Model%TimeStep,Model%ETData,iStat)
        IF (iStat .EQ. -1) RETURN
    END IF
            
! ***** SIMULATE UNSATURATED ZONE AND COMPUTE NET DEEP PERC
    CALL Model%RootZone%GetElementPerc(Model%AppGrid%AppElement%Subregion,rElemPerc)
    IF (Model%lAppUnsatZone_Defined) THEN
        CALL Model%AppUnsatZone%Simulate(rElemPerc,Model%DepthToGW,Model%AppGrid,iStat)
        IF (iStat .EQ. -1) RETURN
        Model%QDEEPPERC = Model%AppUnsatZone%GetDeepPerc(Model%AppGrid%NElements)
    ELSE
        IF (Model%lRootZone_Defined) Model%QDEEPPERC = rElemPerc
    END IF

! ***** SIMULATE APPLICATION LAKES AND UPDATE MATRIX COEFF AND RHS ACCORDINGLY
    CALL Model%RootZone%GetFlowsToLakes(Model%AppGrid,Model%LakeRunoff,Model%LakeReturnFlow,Model%LakePondDrain)
    !CALL Model%LakeGWConnector%Simulate(Model%AppLake%GetElevs(NLakes)  , &
    !                                    Model%GWHeads                   , &
    !                                    Model%Stratigraphy%GSElev       , &
    !                                    Model%Matrix                    )
    !CALL Model%AppLake%Simulate(Model%Stratigraphy%GSElev  , &
    !                            Model%GWHeads              , &
    !                            Model%LakeRunoff           , &
    !                            Model%LakeReturnFlow       , &
    !                            Model%LakePondDrain        , &
    !                            Model%LakeGWConnector      , &
    !                            Model%StrmLakeConnector    , &
    !                            Model%Matrix               )
    
! ***** CONTRIBUTION OF AQUIFER TO RHS VECTOR
    !Element level recoverable losses
    IF (iNStrmNodes .GT. 0) Model%QERELS = Model%AppStream%GetElemRecvLosses(Model%AppGrid%NElements,f_iAllRecvLoss)
    !Element level gw inflow into root zone
    IF (Model%lRootZone_Defined) Model%GWToRZFlows = Model%RootZone%GetElementGWInflows(Model%AppGrid%NElements)
    !Element level net source to top active aquifer layer
    Model%NetElemSource = Model%QERELS + Model%QDEEPPERC - Model%GWToRZFlows
    CALL Model%AppGW%ComputeRHS(Model%AppGrid       , &
                                Model%Stratigraphy  , &
                                Model%NetElemSource , &
                                Model%Matrix        )
    
! ***** CALCULATE WSAs
    CALL Model%WSA%Calculate(Model%QROFF           , &
                             Model%QRTRN           , &
                             Model%QRPONDDRAIN     , &
                             Model%QTRIB           , &
                             Model%QERELS          , &
                             Model%QDEEPPERC       , &
                             Model%TimeStep        , &
                             Model%AppGrid         , &
                             Model%RootZone        , &
                             Model%AppStream       , &
                             Model%AppGW           , &
                             Model%StrmGWConnector , &
                             iStat                 )
    IF (iStat .NE. 0) RETURN

    !Retrieve RHS
    CALL Model%Matrix%GetRHSVector(rRHS)
    
    !Restore process heads back to what they were
    IF (Model%AppStream%IsDefined()) CALL Model%AppStream%SetHeads(rStrmHeads)
    IF (Model%AppLake%IsDefined()) THEN
!        CALL Model%AppLake%SetHeads(rLakeHeads)
    END IF
    CALL Model%AppGW%SetHeads(PACK(rGWHeads,MASK=.TRUE.))
    
  END SUBROUTINE RHSFunction

    
  ! -------------------------------------------------------------
  ! --- COMPILE HYDROLOGIC PROCESS HEADS INTO ONE ARRAY
  ! -------------------------------------------------------------
  SUBROUTINE CompileHeadsInto1DArray(iNNodes,iNLayers,lHeadsAtBeginningOfTimeStep,AppStream,AppLake,AppGW,Matrix,rHeads)
    INTEGER,INTENT(IN)             :: iNNodes,iNLayers
    LOGICAL,INTENT(IN)             :: lHeadsAtBeginningOfTimeStep
    TYPE(AppStreamType),INTENT(IN) :: AppStream
    TYPE(AppLakeType),INTENT(IN)   :: AppLake
    TYPE(AppGWType),INTENT(IN)     :: AppGW
    TYPE(MatrixType),INTENT(IN)    :: Matrix
    REAL(8),INTENT(OUT)            :: rHeads(:)
    
    !Local variables
    INTEGER :: iCompRowStart,iCompRowEnd
    REAL(8) :: rGWHeads(iNNodes,iNLayers)
    
    !Streams
    IF (AppStream%IsDefined()) THEN
        CALL Matrix%GetCompRowIndices(f_iStrmComp,iCompRowStart,iCompRowEnd)
        CALL AppStream%GetHeads(rHeads(iCompRowStart:iCompRowEnd))
    END IF
    
    !Lakes
    IF (AppLake%IsDefined()) THEN
        CALL Matrix%GetCompRowIndices(f_iLakeComp,iCompRowStart,iCompRowEnd)
        rHeads(iCompRowStart:iCompRowEnd) = AppLake%GetElevs(iCompRowEnd-iCompRowStart+1)
    END IF
    
    !GW
    CALL Matrix%GetCompRowIndices(f_iGWComp,iCompRowStart,iCompRowEnd)
    CALL AppGW%GetHeads_All(lPrevious=lHeadsAtBeginningOfTimeStep,Heads=rGWHeads)
    rHeads(iCompRowStart:iCompRowEnd) = PACK(rGWHeads,.TRUE.)
    
  END SUBROUTINE CompileHeadsInto1DArray
    
  SUBROUTINE FEInterpolate(Model,rX,rY,iElemIndex,iNodes,rCoeff)
    CLASS(ModelType),TARGET         :: Model
    REAL(8),INTENT(IN)              :: rX,rY
    INTEGER,INTENT(OUT)             :: iElemIndex
    INTEGER,ALLOCATABLE,INTENT(OUT) :: iNodes(:)
    REAL(8),ALLOCATABLE,INTENT(OUT) :: rCoeff(:)
    
    CALL Model%AppGrid%FEInterpolate(rX,rY,iElemIndex,iNodes,rCoeff)
    
  END SUBROUTINE FEInterpolate

END MODULE