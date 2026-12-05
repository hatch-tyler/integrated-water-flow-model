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
MODULE Package_AppStream
  USE IWFM_Kernel_Version         , ONLY: ReadVersion                                      , &
                                          IWFMKernelVersion
  USE MessageLogger               , ONLY: MessageArray                                     , &
                                          MessageLoggerType                                , &
                                          DefaultLogger                                    , &
                                          f_iFatal                                         , &
                                          f_iInfo                                          , &
                                          f_iWarn                                          , &
                                          f_lLogPerfMarkers
  USE GeneralUtilities            , ONLY: IntToText                                        , &
                                          FindSubStringInString                            , &
                                          StripTextUntilCharacter 
  USE TimeSeriesUtilities         , ONLY: TimeStepType                                     , &
                                          NPeriods                                         , &
                                          IncrementTimeStamp                               , & 
                                          CTimeStep_To_RTimeStep                           , &
                                          GetJulianDatesBetweenTimeStampsWithTimeIncrement , &
                                          f_iTimeStampLength 
  USE IOInterface                 , ONLY: GenericFileType                                  , &
                                          DoesFileExist                                    , &
                                          f_iUNKNOWN
  USE Package_Discretization      , ONLY: StratigraphyType                                 , &
                                          AppGridType
  USE Package_PrecipitationET     , ONLY: ETType
  USE Package_Misc                , ONLY: FlowDestinationType                              , &
                                          f_iDataUnitType_Length                           , &
                                          f_iDataUnitType_Volume                           
  USE Package_ComponentConnectors , ONLY: StrmLakeConnectorType                            , &
                                          StrmGWConnectorType                              , &
                                          SupplyType                                       , &
                                          SupplyToDestinationType                          , &
                                          SupplyDestinationConnectorType                   , &
                                          Supply_GetDestination                            
  USE StrmHydrograph              , ONLY: iHydFlow  , &
                                          iHydBoth
  USE Class_BaseAppStream         , ONLY: BaseAppStreamType                                , &
                                          RoutingOrderedReachIndex_To_IDOrderedReachIndex  , &
                                          f_iBudgetType_StrmNode                           , &
                                          f_iBudgetType_StrmReach                          , &
                                          f_iBudgetType_DiverDetail
  USE Class_AppStream_v40         , ONLY: AppStream_v40_Type
  USE Class_AppStream_v41         , ONLY: AppStream_v41_Type
  USE Class_AppStream_v42         , ONLY: AppStream_v42_Type
  USE Class_AppStream_v42_WSA     , ONLY: AppStream_v42_WSA_Type
  USE Class_AppStream_v421        , ONLY: AppStream_v421_Type
  USE Class_AppStream_v50         , ONLY: AppStream_v50_Type
  USE Class_AppDiverBypass        , ONLY: f_iDiverRecvLoss                                 , &
                                          f_iBypassRecvLoss                                , &
                                          f_iAllRecvLoss
  USE Class_Diversion             , ONLY: DiversionType                                    , &
                                          DeliveryType
  USE Class_StrmNodeBudget        , ONLY: StrmNodeBudgetType
  USE Package_Matrix              , ONLY: MatrixType                                       , &
                                          ConnectivityListType
  USE Package_Budget              , ONLY: BudgetType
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
  PUBLIC :: AppStreamType                                    , &
            StrmNodeBudgetType                               , &
            RoutingOrderedReachIndex_To_IDOrderedReachIndex  , &
            f_iDiverRecvLoss                                 , &
            f_iBypassRecvLoss                                , &
            f_iAllRecvLoss                                   , &
            f_iBudgetType_StrmNode                           , &
            f_iBudgetType_StrmReach                          , &
            f_iBudgetType_DiverDetail
  
  
  ! -------------------------------------------------------------
  ! --- STREAM COMPONENT FACADE DATA TYPE
  ! -------------------------------------------------------------
  TYPE AppStreamType
      PRIVATE
      TYPE(MessageLoggerType),POINTER      :: Logger => NULL()
      INTEGER                              :: iComponentVersion = 0
      LOGICAL                              :: lDefined          = .FALSE.
      CLASS(BaseAppStreamType),ALLOCATABLE :: Me
  CONTAINS
      PROCEDURE,PASS   :: SetStaticComponent
      PROCEDURE,PASS   :: SetStaticComponentFromBinFile
      PROCEDURE,PASS   :: SetDynamicComponent
      PROCEDURE,PASS   :: SetAllComponents
      PROCEDURE,PASS   :: SetAllComponentsWithoutBinFile           
      PROCEDURE,PASS   :: Kill                            
      PROCEDURE,PASS   :: GetHydrograph_GivenAppStream
      PROCEDURE,NOPASS :: GetHydrograph_GivenFile
      PROCEDURE,PASS   :: GetBudget_List
      PROCEDURE,PASS   :: GetBudget_NColumns
      PROCEDURE,PASS   :: GetBudget_ColumnTitles
      PROCEDURE,PASS   :: GetBudget_MonthlyFlows_GivenAppStream
      PROCEDURE,NOPASS :: GetBudget_MonthlyFlows_GivenFile
      PROCEDURE,PASS   :: GetBudget_TSData
      PROCEDURE,PASS   :: GetStrmNodeIDs                   
      PROCEDURE,PASS   :: GetStrmNodeID                    
      PROCEDURE,PASS   :: GetStrmNodeIndex
      PROCEDURE,PASS   :: GetReaches_ForStrmNodes
      PROCEDURE,PASS   :: GetNames                         
      PROCEDURE,PASS   :: GetHydrographTypeList
      PROCEDURE,PASS   :: GetNHydrographs 
      PROCEDURE,PASS   :: GetHydrographIDs                 
      PROCEDURE,PASS   :: GetHydrographCoordinates   
      PROCEDURE,PASS   :: GetNStrmNodes_WithBudget
      PROCEDURE,PASS   :: GetStrmNodeIDs_WithBudget
      PROCEDURE,PASS   :: GetNStrmNodes                                    
      PROCEDURE,PASS   :: GetNReaches                                        
      PROCEDURE,PASS   :: GetNDiver                         
      PROCEDURE,PASS   :: GetDiversionIDs
      PROCEDURE,PASS   :: GetDeliveryAtDiversion
      PROCEDURE,PASS   :: GetDiversionsForDeliveries
      PROCEDURE,PASS   :: GetRequiredDiversions_AtSomeDiversions
      PROCEDURE,PASS   :: GetDiversionDataValues
      PROCEDURE,PASS   :: GetActualDiversions_AtSomeDiversions
      PROCEDURE,PASS   :: GetActualDiversions_AtSomeNodes
      PROCEDURE,PASS   :: GetDiversionsExportNodes
      PROCEDURE,PASS   :: GetDiversionPurpose
      PROCEDURE,PASS   :: GetDiversionDestination
      PROCEDURE,PASS   :: GetDiversionRechargeZone
      PROCEDURE,PASS   :: GetNBypass                       
      PROCEDURE,PASS   :: GetBypassDiverOriginDestData
      PROCEDURE,PASS   :: GetBypassIDs
      PROCEDURE,PASS   :: GetBypassReceived_FromABypass
      PROCEDURE,PASS   :: GetNetBypassInflows
      PROCEDURE,PASS   :: GetStrmBypassInflows
      PROCEDURE,PASS   :: GetBypassOutflows
      PROCEDURE,PASS   :: GetBypassRecoverableLossFactor
      PROCEDURE,PASS   :: GetBypassNonRecoverableLossFactor
      PROCEDURE,PASS   :: GetReachIDs  
      PROCEDURE,PASS   :: GetReachNNodes
      PROCEDURE,PASS   :: GetReachIndex
      PROCEDURE,PASS   :: GetUpstrmNodeFlags
      PROCEDURE,PASS   :: GetNUpstrmNodes
      PROCEDURE,PASS   :: GetUpstrmNodes
      PROCEDURE,PASS   :: GetStrmConnectivity              
      PROCEDURE,PASS   :: GetReachUpstrmNode                        
      PROCEDURE,PASS   :: GetReachDownstrmNode 
      PROCEDURE,PASS   :: GetNReaches_InUpstrmNetwork
      PROCEDURE,PASS   :: GetReaches_InUpstrmNetwork
      PROCEDURE,PASS   :: GetReachNUpstrmReaches
      PROCEDURE,PASS   :: GetReachUpstrmReaches
      PROCEDURE,PASS   :: GetReachStrmNodes
      PROCEDURE,PASS   :: GetReachOutflowDestType           
      PROCEDURE,PASS   :: GetReachOutflowDest                       
      PROCEDURE,PASS   :: GetStageFlowRatingTable           
      PROCEDURE,PASS   :: GetSupply                                           
      PROCEDURE,PASS   :: GetSupplySpecs                                       
      PROCEDURE,PASS   :: GetSupplyAdjustData                        
      PROCEDURE,PASS   :: GetElemRecvLosses                            
      PROCEDURE,PASS   :: GetElemsWithRecvLoss                      
      PROCEDURE,PASS   :: GetMaxDiversionRank                        
      PROCEDURE,PASS   :: GetiColAdjust                     
      PROCEDURE,PASS   :: GetInflow_AtANode
      PROCEDURE,PASS   :: GetInflows_AtSomeNodes
      PROCEDURE,PASS   :: GetInflows_AtSomeInflows
      PROCEDURE,PASS   :: GetNInflows
      PROCEDURE,PASS   :: GetInflowNodes
      PROCEDURE,PASS   :: GetInflowIDs
      PROCEDURE,PASS   :: GetBypassReachIDs
      PROCEDURE,PASS   :: SetInquiryDataFromFile
      PROCEDURE,PASS   :: GetFlow                                               
      PROCEDURE,PASS   :: GetFlows                                              
      PROCEDURE,PASS   :: GetHeads                          
      PROCEDURE,PASS   :: GetStages                        
      PROCEDURE,PASS   :: GetHead_AtOneNode 
      PROCEDURE,PASS   :: GetStrmGWFlow_GivenStrmFlow
      PROCEDURE,PASS   :: GetBottomElevations                        
      PROCEDURE,PASS   :: GetSubregionalRecvLosses              
      PROCEDURE,PASS   :: GetStrmConnectivityInGWNodes      
      PROCEDURE,PASS   :: GetNRatingTablePoints
      PROCEDURE,PASS   :: GetWSAs_AtSomeNodes
      PROCEDURE,PASS   :: GetStrmEvap
      PROCEDURE,PASS   :: IsDefined                        
      PROCEDURE,PASS   :: IsRouted                         
      PROCEDURE,PASS   :: IsDiversionsDefined              
      PROCEDURE,PASS   :: IsDiversionToModelDomain         
      PROCEDURE,PASS   :: IsUpstreamNode                   
      PROCEDURE,PASS   :: ReadTSData                                         
      PROCEDURE,PASS   :: ReadRestartData                                     
      PROCEDURE,PASS   :: PrintResults                      
      Procedure,PASS   :: PrintRestartData                 
      PROCEDURE,PASS   :: WritePreprocessedData                    
      PROCEDURE,PASS   :: WriteDataToTextFile                        
      PROCEDURE,PASS   :: ResetIrigFracs                                  
      PROCEDURE,PASS   :: SetHeads
      PROCEDURE,PASS   :: SetIrigFracsRead                              
      PROCEDURE,PASS   :: SetSupplySpecs
      PROCEDURE,PASS   :: GetDiversionRequirements
      PROCEDURE,PASS   :: RestoreDiversionRequirements
      PROCEDURE,PASS   :: SetStreamFlow                                
      PROCEDURE,PASS   :: SetStreamInflow                 
      PROCEDURE,PASS   :: SetBypassFlows_AtABypass
      PROCEDURE,PASS   :: SetDiversionRead
      PROCEDURE,PASS   :: UpdateHeads                                        
      PROCEDURE,PASS   :: ConvertTimeUnit                  
      PROCEDURE,PASS   :: ConvertFlowToElev                
      PROCEDURE,PASS   :: CheckSupplyDestinationConnection  
      PROCEDURE,PASS   :: ResetHeads                                          
      PROCEDURE,PASS   :: AdvanceState                                      
      PROCEDURE,PASS   :: Simulate                          
      PROCEDURE,PASS   :: ComputeRHS                          
      PROCEDURE,PASS   :: RegisterWithMatrix               
      PROCEDURE,PASS   :: TransferOutputToHDF              
      PROCEDURE,PASS   :: DestinationIDs_To_Indices                   
      PROCEDURE,PASS   :: AddBypass
      PROCEDURE,NOPASS :: RoutingOrderedReachIndex_To_IDOrderedReachIndex
      GENERIC          :: New                              => SetStaticComponent                       , &
                                                              SetStaticComponentFromBinFile            , &
                                                              SetDynamicComponent                      , &
                                                              SetAllComponents                         , &
                                                              SetAllComponentsWithoutBinFile
      GENERIC          :: GetBudget_MonthlyFlows           => GetBudget_MonthlyFlows_GivenFile                   , &
                                                              GetBudget_MonthlyFlows_GivenAppStream
      GENERIC          :: GetHydrograph                    => GetHydrograph_GivenFile                            , &
                                                              GetHydrograph_GivenAppStream
  END TYPE AppStreamType
  

  ! -------------------------------------------------------------
  ! --- MISC. ENTITIES
  ! -------------------------------------------------------------
  INTEGER,PARAMETER                   :: ModNameLen = 19
  CHARACTER(LEN=ModNameLen),PARAMETER :: ModName    = 'Package_AppStream::'

  

  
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
  ! --- READ RAW STREAM DATA (GENERALLY CALLED IN PRE-PROCESSOR)
  ! -------------------------------------------------------------
  SUBROUTINE SetStaticComponent(AppStream,Logger,cFileName,AppGrid,Stratigraphy,lRoutedStreams,lWSA,StrmGWConnector,StrmLakeConnector,iStat)
    CLASS(AppStreamType),INTENT(OUT)           :: AppStream
    TYPE(MessageLoggerType),POINTER,INTENT(IN) :: Logger
    CHARACTER(LEN=*),INTENT(IN)                :: cFileName
    TYPE(AppGridType),INTENT(IN)               :: AppGrid
    TYPE(StratigraphyType),INTENT(IN)          :: Stratigraphy
    LOGICAL,INTENT(IN)                         :: lRoutedStreams,lWSA
    TYPE(StrmGWConnectorType),INTENT(INOUT)     :: StrmGWConnector
    TYPE(StrmLakeConnectorType)                :: StrmLakeConnector
    INTEGER,INTENT(OUT)                        :: iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+18) :: ThisProcedure = ModName // 'SetStaticComponent'
    TYPE(GenericFileType)        :: AppStreamMainFile
    CHARACTER(:),ALLOCATABLE     :: cVersionLocal
    INTEGER                      :: iPerfStart(8), iPerfEnd(8)
    REAL(8)                      :: rPerfSec
    CHARACTER(LEN=80)            :: cPerfMsg

    !Initialize
    iStat = 0
    AppStream%Logger => Logger

    !Return if no filename is defined
    IF (cFileName .EQ. '') RETURN

    !Open main control file and retrieve version number
    CALL AppStreamMainFile%New(FileName=cFileName,InputFile=.TRUE.,IsTSFile=.FALSE.,iStat=iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL ReadVersion(AppStreamMainFile,'STREAM',cVersionLocal,iStat,AppStream%Logger)
    IF (iStat .EQ. -1) RETURN

    !Close file to reset it
    CALL AppStreamMainFile%Kill()

    !Instantiate stream component based on version
    CALL DATE_AND_TIME(VALUES=iPerfStart)
    SELECT CASE (TRIM(cVersionLocal))
        CASE ('4.0')
            ALLOCATE(AppStream_v40_Type :: AppStream%Me)
            AppStream%Me%Logger => AppStream%Logger
            CALL AppStream%Me%New(cFileName,AppGrid,Stratigraphy,lRoutedStreams,StrmGWConnector,StrmLakeConnector,iStat)
            IF (iStat .EQ. -1) RETURN
            AppStream%iComponentVersion = 40
            AppStream%lDefined          = .TRUE.
        CASE ('4.1')
            ALLOCATE(AppStream_v41_Type :: AppStream%Me)
            AppStream%Me%Logger => AppStream%Logger
            CALL AppStream%Me%New(cFileName,AppGrid,Stratigraphy,lRoutedStreams,StrmGWConnector,StrmLakeConnector,iStat)
            IF (iStat .EQ. -1) RETURN
            AppStream%iComponentVersion = 41
            AppStream%lDefined          = .TRUE.
        CASE ('4.2')
            IF (lWSA) THEN
                ALLOCATE(AppStream_v42_WSA_Type :: AppStream%Me)
            ELSE
                ALLOCATE(AppStream_v42_Type :: AppStream%Me)
            END IF
            AppStream%Me%Logger => AppStream%Logger
            CALL AppStream%Me%New(cFileName,AppGrid,Stratigraphy,lRoutedStreams,StrmGWConnector,StrmLakeConnector,iStat)
            IF (iStat .EQ. -1) RETURN
            AppStream%iComponentVersion = 42
            AppStream%lDefined          = .TRUE.
        CASE ('4.21')
            ALLOCATE(AppStream_v421_Type :: AppStream%Me)
            AppStream%Me%Logger => AppStream%Logger
            CALL AppStream%Me%New(cFileName,AppGrid,Stratigraphy,lRoutedStreams,StrmGWConnector,StrmLakeConnector,iStat)
            IF (iStat .EQ. -1) RETURN
            AppStream%iComponentVersion = 421
            AppStream%lDefined          = .TRUE.
        CASE ('5.0')
            ALLOCATE(AppStream_v50_Type :: AppStream%Me)
            AppStream%Me%Logger => AppStream%Logger
            CALL AppStream%Me%New(cFileName,AppGrid,Stratigraphy,lRoutedStreams,StrmGWConnector,StrmLakeConnector,iStat)
            IF (iStat .EQ. -1) RETURN
            AppStream%iComponentVersion = 50
            AppStream%lDefined          = .TRUE.
        CASE DEFAULT
            CALL AppStream%Logger%SetLastMessage('Stream Component version number is not recognized ('//TRIM(cVersionLocal)//')!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
    END SELECT
    IF (ALLOCATED(AppStream%Me)) AppStream%Me%Logger => AppStream%Logger
    IF (f_lLogPerfMarkers) THEN
        CALL DATE_AND_TIME(VALUES=iPerfEnd)
        rPerfSec = (iPerfEnd(5)*3600d0+iPerfEnd(6)*60d0+iPerfEnd(7)+iPerfEnd(8)/1000d0) &
                 - (iPerfStart(5)*3600d0+iPerfStart(6)*60d0+iPerfStart(7)+iPerfStart(8)/1000d0)
        WRITE(cPerfMsg,'(A,F8.3,A)') '    [PERF] Stream Network: ', rPerfSec, ' sec'
        CALL AppStream%Logger%LogMessage(TRIM(cPerfMsg), f_iInfo, ModName)
    END IF

  END SUBROUTINE SetStaticComponent
  
  
  ! -------------------------------------------------------------
  ! --- INSTANTIATE DYNAMIC COMPONENT STREAM DATA (GENERALLY CALLED IN SIMULATION)
  ! --- Note: The "%Me" part must be already instantiated in one of the Static part instantiators
  ! -------------------------------------------------------------
  SUBROUTINE SetDynamicComponent(AppStream,IsForInquiry,cFileName,cWorkingDirectory,TimeStep,NTIME,iLakeIDs,AppGrid,Stratigraphy,ETData,StrmGWConnector,StrmLakeConnector,iStat)
    CLASS(AppStreamType)              :: AppStream
    LOGICAL,INTENT(IN)                :: IsForInquiry
    CHARACTER(LEN=*),INTENT(IN)       :: cFileName,cWorkingDirectory
    TYPE(TimeStepType),INTENT(IN)     :: TimeStep
    INTEGER,INTENT(IN)                :: NTIME,iLakeIDs(:)
    TYPE(AppGridType),INTENT(IN)      :: AppGrid
    TYPE(StratigraphyType),INTENT(IN) :: Stratigraphy
    TYPE(ETType),INTENT(IN)           :: ETData
    TYPE(StrmGWConnectorType)         :: StrmGWConnector
    TYPE(StrmLakeConnectorType)       :: StrmLakeConnector
    INTEGER,INTENT(OUT)               :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+19) :: ThisProcedure = ModName // 'SetDynamicComponent'
    TYPE(GenericFileType)        :: AppStreamMainFile
    INTEGER                      :: ErrorCode
    CHARACTER                    :: cVersionPre*4
    CHARACTER(:),ALLOCATABLE     :: cVersionSim
    INTEGER                      :: iPerfStart(8), iPerfEnd(8)
    REAL(8)                      :: rPerfSec
    CHARACTER(LEN=80)            :: cPerfMsg
    
    !Initailize
    iStat = 0
    IF (.NOT. ASSOCIATED(AppStream%Logger)) AppStream%Logger => DefaultLogger

    !Return if no filename is defined
    IF (cFileName .EQ. '') THEN
        !If static component of streams are defined, dynamic component must be defined as well
        IF (AppStream%lDefined) THEN
            MessageArray(1) = 'For proper simulation of streams, relevant stream data files must'
            MessageArray(2) = 'be specified when stream nodes are defined in Pre-Processor.'
            CALL AppStream%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        ELSE
            RETURN
        END IF
    END IF

    !Open main control file and retrieve version number
    CALL AppStreamMainFile%New(FileName=cFileName,InputFile=.TRUE.,IsTSFile=.FALSE.,iStat=iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL ReadVersion(AppStreamMainFile,'STREAM',cVersionSim,iStat,AppStream%Logger)
    IF (iStat .EQ. -1) RETURN

    !Close file to reset it
    CALL AppStreamMainFile%Kill()

    !Make sure versions from static and dynamic components are the same
    ErrorCode   = 0
    SELECT CASE (TRIM(cVersionSim))
        CASE ('4.0')
            IF (AppStream%iComponentVersion .NE. 40) ErrorCode = 1
        CASE ('4.1')
            IF (AppStream%iComponentVersion .NE. 41) ErrorCode = 1
        CASE ('4.2')
            IF (AppStream%iComponentVersion .NE. 42) ErrorCode = 1
        CASE ('4.21')
            IF (AppStream%iComponentVersion .NE. 421) ErrorCode = 1
        CASE ('5.0')
            IF (AppStream%iComponentVersion .NE. 50) ErrorCode = 1
        CASE DEFAULT
            CALL AppStream%Logger%SetLastMessage('Stream Component version number is not recognized ('//TRIM(cVersionSim)//')!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
    END SELECT
    IF (ErrorCode .EQ. 1) THEN
        SELECT CASE (AppStream%iComponentVersion)
            CASE (40)
                cVersionPre = '4.0'
            CASE (41)
                cVersionPre = '4.1'
            CASE (42)
                cVersionPre = '4.2'
            CASE (421)
                cVersionPre = '4.21'
            CASE (50)
                cVersionPre = '5.0'
        END SELECT
        MessageArray(1) = 'Stream Component versions used in Pre-Processor and Simulation must match!'
        MessageArray(2) = 'Version number in Pre-Processor = ' // TRIM(cVersionPre)
        MessageArray(3) = 'Version number in Simulation    = ' // TRIM(cVersionSim)
        CALL AppStream%Logger%SetLastMessage(MessageArray(1:3),f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF

    !Instantiate the dynamic component
    CALL DATE_AND_TIME(VALUES=iPerfStart)
    IF (ALLOCATED(AppStream%Me)) AppStream%Me%Logger => AppStream%Logger
    CALL AppStream%Me%New(IsForInquiry,cFileName,cWorkingDirectory,IWFMKernelVersion%GetVersion(),TimeStep,NTIME,iLakeIDs,AppGrid,Stratigraphy,ETData,StrmLakeConnector,StrmGWConnector,iStat)
    IF (f_lLogPerfMarkers) THEN
        CALL DATE_AND_TIME(VALUES=iPerfEnd)
        rPerfSec = (iPerfEnd(5)*3600d0+iPerfEnd(6)*60d0+iPerfEnd(7)+iPerfEnd(8)/1000d0) &
                 - (iPerfStart(5)*3600d0+iPerfStart(6)*60d0+iPerfStart(7)+iPerfStart(8)/1000d0)
        WRITE(cPerfMsg,'(A,F8.3,A)') '    [PERF] Stream DynInit: ', rPerfSec, ' sec'
        CALL AppStream%Logger%LogMessage(TRIM(cPerfMsg), f_iInfo, ModName)
    END IF

  END SUBROUTINE SetDynamicComponent
  
  
  ! -------------------------------------------------------------
  ! --- READ PRE-PROCESSED STATIC COMPONENT FROM BINARY FILE 
  ! -------------------------------------------------------------
  SUBROUTINE SetStaticComponentFromBinFile(AppStream,Logger,BinFile,lWSA,iStat)
    CLASS(AppStreamType),INTENT(OUT)           :: AppStream
    TYPE(MessageLoggerType),POINTER,INTENT(IN) :: Logger
    TYPE(GenericFileType)                      :: BinFile
    LOGICAL,INTENT(IN)                         :: lWSA
    INTEGER,INTENT(OUT)                        :: iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+29) :: ThisProcedure = ModName // 'SetStaticComponentFromBinFile'
    INTEGER                      :: iVersion

    !Initialize
    AppStream%Logger => Logger

    !Read version number from binary file
    CALL BinFile%ReadData(iVersion,iStat)
    IF (iStat .EQ. -1) RETURN
    
    !Return if version number is zero (streams are not simulated)
    IF (iVersion .EQ. 0) RETURN
    
    !If AppStream is already instantiated kill first
    IF (ALLOCATED(AppStream%Me)) CALL AppStream%Kill()
  
    !Instantiate stream component based on version
    SELECT CASE (iVersion)
        CASE (40)
            ALLOCATE(AppStream_v40_Type :: AppStream%Me)
            AppStream%Me%Logger => AppStream%Logger
            CALL AppStream%Me%New(BinFile,iStat)
            IF (iStat .EQ. -1) RETURN
            AppStream%iComponentVersion = 40
            AppStream%lDefined          = .TRUE.
        CASE (41)
            ALLOCATE(AppStream_v41_Type :: AppStream%Me)
            AppStream%Me%Logger => AppStream%Logger
            CALL AppStream%Me%New(BinFile,iStat)
            IF (iStat .EQ. -1) RETURN
            AppStream%iComponentVersion = 41
            AppStream%lDefined          = .TRUE.
        CASE (42)
            IF (lWSA) THEN
                ALLOCATE(AppStream_v42_WSA_Type :: AppStream%Me)
            ELSE
                ALLOCATE(AppStream_v42_Type :: AppStream%Me)
            END IF
            AppStream%Me%Logger => AppStream%Logger
            CALL AppStream%Me%New(BinFile,iStat)
            IF (iStat .EQ. -1) RETURN
            AppStream%iComponentVersion = 42
            AppStream%lDefined          = .TRUE.
        CASE (421)
            ALLOCATE(AppStream_v421_Type :: AppStream%Me)
            AppStream%Me%Logger => AppStream%Logger
            CALL AppStream%Me%New(BinFile,iStat)
            IF (iStat .EQ. -1) RETURN
            AppStream%iComponentVersion = 421
            AppStream%lDefined          = .TRUE.
        CASE (50)
            ALLOCATE(AppStream_v50_Type :: AppStream%Me)
            AppStream%Me%Logger => AppStream%Logger
            CALL AppStream%Me%New(BinFile,iStat)
            IF (iStat .EQ. -1) RETURN
            AppStream%iComponentVersion = 50
            AppStream%lDefined          = .TRUE.
        CASE DEFAULT
            CALL AppStream%Logger%SetLastMessage('Stream Component version number is not recognized ('//TRIM(IntToText(iVersion))//')!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
    END SELECT

  END SUBROUTINE SetStaticComponentFromBinFile
  
  
  ! -------------------------------------------------------------
  ! --- INSTANTIATE COMPLETE STREAM DATA
  ! -------------------------------------------------------------
  SUBROUTINE SetAllComponents(AppStream,Logger,lForInquiry,lWSA,cFileName,cSimWorkingDirectory,TimeStep,NTIME,iLakeIDs,AppGrid,Stratigraphy,ETData,BinFile,StrmLakeConnector,StrmGWConnector,iStat)
    CLASS(AppStreamType),INTENT(OUT)           :: AppStream
    TYPE(MessageLoggerType),POINTER,INTENT(IN) :: Logger
    LOGICAL,INTENT(IN)                         :: lForInquiry,lWSA
    CHARACTER(LEN=*),INTENT(IN)                :: cFileName,cSimWorkingDirectory
    TYPE(TimeStepType),INTENT(IN)              :: TimeStep
    INTEGER,INTENT(IN)                         :: NTIME,iLakeIDs(:)
    TYPE(AppGridType),INTENT(IN)               :: AppGrid
    TYPE(StratigraphyType),INTENT(IN)          :: Stratigraphy
    TYPE(ETType),INTENT(IN)                    :: ETData
    TYPE(GenericFileType)                      :: BinFile
    TYPE(StrmLakeConnectorType)                :: StrmLakeConnector
    TYPE(StrmGWConnectorType)                  :: StrmGWConnector
    INTEGER,INTENT(OUT)                        :: iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+16) :: ThisProcedure = ModName // 'SetAllComponents'
    INTEGER                      :: iVersion
    INTEGER                      :: iPerfStart(8), iPerfEnd(8)
    REAL(8)                      :: rPerfSec
    CHARACTER(LEN=80)            :: cPerfMsg

    !Initialize
    AppStream%Logger => Logger
    iStat = 0

    !If a binary file is supplied, read the flag to see if streams are simulated
    IF (BinFile%iGetFileType() .NE. f_iUNKNOWN) THEN
        CALL BinFile%ReadData(iVersion,iStat)  
        IF (iStat .EQ. -1) RETURN
        IF (iVersion .EQ. 0) RETURN
    END IF

    !Return if a Simulation filename is not specified
    IF (cFileName .EQ. ''  .OR.  BinFile%iGetFileType() .EQ. f_iUNKNOWN) RETURN
    
    !If AppStream is already instantiated, kill first
    IF (ALLOCATED(AppStream%Me)) CALL AppStream%Kill()
    
    !Instantiate stream component based on version
    CALL DATE_AND_TIME(VALUES=iPerfStart)
    SELECT CASE (iVersion)
        CASE (40)
            ALLOCATE(AppStream_v40_Type :: AppStream%Me)
            AppStream%Me%Logger => AppStream%Logger
            CALL AppStream%Me%New(lForInquiry,cFileName,cSimWorkingDirectory,IWFMKernelVersion%GetVersion(),TimeStep,NTIME,iLakeIDs,AppGrid,Stratigraphy,ETData,BinFile,StrmLakeConnector,StrmGWConnector,iStat)
            IF (iStat .EQ. -1) RETURN
            AppStream%iComponentVersion = 40
            AppStream%lDefined          = .TRUE.
        CASE (41)
            ALLOCATE(AppStream_v41_Type :: AppStream%Me)
            AppStream%Me%Logger => AppStream%Logger
            CALL AppStream%Me%New(lForInquiry,cFileName,cSimWorkingDirectory,IWFMKernelVersion%GetVersion(),TimeStep,NTIME,iLakeIDs,AppGrid,Stratigraphy,ETData,BinFile,StrmLakeConnector,StrmGWConnector,iStat)
            IF (iStat .EQ. -1) RETURN
            AppStream%iComponentVersion = 41
            AppStream%lDefined          = .TRUE.
        CASE (42)
            IF (lWSA) THEN
                ALLOCATE(AppStream_v42_WSA_Type :: AppStream%Me)
            ELSE
                ALLOCATE(AppStream_v42_Type :: AppStream%Me)
            END IF
            AppStream%Me%Logger => AppStream%Logger
            CALL AppStream%Me%New(lForInquiry,cFileName,cSimWorkingDirectory,IWFMKernelVersion%GetVersion(),TimeStep,NTIME,iLakeIDs,AppGrid,Stratigraphy,ETData,BinFile,StrmLakeConnector,StrmGWConnector,iStat)
            IF (iStat .EQ. -1) RETURN
            AppStream%iComponentVersion = 42
            AppStream%lDefined          = .TRUE.
        CASE (421)
            ALLOCATE(AppStream_v421_Type :: AppStream%Me)
            AppStream%Me%Logger => AppStream%Logger
            CALL AppStream%Me%New(lForInquiry,cFileName,cSimWorkingDirectory,IWFMKernelVersion%GetVersion(),TimeStep,NTIME,iLakeIDs,AppGrid,Stratigraphy,ETData,BinFile,StrmLakeConnector,StrmGWConnector,iStat)
            IF (iStat .EQ. -1) RETURN
            AppStream%iComponentVersion = 421
            AppStream%lDefined          = .TRUE.
        CASE (50)
            ALLOCATE(AppStream_v50_Type :: AppStream%Me)
            AppStream%Me%Logger => AppStream%Logger
            CALL AppStream%Me%New(lForInquiry,cFileName,cSimWorkingDirectory,IWFMKernelVersion%GetVersion(),TimeStep,NTIME,iLakeIDs,AppGrid,Stratigraphy,ETData,BinFile,StrmLakeConnector,StrmGWConnector,iStat)
            IF (iStat .EQ. -1) RETURN
            AppStream%iComponentVersion = 50
            AppStream%lDefined          = .TRUE.
        CASE DEFAULT
            CALL AppStream%Logger%SetLastMessage('Stream Component version number is not recognized ('//TRIM(IntToText(iVersion))//')!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
    END SELECT
    IF (f_lLogPerfMarkers) THEN
        CALL DATE_AND_TIME(VALUES=iPerfEnd)
        rPerfSec = (iPerfEnd(5)*3600d0+iPerfEnd(6)*60d0+iPerfEnd(7)+iPerfEnd(8)/1000d0) &
                 - (iPerfStart(5)*3600d0+iPerfStart(6)*60d0+iPerfStart(7)+iPerfStart(8)/1000d0)
        WRITE(cPerfMsg,'(A,F8.3,A)') '    [PERF] Stream AllComponents: ', rPerfSec, ' sec'
        CALL AppStream%Logger%LogMessage(TRIM(cPerfMsg), f_iInfo, ModName)
    END IF

  END SUBROUTINE SetAllComponents
  
  
  ! -------------------------------------------------------------
  ! --- INSTANTIATE COMPLETE STREAM DATA WITHOUT INTERMEDIATE BINARY FILE
  ! -------------------------------------------------------------
  SUBROUTINE SetAllComponentsWithoutBinFile(AppStream,Logger,lForInquiry,lRoutedStreams,lWSA,cPPFileName,cSimFileName,cSimWorkingDirectory,AppGrid,Stratigraphy,ETData,TimeStep,NTIME,iLakeIDs,StrmLakeConnector,StrmGWConnector,iStat)
    CLASS(AppStreamType),INTENT(OUT)           :: AppStream
    TYPE(MessageLoggerType),POINTER,INTENT(IN) :: Logger
    LOGICAL,INTENT(IN)                         :: lForInquiry,lRoutedStreams,lWSA
    CHARACTER(LEN=*),INTENT(IN)                :: cPPFileName,cSimFileName,cSimWorkingDirectory
    TYPE(AppGridType),INTENT(IN)               :: AppGrid
    TYPE(StratigraphyType),INTENT(IN)          :: Stratigraphy
    TYPE(ETType),INTENT(IN)                    :: ETData
    TYPE(TimeStepType),INTENT(IN)              :: TimeStep
    INTEGER,INTENT(IN)                         :: NTIME,iLakeIDs(:)
    TYPE(StrmLakeConnectorType)                :: StrmLakeConnector
    TYPE(StrmGWConnectorType),INTENT(INOUT)     :: StrmGWConnector
    INTEGER,INTENT(OUT)                        :: iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+30) :: ThisProcedure = ModName // 'SetAllComponentsWithoutBinFile'
    TYPE(GenericFileType)        :: MainFile
    CHARACTER(:),ALLOCATABLE     :: cVersionPre
    INTEGER                      :: iPerfStart(8), iPerfEnd(8)
    REAL(8)                      :: rPerfSec
    CHARACTER(LEN=80)            :: cPerfMsg

    !Initialize
    iStat = 0
    AppStream%Logger => Logger

    !Return if a Simulation filename is not specified
    IF (cSimFileName .EQ. ''  .OR.  cPPFileName .EQ. '') RETURN

    !Open file and read the version number line to decide which component to instantiate
    CALL MainFile%New(FileName=cPPFileName,InputFile=.TRUE.,Descriptor='main stream data file',iStat=iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL ReadVersion(MainFile,'STREAM',cVersionPre,iStat,AppStream%Logger)
    IF (iStat .EQ. -1) RETURN

    !Close main input file to reset it
    CALL MainFile%Kill()

    !Instantiate stream component based on version
    CALL DATE_AND_TIME(VALUES=iPerfStart)
    SELECT CASE (TRIM(cVersionPre))
        CASE ('4.0')
            ALLOCATE(AppStream_v40_Type :: AppStream%Me)
            AppStream%Me%Logger => AppStream%Logger
            CALL AppStream%Me%New(lRoutedStreams,lForInquiry,cPPFileName,cSimFileName,cSimWorkingDirectory,IWFMKernelVersion%GetVersion(),AppGrid,Stratigraphy,ETData,TimeStep,NTIME,iLakeIDs,StrmLakeConnector,StrmGWConnector,iStat)
            IF (iStat .EQ. -1) RETURN
            AppStream%iComponentVersion = 40
            AppStream%lDefined          = .TRUE.
        CASE ('4.1')
            ALLOCATE(AppStream_v41_Type :: AppStream%Me)
            AppStream%Me%Logger => AppStream%Logger
            CALL AppStream%Me%New(lRoutedStreams,lForInquiry,cPPFileName,cSimFileName,cSimWorkingDirectory,IWFMKernelVersion%GetVersion(),AppGrid,Stratigraphy,ETData,TimeStep,NTIME,iLakeIDs,StrmLakeConnector,StrmGWConnector,iStat)
            IF (iStat .EQ. -1) RETURN
            AppStream%iComponentVersion = 41
            AppStream%lDefined          = .TRUE.
        CASE ('4.2')
            IF (lWSA) THEN
                ALLOCATE(AppStream_v42_WSA_Type :: AppStream%Me)
            ELSE
                ALLOCATE(AppStream_v42_Type :: AppStream%Me)
            END IF
            AppStream%Me%Logger => AppStream%Logger
            CALL AppStream%Me%New(lRoutedStreams,lForInquiry,cPPFileName,cSimFileName,cSimWorkingDirectory,IWFMKernelVersion%GetVersion(),AppGrid,Stratigraphy,ETData,TimeStep,NTIME,iLakeIDs,StrmLakeConnector,StrmGWConnector,iStat)
            IF (iStat .EQ. -1) RETURN
            AppStream%iComponentVersion = 42
            AppStream%lDefined          = .TRUE.
        CASE ('4.21')
            ALLOCATE(AppStream_v421_Type :: AppStream%Me)
            AppStream%Me%Logger => AppStream%Logger
            CALL AppStream%Me%New(lRoutedStreams,lForInquiry,cPPFileName,cSimFileName,cSimWorkingDirectory,IWFMKernelVersion%GetVersion(),AppGrid,Stratigraphy,ETData,TimeStep,NTIME,iLakeIDs,StrmLakeConnector,StrmGWConnector,iStat)
            IF (iStat .EQ. -1) RETURN
            AppStream%iComponentVersion = 421
            AppStream%lDefined          = .TRUE.
        CASE ('5.0')
            ALLOCATE(AppStream_v50_Type :: AppStream%Me)
            AppStream%Me%Logger => AppStream%Logger
            CALL AppStream%Me%New(lRoutedStreams,lForInquiry,cPPFileName,cSimFileName,cSimWorkingDirectory,IWFMKernelVersion%GetVersion(),AppGrid,Stratigraphy,ETData,TimeStep,NTIME,iLakeIDs,StrmLakeConnector,StrmGWConnector,iStat)
            IF (iStat .EQ. -1) RETURN
            AppStream%iComponentVersion = 50
            AppStream%lDefined          = .TRUE.
        CASE DEFAULT
            CALL AppStream%Logger%SetLastMessage('Stream Component version number is not recognized ('//TRIM(cVersionPre)//')!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
    END SELECT
    IF (f_lLogPerfMarkers) THEN
        CALL DATE_AND_TIME(VALUES=iPerfEnd)
        rPerfSec = (iPerfEnd(5)*3600d0+iPerfEnd(6)*60d0+iPerfEnd(7)+iPerfEnd(8)/1000d0) &
                 - (iPerfStart(5)*3600d0+iPerfStart(6)*60d0+iPerfStart(7)+iPerfStart(8)/1000d0)
        WRITE(cPerfMsg,'(A,F8.3,A)') '    [PERF] Stream AllComponents: ', rPerfSec, ' sec'
        CALL AppStream%Logger%LogMessage(TRIM(cPerfMsg), f_iInfo, ModName)
    END IF

  END SUBROUTINE SetAllComponentsWithoutBinFile


  
  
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
  ! --- KILL AppStream OBJECT 
  ! -------------------------------------------------------------
  SUBROUTINE Kill(AppStream)
    CLASS(AppStreamType) :: AppStream
    
    !Local variables
    INTEGER :: ErrorCode
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%Kill()
        DEALLOCATE (AppStream%Me , STAT=ErrorCode)
        AppStream%iComponentVersion = 0
        AppStream%lDefined          = .FALSE.
    END IF
    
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
  ! --- GET STREAM SURFACE EVAPORATION AT ALL NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmEvap(AppStream,rEvap)
   CLASS(AppStreamType),INTENT(IN) :: AppStream
   REAL(8),INTENT(OUT)             :: rEvap(:)
   
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetStrmEvap(rEvap)
    ELSE
        rEvap = 0.0
    END IF
   
  END SUBROUTINE GetStrmEvap


  ! -------------------------------------------------------------
  ! --- GET WSAs AT SOME NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetWSAs_AtSomeNodes(AppStream,iNodes,rWSAs)
   CLASS(AppStreamType),INTENT(IN) :: AppStream
   INTEGER,INTENT(IN)              :: iNodes(:)
   REAL(8),INTENT(OUT)             :: rWSAs(:)
   
   SELECT TYPE (p => AppStream%Me)
       TYPE IS (AppStream_v42_WSA_Type)
           CALL p%GetWSAs_AtSomeNodes(iNodes,rWSAs)
       CLASS DEFAULT
           rWSAs = 0.0
   END SELECT
   
  END SUBROUTINE GetWSAs_AtSomeNodes


  ! -------------------------------------------------------------
  ! --- GET NUMBER OF STREAM NODES WITH BUDGET OUTPUT 
  ! -------------------------------------------------------------
  FUNCTION GetNStrmNodes_WithBudget(AppStream) RESULT(iNStrmNodeBud)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER                         :: iNStrmNodeBud
    
    IF (AppStream%lDefined) THEN
        iNStrmNodeBud = AppStream%Me%GetNStrmNodes_WithBudget()
    ELSE
        iNStrmNodeBud = 0
    END IF
    
  END FUNCTION GetNStrmNodes_WithBudget
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM NODE IDS WITH BUDGET OUTPUT 
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmNodeIDs_WithBudget(AppStream,iIDs)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,ALLOCATABLE,INTENT(OUT) :: iIDs(:)
    
    IF (ALLOCATED(AppStream%Me)) THEN
        CALL AppStream%Me%GetStrmNodeIDs_WithBudget(iIDs)
    ELSE
        ALLOCATE (iIDs(0))
    END IF
    
  END SUBROUTINE GetStrmNodeIDs_WithBudget
  
  
  ! -------------------------------------------------------------
  ! --- GET ACTUAL DIVERSIONS FROM SOME NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetActualDiversions_AtSomeNodes(AppStream,iNodes,rDivers,iStat)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iNodes(:)
    REAL(8),INTENT(OUT)             :: rDivers(:)
    INTEGER,INTENT(OUT)             :: iStat
    
    CALL AppStream%Me%GetActualDiversions_AtSomeNodes(iNodes,rDivers,iStat)
    
  END SUBROUTINE GetActualDiversions_AtSomeNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET ACTUAL DIVERSIONS FOR SOME DIVERSIONS
  ! -------------------------------------------------------------
  SUBROUTINE GetActualDiversions_AtSomeDiversions(AppStream,iDivers,rDivers,iStat)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iDivers(:)
    REAL(8),INTENT(OUT)             :: rDivers(:)
    INTEGER,INTENT(OUT)             :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+36),PARAMETER :: ThisProcedure = ModName // 'GetActualDiversions_AtSomeDiversions'
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetActualDiversions_AtSomeDiversions(iDivers,rDivers,iStat)
    ELSE
        !No streams, so no diversions
        rDivers = 0.0
        iStat   = 0
        IF (SIZE(iDivers) .GT. 0) THEN
            CALL AppStream%Logger%SetLastMessage('Diversion '//TRIM(IntToText(iDivers(1)))//' is not simulated!',f_iFatal,ThisProcedure)
            iStat = -1
        END IF
    END IF
    
  END SUBROUTINE GetActualDiversions_AtSomeDiversions
  
  
  ! -------------------------------------------------------------
  ! --- GET REQUIRED DIVERSIONS FOR SOME DIVERSIONS
  ! -------------------------------------------------------------
  SUBROUTINE GetRequiredDiversions_AtSomeDiversions(AppStream,iDivers,rDivers,iStat)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iDivers(:)
    REAL(8),INTENT(OUT)             :: rDivers(:)
    INTEGER,INTENT(OUT)             :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+38),PARAMETER :: ThisProcedure = ModName // 'GetRequiredDiversions_AtSomeDiversions'
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetRequiredDiversions_AtSomeDiversions(iDivers,rDivers,iStat)
    ELSE
        !No streams, so no diversions
        rDivers = 0.0
        iStat   = 0
        IF (SIZE(iDivers) .GT. 0) THEN
            CALL AppStream%Logger%SetLastMessage('Diversion '//TRIM(IntToText(iDivers(1)))//' is not simulated!',f_iFatal,ThisProcedure)
            iStat = -1
        END IF
    END IF
    
  END SUBROUTINE GetRequiredDiversions_AtSomeDiversions


  ! -------------------------------------------------------------
  ! --- GET THE VALUES OF ALL COLUMNS OF THE DIVERSION DATA FILE FOR THE CURRENT TIME STEP
  ! -------------------------------------------------------------
  SUBROUTINE GetDiversionDataValues(AppStream,rValues)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    REAL(8),ALLOCATABLE,INTENT(OUT) :: rValues(:)

    IF (ALLOCATED(AppStream%Me)) THEN
        CALL AppStream%Me%GetDiversionDataValues(rValues)
    ELSE
        ALLOCATE (rValues(0))
    END IF

  END SUBROUTINE GetDiversionDataValues
  
  
  ! -------------------------------------------------------------
  ! --- GET DIVERSIONS FOR A SPECIFIED DELIVERIES; I.E. ADD LOSSES TO DELIVERIES
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetDiversionsForDeliveries(AppStream,iDivers,rDelis,rDivers)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iDivers(:)
    REAL(8),INTENT(IN)              :: rDelis(:)
    REAL(8),INTENT(OUT)             :: rDivers(:)
    
    CALL AppStream%Me%GetDiversionsForDeliveries(iDivers,rDelis,rDivers)
    
  END SUBROUTINE GetDiversionsForDeliveries
  
  
  ! -------------------------------------------------------------
  ! --- GET DELIVERY RELATED TO A DIVERSION
  ! -------------------------------------------------------------
  PURE FUNCTION GetDeliveryAtDiversion(AppStream,iDiver) RESULT(rDeli)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iDiver
    REAL(8)                         :: rDeli
    
    IF (AppStream%lDefined) THEN
        rDeli = AppStream%Me%GetDeliveryAtDiversion(iDiver)
    ELSE
        rDeli = 0.0
    END IF
    
  END FUNCTION GetDeliveryAtDiversion
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM NODE INDICES FOR A GIVEN SET OF DIVERSION INDICES
  ! -------------------------------------------------------------
  SUBROUTINE GetDiversionsExportNodes(AppStream,iDivList,iStrmNodeList)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iDivList(:)
    INTEGER,INTENT(OUT)             :: iStrmNodeList(:)
    
    !If streams are not defined, return
    IF (AppStream%iComponentVersion .EQ. 0) THEN
        iStrmNodeList = 0
        RETURN
    END IF
    
    !Get the stream nodes for diversions
    CALL AppStream%Me%GetDiversionsExportNodes(iDivList,iStrmNodeList)
    
  END SUBROUTINE GetDiversionsExportNodes


  ! -------------------------------------------------------------
  ! --- GET PURPOSE OF DIVERSIONS (IF THEY SERVE AG, URBAN OR BOTH) BEFORE ANY ADJUSTMENT
  ! -------------------------------------------------------------
  SUBROUTINE GetDiversionPurpose(AppStream,iDivers,iAgOrUrban,iStat)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iDivers(:)
    INTEGER,INTENT(OUT)             :: iAgOrUrban(:),iStat
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetDiversionPurpose(iDivers,iAgOrUrban,iStat)
    END IF
    
  END SUBROUTINE GetDiversionPurpose

  
  ! -------------------------------------------------------------
  ! --- GET RECHARGE ZONE FOR A DIVERSION
  ! -------------------------------------------------------------
  SUBROUTINE GetDiversionRechargeZone(AppStream,cStrmSimMainFileName,cWorkingDirectory,iElemIDs,iDiver,iElems,rFracs,iStat)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    CHARACTER(LEN=*),INTENT(IN)     :: cStrmSimMainFileName,cWorkingDirectory
    INTEGER,INTENT(IN)              :: iElemIDs(:),iDiver
    INTEGER,ALLOCATABLE,INTENT(OUT) :: iElems(:)
    REAL(8),ALLOCATABLE,INTENT(OUT) :: rFracs(:)
    INTEGER,INTENT(OUT)             :: iStat
    
    !Local variables
    INTEGER :: iErrorCode
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetDiversionRechargeZone(cStrmSimMainFileName,cWorkingDirectory,iElemIDs,iDiver,iElems,rFracs,iStat)
    ELSE
        DEALLOCATE (iElems , rFracs , STAT=iErrorCode)
        ALLOCATE (iElems(0) , rFracs(0))
        iStat = 0
    END IF
    
  END SUBROUTINE GetDiversionRechargeZone

  
  ! -------------------------------------------------------------
  ! --- GET HYDROGRAPH FROM AppStream OBJECT
  ! -------------------------------------------------------------
  SUBROUTINE GetHydrograph_GivenAppStream(AppStream,TimeStep,iHydIndex,rFact_LT,rFact_VL,cBeginDate,cEndDate,cInterval,iDataUnitType,rDates,rValues,iStat) 
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    TYPE(TimeStepType),INTENT(IN)   :: TimeStep
    INTEGER,INTENT(IN)              :: iHydIndex
    REAL(8),INTENT(IN)              :: rFact_LT,rFact_VL
    CHARACTER(LEN=*),INTENT(IN)     :: cBeginDate,cEndDate,cInterval
    REAL(8),ALLOCATABLE,INTENT(OUT) :: rDates(:),rValues(:)
    INTEGER,INTENT(OUT)             :: iDataUnitType,iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+28) :: ThisProcedure = ModName // 'GetHydrograph_GivenAppStream'
    CHARACTER(:),ALLOCATABLE     :: cFileName
    
    !Return if AppStream is not defined
    IF (.NOT. AppStream%lDefined) THEN
       ALLOCATE (rDates(0) , rValues(0))
       iDataUnitType = -1
       iStat         = 0
       RETURN
    END IF
    
    !Get filename
    CALL AppStream%Me%GetHydOutputFileName(cFileName)
    
    !If filename is empty, return with error
    IF (LEN_TRIM(cFileName) .EQ. 0) THEN
        CALL AppStream%Logger%SetLastMessage('Stream hydrographs are not part of model output!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    
    !Replace filename extension with hdf
    cFileName = TRIM(StripTextUntilCharacter(ADJUSTL(cFileName),'.',Back=.TRUE.)) // '.hdf' 
    
    !Retrieve data
    CALL GetHydrograph_GivenFile(cFileName,TimeStep,iHydIndex,rFact_LT,rFact_VL,cBeginDate,cEndDate,cInterval,iDataUnitType,rDates,rValues,iStat)

  END SUBROUTINE GetHydrograph_GivenAppStream
  
  
  ! -------------------------------------------------------------
  ! --- GET HYDROGRAPH FROM A GIVEN FILE
  ! -------------------------------------------------------------
  SUBROUTINE GetHydrograph_GivenFile(cFileName,TimeStep,iHydIndex,rFact_LT,rFact_VL,cBeginDate,cEndDate,cInterval,iDataUnitType,rDates,rValues,iStat) 
    CHARACTER(LEN=*),INTENT(IN)     :: cFileName
    TYPE(TimeStepType),INTENT(IN)   :: TimeStep
    INTEGER,INTENT(IN)              :: iHydIndex
    REAL(8),INTENT(IN)              :: rFact_LT,rFact_VL
    CHARACTER(LEN=*),INTENT(IN)     :: cBeginDate,cEndDate,cInterval
    REAL(8),ALLOCATABLE,INTENT(OUT) :: rDates(:),rValues(:)
    INTEGER,INTENT(OUT)             :: iDataUnitType,iStat
    
    !Local variables
    INTEGER               :: iHydType,iFileReadCode,iNData,iErrorCode,iNDataReturn,iDeltaT_InMinutes,iNIntervals,indx,iPos
    REAL(8)               :: rFactor,rDummy
    CHARACTER             :: cDate*(f_iTimeStampLength)
    REAL(8),ALLOCATABLE   :: rDates_Local(:),rValues_Local(:)
    TYPE(GenericFileType) :: InFile
    
    !Initialize
    iStat = 0
    
    !Open file
    CALL InFile%New(FileName=cFileName,InputFile=.TRUE.,IsTSFile=.TRUE.,iStat=iStat)
    IF (iStat .EQ. -1) RETURN
    
    !Read hydrograph type (flow or stream surface elevation?)
    CALL InFile%ReadAttribute('/Stream_Hydrographs','HydrographType',ScalarAttrData=iHydType,iStat=iStat)
    
    !Data type and conversion factor (with flows and depths printed, hydrograph iHydIndex is a flow column)
    IF (iHydType.EQ.iHydFlow  .OR.  iHydType.EQ.iHydBoth) THEN
        iDataUnitType = f_iDataUnitType_Volume
        rFactor       = rFact_VL
    ELSE
        iDataUnitType = f_iDataUnitType_Length
        rFactor       = rFact_LT
    END IF
    
    !Number of timesteps for which data will be read
    iNData = NPeriods(TimeStep%DELTAT_InMinutes,cBeginDate,cEndDate) + 1
    ALLOCATE (rValues_Local(iNData) , rDates_Local(iNData))
    
    !Julian dates for data
    CALL GetJulianDatesBetweenTimeStampsWithTimeIncrement(TimeStep%DeltaT_InMinutes,cBeginDate,cEndDate,rDates_Local)
    
    !Read data
    CALL InFile%ReadData(cBeginDate,1,iHydIndex,rValues_Local,iFileReadCode,iStat)
    IF (iStat .NE. 0) GOTO 10
    
    !Number of timesteps to sample data
    CALL CTimeStep_To_RTimeStep(cInterval,rDummy,iDeltaT_InMinutes,iStat)  
    IF (iStat .NE. 0) GOTO 10
    iNDataReturn = NPeriods(iDELTAT_InMinutes,cBeginDate,cEndDate) + 1
    ALLOCATE (rDates(iNDataReturn) , rValues(iNDataReturn))
    
    !Sample read data into return argument
    IF (iNData .EQ. iNDataReturn) THEN
        rValues = rValues_Local * rFactor
        rDates  = rDates_Local
    ELSE
        !Values at the beginning date and every output interval after it (calendar months have varying numbers of time steps)
        rValues = 0.0
        rDates  = 0.0
        DO indx=1,iNDataReturn
            cDate = IncrementTimeStamp(cBeginDate,iDeltaT_InMinutes,indx-1)
            iPos  = NPeriods(TimeStep%DeltaT_InMinutes,cBeginDate,cDate) + 1
            IF (iPos .GT. iNData) EXIT
            rValues(indx) = rValues_Local(iPos) * rFactor
            rDates(indx)  = rDates_Local(iPos)
        END DO
    END IF
    
    !Close file
10  CALL InFile%Kill()
            
    !Clear memory
    DEALLOCATE (rValues_Local , rDates_Local , STAT=iErrorCode)
    
  END SUBROUTINE GetHydrograph_GivenFile
  
  
  ! -------------------------------------------------------------
  ! --- GET BUDGET LIST 
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_List(AppStream,iBudgetTypeList,iBudgetLocationTypeList,cBudgetDescriptions,cBudgetFiles)
    CLASS(AppStreamType),INTENT(IN)          :: AppStream
    INTEGER,ALLOCATABLE,INTENT(OUT)          :: iBudgetTypeList(:),iBudgetLocationTypeList(:)          
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cBudgetDescriptions(:),cBudgetFiles(:)
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetBudget_List(iBudgetTypeList,iBudgetLocationTypeList,cBudgetDescriptions,cBudgetFiles)
    ELSE
        ALLOCATE (iBudgetTypeList(0),iBudgetLocationTypeList(0),cBudgetDescriptions(0),cBudgetFiles(0))
    ENDIF
    
  END SUBROUTINE GetBudget_List


  ! -------------------------------------------------------------
  ! --- GET NUMBER OF COLUMNS IN BUDGET FILE (EXCLUDING TIME COLUMN) 
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_NColumns(AppStream,iBudgetType,iLocationIndex,iNCols,iStat)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iBudgetType,iLocationIndex
    INTEGER,INTENT(OUT)             :: iNCols,iStat       
        
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetBudget_NColumns(iBudgetType,iLocationIndex,iNCols,iStat)
    ELSE
        iStat  = 0
        iNCols = 0
    ENDIF
        
  END SUBROUTINE GetBudget_NColumns


  ! -------------------------------------------------------------
  ! --- GET BUDGET COLUMN TITLES (EXCLUDING TIME COLUMN) 
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_ColumnTitles(AppStream,iBudgetType,iLocationIndex,cUnitLT,cUnitAR,cUnitVL,cColTitles,iStat)
    CLASS(AppStreamType),INTENT(IN)          :: AppStream
    INTEGER,INTENT(IN)                       :: iBudgetType,iLocationIndex
    CHARACTER(LEN=*),INTENT(IN)              :: cUnitLT,cUnitAR,cUnitVL
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cColTitles(:)       
    INTEGER,INTENT(OUT)                      :: iStat
        
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetBudget_ColumnTitles(iBudgetType,iLocationIndex,cUnitLT,cUnitAR,cUnitVL,cColTitles,iStat)
    ELSE
        iStat = 0
        ALLOCATE (cColTitles(0))
    ENDIF
        
  END SUBROUTINE GetBudget_ColumnTitles


  ! -------------------------------------------------------------
  ! --- GET MONTHLY BUDGET FLOWS FROM AppStream OBJECT
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_MonthlyFlows_GivenAppStream(AppStream,iBudgetType,iLocationIndex,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat)
    CLASS(AppStreamType),INTENT(IN)          :: AppStream
    CHARACTER(LEN=*),INTENT(IN)              :: cBeginDate,cEndDate
    INTEGER,INTENT(IN)                       :: iBudgetType,iLocationIndex !Location can be stream node, reach or diversion
    REAL(8),INTENT(IN)                       :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)          :: rFlows(:,:)     !In (column,month) format
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cFlowNames(:)
    INTEGER,INTENT(OUT)                      :: iStat
    
    IF (AppStream%lDefined) THEN    
        CALL AppStream%Me%GetBudget_MonthlyFlows_GivenAppStream(iBudgetType,iLocationIndex,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat)
    ELSE
        iStat = 0
        ALLOCATE (rFlows(0,0) , cFlowNames(0))
    END IF
    
  END SUBROUTINE GetBudget_MonthlyFlows_GivenAppStream
  
  
  ! -------------------------------------------------------------
  ! --- GET MONTHLY BUDGET FLOWS FROM A DEFINED BUDGET FILE
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_MonthlyFlows_GivenFile(Budget,iBudgetType,iLocationIndex,iStrmReachIDs,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,Logger,iStat)
    TYPE(BudgetType),INTENT(IN)                :: Budget          !Assumes Budget file is already open
    CHARACTER(LEN=*),INTENT(IN)                :: cBeginDate,cEndDate
    INTEGER,INTENT(IN)                         :: iBudgetType,iStrmReachIDs(:),iLocationIndex !Location can be stream node, reach or diversion
    REAL(8),INTENT(IN)                         :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)            :: rFlows(:,:)     !In (column,month) format
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT)   :: cFlowNames(:)
    TYPE(MessageLoggerType),POINTER,INTENT(IN) :: Logger
    INTEGER,INTENT(OUT)                        :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+32) :: ThisProcedure = ModName // 'GetBudget_MonthlyFlows_GivenFile'
    INTEGER                      :: iErrorCode  
    CHARACTER(:),ALLOCATABLE     :: cVersion
    TYPE(AppStreamType)          :: AppStream
    
    !Get version number
    CALL GetPackageVersion(Budget,cVersion)
    
    !Based on component version, allocate base stream type
    SELECT CASE (cVersion)
        CASE ('4.0')
            ALLOCATE(AppStream_v40_Type :: AppStream%Me)
        CASE ('4.1')
            ALLOCATE(AppStream_v41_Type :: AppStream%Me)
        CASE ('4.2')
            ALLOCATE(AppStream_v42_Type :: AppStream%Me)
        CASE ('4.21')
            ALLOCATE(AppStream_v421_Type :: AppStream%Me)
        CASE ('5.0')
            ALLOCATE(AppStream_v50_Type :: AppStream%Me)
        CASE DEFAULT
            IF (ASSOCIATED(Logger)) THEN
                CALL Logger%SetLastMessage('Stream Component version number is not recognized ('//TRIM(cVersion)//')!',f_iFatal,ThisProcedure)
            ELSE
                CALL Logger%SetLastMessage('Stream Component version number is not recognized ('//TRIM(cVersion)//')!',f_iFatal,ThisProcedure)
            END IF
            iStat = -1
            RETURN
    END SELECT
        
    !Get monthly data    
    CALL AppStream%Me%GetBudget_MonthlyFlows_GivenFile(Budget,iBudgetType,iLocationIndex,iStrmReachIDs,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,Logger,iStat)
    
    !Clear memory
    DEALLOCATE (AppStream%Me , cVersion , STAT=iErrorCode)
    
  CONTAINS
   
    !#######################################################
    !### FIND THE VERSION NUMBER OF THE STREAM PACKAGE USED
    !#######################################################
    SUBROUTINE GetPackageVersion(Budget,cVersion)
      TYPE(BudgetType),INTENT(IN) :: Budget
      CHARACTER(:),ALLOCATABLE,INTENT(OUT) :: cVersion
      
      !Local variables
      INTEGER                      :: iNTitles,iLenTitles,indx,iLoc,iLoc1
      CHARACTER(LEN=:),ALLOCATABLE :: cTitles(:)
      CHARACTER(:),ALLOCATABLE     :: cTitlesConc
     
      !Get the ASCII titles from the Budget file; one of these titles include component version number
      iNTitles   = Budget%GetNPersistentTitles()
      iLenTitles = Budget%GetTitleLen()
      ALLOCATE (CHARACTER(iLenTitles) :: cTitles(iNTitles))
      cTitles = Budget%GetPersistentTitles(iNTitles)
      
      !Concotonate titles
      ALLOCATE (CHARACTER(LEN=iNTitles*iLenTitles) :: cTitlesConc)
      cTitlesConc = ''
      DO indx=1,iNTitles
          cTitlesConc = TRIM(cTitlesConc) // TRIM(ADJUSTL(cTitles(indx)))
      END DO  
      
      !Check for version 4.0
      CALL FindSubStringInString('v4.0.',TRIM(cTitlesConc),iLoc)
      CALL FindSubStringInString('v4.0-',TRIM(cTitlesConc),iLoc1)
      IF (iLoc.GT.0  .OR.  iLoc1.GT.0) THEN
          ALLOCATE (CHARACTER(3) :: cVersion)
          cVersion = '4.0'
          RETURN
      END IF 
      
      !Check for version 4.1
      CALL FindSubStringInString('v4.1.',TRIM(cTitlesConc),iLoc)
      CALL FindSubStringInString('v4.1-',TRIM(cTitlesConc),iLoc1)
      IF (iLoc.GT.0  .OR. iLoc1.GT.0) THEN
          ALLOCATE (CHARACTER(3) :: cVersion)
          cVersion = '4.1'
          RETURN
      END IF  

      !Check for version 4.2
      CALL FindSubStringInString('v4.2.',TRIM(cTitlesConc),iLoc)
      CALL FindSubStringInString('v4.2-',TRIM(cTitlesConc),iLoc1)
      IF (iLoc.GT.0  .OR. iLoc1.GT.0) THEN
          ALLOCATE (CHARACTER(3) :: cVersion)
          cVersion = '4.2'
          RETURN
      END IF  

      !Check for version 4.21
      CALL FindSubStringInString('v4.21.',TRIM(cTitlesConc),iLoc)
      CALL FindSubStringInString('v4.21-',TRIM(cTitlesConc),iLoc1)
      IF (iLoc.GT.0  .OR. iLoc1.GT.0) THEN
          ALLOCATE (CHARACTER(4) :: cVersion)
          cVersion = '4.21'
          RETURN
      END IF  

      !Check for version 5.0
      CALL FindSubStringInString('v5.0.',TRIM(cTitlesConc),iLoc)
      CALL FindSubStringInString('v5.0-',TRIM(cTitlesConc),iLoc1)
      IF (iLoc.GT.0  .OR. iLoc1.GT.0) THEN
          ALLOCATE (CHARACTER(3) :: cVersion)
          cVersion = '5.0'
          RETURN
      END IF 
      
      !If made to this point, something is wrong
      ALLOCATE (CHARACTER(3) :: cVersion)
      cVersion = '0.0'

    END SUBROUTINE GetPackageVersion
    
  END SUBROUTINE GetBudget_MonthlyFlows_GivenFile
  
  
  ! -------------------------------------------------------------
  ! --- GET BUDGET TIME SERIES DATA FOR A SET OF COLUMNS 
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_TSData(AppStream,iBudgetType,iLocationIndex,iCols,cBeginDate,cEndDate,cInterval,rFactLT,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,inActualOutput,iStat)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iBudgetType,iLocationIndex,iCols(:)
    CHARACTER(LEN=*),INTENT(IN)     :: cBeginDate,cEndDate,cInterval
    REAL(8),INTENT(IN)              :: rFactLT,rFactAR,rFactVL
    REAL(8),INTENT(OUT)             :: rOutputDates(:),rOutputValues(:,:)    !rOutputValues is in (timestep,column) format
    INTEGER,INTENT(OUT)             :: iDataTypes(:),inActualOutput,iStat
    
    IF (AppStream%lDefined) THEN    
        CALL AppStream%Me%GetBudget_TSData(iBudgetType,iLocationIndex,iCols,cBeginDate,cEndDate,cInterval,rFactLT,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,inActualOutput,iStat)
    ELSE
        iStat          = 0
        inActualOutput = 0
        iDataTypes     = -1
        rOutputDates   = 0.0
        rOutputValues  = 0.0
    END IF
           
  END SUBROUTINE GetBudget_TSData
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM NODE IDS
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetStrmNodeIDs(AppStream,iStrmNodeIDs)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(OUT)             :: iStrmNodeIDs(:)
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetStrmNodeIDs(iStrmNodeIDs)
    ENDIF
    
  END SUBROUTINE GetStrmNodeIDs
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM NODE ID GIVEN INDEX
  ! -------------------------------------------------------------
  FUNCTION GetStrmNodeID(AppStream,indx) RESULT(iStrmNodeID)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: indx
    INTEGER                         :: iStrmNodeID
    
    IF (AppStream%lDefined) THEN
        iStrmNodeID = AppStream%Me%GetStrmNodeID(indx)
    ELSE
        iStrmNodeID = 0
    ENDIF
    
  END FUNCTION GetStrmNodeID
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM INDEX GIVEN ID
  ! -------------------------------------------------------------
  PURE FUNCTION GetStrmNodeIndex(AppStream,iNodeID) RESULT(Index)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iNodeID
    INTEGER                         :: Index
    
    IF (AppStream%lDefined) THEN
        Index = AppStream%Me%GetStrmNodeIndex(iNodeID)
    ELSE
        Index = 0
    END IF
    
  END FUNCTION GetStrmNodeIndex
  
  
  ! -------------------------------------------------------------
  ! --- GET NAMES OF LOCATIONS FOR POST_PROCESSING
  ! -------------------------------------------------------------
  SUBROUTINE GetNames(AppStream,iLocationType,cNamesList)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iLocationType
    CHARACTER(LEN=*),INTENT(OUT)    :: cNamesList(:)  !Assumes array is previously dimensioned according to the number of locations
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetNames(iLocationType,cNamesList)
    ELSE
        cNamesList = ''
    END IF
    
  END SUBROUTINE GetNames
  
    
  ! -------------------------------------------------------------
  ! --- GET A LIST OF HYDROGRAPH TYPES AVAILABLE FOR RETRIEVAL
  ! -------------------------------------------------------------
  SUBROUTINE GetHydrographTypeList(AppStream,cHydTypeList,iHydLocationTypeList,cHydFileList)
    CLASS(AppStreamType),INTENT(IN)          :: AppStream
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cHydTypeList(:),cHydFileList(:)
    INTEGER,ALLOCATABLE,INTENT(OUT)          :: iHydLocationTypeList(:)
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetHydrographTypeList(cHydTypeList,iHydLocationTypeList,cHydFileList)
    ELSE
        ALLOCATE(cHydTypeList(0) , iHydLocationTypeList(0) , cHydFileList(0))
    END IF
        
  END SUBROUTINE GetHydrographTypeList
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF HYDROGRAPHS PRINTED
  ! -------------------------------------------------------------
  FUNCTION GetNHydrographs(AppStream) RESULT(NHydrographs)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER                         :: NHydrographs
    
    IF (AppStream%lDefined) THEN
        NHydrographs = AppStream%Me%StrmHyd%GetNHydrographs()
    ELSE
        NHydrographs = 0
    END IF

  END FUNCTION GetNHydrographs
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM NODE IDS WHERE HYDROGRAPHS AREPRINTED
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetHydrographIDs(AppStream,IDs)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(OUT)             :: IDs(:)
    
    !Localk variables
    INTEGER,ALLOCATABLE :: iStrmNodeIDs(:)
    
    IF (AppStream%lDefined) THEN
        !Return if the size of IDs array is zero
        IF (SIZE(IDs) .EQ. 0) RETURN
    
        ALLOCATE (iStrmNodeIDs(AppStream%Me%NStrmNodes))
        CALL AppStream%Me%GetStrmNodeIDs(iStrmNodeIDs)
        CALL AppStream%Me%StrmHyd%GetHydrographNodes(IDs)
        
        IDs = iStrmNodeIDs(IDs)
        
    END IF

  END SUBROUTINE GetHydrographIDs
  
  
  ! -------------------------------------------------------------
  ! --- GET COORDINATES OF HYDROGRAPHS PRINTED
  ! -------------------------------------------------------------
  SUBROUTINE GetHydrographCoordinates(AppStream,StrmGWConnector,GridX,GridY,XHyd,YHyd)
    CLASS(AppStreamType),INTENT(IN)      :: AppStream
    TYPE(StrmGWConnectorType),INTENT(IN) :: StrmGWConnector
    REAL(8),INTENT(IN)                   :: GridX(:),GridY(:)
    REAL(8),INTENT(OUT)                  :: XHyd(:),YHyd(:)
    
    !Local variables
    INTEGER,ALLOCATABLE :: iGWNodes(:)
    
    !Return if streams are not modeled
    IF (.NOT. AppStream%lDefined) RETURN
        
    !Get the corresponding gw nodes
    CALL StrmGWConnector%GetAllGWNodes(iGWNodes)
    
    CALL AppStream%Me%StrmHyd%GetCoordinates(iGWNodes,GridX,GridY,XHyd,YHyd)

  END SUBROUTINE GetHydrographCoordinates
  
  
  ! -------------------------------------------------------------
  ! --- GET DESTINATION FOR DIVERSIONS
  ! -------------------------------------------------------------
  SUBROUTINE GetDiversionDestination(AppStream,Destination)
    CLASS(AppStreamType),INTENT(IN)       :: AppStream
    TYPE(FlowDestinationType),ALLOCATABLE :: Destination(:)
    
    !Local variables
    INTEGER :: indx,ErrorCode
    
    !Copy the destinations diversion by diversion (what Supply_GetDestination does: gfortran mishandles
    !the component section Diver%Deli passed as a polymorphic array)
    IF (AppStream%lDefined) THEN
        DEALLOCATE (Destination , STAT=ErrorCode)
        ALLOCATE (Destination(AppStream%Me%AppDiverBypass%NDiver))
        DO indx=1,AppStream%Me%AppDiverBypass%NDiver
            Destination(indx) = AppStream%Me%AppDiverBypass%Diver(indx)%Deli%Destination
        END DO
    ELSE
        !Without streams, no diversions (callers take the SIZE of the list)
        DEALLOCATE (Destination , STAT=ErrorCode)
        ALLOCATE (Destination(0))
    END IF
    
  END SUBROUTINE GetDiversionDestination
  
  
  ! -------------------------------------------------------------
  ! --- GET DIVERSION IDs
  ! -------------------------------------------------------------
  PURE SUBROUTINE AppStream_GetDiversionIDs(AppStream,IDs)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(OUT)             :: IDs(:)
    
    IF (AppStream%lDefined) CALL AppStream%Me%GetDiversionIDs(IDs)
    
  END SUBROUTINE AppStream_GetDiversionIDs
  
  
  ! -------------------------------------------------------------
  ! --- GET DIVERSION SUPPLY SPECS
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetSupplySpecs(AppStream,DiverSpecs)
    CLASS(AppStreamType),INTENT(IN)          :: AppStream
    TYPE(SupplyType),ALLOCATABLE,INTENT(OUT) :: DiverSpecs(:)
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetSupplySpecs(DiverSpecs)
    ELSE
        ALLOCATE (DiverSpecs(0))
    END IF
    
  END SUBROUTINE GetSupplySpecs
  
    
  ! -------------------------------------------------------------
  ! --- GET RATING TABLE (STAGE VS. FLOW) AT A NODE
  ! -------------------------------------------------------------
  SUBROUTINE GetStageFlowRatingTable(AppStream,iNode,Stage,Flow)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iNode
    REAL(8),INTENT(OUT)             :: Stage(:),Flow(:)
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetStageFlowRatingTable(iNode,Stage,Flow)
    ELSE
        Stage = 0.0
        Flow  = 0.0
    END IF
    
  END SUBROUTINE GetStageFlowRatingTable
  
  
  ! -------------------------------------------------------------
  ! --- GET REACH DESTINATION
  ! -------------------------------------------------------------
  PURE FUNCTION GetReachOutflowDest(AppStream,iReach) RESULT(iDest)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iReach
    INTEGER                         :: iDest

    IF (AppStream%lDefined) THEN
        iDest = AppStream%Me%GetReachOutflowDest(iReach)
    ELSE
        iDest = -1
    END IF
    
  END FUNCTION GetReachOutflowDest

  
  ! -------------------------------------------------------------
  ! --- GET REACH DESTINATION TYPE
  ! -------------------------------------------------------------
  PURE FUNCTION GetReachOutflowDestType(AppStream,iReach) RESULT(iDestType)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iReach
    INTEGER                         :: iDestType
    
    IF (AppStream%lDefined) THEN
        iDestType = AppStream%Me%GetReachOutflowDestType(iReach)
    ELSE
        iDestType = -1
    END IF
    
  END FUNCTION GetReachOutflowDestType


  ! -------------------------------------------------------------
  ! --- GET NUMBER OF STREAM NODES IN A REACH DEFINED WITH ITS INDEX
  ! -------------------------------------------------------------
  PURE FUNCTION GetReachNNodes(AppStream,iReach) RESULT(iNNodes)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iReach
    INTEGER                         :: iNNodes
    
    IF (AppStream%lDefined) THEN
        iNNodes = Appstream%Me%GetReachNNodes(iReach)
    ELSE
        iNNodes = 0
    END IF
    
  END FUNCTION GetReachNNodes

  
  ! -------------------------------------------------------------
  ! --- GET DOWNSTREAM NODE FOR A REACH
  ! -------------------------------------------------------------
  PURE FUNCTION GetReachDownstrmNode(AppStream,iReach) RESULT(iNode)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iReach
    INTEGER                         :: iNode

    IF (AppStream%lDefined) THEN
        iNode = Appstream%Me%GetReachDownstrmNode(iReach)
    ELSE
        iNode = 0
    END IF
    
  END FUNCTION GetReachDownstrmNode
    

  ! -------------------------------------------------------------
  ! --- GET UPSTREAM NODE FLAGS FOR ALL STREAM NODES
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetUpstrmNodeFlags(AppStream,lUpstrmNode)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    LOGICAL,INTENT(OUT)             :: lUpstrmNode(:)
    
    IF (AppStream%lDefined) THEN
        lUpstrmNode = Appstream%Me%GetUpstrmNodeFlags()
    ELSE
        lUpstrmNode = .FALSE.
    END IF
    
  END SUBROUTINE GetUpstrmNodeFlags

  
  ! -------------------------------------------------------------
  ! --- GET UPSTREAM NODE FOR A REACH
  ! -------------------------------------------------------------
  PURE FUNCTION GetReachUpstrmNode(AppStream,iReach) RESULT(iNode)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iReach
    INTEGER                         :: iNode
    
    IF (AppStream%lDefined) THEN
        iNode = Appstream%Me%GetReachUpstrmNode(iReach)
    ELSE
        iNode = 0
    END IF
    
  END FUNCTION GetReachUpstrmNode
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM NODES FOR A GIVEN REACH 
  ! -------------------------------------------------------------
  SUBROUTINE GetReachStrmNodes(AppStream,iReach,iStrmNodes,iStat)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iReach
    INTEGER,ALLOCATABLE             :: iStrmNodes(:)
    INTEGER,INTENT(OUT)             :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+17),PARAMETER :: ThisProcedure = ModName // 'GetReachStrmNodes'
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetReachStrmNodes(iReach,iStrmNodes,iStat)
    ELSE
        CALL AppStream%Logger%SetLastMessage('Streams are not defined to retrieve stream node IDs for a given reach!',f_iFatal,ThisProcedure)
        iStat = -1
    END IF
    
  END SUBROUTINE GetReachStrmNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF ALL REACHES WITHIN THE NETWORK UPSTREAM FROM A REACH GIVEN WITH ITS INDEX
  ! --- Note: Must be used after reach network is compiled
  ! -------------------------------------------------------------
  FUNCTION GetNReaches_InUpstrmNetwork(AppStream,iReach) RESULT(iNReaches)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iReach
    INTEGER                         :: iNReaches
    
    !Return if AppStream object is not instantiated
    IF (.NOT. AppStream%lDefined) THEN
        iNReaches = 0
        RETURN
    END IF
    
    !Get number of reaches upstream
    iNReaches = AppStream%Me%GetNReaches_InUpstrmNetwork(iReach)
    
  END FUNCTION GetNReaches_InUpstrmNetwork
  
  
  ! -------------------------------------------------------------
  ! --- GET ALL REACH NETWORK UPSTREAM FROM A REACH GIVEN WITH ITS INDEX
  ! --- Note: Must be used after reach network is compiled
  ! -------------------------------------------------------------
  SUBROUTINE GetReaches_InUpstrmNetwork(AppStream,iReach,iUpstrmReaches)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iReach
    INTEGER,ALLOCATABLE             :: iUpstrmReaches(:)
    
    !Return if AppStream object is not instantiated
    IF (.NOT. AppStream%lDefined) THEN
        ALLOCATE(iUpstrmReaches(0))
        RETURN
    END IF
    
    !Get reaches upstream
    CALL AppStream%Me%GetReaches_InUpstrmNetwork(iReach,iUpstrmReaches)
    
  END SUBROUTINE GetReaches_InUpstrmNetwork
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF REACHES IMMEDIATELY UPSTREAM OF A GIVEN REACH
  ! --- Note: Must be used after reach network is compiled
  ! -------------------------------------------------------------
  FUNCTION GetReachNUpstrmReaches(AppStream,iReach) RESULT(iNReaches)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iReach
    INTEGER                         :: iNReaches
    
    !Return if AppStream object is not instantiated
    IF (.NOT. AppStream%lDefined) THEN
        iNReaches = 0
        RETURN
    END IF
    
    !Get number of reaches upstream
    iNReaches = AppStream%Me%GetReachNUpstrmReaches(iReach)
    
  END FUNCTION GetReachNUpstrmReaches
  
  
  ! -------------------------------------------------------------
  ! --- GET REACHES IMMEDIATELY UPSTREAM OF A GIVEN REACH
  ! --- Note: Must be used after reach network is compiled
  ! -------------------------------------------------------------
  SUBROUTINE GetReachUpstrmReaches(AppStream,iReach,iUpstrmReaches)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iReach
    INTEGER,ALLOCATABLE             :: iUpstrmReaches(:)
    
    !Return if AppStream object is not instantiated
    IF (.NOT. AppStream%lDefined) THEN
        ALLOCATE(iUpstrmReaches(0))
        RETURN
    END IF
    
    !Get reaches upstream
    CALL AppStream%Me%GetReachUpstrmReaches(iReach,iUpstrmReaches)
    
  END SUBROUTINE GetReachUpstrmReaches
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM NODE CONNECTIVITY
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmConnectivity(AppStream,StrmConnectivity)
    CLASS(AppStreamType),INTENT(IN)        :: AppStream
    TYPE(ConnectivityListType),ALLOCATABLE :: StrmConnectivity(:)
    
    !Local variables
    INTEGER :: indxNode
    
    IF (AppStream%lDefined) THEN
        ALLOCATE (StrmConnectivity(AppStream%Me%NStrmNodes))
        DO indxNode=1,AppStream%Me%NStrmNodes
            CALL AppStream%Me%GetUpstrmNodes(indxNode,StrmConnectivity(indxNode)%ConnectedNodes)
            StrmConnectivity(indxNode)%nConnectedNodes = SIZE(StrmConnectivity(indxNode)%ConnectedNodes)
        END DO
    ELSE
        ALLOCATE (StrmConnectivity(0))
    END IF
    
  END SUBROUTINE GetStrmConnectivity
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF STREAM NODES DRAINING INTO A NODE
  ! -------------------------------------------------------------
  FUNCTION GetNUpstrmNodes(AppStream,iStrmNode) RESULT(iNNodes)
     CLASS(AppStreamType),INTENT(IN) :: AppStream
     INTEGER,INTENT(IN)              :: iStrmNode
     INTEGER                         :: iNNodes
     
    IF (AppStream%lDefined) THEN
        iNNodes = AppStream%Me%GetNUpstrmNodes(iStrmNode) 
    ELSE
        iNNodes = 0
    END IF
    
  END FUNCTION GetNUpstrmNodes
     
     
  ! -------------------------------------------------------------
  ! --- GET STREAM NODE INDICES FLOWING INTO ANOTHER NODE
  ! -------------------------------------------------------------
  SUBROUTINE GetUpstrmNodes(AppStream,iStrmNode,iUpstrmNodes)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iStrmNode
    INTEGER,ALLOCATABLE             :: iUpstrmNodes(:)
    
    !Local variables
    INTEGER :: ErrorCode
    
    !Initailize
    DEALLOCATE (iUpstrmNodes , STAT=ErrorCode)
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetUpstrmNodes(iStrmNode,iUpstrmNodes) 
    ELSE
        ALLOCATE (iUpstrmNodes(0))
    END IF
    
  END SUBROUTINE GetUpstrmNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET SUPPLY ADJUSTMENT RELATED DATA
  ! -------------------------------------------------------------
  SUBROUTINE GetSupplyAdjustData(AppStream,iDiverRank,iColAdjust,DeliRequired,DeliMax,DeliActual,IrigFracs)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(OUT)             :: iDiverRank(:),iColAdjust(:)
    REAL(8),INTENT(OUT)             :: DeliRequired(:),DeliMax(:),DeliActual(:),IrigFracs(:)
    
    IF (AppStream%lDefined) CALL AppStream%Me%GetSupplyAdjustData(iDiverRank,iColAdjust,DeliRequired,DeliMax,DeliActual,IrigFracs)
    
  END SUBROUTINE GetSupplyAdjustData
  
  
  ! -------------------------------------------------------------
  ! --- GET DELIVERY SUPPLY TO ELEMENTS
  ! -------------------------------------------------------------
  SUBROUTINE GetSupply(AppStream,DeliDestConnector,Supply_Ag,Supply_Urb)
    CLASS(AppStreamType),INTENT(IN)                 :: AppStream
    TYPE(SupplyDestinationConnectorType),INTENT(IN) :: DeliDestConnector
    REAL(8),INTENT(OUT)                             :: Supply_Ag(:),Supply_Urb(:)
    
    IF (AppStream%lDefined) CALL AppStream%Me%GetSupply(DeliDestConnector,Supply_Ag,Supply_Urb)
    
  END SUBROUTINE GetSupply
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM CONNECTIVITY IN TERMS OF GW NODES AS A SET OF COMPLEX NUMBERS 
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmConnectivityInGWNodes(AppStream,StrmGWConnector,Connectivity)
    CLASS(AppStreamType),INTENT(IN)      :: AppStream
    TYPE(StrmGWConnectorType),INTENT(IN) :: StrmGWConnector
    COMPLEX,ALLOCATABLE,INTENT(OUT)      :: Connectivity(:)
    
    !Without streams, an empty list (callers pass it on as an array)
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetStrmConnectivityInGWNodes(StrmGWConnector,Connectivity)
    ELSE
        ALLOCATE (Connectivity(0))
    END IF
    
  END SUBROUTINE GetStrmConnectivityInGWNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET ELEMENTS THAT RECEIVE RECOVERABLE LOSSES
  ! -------------------------------------------------------------
  SUBROUTINE GetElemsWithRecvLoss(AppStream,iSource,Elems)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iSource
    INTEGER,ALLOCATABLE,INTENT(OUT) :: Elems(:)
    
    !Without streams, an empty list (callers pass it on as an array)
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetElemsWithRecvLoss(iSource,Elems)
    ELSE
        ALLOCATE (Elems(0))
    END IF
    
  END SUBROUTINE GetElemsWithRecvLoss
  
  
  ! -------------------------------------------------------------
  ! --- GET SUBREGIONAL RECOVERABLE LOSSES
  ! -------------------------------------------------------------
  PURE FUNCTION GetSubregionalRecvLosses(AppStream,AppGrid) RESULT(RecvLosses)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    TYPE(AppGridType),INTENT(IN)    :: AppGrid
    REAL(8)                         :: RecvLosses(AppGrid%NSubregions)
    
    IF (AppStream%lDefined) THEN
        RecvLosses = AppStream%Me%GetSubregionalRecvLosses(AppGrid)
    ELSE
        RecvLosses = 0.0
    END IF
    
  END FUNCTION GetSubregionalRecvLosses
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF RATING TABLE POINTS AT A STREAM NODE
  ! -------------------------------------------------------------
  PURE FUNCTION GetNRatingTablePoints(AppStream,iStrmNode) RESULT(N)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iStrmNode
    INTEGER                         :: N
    
    IF (.NOT. AppStream%lDefined) THEN
        N = 0
        RETURN
    END IF
    
    IF (iStrmNode .GT. 0) THEN
      IF (iStrmNode .LE. AppStream%Me%NStrmNodes) N = AppStream%Me%GetNRatingTablePoints(iStrmNode)
    ELSE
      N = 0
    END IF
    
  END FUNCTION GetNRatingTablePoints


  ! -------------------------------------------------------------
  ! --- GET BOTTOM ELEVATIONS
  ! -------------------------------------------------------------
  SUBROUTINE GetBottomElevations(AppStream,lModel_ForInquiry_Defined,BottomElev,iStat)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    LOGICAL,INTENT(IN)              :: lModel_ForInquiry_Defined
    REAL(8),INTENT(INOUT)           :: BottomElev(:)
    INTEGER,INTENT(OUT)             :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+19),PARAMETER :: ThisProcedure = ModName // 'GetBottomElevations'

    iStat = 0
    IF (AppStream%lDefined)  THEN
        IF (lModel_ForInquiry_Defined) THEN
            SELECT TYPE (p => AppStream%Me)
                TYPE IS (AppStream_v50_Type)
                    CALL AppStream%Logger%SetLastMessage('Model is instantiated only partially. Stream bottom elevations for Stream Package Component v5.0 cannot be retrieved from a partially instantiated model.',f_iWarn,ThisProcedure)
                    BottomElev = 0.0
                    iStat      = -1
                CLASS DEFAULT
                    BottomElev = AppStream%Me%GetBottomElevations()
                    iStat      = 0
            END SELECT
        ELSE
            BottomElev = AppStream%Me%GetBottomElevations()
            iStat      = 0
        END IF
    END IF
    
  END SUBROUTINE GetBottomElevations
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM FLOWS
  ! -------------------------------------------------------------
  SUBROUTINE GetFlows(AppStream,Flows)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    REAL(8),INTENT(INOUT)           :: Flows(:)
    
    IF (AppStream%lDefined) CALL AppStream%Me%GetFlows(Flows)
    
  END SUBROUTINE GetFlows
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM FLOW AT A NODE
  ! -------------------------------------------------------------
  PURE FUNCTION GetFlow(AppStream,iStrmNode) RESULT(Flow)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iStrmNode
    REAL(8)                         :: Flow
    
    IF (AppStream%lDefined) THEN
        Flow = AppStream%Me%GetFlow(iStrmNode)
    ELSE
        Flow = 0.0
    END IF
    
  END FUNCTION GetFlow
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM INFLOWS AT SOME INFLOWS
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetInflows_AtSomeInflows(AppStream,iInflows,rInflows)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iInflows(:)
    REAL(8),INTENT(OUT)             :: rInflows(:)
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetInflows_AtSomeInflows(iInflows,rInflows)
    ELSE
        rInflows = 0.0
    END IF
       
  END SUBROUTINE GetInflows_AtSomeInflows
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM INFLOWS AT A SET OF NODES
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetInflows_AtSomeNodes(AppStream,iStrmNodes,rInflows)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iStrmNodes(:)
    REAL(8),INTENT(OUT)             :: rInflows(:)
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetInflows_AtSomeNodes(iStrmNodes,rInflows)
    ELSE
        rInflows = 0.0
    END IF
    
  END SUBROUTINE GetInflows_AtSomeNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM INFLOW AT A NODE
  ! -------------------------------------------------------------
  PURE FUNCTION GetInflow_AtANode(AppStream,iStrmNode) RESULT(rInflow)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iStrmNode
    REAL(8)                         :: rInflow
    
    IF (AppStream%lDefined) THEN
        rInflow = AppStream%Me%GetInflow_AtANode(iStrmNode)
    ELSE
        rInflow = 0.0
    END IF
    
  END FUNCTION GetInflow_AtANode
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF INFLOWS
  ! -------------------------------------------------------------
  PURE FUNCTION GetNInflows(AppStream) RESULT(iNInflows)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER                         :: iNInflows
    
    IF (AppStream%lDefined) THEN
        iNInflows = AppStream%Me%GetNInflows()
    ELSE
        iNInflows = 0
    END IF
    
  END FUNCTION GetNInflows
  
  
  ! -------------------------------------------------------------
  ! --- GET INFLOW NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetInflowNodes(AppStream,iNodes)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,ALLOCATABLE             :: iNodes(:)
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetInflowNodes(iNodes)
    ELSE
        ALLOCATE (iNodes(0))
    END IF
    
  END SUBROUTINE GetInflowNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET INFLOW IDs
  ! -------------------------------------------------------------
  SUBROUTINE GetInflowIDs(AppStream,IDs)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,ALLOCATABLE             :: IDs(:)
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetInflowIDs(IDs)
    ELSE
        ALLOCATE (IDs(0))
    END IF
    
  END SUBROUTINE GetInflowIDs
  
  
  ! -------------------------------------------------------------
  ! --- GET THE REACH IDs EACH BYPASS TAKES WATER FROM AND DELIVERS IT TO
  ! -------------------------------------------------------------
  SUBROUTINE GetBypassReachIDs(AppStream,iOutReachIDs,iInReachIDs)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,ALLOCATABLE,INTENT(OUT) :: iOutReachIDs(:),iInReachIDs(:)
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetBypassReachIDs(iOutReachIDs,iInReachIDs)
    ELSE
        ALLOCATE (iOutReachIDs(0) , iInReachIDs(0))
    END IF
    
  END SUBROUTINE GetBypassReachIDs
  
  
  ! -------------------------------------------------------------
  ! --- SET DATA THAT THE SIMULATION INPUT FILES WOULD GIVE THE MODEL FOR 
  ! --- INQUIRY BUILT FROM ITS DATA FILE: reach routing order with the bypasses,
  ! --- inflow IDs and the nodes they flow into
  ! -------------------------------------------------------------
  SUBROUTINE SetInquiryDataFromFile(AppStream,iBypassOutReachIDs,iBypassInReachIDs,iInflowIDs,iInflowNodes,iStat)
    CLASS(AppStreamType) :: AppStream
    INTEGER,INTENT(IN)   :: iBypassOutReachIDs(:),iBypassInReachIDs(:),iInflowIDs(:),iInflowNodes(:)
    INTEGER,INTENT(OUT)  :: iStat
    
    iStat = 0
    IF (.NOT. AppStream%lDefined) RETURN
    CALL AppStream%Me%OrderReachesForBypasses(iBypassOutReachIDs,iBypassInReachIDs,iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL AppStream%Me%SetInflowLocations(iInflowIDs,iInflowNodes)
    
  END SUBROUTINE SetInquiryDataFromFile
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM HEADS
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetHeads(AppStream,Heads)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    REAL(8),INTENT(INOUT)           :: Heads(:)
    
    IF (AppStream%lDefined) CALL AppStream%Me%GetHeads(Heads)
    
  END SUBROUTINE GetHeads
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM STAGES
  ! -------------------------------------------------------------
  SUBROUTINE GetStages(AppStream,lModel_ForInquiry_Defined,Stages,iStat)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    LOGICAL,INTENT(IN)              :: lModel_ForInquiry_Defined
    REAL(8),INTENT(INOUT)           :: Stages(:)
    INTEGER,INTENT(OUT)             :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+9),PARAMETER :: ThisProcedure = ModName // 'GetStages'
    INTEGER                               :: NStrmNodes
    REAL(8),ALLOCATABLE                   :: Heads(:),BottomElev(:)

    iStat = 0
    IF (AppStream%lDefined) THEN
        IF (lModel_ForInquiry_Defined) THEN
            SELECT TYPE (p => AppStream%Me)
                TYPE IS (AppStream_v50_Type)
                    CALL AppStream%Logger%SetLastMessage('Model is instantiated only partially. Stream stages for Stream Package Component v5.0 cannot be retrieved from a partially instantiated model.',f_iWarn,ThisProcedure)
                    Stages = 0.0
                    iStat  = -1
                CLASS DEFAULT
                    !Stream heads are not part of a model built from the inquiry data file
                    IF (.NOT. ALLOCATED(AppStream%Me%State)) THEN
                        CALL AppStream%Logger%SetLastMessage('Model is instantiated only partially. Stream stages cannot be retrieved from a partially instantiated model.',f_iWarn,ThisProcedure)
                        Stages = 0.0
                        iStat  = -1
                        RETURN
                    END IF
                    NStrmNodes = AppStream%GetNStrmNodes()
                    ALLOCATE (Heads(NStrmNodes) , BottomElev(NStrmNodes))
                    CALL AppStream%GetHeads(Heads)
                    CALL AppStream%GetBottomElevations(lModel_ForInquiry_Defined,BottomElev,iStat)
                    Stages = Heads - BottomElev
                    iStat  = 0
            END SELECT
        ELSE
            NStrmNodes = AppStream%GetNStrmNodes()
            ALLOCATE (Heads(NStrmNodes) , BottomElev(NStrmNodes))
            CALL AppStream%GetHeads(Heads)
            CALL AppStream%GetBottomElevations(lModel_ForInquiry_Defined,BottomElev,iStat)
            Stages = Heads - BottomElev
        END IF
    END IF
    
  END SUBROUTINE GetStages
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM HEAD AT A NODE
  ! -------------------------------------------------------------
  PURE FUNCTION GetHead_AtOneNode(AppStream,iNode,lPrevious) RESULT(Head)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iNode
    LOGICAL,INTENT(IN)              :: lPrevious
    REAL(8)                         :: Head
    
    IF (AppStream%lDefined) Head = AppStream%Me%GetHead_AtOneNode(iNode,lPrevious)
    
  END FUNCTION GetHead_AtOneNode
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM-GW INTERACTION GIVEN A STREAM FLOW AT A NODE
  ! -------------------------------------------------------------
  FUNCTION GetStrmGWFlow_GivenStrmFlow(AppStream,iStrmNode,rStrmFlow,rGWHeads,StrmGWConnector) RESULT(rStrmGWFlow)
    CLASS(AppStreamType),INTENT(IN)      :: AppStream
    INTEGER,INTENT(IN)                   :: iStrmNode
    REAL(8),INTENT(IN)                   :: rStrmFlow,rGWHeads(:,:)
    TYPE(StrmGWConnectorType),INTENT(IN) :: StrmGWConnector
    REAL(8)                              :: rStrmGWFlow
    
    IF (AppStream%lDefined) rStrmGWFlow = AppStream%Me%GetStrmGWFlow_GivenStrmFlow(iStrmNode,rStrmFlow,rGWHeads,StrmGWConnector)
    
  END FUNCTION GetStrmGWFlow_GivenStrmFlow
  
    
  ! -------------------------------------------------------------
  ! --- GET SUPPLY ADJUSTMENT FLAGS
  ! -------------------------------------------------------------
  SUBROUTINE GetiColAdjust(AppStream,iColAdjust)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(OUT)             :: iColAdjust(:)
    
    CALL AppStream%Me%GetiColAdjust(iColAdjust)
        
  END SUBROUTINE GetiColAdjust


  ! -------------------------------------------------------------
  ! --- GET MAXIMUM VALUE OF THE DELIVERY RANKS
  ! -------------------------------------------------------------
  PURE FUNCTION GetMaxDiversionRank(AppStream) RESULT(iMaxRank)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER                         :: iMaxRank
    
    iMaxRank = AppStream%Me%GetMaxDiversionRank()
    
  END FUNCTION GetMaxDiversionRank
  
  
  ! -------------------------------------------------------------
  ! --- GET ELEMENT LEVEL RECOVERABLE LOSSES
  ! -------------------------------------------------------------
  FUNCTION GetElemRecvLosses(AppStream,NElements,iSource) RESULT(ElemRecvLosses)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: NElements,iSource
    REAL(8)                         :: ElemRecvLosses(NElements)
    
    IF (AppStream%lDefined) THEN
        ElemRecvLosses = AppStream%Me%GetElemRecvLosses(NElements,iSource)
    ELSE
        ElemRecvLosses = 0.0
    END IF
    
  END FUNCTION GetElemRecvLosses
  
  
  ! -------------------------------------------------------------
  ! --- GET THE NUMBER OF DIVERSIONS
  ! -------------------------------------------------------------
  PURE FUNCTION GetNDiver(AppStream) RESULT(NDiver)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER                         :: NDiver
    
    IF (AppStream%lDefined) THEN
        NDiver = AppStream%Me%GetNDiver()
    ELSE
        NDiver = 0
    END IF
    
  END FUNCTION GetNDiver
  
  
  ! -------------------------------------------------------------
  ! --- GET THE NUMBER OF BYPASSES
  ! -------------------------------------------------------------
  PURE FUNCTION GetNBypass(AppStream) RESULT(NBypass)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER                         :: NBypass
    
    IF (AppStream%lDefined) THEN
        NBypass = AppStream%Me%GetNBypass()
    ELSE
        NBypass = 0
    END IF
    
  END FUNCTION GetNBypass
  
  
  ! -------------------------------------------------------------
  ! --- GET THE NUMBER OF REACHES
  ! -------------------------------------------------------------
  PURE FUNCTION GetNReaches(AppStream) RESULT(NReaches)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER                         :: NReaches
    
    IF (AppStream%lDefined) THEN
        NReaches = AppStream%Me%GetNReaches()
    ELSE
        NReaches = 0
    END IF
    
  END FUNCTION GetNReaches
  
  
  ! -------------------------------------------------------------
  ! --- GET THE NUMBER OF STREAM NODES
  ! -------------------------------------------------------------
  PURE FUNCTION GetNStrmNodes(AppStream) RESULT(NStrmNodes)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER                         :: NStrmNodes
    
    IF (AppStream%lDefined) THEN
        NStrmNodes = AppStream%Me%GetNStrmNodes()
    ELSE
        NStrmNodes = 0
    END IF
    
  END FUNCTION GetNStrmNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET DIVERSION/DELIVERY IDS
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetDiversionIDs(AppStream,IDs)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(OUT)             :: IDs(:)
    
    IF (AppStream%lDefined) CALL AppStream%Me%GetDiversionIDs(IDs)
    
  END SUBROUTINE GetDiversionIDs
  
  
  ! -------------------------------------------------------------
  ! --- GET BYPASS IDS
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetBypassIDs(AppStream,IDs)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(OUT)             :: IDs(:)
    
    IF (AppStream%lDefined) CALL AppStream%Me%GetBypassIDs(IDs)
    
  END SUBROUTINE GetBypassIDs
  
  
  ! -------------------------------------------------------------
  ! --- GET BYPASS/DIVERSION ORIGIN AND DESTINATION DATA
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetBypassDiverOriginDestData(AppStream,lIsBypass,iBypassOrDiver,iNodeExport,iDestType,iDest)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    LOGICAL,INTENT(IN)              :: lIsBypass
    INTEGER,INTENT(IN)              :: iBypassOrDiver
    INTEGER,INTENT(OUT)             :: iNodeExport,iDestType,iDest
    
    IF (AppStream%lDefined) CALL AppStream%Me%GetBypassDiverOriginDestData(lIsBypass,iBypassOrDiver,iNodeExport,iDestType,iDest)
    
  END SUBROUTINE GetBypassDiverOriginDestData
  

  ! -------------------------------------------------------------
  ! --- GET NET FLOW FROM A BYPASS (AFTER RECOVERABLE AND NON-RECOVERABLE LOSSES ARE TAKEN OUT)
  ! -------------------------------------------------------------
  PURE FUNCTION GetBypassReceived_FromABypass(AppStream,iBypass) RESULT(rFlow)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iBypass
    REAL(8)                         :: rFlow
    
    IF (AppStream%lDefined) THEN
        rFlow = AppStream%Me%GetBypassReceived_FromABypass(iBypass)
    ELSE
        rFlow = 0.0
    END IF
    
  END FUNCTION GetBypassReceived_FromABypass
  
  
  ! -------------------------------------------------------------
  ! --- GET NET BYPASS INFLOWS AT ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetNetBypassInflows(AppStream,rBPInflows)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    REAL(8),INTENT(OUT)             :: rBPInflows(:)
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetNetBypassInflows(rBPInflows)
    ELSE
        rBPInflows = 0.0
    END IF
    
  END SUBROUTINE GetNetBypassInflows
  
  
  ! -------------------------------------------------------------
  ! --- GET BYPASS INFLOWS AT ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetStrmBypassInflows(AppStream,rBPInflows)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    REAL(8),INTENT(OUT)             :: rBPInflows(:)
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetStrmBypassInflows(rBPInflows)
    ELSE
        rBPInflows = 0.0
    END IF
    
  END SUBROUTINE GetStrmBypassInflows
  
  
  ! -------------------------------------------------------------
  ! --- GET BYPASS OUTFLOWS FOR ALL BYPASSES
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetBypassOutflows(AppStream,rOutflows)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    REAL(8),INTENT(OUT)             :: rOutflows(:)
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%GetBypassOutflows(rOutflows)
    ELSE
        rOutflows = 0.0
    END IF
    
  END SUBROUTINE GetBypassOutflows
  
  
  ! -------------------------------------------------------------
  ! --- GET BYPASS RECOVERABLE LOSS FACTOR
  ! -------------------------------------------------------------
  FUNCTION GetBypassRecoverableLossFactor(AppStream,iBypass) RESULT(rFactor)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iBypass
    REAL(8)                         :: rFactor
    
    IF (AppStream%lDefined) THEN
        rFactor = AppStream%Me%AppDiverBypass%GetBypassRecoverableLossFactor(iBypass)
    ELSE
        rFactor = 0.0
    END IF
    
  END FUNCTION GetBypassRecoverableLossFactor
  
  
  ! -------------------------------------------------------------
  ! --- GET BYPASS NON-RECOVERABLE LOSS FACTOR
  ! -------------------------------------------------------------
  FUNCTION GetBypassNonRecoverableLossFactor(AppStream,iBypass) RESULT(rFactor)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iBypass
    REAL(8)                         :: rFactor
    
    IF (AppStream%lDefined) THEN
        rFactor = AppStream%Me%AppDiverBypass%GetBypassNonRecoverableLossFactor(iBypass)
    ELSE
        rFactor = 0.0
    END IF
    
  END FUNCTION GetBypassNonRecoverableLossFactor
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM REACH IDS
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetReachIDs(AppStream,IDs)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(OUT)             :: IDs(:)
    
    IF (AppStream%lDefined) CALL AppStream%Me%GetReachIDs(IDs)
    
  END SUBROUTINE GetReachIDs
  
  
  ! -------------------------------------------------------------
  ! --- CONVERT STREAM REACH ID TO INDEX
  ! -------------------------------------------------------------
  PURE FUNCTION GetReachIndex(AppStream,iReachID) RESULT(Index)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iReachID
    INTEGER                         :: Index
    
    IF (AppStream%lDefined) THEN
        Index = AppStream%Me%GetReachIndex(iReachID)
    ELSE
        Index = 0
    END IF
    
  END FUNCTION GetReachIndex
  
  
  ! -------------------------------------------------------------
  ! --- GET REACHES FOR SOME STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE GetReaches_ForStrmNodes(AppStream,iStrmNodes,iReaches,iStat)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: iStrmNodes(:)
    INTEGER,INTENT(OUT)             :: iReaches(:),iStat
    
    !Return if no streams are defined
    IF (AppStream%iComponentVersion .EQ. 0) THEN
        iReaches = 0
        iStat    = 0
        RETURN
    END IF
    
    !Get reaches for stream nodes
    CALL AppStream%Me%GetReaches_ForStrmNodes(iStrmNodes,iReaches,iStat)
    
  END SUBROUTINE GetReaches_ForStrmNodes

    

  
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
  ! --- SET STREAM HEADS
  ! -------------------------------------------------------------
  SUBROUTINE SetHeads(AppStream,rHeads)
    CLASS(AppStreamType) :: AppStream
    REAL(8),INTENT(IN)   :: rHeads(:)
    
    IF (AppStream%lDefined) CALL AppStream%Me%SetHeads(rHeads)
        
  END SUBROUTINE SetHeads
  
  
  ! -------------------------------------------------------------
  ! --- SET DIVERSION READ
  ! -------------------------------------------------------------
  SUBROUTINE SetDiversionRead(AppStream,iDiver,rDiversion)
    CLASS(AppStreamType) :: AppStream
    INTEGER,INTENT(IN)   :: iDiver
    REAL(8),INTENT(IN)   :: rDiversion
    
    IF (AppStream%lDefined) CALL AppStream%Me%SetDiversionRead(iDiver,rDiversion) 
    
  END SUBROUTINE SetDiversionRead
  
  
  ! -------------------------------------------------------------
  ! --- SET SUPPLY SPECS
  ! -------------------------------------------------------------
  SUBROUTINE SetSupplySpecs(AppStream,DeliDestConnector,DeliRequired,IrigFracs,DeliToDest)
    CLASS(AppStreamType)                     :: AppStream
    TYPE(SupplyDestinationConnectorType)     :: DeliDestConnector
    REAL(8),INTENT(IN)                       :: DeliRequired(:),IrigFracs(:)
    TYPE(SupplyToDestinationType),INTENT(IN) :: DeliToDest(:)
    
    IF (AppStream%lDefined) CALL AppStream%Me%SetSupplySpecs(DeliDestConnector,DeliRequired,IrigFracs,DeliToDest)

  END SUBROUTINE SetSupplySpecs


  ! -------------------------------------------------------------
  ! --- GET REQUIRED DIVERSIONS AND REQUIRED DELIVERIES OF ALL DIVERSIONS
  ! -------------------------------------------------------------
  SUBROUTINE GetDiversionRequirements(AppStream,rDiverRequired,rDeliRequired)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    REAL(8),INTENT(OUT)             :: rDiverRequired(:),rDeliRequired(:)

    IF (AppStream%lDefined) CALL AppStream%Me%GetDiversionRequirements(rDiverRequired,rDeliRequired)

  END SUBROUTINE GetDiversionRequirements


  ! -------------------------------------------------------------
  ! --- RESTORE REQUIRED DIVERSIONS AND REQUIRED DELIVERIES (ACTUAL VALUES ARE NOT CHANGED)
  ! -------------------------------------------------------------
  SUBROUTINE RestoreDiversionRequirements(AppStream,rDiverRequired,rDeliRequired)
    CLASS(AppStreamType) :: AppStream
    REAL(8),INTENT(IN)   :: rDiverRequired(:),rDeliRequired(:)

    IF (AppStream%lDefined) CALL AppStream%Me%RestoreDiversionRequirements(rDiverRequired,rDeliRequired)

  END SUBROUTINE RestoreDiversionRequirements
  
  
  ! -------------------------------------------------------------
  ! --- SET DELIVERY IRRIGATION FRACTIONS
  ! -------------------------------------------------------------
  SUBROUTINE SetIrigFracsRead(AppStream,IrigFrac)
    CLASS(AppStreamType) :: AppStream
    REAL(8),INTENT(IN)   :: IrigFrac(:)
    
    IF (AppStream%lDefined) CALL AppStream%Me%SetIrigFracsRead(IrigFrac)
    
  END SUBROUTINE SetIrigFracsRead
  
  
  ! -------------------------------------------------------------
  ! --- SET STREAM FLOW IF STREAMS ARE NON-ROUTED
  ! -------------------------------------------------------------
  SUBROUTINE SetStreamFlow(AppStream,iStrmNode,rFlow,iStat)
    CLASS(AppStreamType) :: AppStream
    INTEGER,INTENT(IN)   :: iStrmNode
    REAL(8),INTENT(IN)   :: rFlow
    INTEGER,INTENT(OUT)  :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+13),PARAMETER :: ThisProcedure = ModName // 'SetStreamFlow'
    
    !Initialize
    iStat = 0
    
    IF (AppStream%lDefined) THEN
        !Make sure this is done only when streams are non-routed
        IF (AppStream%Me%lRouted) THEN
            CALL AppStream%Logger%SetLastMessage('Stream flows can only be assigned when streams are simulated as non-routed streams!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
        END IF
        CALL AppStream%Me%SetStrmFlow(iStrmNode,rFlow)
    END IF
    
  END SUBROUTINE SetStreamFlow
  
  
  ! -------------------------------------------------------------
  ! --- SET STREAM INFLOW AT A NODE
  ! -------------------------------------------------------------
  SUBROUTINE SetStreamInflow(AppStream,iStrmNode,rFlow,lAdd,iStat)
    CLASS(AppStreamType) :: AppStream
    INTEGER,INTENT(IN)   :: iStrmNode
    REAL(8),INTENT(IN)   :: rFlow
    LOGICAL,INTENT(IN)   :: lAdd
    INTEGER,INTENT(OUT)  :: iStat
    
    !Initialize
    iStat = 0
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%SetStreamInflow(iStrmNode,rFlow,lAdd)
    END IF
    
  END SUBROUTINE SetStreamInflow
  
  
  ! -------------------------------------------------------------
  ! --- SET BYPASS ORIGINATING FLOW AS WELL AS OTHER RELATED FLOWS
  ! -------------------------------------------------------------
  SUBROUTINE SetBypassFlows_AtABypass(AppStream,iBypass,rOriginatingFlow)
    CLASS(AppStreamType) :: AppStream
    INTEGER,INTENT(IN)   :: iBypass
    REAL(8),INTENT(IN)   :: rOriginatingFlow
    
    IF (AppStream%lDefined) CALL AppStream%Me%SetBypassFlows_AtABypass(iBypass,rOriginatingFlow) 
    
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
  ! --- READ RESTART DATA
  ! -------------------------------------------------------------
  SUBROUTINE ReadRestartData(AppStream,InFile,iStat)
    CLASS(AppStreamType)  :: AppStream
    TYPE(GenericFileType) :: InFile
    INTEGER,INTENT(OUT)   :: iStat
    
    IF (AppStream%Me%lRouted) THEN
        CALL AppStream%Me%ReadRestartData(InFile,iStat)
    ELSE
        iStat = 0
    END IF
    
  END SUBROUTINE ReadRestartData

  
  ! -------------------------------------------------------------
  ! --- READ APPLICATION STREAMS RELATED DATA
  ! -------------------------------------------------------------
  SUBROUTINE ReadTSData(AppStream,lDiverAdjusted,TimeStep,iDiversions,rDiversions,iStrmInflows,rStrmInflows,iBypasses,rBypasses,StrmLakeConnector,iStat)
    CLASS(AppStreamType)          :: AppStream
    LOGICAL,INTENT(IN)            :: lDiverAdjusted
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    INTEGER,INTENT(IN)            :: iDiversions(:),iStrmInflows(:),iBypasses(:)
    REAL(8),INTENT(IN)            :: rDiversions(:),rStrmInflows(:),rBypasses(:)
    TYPE(StrmLakeConnectorType)   :: StrmLakeConnector
    INTEGER,INTENT(OUT)           :: iStat
    
    iStat = 0
    
    IF (AppStream%lDefined) THEN
        IF (AppStream%Me%lRouted) THEN 
            CALL AppStream%Me%ReadTSData(lDiverAdjusted,TimeStep,iDiversions,rDiversions,iStrmInflows,rStrmInflows,iBypasses,rBypasses,StrmLakeConnector,iStat)
        END IF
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
  SUBROUTINE PrintRestartData(AppStream,OutFile)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    TYPE(GenericFileType)           :: OutFile
    
    IF (AppStream%Me%lRouted) CALL AppStream%Me%PrintRestartData(OutFile)
    
  END SUBROUTINE PrintRestartData
  
  
  ! -------------------------------------------------------------
  ! --- PRINT OUT SIMULATION RESULTS
  ! -------------------------------------------------------------
  SUBROUTINE PrintResults(AppStream,TimeStep,lEndOfSimulation,rGWReturnFlows,QTRIB,QROFF,QRTRN,QRPONDDRAIN,QTDRAIN,QRVET,StrmGWConnector,StrmLakeConnector)
    CLASS(AppStreamType)                   :: AppStream
    TYPE(TimeStepType),INTENT(IN)          :: TimeStep
    LOGICAL,INTENT(IN)                     :: lEndOfSimulation
    REAL(8),INTENT(IN)                     :: rGWReturnFlows(:),QTRIB(:),QROFF(:),QRTRN(:),QRPONDDRAIN(:),QTDRAIN(:),QRVET(:)
    TYPE(StrmGWConnectorType),INTENT(IN)   :: StrmGWConnector
    TYPE(StrmLakeConnectorType),INTENT(IN) :: StrmLakeConnector
    
    !Local variables
    REAL(8) :: BottomElevs(SIZE(QTRIB))
    
    IF (AppStream%lDefined) THEN
        IF (AppStream%Me%lRouted) THEN
            BottomElevs = AppStream%Me%GetBottomElevations()
            CALL AppStream%Me%PrintResults(TimeStep,lEndOfSimulation,rGWReturnFlows,QTRIB,QROFF,QRTRN,QRPONDDRAIN,QTDRAIN,QRVET,BottomElevs,StrmGWConnector,StrmLakeConnector)
        END IF
    END IF
    
  END SUBROUTINE PrintResults
  
  
  ! -------------------------------------------------------------
  ! --- WRITE PREPROCESSED DATA TO TEXT FILE
  ! -------------------------------------------------------------
  SUBROUTINE WriteDataToTextFile(AppStream,iGWNodeIDs,UNITLTOU,FACTLTOU,Stratigraphy,StrmGWConnector,iStat)
    CLASS(AppStreamType),INTENT(IN)      :: AppStream
    INTEGER,INTENT(IN)                   :: iGWNodeIDs(:)
    CHARACTER(LEN=*),INTENT(IN)          :: UNITLTOU
    REAL(8),INTENT(IN)                   :: FACTLTOU
    TYPE(StratigraphyType),INTENT(IN)    :: Stratigraphy
    TYPE(StrmGWConnectorType),INTENT(IN) :: StrmGWConnector
    INTEGER,INTENT(OUT)                  :: iStat
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%WriteDataToTextFile(iGWNodeIDs,UNITLTOU,FACTLTOU,Stratigraphy,StrmGWConnector,iStat)
    ELSE
        iStat = 0
    END IF
    
  END SUBROUTINE WriteDataToTextFile
  
  
  ! -------------------------------------------------------------
  ! --- WRITE PRE-PROCESSED DATA
  ! -------------------------------------------------------------
  SUBROUTINE WritePreprocessedData(AppStream,OutFile)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    TYPE(GenericFileType)           :: OutFile
    
    IF (AppStream%lDefined) THEN
        CALL Outfile%WriteData(AppStream%iComponentVersion)
        CALL AppStream%Me%WritePreprocessedData(OutFile)
    ELSE
        CALL Outfile%WriteData(0)
    END IF
    
  END SUBROUTINE WritePreprocessedData

  
  
  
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
  ! --- CONVERT REACH DESTINATION IDs TO INDICES (MAINLY FOR LAKE DESTINATIONS)
  ! -------------------------------------------------------------
  SUBROUTINE DestinationIDs_To_Indices(AppStream,iLakeIDs,iStat)
    CLASS(AppStreamType) :: AppStream
    INTEGER,INTENT(IN)   :: iLakeIDs(:)
    INTEGER,INTENT(OUT)  :: iStat
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%DestinationIDs_To_Indices(iLakeIDs,iStat)
    ELSE
        iStat = 0
    END IF
    
  END SUBROUTINE DestinationIDs_To_Indices
  
  
  ! -------------------------------------------------------------
  ! --- MODIFY HEADS USING DELTA_HEADS
  ! -------------------------------------------------------------
  SUBROUTINE UpdateHeads(AppStream,HDelta)
    CLASS(AppStreamType) :: AppStream
    REAL(8),INTENT(IN)   :: HDelta(:)
    
    IF (AppStream%lDefined) CALL AppStream%Me%UpdateHeads(HDelta)
    
  END SUBROUTINE UpdateHeads
  
  
  ! -------------------------------------------------------------
  ! --- CHECK IF DIVERSIONS ARE DEFINED
  ! -------------------------------------------------------------
  PURE FUNCTION IsDiversionsDefined(AppStream) RESULT(lDefined)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    LOGICAL                         :: lDefined
    
    IF (AppStream%GetNDiver() .GT. 0) THEN
        lDefined = .TRUE.
    ELSE
        lDefined = .FALSE.
    END IF

  END FUNCTION IsDiversionsDefined
  

  ! -------------------------------------------------------------
  ! --- CHECK IF ANY OF THE DIVERSIONS GO TO MODEL DOMAIN
  ! -------------------------------------------------------------
  PURE FUNCTION IsDiversionToModelDomain(AppStream) RESULT(lDest)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    LOGICAL                         :: lDest
    
    IF (AppStream%lDefined) THEN
        lDest = AppStream%Me%IsDiversionToModelDomain()
    ELSE
        lDest = .FALSE.
    END IF
  
  END FUNCTION IsDiversionToModelDomain
  

  ! -------------------------------------------------------------
  ! --- CHECK IF STREAMS ARE DEFINED
  ! -------------------------------------------------------------
  PURE FUNCTION IsDefined(AppStream) RESULT(lDefined)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    LOGICAL                         :: lDefined
    
    lDefined = AppStream%lDefined
  
  END FUNCTION IsDefined
  

  ! -------------------------------------------------------------
  ! --- CHECK IF STREAMS ARE ROUTED STREAMS
  ! -------------------------------------------------------------
  PURE FUNCTION IsRouted(AppStream) RESULT(lRouted)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    LOGICAL                         :: lRouted
    
    lRouted = AppStream%Me%lRouted
  
  END FUNCTION IsRouted
  

  ! -------------------------------------------------------------
  ! --- RESET IRRIGATION FRACTIONS TO THOSE READ FROM FILE
  ! -------------------------------------------------------------
  SUBROUTINE ResetIrigFracs(AppStream)
    CLASS(AppStreamType) :: AppStream
    
    IF (AppStream%lDefined) CALL AppStream%Me%ResetIrigFracs()

  END SUBROUTINE ResetIrigFracs
  
  
  ! -------------------------------------------------------------
  ! --- CONVERT STREAM FLOWS TO HEADS
  ! -------------------------------------------------------------
  SUBROUTINE ConvertFlowToElev(AppStream)
    CLASS(AppStreamType) :: AppStream
    
    IF (AppStream%lDefined) CALL AppStream%Me%ConvertFlowToElev()
    
  END SUBROUTINE ConvertFlowToElev
  
  
  ! -------------------------------------------------------------
  ! --- CONVERT TIME UNIT OF STREAMS RELATED ENTITIES
  ! -------------------------------------------------------------
  SUBROUTINE ConvertTimeUnit(AppStream,NewUnit)
    CLASS(AppStreamType)        :: AppStream
    CHARACTER(LEN=*),INTENT(IN) :: NewUnit
    
    IF (NewUnit .EQ. '') RETURN

    IF (AppStream%lDefined) CALL AppStream%Me%ConvertTimeUnit(NewUnit)
    
  END SUBROUTINE ConvertTimeUnit
  
  
  ! -------------------------------------------------------------
  ! --- MAKE SURE SUPPLY TO MEET DEMAND GOES TO MODELED DESTINATIONS
  ! -------------------------------------------------------------
  SUBROUTINE CheckSupplyDestinationConnection(AppStream,DeliDestConnector,iStat)
    CLASS(AppStreamType),INTENT(IN)                 :: AppStream
    TYPE(SupplyDestinationConnectorType),INTENT(IN) :: DeliDestConnector
    INTEGER,INTENT(OUT)                             :: iStat

    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%CheckSupplyDestinationConnection(DeliDestConnector,iStat)
    ELSE
        iStat = 0
    END IF
 
  END SUBROUTINE CheckSupplyDestinationConnection
  
  
  ! -------------------------------------------------------------
  ! --- RESET THE STREAM HEADS TO HEADS FROM PREVIOUS TIME STEP
  ! -------------------------------------------------------------
  SUBROUTINE ResetHeads(AppStream)
    CLASS(AppStreamType) :: AppStream
    
    IF (AppStream%lDefined) CALL AppStream%Me%ResetHeads()

  END SUBROUTINE ResetHeads


  ! -------------------------------------------------------------
  ! --- CALCULATE STREAM FLOWS
  ! -------------------------------------------------------------
  SUBROUTINE Simulate(AppStream,GWHeads,GWReturnFlow,Runoff,ReturnFlow,PondDrain,TributaryFlow,DrainInflows,RiparianET,ETData,RiparianETFrac,StrmGWConnector,StrmLakeConnector,Matrix,rWSA,iStrmFlowNodes,rStrmFlows)
    CLASS(AppStreamType)        :: AppStream
    REAL(8),INTENT(IN)          :: GWHeads(:,:),GWReturnFlow(:),Runoff(:),ReturnFlow(:),PondDrain(:),TributaryFlow(:),DrainInflows(:),RiparianET(:)
    TYPE(ETType),INTENT(IN)     :: ETData 
    REAL(8),INTENT(OUT)         :: RiparianETFrac(:)
    TYPE(StrmGWConnectorType)   :: StrmGWConnector
    TYPE(StrmLakeConnectorType) :: StrmLakeConnector
    TYPE(MatrixType)            :: Matrix
    REAL(8),OPTIONAL,INTENT(IN) :: rWSA(:),rStrmFlows(:)
    INTEGER,OPTIONAL,INTENT(IN) :: iStrmFlowNodes(:)
   
    IF (AppStream%lDefined) THEN
        IF (AppStream%Me%lRouted) THEN
            SELECT TYPE (p => AppStream%Me)
                TYPE IS (AppStream_v42_WSA_Type)
                    !Either WSA should be provided for scenerio runs...
                    IF (PRESENT(rWSA)) THEN
                        CALL p%Simulate_UsingWSA(rWSA,GWHeads,GWReturnFlow,Runoff,ReturnFlow,PondDrain,TributaryFlow,DrainInflows,RiparianET,ETData,RiparianETFrac,StrmGWConnector,StrmLakeConnector,Matrix)
                    !...or iStrmFlowNodes and rStrmFlows for historical calculation of WSAs... 
                    ELSEIF (PRESENT(iStrmFlowNodes)) THEN
                        CALL p%Simulate_UsingHistFlows(iStrmFlowNodes,rStrmFlows,GWHeads,GWReturnFlow,Runoff,ReturnFlow,PondDrain,TributaryFlow,DrainInflows,RiparianET,ETData,RiparianETFrac,StrmGWConnector,StrmLakeConnector,Matrix)
                    !...or just good old simulation without worrying about WSAs
                    ELSE
                        CALL p%Simulate(GWHeads,GWReturnFlow,Runoff,ReturnFlow,PondDrain,TributaryFlow,DrainInflows,RiparianET,ETData,RiparianETFrac,StrmGWConnector,StrmLakeConnector,Matrix)
                    END IF
                    
                CLASS DEFAULT
                    CALL AppStream%Me%Simulate(GWHeads,GWReturnFlow,Runoff,ReturnFlow,PondDrain,TributaryFlow,DrainInflows,RiparianET,ETData,RiparianETFrac,StrmGWConnector,StrmLakeConnector,Matrix)
            END SELECT
        END IF
    END IF
    
  END SUBROUTINE Simulate
  
  
  ! -------------------------------------------------------------
  ! --- CALCULATE EFECT OF STREAM FLOWS ON RHS VECTOR ONLYS
  ! -------------------------------------------------------------
  SUBROUTINE ComputeRHS(AppStream,GWHeads,GWReturnFlow,Runoff,ReturnFlow,PondDrain,TributaryFlow,DrainInflows,RiparianET,ETData,RiparianETFrac,StrmGWConnector,StrmLakeConnector,Matrix,rWSA,iStrmFlowNodes,rStrmFlows)
    CLASS(AppStreamType)        :: AppStream
    REAL(8),INTENT(IN)          :: GWHeads(:,:),GWReturnFlow(:),Runoff(:),ReturnFlow(:),PondDrain(:),TributaryFlow(:),DrainInflows(:),RiparianET(:)
    TYPE(ETType),INTENT(IN)     :: ETData 
    REAL(8),INTENT(OUT)         :: RiparianETFrac(:)
    TYPE(StrmGWConnectorType)   :: StrmGWConnector
    TYPE(StrmLakeConnectorType) :: StrmLakeConnector
    TYPE(MatrixType)            :: Matrix
    REAL(8),OPTIONAL,INTENT(IN) :: rWSA(:),rStrmFlows(:)
    INTEGER,OPTIONAL,INTENT(IN) :: iStrmFlowNodes(:)
   
    IF (AppStream%lDefined) THEN
        IF (AppStream%Me%lRouted) THEN
            SELECT TYPE (p => AppStream%Me)
                TYPE IS (AppStream_v42_WSA_Type)
                    !Either WSA should be provided for scenerio runs...
                    IF (PRESENT(rWSA)) THEN
                        CALL p%ComputeRHS_UsingWSA(rWSA,GWHeads,GWReturnFlow,Runoff,ReturnFlow,PondDrain,TributaryFlow,DrainInflows,RiparianET,ETData,RiparianETFrac,StrmGWConnector,StrmLakeConnector,Matrix)
                    !...or iStrmFlowNodes and rStrmFlows for historical calculation of WSAs... 
                    ELSEIF (PRESENT(iStrmFlowNodes)) THEN
                        CALL p%ComputeRHS_UsingHistFlows(iStrmFlowNodes,rStrmFlows,GWHeads,GWReturnFlow,Runoff,ReturnFlow,PondDrain,TributaryFlow,DrainInflows,RiparianET,ETData,RiparianETFrac,StrmGWConnector,StrmLakeConnector,Matrix)
                    !...or just good old simulation without worrying about WSAs
                    ELSE
                        CALL p%ComputeRHS(GWHeads,GWReturnFlow,Runoff,ReturnFlow,PondDrain,TributaryFlow,DrainInflows,RiparianET,ETData,RiparianETFrac,StrmGWConnector,StrmLakeConnector,Matrix)
                    END IF
                    
                CLASS DEFAULT
                    CALL AppStream%Me%ComputeRHS(GWHeads,GWReturnFlow,Runoff,ReturnFlow,PondDrain,TributaryFlow,DrainInflows,RiparianET,ETData,RiparianETFrac,StrmGWConnector,StrmLakeConnector,Matrix)
            END SELECT
        END IF
    END IF
    
  END SUBROUTINE ComputeRHS
  
  
  ! -------------------------------------------------------------
  ! --- ADVANCE STATE OF STREAMS IN TIME
  ! -------------------------------------------------------------
  SUBROUTINE AdvanceState(AppStream)
    CLASS(AppStreamType) :: AppStream
    
    IF (AppStream%lDefined) THEN
        IF (AppStream%Me%lRouted) CALL AppStream%Me%AdvanceState()
    END IF
    
  END SUBROUTINE AdvanceState


  ! -------------------------------------------------------------
  ! --- ADD STREAM COMPONENT AND ITS CONNECTIVITY TO MATRIX
  ! -------------------------------------------------------------
  SUBROUTINE RegisterWithMatrix(AppStream,Matrix,iStat)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    TYPE(MatrixType)                :: Matrix
    INTEGER,INTENT(OUT)             :: iStat
    
    !Initialize
    iStat = 0
    
    IF (AppStream%lDefined) THEN
        IF (AppStream%Me%lRouted) THEN
            CALL AppStream%Logger%EchoProgress('Registering stream component with matrix...')
            CALL AppStream%Me%RegisterWithMatrix(Matrix,iStat)
        END IF
    END IF
    
  END SUBROUTINE RegisterWithMatrix
  
  
  ! -------------------------------------------------------------
  ! --- CHECK IF ONE STREAM NODE (Node1) IS UPSTREAM OF ANOTHER (Node2)
  ! --- Note: If lBypass is TRUE then, Node2 is the bypass ID number
  ! -------------------------------------------------------------
  SUBROUTINE IsUpstreamNode(AppStream,Node1,Node2,lBypass,lUpstream,iStat)
    CLASS(AppStreamType),INTENT(IN) :: AppStream
    INTEGER,INTENT(IN)              :: Node1,Node2
    LOGICAL,INTENT(IN)              :: lBypass
    LOGICAL,INTENT(OUT)             :: lUpstream
    INTEGER,INTENT(OUT)             :: iStat
    
    iStat = 0
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%IsUpstreamNode(Node1,Node2,lBypass,lUpstream,iStat)
    ELSE
        lUpstream = .FALSE.
    END IF
    
  END SUBROUTINE IsUpstreamNode
  
  
  ! -------------------------------------------------------------
  ! ---TRANSFER ANY TEXT/DSS OUTPUT TO HDF FOR POST_PROCESSING
  ! -------------------------------------------------------------
  SUBROUTINE TransferOutputToHDF(AppStream,TimeStep,NTIME,iStat)
    CLASS(AppStreamType)          :: AppStream
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    INTEGER,INTENT(IN)            :: NTIME
    INTEGER,INTENT(OUT)           :: iStat
    
    iStat = 0
    
    IF (AppStream%lDefined) CALL AppStream%Me%TransferOutputToHDF(TimeStep,NTIME,iStat)
        
  END SUBROUTINE TransferOutputToHDF


  ! -------------------------------------------------------------
  ! --- ADD BYPASS
  ! -------------------------------------------------------------
  SUBROUTINE AddBypass(AppStream,ID,iNode_Exp,iColBypass,cName,rFracRecvLoss,rFracNonRecvLoss,iNRechargeElems,iRechargeElems,rRechargeFractions,iDestType,iDest,StrmLakeConnector,iStat)
    CLASS(AppStreamType)        :: AppStream
    INTEGER,INTENT(IN)          :: ID,iNode_Exp,iColBypass,iNRechargeElems,iRechargeElems(iNRechargeElems),iDestType,iDest
    CHARACTER(LEN=*),INTENT(IN) :: cName
    REAL(8),INTENT(IN)          :: rFracRecvLoss,rFracNonRecvLoss,rRechargeFractions(iNRechargeElems)
    TYPE(StrmLakeConnectorType) :: StrmLakeConnector
    INTEGER,INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+9),PARAMETER :: ThisProcedure = ModName // 'AddBypass'
    
    IF (AppStream%lDefined) THEN
        CALL AppStream%Me%AddBypass(ID,iNode_Exp,iColBypass,cName,rFracRecvLoss,rFracNonRecvLoss,iNRechargeElems,iRechargeElems,rRechargeFractions,iDestType,iDest,StrmLakeConnector,iStat)
    ELSE
        CALL AppStream%Logger%SetLastMessage('Streams not not defined to add bypass!',f_iFatal,ThisProcedure)
        iStat = -1
    END IF

  END SUBROUTINE AddBypass
  
END MODULE