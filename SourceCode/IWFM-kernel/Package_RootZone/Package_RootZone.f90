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
MODULE Package_RootZone
  USE IWFM_Kernel_Version        , ONLY : ReadVersion                        , &
                                          IWFMKernelVersion
  USE MessageLogger              , ONLY : DefaultLogger , MessageLoggerType                  , &
                                          MessageArray                       , &
                                          DefaultLogger                      , &
                                          f_iFatal
  USE TimeSeriesUtilities        , ONLY : TimeStepType                       
  USE GeneralUtilities           , ONLY : FirstLocation                      , &
                                          CleanSpecialCharacters             , &
                                          FindSubStringInString              , &
                                          NormalizeArray                     , &
                                          IntToText                          , &
                                          ConvertID_To_Index
  USE IOInterface                , ONLY : GenericFileType                    
  USE Package_Misc               , ONLY : f_iLocationType_Subregion          , &
                                          f_iFlowDest_Element                , &
                                          f_iFlowDest_Subregion              , &
                                          f_iSupply_Diversion                , &
                                          f_iSupply_ElemPump                 , &
                                          f_iSupply_Well                     
  USE Package_Discretization     , ONLY : AppGridType
  USE Class_BaseRootZone         , ONLY : BaseRootZoneType                   , &
                                          ElementLU_InterpolateExtrapolate   , &
                                          f_iMeasuredLUDataForSubregion      , &
                                          f_iMeasuredLUDataForModelDomain
  USE Util_Package_RootZone      , ONLY : f_iBudgetType_LWU                  , &
                                          f_iBudgetType_RootZone             , &
                                          f_iBudgetType_NonPondedCrop_LWU    , &
                                          f_iBudgetType_NonPondedCrop_RZ     , & 
                                          f_iBudgetType_PondedCrop_LWU       , &
                                          f_iBudgetType_PondedCrop_RZ        , & 
                                          f_iZBudgetType_RootZone            , &
                                          f_iZBudgetType_LWU             
  USE RootZone_v40               , ONLY : RootZone_v40_Type
  USE RootZone_v401              , ONLY : RootZone_v401_Type
  USE RootZone_v41               , ONLY : RootZone_v41_Type
  USE RootZone_v411              , ONLY : RootZone_v411_Type
  USE RootZone_v412              , ONLY : RootZone_v412_Type
  USE RootZone_v413              , ONLY : RootZone_v413_Type
  USE RootZone_v50               , ONLY : RootZone_v50_Type
  USE Package_PrecipitationET    , ONLY : PrecipitationType                  ,  &
                                          ETType
  USE Package_ComponentConnectors, ONLY : SupplyDestinationConnectorType
  USE Package_ZBudget            , ONLY : ZBudgetType                        , &
                                          ZoneListType
  USE Package_Budget             , ONLY : BudgetType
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
  PUBLIC :: RootZoneType                       , &
            ElementLU_InterpolateExtrapolate   , &
            f_iMeasuredLUDataForSubregion      , &
            f_iMeasuredLUDataForModelDomain    , &
            f_iBudgetType_LWU                  , &
            f_iBudgetType_RootZone             , &
            f_iBudgetType_NonPondedCrop_LWU    , &
            f_iBudgetType_NonPondedCrop_RZ     , &
            f_iBudgetType_PondedCrop_LWU       , &
            f_iBudgetType_PondedCrop_RZ        , &
            f_iZBudgetType_RootZone            , &
            f_iZBudgetType_LWU
  
  
  ! -------------------------------------------------------------
  ! --- ROOT ZONE FACADE DATA TYPE
  ! -------------------------------------------------------------
  TYPE RootZoneType
      PRIVATE
      TYPE(MessageLoggerType),POINTER     :: Logger => NULL()
      INTEGER                             :: iComponentVersion   =  0
      CLASS(BaseRootZoneType),ALLOCATABLE :: Me
  CONTAINS
      PROCEDURE,PASS   :: New
      PROCEDURE,PASS   :: Kill
      PROCEDURE,PASS   :: GetMaxAndMinNetReturnFlowFrac
      PROCEDURE,PASS   :: GetBudget_NColumns
      PROCEDURE,PASS   :: GetBudget_ColumnTitles
      PROCEDURE,PASS   :: GetBudget_List
      PROCEDURE,PASS   :: GetBudget_MonthlyFlows_GivenRootZone
      PROCEDURE,NOPASS :: GetBudget_MonthlyFlows_GivenFile
      PROCEDURE,PASS   :: GetBudget_AnnualFlows_GivenRootZone
      PROCEDURE,NOPASS :: GetBudget_AnnualFlows_GivenFile
      PROCEDURE,PASS   :: GetBudget_TSData
      PROCEDURE,PASS   :: GetZBudget_List
      PROCEDURE,PASS   :: GetZBudget_NColumns
      PROCEDURE,PASS   :: GetZBudget_ColumnTitles
      PROCEDURE,PASS   :: GetZBudget_MonthlyFlows_GivenRootZone
      PROCEDURE,NOPASS :: GetZBudget_MonthlyFlows_GivenFile
      PROCEDURE,PASS   :: GetZBudget_AnnualFlows_GivenRootZone
      PROCEDURE,NOPASS :: GetZBudget_AnnualFlows_GivenFile
      PROCEDURE,PASS   :: GetZBudget_TSData
      PROCEDURE,PASS   :: GetNAgCrops
      PROCEDURE,PASS   :: GetNDemandLocations
      PROCEDURE,PASS   :: GetDemandCalcLocation
      PROCEDURE,PASS   :: GetLandUseCodes
      PROCEDURE,PASS   :: GetElementPrecip
      PROCEDURE,PASS   :: GetElementPrecip_ForLUType_AtEachLU
      PROCEDURE,PASS   :: GetElementRunoff
      PROCEDURE,PASS   :: GetElementRunoff_ForLUType_AtEachLU
      PROCEDURE,PASS   :: GetElementAppliedWater
      PROCEDURE,PASS   :: GetElementAppliedWater_ForLUType
      PROCEDURE,PASS   :: GetElementAppliedWater_ForLUType_AtEachLU
      PROCEDURE,PASS   :: GetElementReturnFlow
      PROCEDURE,PASS   :: GetElementReturnFlow_ForLUType
      PROCEDURE,PASS   :: GetElementReturnFlow_ForLUType_AtEachLU
      PROCEDURE,PASS   :: GetElementPrecipInfilt
      PROCEDURE,PASS   :: GetElementInfilt
      PROCEDURE,PASS   :: GetElementPondDrain
      PROCEDURE,PASS   :: GetElementPondDrain_ForLUType
      PROCEDURE,PASS   :: GetElementPondDrain_ForLUType_AtEachLU
      PROCEDURE,PASS   :: GetElementActualET
      PROCEDURE,PASS   :: GetElementActualET_ForLUType_AtEachLU
      PROCEDURE,PASS   :: GetElementAgAreas                            
      PROCEDURE,PASS   :: GetElementUrbanAreas 
      PROCEDURE,PASS   :: GetElementNativeVegAreas 
      PROCEDURE,PASS   :: GetElementRiparianVegAreas 
      PROCEDURE,PASS   :: GetElementSoilMVolume
      PROCEDURE,PASS   :: GetElementSoilMVolume_ForLUType_AtEachLU
      PROCEDURE,PASS   :: GetElementPondStorage_AtEachLU
      PROCEDURE,PASS   :: GetElementGWInflows                      
      PROCEDURE,PASS   :: GetWaterDemandAll                     
      PROCEDURE,PASS   :: GetWaterDemandAtLocations                     
      PROCEDURE,PASS   :: GetWaterSupply                      
      PROCEDURE,PASS   :: GetSupplyShortAtDestination_ForSomeSupplies
      PROCEDURE,NOPASS :: GetLandUseAreasForTimePeriod_FileNotOpen
      PROCEDURE,PASS   :: GetLandUseAreasForTimePeriod_FileOpen
      PROCEDURE,NOPASS :: GetLandUseAreasForTimePeriod_All_FileNotOpen
      PROCEDURE,PASS   :: GetLandUseAreasForTimePeriod_All_FileOpen
      PROCEDURE,PASS   :: KeepsLandUseFilesOpenForInquiry
      PROCEDURE,PASS   :: GetSubregionAgAreas                            
      PROCEDURE,PASS   :: GetSubregionUrbanAreas 
      PROCEDURE,PASS   :: GetSubregionNativeVegAreas 
      PROCEDURE,PASS   :: GetSubregionRiparianVegAreas 
      PROCEDURE,PASS   :: GetDemandAgAreas                            
      PROCEDURE,PASS   :: GetDemandUrbanAreas 
      PROCEDURE,PASS   :: GetRatio_DestinationSupplyToRegionSupply_Ag  
      PROCEDURE,PASS   :: GetRatio_DestinationSupplyToRegionSupply_Urb 
      PROCEDURE,PASS   :: GetSurfaceFlowDestinations            
      PROCEDURE,PASS   :: GetSurfaceFlowDestinationTypes        
      PROCEDURE,PASS   :: GetElementPerc                        
      PROCEDURE,PASS   :: GetElementPerc_ForLUType_AtEachLU                        
      PROCEDURE,PASS   :: GetPercElement                    
      PROCEDURE,PASS   :: GetFlowsToStreams                     
      PROCEDURE,PASS   :: GetFlowsToLakes                       
      PROCEDURE,PASS   :: GetActiveVersion                      
      PROCEDURE,PASS   :: GetActualRiparianET_AtStrmNodes       
      PROCEDURE,PASS   :: GetRegionalPerc 
      PROCEDURE,PASS   :: GetRegionalReturnFlow_Ag 
      PROCEDURE,PASS   :: GetRegionalReturnFlow_Urb 
      PROCEDURE,PASS   :: GetFutureWaterDemands
      PROCEDURE,PASS   :: SetSupply
      PROCEDURE,PASS   :: SetLakeElemFlag                       
      PROCEDURE,PASS   :: SetActualRiparianET_AtStrmNodes       
      PROCEDURE,PASS   :: IsDefined
      PROCEDURE,PASS   :: IsLandUseUpdated
      PROCEDURE,PASS   :: ComputeWaterDemand
      PROCEDURE,PASS   :: ComputeFutureWaterDemands
      PROCEDURE,PASS   :: Simulate 
      PROCEDURE,PASS   :: ConvertTimeUnit   
      PROCEDURE,PASS   :: ReadTSData                            
      PROCEDURE,PASS   :: ReadRestartData
      PROCEDURE,PASS   :: ReadRestartMoistDepths
      PROCEDURE,PASS   :: AdvanceState
      PROCEDURE,PASS   :: ZeroSupply                            
      PROCEDURE,PASS   :: ZeroSurfaceFlows                            
      PROCEDURE,PASS   :: PrintResults
      PROCEDURE,PASS   :: PrintRestartData
      PROCEDURE,PASS   :: PrintRestartMoistDepths
      PROCEDURE,PASS   :: ComputeGWInflow
      GENERIC          :: GetLandUseAreasForTimePeriod     => GetLandUseAreasForTimePeriod_FileNotOpen     , &
                                                              GetLandUseAreasForTimePeriod_FileOpen
      GENERIC          :: GetLandUseAreasForTimePeriod_All => GetLandUseAreasForTimePeriod_All_FileNotOpen , &
                                                              GetLandUseAreasForTimePeriod_All_FileOpen
      GENERIC          :: GetWaterDemand          => GetWaterDemandAll                      , &
                                                     GetWaterDemandAtLocations 
      GENERIC          :: GetBudget_MonthlyFlows  => GetBudget_MonthlyFlows_GivenFile       , &
                                                     GetBudget_MonthlyFlows_GivenRootZone 
      GENERIC          :: GetZBudget_MonthlyFlows => GetZBudget_MonthlyFlows_GivenFile      , &
                                                     GetZBudget_MonthlyFlows_GivenRootZone 
      GENERIC          :: GetBudget_AnnualFlows   => GetBudget_AnnualFlows_GivenFile        , &
                                                     GetBudget_AnnualFlows_GivenRootZone 
      GENERIC          :: GetZBudget_AnnualFlows  => GetZBudget_AnnualFlows_GivenFile       , &
                                                     GetZBudget_AnnualFlows_GivenRootZone 
  END TYPE RootZoneType
  

  ! -------------------------------------------------------------
  ! --- MISC. ENTITIES
  ! -------------------------------------------------------------
  INTEGER,PARAMETER                   :: ModNameLen = 18
  CHARACTER(LEN=ModNameLen),PARAMETER :: ModName    = 'Package_RootZone::'

  
  
  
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
  SUBROUTINE New(RootZone,Logger,IsForInquiry,cProjectNameForDSS,cFileName,cCropCoeffFileName,cWorkingDirectory,AppGrid,TimeStep,NTIME,ET,Precip,iStat,iStrmNodeIDs,iLakeIDs)
    CLASS(RootZoneType),INTENT(OUT)              :: RootZone
    TYPE(MessageLoggerType),POINTER,INTENT(IN)   :: Logger
    LOGICAL,INTENT(IN)                 :: IsForInquiry
    CHARACTER(LEN=*),INTENT(IN)        :: cProjectNameForDSS,cFileName,cCropCoeffFileName,cWorkingDirectory
    TYPE(AppGridType),INTENT(IN)       :: AppGrid
    TYPE(TimeStepType),INTENT(IN)      :: TimeStep
    INTEGER,INTENT(IN)                 :: NTIME
    TYPE(ETType),INTENT(IN)            :: ET
    TYPE(PrecipitationType),INTENT(IN) :: Precip
    INTEGER,INTENT(OUT)                :: iStat
    INTEGER,OPTIONAL,INTENT(IN)        :: iStrmNodeIDs(:),iLakeIDs(:)

    !Local variables
    CHARACTER(LEN=ModNameLen+3) :: ThisProcedure = ModName // 'New'
    TYPE(GenericFileType)       :: RootZoneParamFile
    CHARACTER(:),ALLOCATABLE    :: cVersion

    !Initialize
    RootZone%Logger => Logger
    iStat = 0
    
    !Return if no filename is defined
    IF (cFileName .EQ. '') RETURN
    
    !Open root zone file and retrieve version number
    CALL RootZoneParamFile%New(FileName=cFileName,InputFile=.TRUE.,IsTSFile=.FALSE.,iStat=iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL ReadVersion(RootZoneParamFile,'ROOT ZONE',cVersion,iStat,RootZone%Logger)
    IF (iStat .EQ. -1) RETURN

    !Close file to reset it
    CALL RootZoneParamFile%Kill()
    
    !If instantaited, kill RootZone object
    IF (ALLOCATED(RootZone%Me)) CALL RootZone%Kill()
    
    !Allocate memory based on version
    SELECT CASE (TRIM(cVersion))
        CASE ('4.0')
            ALLOCATE(RootZone_v40_Type :: RootZone%Me)
            RootZone%iComponentVersion = 40
        CASE ('4.01')
            ALLOCATE(RootZone_v401_Type :: RootZone%Me)
            RootZone%iComponentVersion = 401
        CASE ('4.1')
            ALLOCATE(RootZone_v41_Type :: RootZone%Me)
            RootZone%iComponentVersion = 41
        CASE ('4.11')
            ALLOCATE(RootZone_v411_Type :: RootZone%Me)
            RootZone%iComponentVersion = 411
        CASE ('4.12')
            ALLOCATE(RootZone_v412_Type :: RootZone%Me)
            RootZone%iComponentVersion = 412
        CASE ('4.13')
            ALLOCATE(RootZone_v413_Type :: RootZone%Me)
            RootZone%iComponentVersion = 413
        CASE ('5.0')
            ALLOCATE(RootZone_v50_Type :: RootZone%Me)
            RootZone%iComponentVersion = 50
        CASE DEFAULT
            IF (ASSOCIATED(RootZone%Logger)) THEN
                CALL RootZone%Logger%SetLastMessage('Root Zone Component version number is not recognized ('//TRIM(cVersion)//')!',f_iFatal,ThisProcedure)
            ELSE
                CALL RootZone%Logger%SetLastMessage('Root Zone Component version number is not recognized ('//TRIM(cVersion)//')!',f_iFatal,ThisProcedure)
            END IF
            iStat = -1
            RETURN
    END SELECT

    !Propagate Logger to the version-specific type
    IF (ALLOCATED(RootZone%Me)) RootZone%Me%Logger => RootZone%Logger

    !Now, instantiate
    CALL RootZone%Me%New(IsForInquiry,cProjectNameForDSS,cFileName,cCropCoeffFileName,cWorkingDirectory,AppGrid,TimeStep,NTIME,ET,Precip,iStat,iStrmNodeIDs=iStrmNodeIDs,iLakeIDs=iLakeIDs)

  END SUBROUTINE New
  
  
  
  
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
  ! --- KILL ROOT ZONE OBJECT
  ! -------------------------------------------------------------
  SUBROUTINE Kill(RootZone)
    CLASS(RootZoneType) :: RootZone
    
    !Local variables
    TYPE(RootZoneType) :: Dummy
    
    IF (.NOT. ALLOCATED(RootZone%Me)) RETURN
    
    CALL RootZone%Me%Kill()
    DEALLOCATE (RootZone%Me)
    RootZone%iComponentVersion =  Dummy%iComponentVersion
    
  END SUBROUTINE Kill 
  
  
  
        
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
  ! --- CHECK IF THE ROOT ZONE IS DEFINED
  ! -------------------------------------------------------------
  FUNCTION IsDefined(RootZone) RESULT(lDefined)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    LOGICAL                        :: lDefined
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        lDefined = .FALSE.
    ELSE
        lDefined = .TRUE.
    END IF
    
  END FUNCTION IsDefined
  
  
  ! -------------------------------------------------------------
  ! --- IS LAND USE UPDATED
  ! -------------------------------------------------------------
  FUNCTION IsLandUseUpdated(RootZone) RESULT(lUpdated)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    LOGICAL                        :: lUpdated
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        lUpdated = .FALSE.
    ELSE
        lUpdated = RootZone%Me%IsLandUseUpdated()
    END IF
      
  END FUNCTION IsLandUseUpdated
  
  

  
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
  SUBROUTINE GetBudget_List(RootZone,iBudgetTypeList,iBudgetLocationTypeList,cBudgetDescriptions,cBudgetFiles)
    CLASS(RootZoneType),INTENT(IN)           :: RootZone
    INTEGER,ALLOCATABLE,INTENT(OUT)          :: iBudgetTypeList(:),iBudgetLocationTypeList(:)          
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cBudgetDescriptions(:),cBudgetFiles(:)
    
    IF (ALLOCATED(RootZone%Me)) THEN
        CALL RootZone%Me%GetBudget_List(iBudgetTypeList,iBudgetLocationTypeList,cBudgetDescriptions,cBudgetFiles)
    ELSE
        ALLOCATE (iBudgetTypeList(0) , iBudgetLocationTypeList(0) , cBudgetDescriptions(0) , cBudgetFiles(0))
    END IF
        
  END SUBROUTINE GetBudget_List
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF BUDGET FILE COLUMNS
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_NColumns(RootZone,iBudgetType,iLocationIndex,iNCols,iStat)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iBudgetType,iLocationIndex
    INTEGER,INTENT(OUT)            :: iNCols,iStat
    
    IF (ALLOCATED(RootZone%Me)) THEN
        CALL RootZone%Me%GetBudget_NColumns(iBudgetType,iLocationIndex,iNCols,iStat)
    ELSE
        iStat  = 0
        iNCols = 0
    END IF
                
  END SUBROUTINE GetBudget_NColumns
     
     
  ! -------------------------------------------------------------
  ! --- GET BUDGET COLUMN TITLES
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_ColumnTitles(RootZone,iBudgetType,iLocationIndex,cUnitLT,cUnitAR,cUnitVL,cColTitles,iStat)
    CLASS(RootZoneType),INTENT(IN)           :: RootZone
    INTEGER,INTENT(IN)                       :: iBudgetType,iLocationIndex
    CHARACTER(LEN=*),INTENT(IN)              :: cUnitLT,cUnitAR,cUnitVL
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cColTitles(:)
    INTEGER,INTENT(OUT)                      :: iStat

    IF (ALLOCATED(RootZone%Me)) THEN
        CALL RootZone%Me%GetBudget_ColumnTitles(iBudgetType,iLocationIndex,cUnitLT,cUnitAR,cUnitVL,cColTitles,iStat)
    ELSE
        iStat = 0
        ALLOCATE (cColTitles(0))
    END IF

  END SUBROUTINE GetBudget_ColumnTitles
     
     
  ! -------------------------------------------------------------
  ! --- GET MONTHLY BUDGET FLOWS FROM RootZone OBJECT
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_MonthlyFlows_GivenRootZone(RootZone,iBudgetType,iLUType,iSubregionIndex,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat)
    CLASS(RootZoneType),INTENT(IN)           :: RootZone
    CHARACTER(LEN=*),INTENT(IN)              :: cBeginDate,cEndDate
    INTEGER,INTENT(IN)                       :: iBudgetType,iLUType,iSubregionIndex  
    REAL(8),INTENT(IN)                       :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)          :: rFlows(:,:)     !In (column,month) format
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cFlowNames(:)
    INTEGER,INTENT(OUT)                      :: iStat
    
    IF (ALLOCATED(RootZone%Me)) THEN
        CALL RootZone%Me%GetBudget_MonthlyFlows_GivenRootZone(iBudgetType,iLUType,iSubregionIndex,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat)
    ELSE
        ALLOCATE (rFlows(0,0) , cFlowNames(0))
        iStat = 0
    END IF
    
  END SUBROUTINE GetBudget_MonthlyFlows_GivenRootZone
  
  
  ! -------------------------------------------------------------
  ! --- GET MONTHLY BUDGET FLOWS FROM A DEFINED BUDGET FILE
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_MonthlyFlows_GivenFile(Budget,iBudgetType,iLUType,iSubregionIndex,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat,Logger)
    TYPE(BudgetType),INTENT(IN)                :: Budget          !Assumes Budget file is already open
    CHARACTER(LEN=*),INTENT(IN)                :: cBeginDate,cEndDate
    INTEGER,INTENT(IN)                         :: iBudgetType,iLUType,iSubregionIndex
    REAL(8),INTENT(IN)                         :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)            :: rFlows(:,:)     !In (column,month) format
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT)   :: cFlowNames(:)
    INTEGER,INTENT(OUT)                        :: iStat
    TYPE(MessageLoggerType),OPTIONAL,INTENT(INOUT) :: Logger
    
    !Local variables
    CHARACTER(LEN=ModNameLen+32) :: ThisProcedure = ModName // 'GetBudget_MonthlyFlows_GivenFile'
    INTEGER                      :: iErrorCode  
    CHARACTER(:),ALLOCATABLE     :: cVersion
    TYPE(RootZoneType)           :: RootZone
    
    !Get version number
    CALL GetPackageVersion(Budget,cVersion)
    
    !Based on component version, allocate base stream type
    SELECT CASE (cVersion)
        CASE ('4.0')
            ALLOCATE(RootZone_v40_Type :: RootZone%Me)
        CASE ('4.01')
            ALLOCATE(RootZone_v401_Type :: RootZone%Me)
        CASE ('4.1')
            ALLOCATE(RootZone_v41_Type :: RootZone%Me)
        CASE ('4.11')
            ALLOCATE(RootZone_v411_Type :: RootZone%Me)
        CASE ('4.12')
            ALLOCATE(RootZone_v412_Type :: RootZone%Me)
        CASE ('4.13')
            ALLOCATE(RootZone_v413_Type :: RootZone%Me)
        CASE ('5.0')
            ALLOCATE(RootZone_v50_Type :: RootZone%Me)
        CASE DEFAULT
            IF (PRESENT(Logger)) THEN
                CALL Logger%SetLastMessage('Root Zone Component version number is not recognized ('//TRIM(cVersion)//')!',f_iFatal,ThisProcedure)
            END IF
            iStat = -1
            RETURN
    END SELECT

    !Get monthly data
    CALL RootZone%Me%GetBudget_MonthlyFlows_GivenFile(Budget,iBudgetType,iLUType,iSubregionIndex,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat,Logger)
    
    !Clear memory
    DEALLOCATE (RootZone%Me , cVersion , STAT=iErrorCode)
    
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
      IF (iLoc.GT.0  .OR. iLoc1.GT. 0) THEN
          ALLOCATE (CHARACTER(3) :: cVersion)
          cVersion = '4.0'
          RETURN
      END IF 
      
      !Check for version 4.01
      CALL FindSubStringInString('v4.01.',TRIM(cTitlesConc),iLoc)
      CALL FindSubStringInString('v4.01-',TRIM(cTitlesConc),iLoc1)
      IF (iLoc.GT.0  .OR. iLoc1.GT. 0) THEN
          ALLOCATE (CHARACTER(4) :: cVersion)
          cVersion = '4.01'
          RETURN
      END IF  

      !Check for version 4.1
      CALL FindSubStringInString('v4.1.',TRIM(cTitlesConc),iLoc)
      CALL FindSubStringInString('v4.1-',TRIM(cTitlesConc),iLoc1)
      IF (iLoc.GT.0  .OR. iLoc1.GT. 0) THEN
          ALLOCATE (CHARACTER(3) :: cVersion)
          cVersion = '4.1'
          RETURN
      END IF  

      !Check for version 4.11
      CALL FindSubStringInString('v4.11.',TRIM(cTitlesConc),iLoc)
      CALL FindSubStringInString('v4.11-',TRIM(cTitlesConc),iLoc1)
      IF (iLoc.GT.0  .OR. iLoc1.GT. 0) THEN
          ALLOCATE (CHARACTER(4) :: cVersion)
          cVersion = '4.11'
          RETURN
      END IF  

      !Check for version 4.12
      CALL FindSubStringInString('v4.12.',TRIM(cTitlesConc),iLoc)
      CALL FindSubStringInString('v4.12-',TRIM(cTitlesConc),iLoc1)
      IF (iLoc.GT.0  .OR. iLoc1.GT. 0) THEN
          ALLOCATE (CHARACTER(4) :: cVersion)
          cVersion = '4.12'
          RETURN
      END IF  

      !Check for version 4.13
      CALL FindSubStringInString('v4.13.',TRIM(cTitlesConc),iLoc)
      CALL FindSubStringInString('v4.13-',TRIM(cTitlesConc),iLoc1)
      IF (iLoc.GT.0  .OR. iLoc1.GT. 0) THEN
          ALLOCATE (CHARACTER(4) :: cVersion)
          cVersion = '4.13'
          RETURN
      END IF  

      !Check for version 5.0
      CALL FindSubStringInString('v5.0.',TRIM(cTitlesConc),iLoc)
      CALL FindSubStringInString('v5.0-',TRIM(cTitlesConc),iLoc1)
      IF (iLoc.GT.0  .OR. iLoc1.GT. 0) THEN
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
  ! --- GET ANNUAL BUDGET FLOWS FROM RootZone OBJECT
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_AnnualFlows_GivenRootZone(RootZone,iBudgetType,iLUType,iSubregionIndex,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat)
    CLASS(RootZoneType),INTENT(IN)           :: RootZone
    CHARACTER(LEN=*),INTENT(IN)              :: cBeginDate,cEndDate
    INTEGER,INTENT(IN)                       :: iBudgetType,iLUType,iSubregionIndex  
    REAL(8),INTENT(IN)                       :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)          :: rFlows(:,:)     !In (column,month) format
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cFlowNames(:)
    INTEGER,INTENT(OUT)                      :: iStat
    
    IF (ALLOCATED(RootZone%Me)) THEN
        CALL RootZone%Me%GetBudget_AnnualFlows_GivenRootZone(iBudgetType,iLUType,iSubregionIndex,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat)
    ELSE
        ALLOCATE (rFlows(0,0) , cFlowNames(0))
        iStat = 0
    END IF
    
  END SUBROUTINE GetBudget_AnnualFlows_GivenRootZone
  
  
  ! -------------------------------------------------------------
  ! --- GET ANNUAL BUDGET FLOWS FROM A DEFINED BUDGET FILE
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_AnnualFlows_GivenFile(Budget,iBudgetType,iLUType,iSubregionIndex,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat,Logger)
    TYPE(BudgetType),INTENT(IN)                :: Budget          !Assumes Budget file is already open
    CHARACTER(LEN=*),INTENT(IN)                :: cBeginDate,cEndDate
    INTEGER,INTENT(IN)                         :: iBudgetType,iLUType,iSubregionIndex
    REAL(8),INTENT(IN)                         :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)            :: rFlows(:,:)     !In (column,month) format
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT)   :: cFlowNames(:)
    INTEGER,INTENT(OUT)                        :: iStat
    TYPE(MessageLoggerType),OPTIONAL,INTENT(INOUT) :: Logger
    
    !Local variables
    CHARACTER(LEN=ModNameLen+31) :: ThisProcedure = ModName // 'GetBudget_AnnualFlows_GivenFile'
    INTEGER                      :: iErrorCode  
    CHARACTER(:),ALLOCATABLE     :: cVersion
    TYPE(RootZoneType)           :: RootZone
    
    !Get version number
    CALL GetPackageVersion(Budget,cVersion)
    
    !Based on component version, allocate base stream type
    SELECT CASE (cVersion)
        CASE ('4.0')
            ALLOCATE(RootZone_v40_Type :: RootZone%Me)
        CASE ('4.01')
            ALLOCATE(RootZone_v401_Type :: RootZone%Me)
        CASE ('4.1')
            ALLOCATE(RootZone_v41_Type :: RootZone%Me)
        CASE ('4.11')
            ALLOCATE(RootZone_v411_Type :: RootZone%Me)
        CASE ('4.12')
            ALLOCATE(RootZone_v412_Type :: RootZone%Me)
        CASE ('4.13')
            ALLOCATE(RootZone_v413_Type :: RootZone%Me)
        CASE ('5.0')
            ALLOCATE(RootZone_v50_Type :: RootZone%Me)
        CASE DEFAULT
            IF (PRESENT(Logger)) THEN
                CALL Logger%SetLastMessage('Root Zone Component version number is not recognized ('//TRIM(cVersion)//')!',f_iFatal,ThisProcedure)
            END IF
            iStat = -1
            RETURN
    END SELECT

    !Get monthly data
    CALL RootZone%Me%GetBudget_AnnualFlows_GivenFile(Budget,iBudgetType,iLUType,iSubregionIndex,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat,Logger)
    
    !Clear memory
    DEALLOCATE (RootZone%Me , cVersion , STAT=iErrorCode)
    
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
      IF (iLoc.GT.0  .OR. iLoc1.GT. 0) THEN
          ALLOCATE (CHARACTER(3) :: cVersion)
          cVersion = '4.0'
          RETURN
      END IF 
      
      !Check for version 4.01
      CALL FindSubStringInString('v4.01.',TRIM(cTitlesConc),iLoc)
      CALL FindSubStringInString('v4.01-',TRIM(cTitlesConc),iLoc1)
      IF (iLoc.GT.0  .OR. iLoc1.GT. 0) THEN
          ALLOCATE (CHARACTER(4) :: cVersion)
          cVersion = '4.01'
          RETURN
      END IF  

      !Check for version 4.1
      CALL FindSubStringInString('v4.1.',TRIM(cTitlesConc),iLoc)
      CALL FindSubStringInString('v4.1-',TRIM(cTitlesConc),iLoc1)
      IF (iLoc.GT.0  .OR. iLoc1.GT. 0) THEN
          ALLOCATE (CHARACTER(3) :: cVersion)
          cVersion = '4.1'
          RETURN
      END IF  

      !Check for version 4.11
      CALL FindSubStringInString('v4.11.',TRIM(cTitlesConc),iLoc)
      CALL FindSubStringInString('v4.11-',TRIM(cTitlesConc),iLoc1)
      IF (iLoc.GT.0  .OR. iLoc1.GT. 0) THEN
          ALLOCATE (CHARACTER(4) :: cVersion)
          cVersion = '4.11'
          RETURN
      END IF  

      !Check for version 4.12
      CALL FindSubStringInString('v4.12.',TRIM(cTitlesConc),iLoc)
      CALL FindSubStringInString('v4.12-',TRIM(cTitlesConc),iLoc1)
      IF (iLoc.GT.0  .OR. iLoc1.GT. 0) THEN
          ALLOCATE (CHARACTER(4) :: cVersion)
          cVersion = '4.12'
          RETURN
      END IF  

      !Check for version 4.13
      CALL FindSubStringInString('v4.13.',TRIM(cTitlesConc),iLoc)
      CALL FindSubStringInString('v4.13-',TRIM(cTitlesConc),iLoc1)
      IF (iLoc.GT.0  .OR. iLoc1.GT. 0) THEN
          ALLOCATE (CHARACTER(4) :: cVersion)
          cVersion = '4.13'
          RETURN
      END IF  

      !Check for version 5.0
      CALL FindSubStringInString('v5.0.',TRIM(cTitlesConc),iLoc)
      CALL FindSubStringInString('v5.0-',TRIM(cTitlesConc),iLoc1)
      IF (iLoc.GT.0  .OR. iLoc1.GT. 0) THEN
          ALLOCATE (CHARACTER(3) :: cVersion)
          cVersion = '5.0'
          RETURN
      END IF 
      
      !If made to this point, something is wrong
      ALLOCATE (CHARACTER(3) :: cVersion)
      cVersion = '0.0'

    END SUBROUTINE GetPackageVersion
    
  END SUBROUTINE GetBudget_AnnualFlows_GivenFile
  
  
  ! -------------------------------------------------------------
  ! --- GET BUDGET TIME SERIES DATA FOR A SET OF COLUMNS 
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_TSData(RootZone,iBudgetType,iSubregionIndex,iCols,cBeginDate,cEndDate,cInterval,rFactLT,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,inActualOutput,iStat)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iBudgetType,iSubregionIndex,iCols(:)
    CHARACTER(LEN=*),INTENT(IN)    :: cBeginDate,cEndDate,cInterval
    REAL(8),INTENT(IN)             :: rFactLT,rFactAR,rFactVL
    REAL(8),INTENT(OUT)            :: rOutputDates(:),rOutputValues(:,:)    !rOutputValues is in (timestep,column) format
    INTEGER,INTENT(OUT)            :: iDataTypes(:),inActualOutput,iStat
    
    IF (ALLOCATED(RootZone%Me)) THEN    
        CALL RootZone%Me%GetBudget_TSData(iBudgetType,iSubregionIndex,iCols,cBeginDate,cEndDate,cInterval,rFactLT,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,inActualOutput,iStat)
    ELSE
        iStat          = 0
        inActualOutput = 0
        iDataTypes     = -1
        rOutputDates   = 0.0
        rOutputValues  = 0.0
    END IF
           
  END SUBROUTINE GetBudget_TSData
  
  
  ! -------------------------------------------------------------
  ! --- GET MAXIMUM AND MINIMUM NET RETURN FLOW FRACTIONS USED DURING THE ENTIRE SIMULATION PERIOD
  ! -------------------------------------------------------------
  SUBROUTINE GetMaxAndMinNetReturnFlowFrac(RootZone,FirstTimeStep,rMaxFrac,rMinFrac,iStat)
    CLASS(RootZoneType)           :: RootZone
    TYPE(TimeStepType),INTENT(IN) :: FirstTimeStep
    REAL(8),INTENT(OUT)           :: rMaxFrac,rMinFrac
    INTEGER,INTENT(OUT)           :: iStat
    
    IF (ALLOCATED(RootZone%Me)) THEN
        CALL RootZone%Me%GetMaxAndMinNetReturnFlowFrac(FirstTimeStep,rMaxFrac,rMinFrac,iStat)
    ELSE
        rMaxFrac = 1.0
        rMinFrac = 0.0
        iStat    = 0
    END IF
    
  END SUBROUTINE GetMaxAndMinNetReturnFlowFrac
  
  
  ! -------------------------------------------------------------
  ! --- GET Z-BUDGET LIST (THIS WILL BE OVERWRITTEN WITH VERSIONS THAT HAVE ZBUDGET OUTPUT)
  ! -------------------------------------------------------------
  SUBROUTINE GetZBudget_List(RootZone,iZBudgetTypeList,cZBudgetDescriptions,cZBudgetFiles)
     CLASS(RootZoneType),INTENT(IN)           :: RootZone
     INTEGER,ALLOCATABLE,INTENT(OUT)          :: iZBudgetTypeList(:)          
     CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cZBudgetDescriptions(:),cZBudgetFiles(:)
     
    IF (ALLOCATED(RootZone%Me)) THEN
        CALL RootZone%Me%GetZBudget_List(iZBudgetTypeList,cZBudgetDescriptions,cZBudgetFiles)
    ELSE
        ALLOCATE (iZBudgetTypeList(0) , cZBudgetDescriptions(0) , cZBudgetFiles(0))
    END IF
     
  END SUBROUTINE GetZBudget_List


  ! -------------------------------------------------------------
  ! --- GET NUMBER OF COLUMNS FOR A ZBUDGET FILE (TIME COLUMN EXCLUDED)
  ! -------------------------------------------------------------
  FUNCTION GetZBudget_NColumns(RootZone,iZBudgetType) RESULT(iNCols)
     CLASS(RootZoneType),INTENT(IN) :: RootZone
     INTEGER,INTENT(IN)             :: iZBudgetType
     INTEGER                        :: iNCols
     
    IF (ALLOCATED(RootZone%Me)) THEN
        iNCols = RootZone%Me%GetZBudget_NColumns(iZBudgetType)
    ELSE
        iNCols = 0
    END IF
    
  END FUNCTION GetZBudget_NColumns


  ! -------------------------------------------------------------
  ! --- GET COLUMN TITLES FOR A ZBUDGET FILE (TIME COlUMN EXCLUDED)
  ! -------------------------------------------------------------
  SUBROUTINE GetZBudget_ColumnTitles(RootZone,iZBudgetType,cUnitAR,cUnitVL,cColTitles,iStat)
     CLASS(RootZoneType),INTENT(IN)           :: RootZone
     INTEGER,INTENT(IN)                       :: iZBudgetType
     CHARACTER(LEN=*),INTENT(IN)              :: cUnitAR,cUnitVL
     CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cColTitles(:)
     INTEGER,INTENT(OUT)                      :: iStat
     
    IF (ALLOCATED(RootZone%Me)) THEN
        CALL RootZone%Me%GetZBudget_ColumnTitles(iZBudgetType,cUnitAR,cUnitVL,cColTitles,iStat)
    ELSE
        iStat = 0
        ALLOCATE (cColTitles(0))
    END IF
    
  END SUBROUTINE GetZBudget_ColumnTitles


  ! -------------------------------------------------------------
  ! --- RETRIEVE MONTHLY FLOW TERMS FROM RootZone OBJECT
  ! -------------------------------------------------------------
  SUBROUTINE GetZBudget_MonthlyFlows_GivenRootZone(RootZone,iZBudgetType,iLUType,iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat)
    CLASS(RootZoneType),INTENT(IN)           :: RootZone 
    INTEGER,INTENT(IN)                       :: iZBudgetType,iZoneID,iLUType,iZExtent,iElems(:),iLayers(:),iZoneIDs(:)
    CHARACTER(LEN=*),INTENT(IN)              :: cBeginDate,cEndDate  !Assumes cBeginDate and cEndDate are properly set for monthly average values
    REAL(8),INTENT(IN)                       :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)          :: rFlows(:,:)          !In (column,month) format
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cFlowNames(:)
    INTEGER,INTENT(OUT)                      :: iStat
    
    IF (ALLOCATED(RootZone%Me)) THEN
        CALL RootZone%Me%GetZBudget_MonthlyFlows_GivenRootZone(iZBudgetType,iLUType,iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat)
    ELSE
        iStat = 0
        ALLOCATE (rFlows(0,0) , cFlowNames(0))
    END IF
    
  END SUBROUTINE GetZBudget_MonthlyFlows_GivenRootZone
    
  
  ! -------------------------------------------------------------
  ! --- RETRIEVE MONTHLY FLOW TERMS FROM ZBUDGET FILE
  ! -------------------------------------------------------------
  SUBROUTINE GetZBudget_MonthlyFlows_GivenFile(ZBudget,iZBudgetType,ZoneList,iZoneID,iLUType,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat,Logger)
    TYPE(ZBudgetType),INTENT(IN)             :: ZBudget              !Assumes ZBudget file is already open 
    TYPE(ZoneListType),INTENT(IN)            :: ZoneList
    INTEGER,INTENT(IN)                       :: iZBudgetType,iZoneID,iLUType
    CHARACTER(LEN=*),INTENT(IN)              :: cBeginDate,cEndDate  !Assumes cBeginDate and cEndDate are properly set for monthly average values
    REAL(8),INTENT(IN)                       :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)          :: rFlows(:,:)          !In (column,month) format
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cFlowNames(:)
    INTEGER,INTENT(OUT)                      :: iStat
    TYPE(MessageLoggerType),OPTIONAL,INTENT(INOUT) :: Logger
    
    !Local variables
    INTEGER            :: iLoc
    TYPE(RootZoneType) :: RootZone
    
    !Is this root zone v4.01?
    CALL FindSubStringInString('v4.01',ZBudget%Header%cSoftwareVersion,iLoc)
    IF (iLoc .GT. 0) THEN
        ALLOCATE (RootZone_v401_Type :: RootZone%Me)
        CALL RootZone%Me%GetZBudget_MonthlyFlows_GivenFile(ZBudget,iZBudgetType,ZoneList,iZoneID,iLUType,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat,Logger)
        CALL RootZone%Kill()
        RETURN
    END IF

    !Is this root zone v4.11?
    CALL FindSubStringInString('v4.11',ZBudget%Header%cSoftwareVersion,iLoc)
    IF (iLoc .GT. 0) THEN
        ALLOCATE (RootZone_v411_Type :: RootZone%Me)
        CALL RootZone%Me%GetZBudget_MonthlyFlows_GivenFile(ZBudget,iZBudgetType,ZoneList,iZoneID,iLUType,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat,Logger)
        CALL RootZone%Kill()
        RETURN
    END IF
    
    !Is this root zone v4.12?
    CALL FindSubStringInString('v4.12',ZBudget%Header%cSoftwareVersion,iLoc)
    IF (iLoc .GT. 0) THEN
        ALLOCATE (RootZone_v412_Type :: RootZone%Me)
        CALL RootZone%Me%GetZBudget_MonthlyFlows_GivenFile(ZBudget,iZBudgetType,ZoneList,iZoneID,iLUType,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat,Logger)
        CALL RootZone%Kill()
        RETURN
    END IF
    
    !Is this root zone v4.13?
    CALL FindSubStringInString('v4.13',ZBudget%Header%cSoftwareVersion,iLoc)
    IF (iLoc .GT. 0) THEN
        ALLOCATE (RootZone_v413_Type :: RootZone%Me)
        CALL RootZone%Me%GetZBudget_MonthlyFlows_GivenFile(ZBudget,iZBudgetType,ZoneList,iZoneID,iLUType,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat,Logger)
        CALL RootZone%Kill()
        RETURN
    END IF
    
    !Is this root zone v5.0?
    CALL FindSubStringInString('v5.0',ZBudget%Header%cSoftwareVersion,iLoc)
    IF (iLoc .GT. 0) THEN
        ALLOCATE (RootZone_v50_Type :: RootZone%Me)
        CALL RootZone%Me%GetZBudget_MonthlyFlows_GivenFile(ZBudget,iZBudgetType,ZoneList,iZoneID,iLUType,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat,Logger)
        CALL RootZone%Kill()
        RETURN
    END IF
    
    !Otherwise, allocate all return data with null values
    iStat = 0
    ALLOCATE (rFlows(0,0) , cFlowNames(0))
    
  END SUBROUTINE GetZBudget_MonthlyFlows_GivenFile
    
  
  ! -------------------------------------------------------------
  ! --- RETRIEVE ANNUAL FLOW TERMS FROM RootZone OBJECT
  ! -------------------------------------------------------------
  SUBROUTINE GetZBudget_AnnualFlows_GivenRootZone(RootZone,iZBudgetType,iLUType,iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat)
    CLASS(RootZoneType),INTENT(IN)           :: RootZone 
    INTEGER,INTENT(IN)                       :: iZBudgetType,iZoneID,iLUType,iZExtent,iElems(:),iLayers(:),iZoneIDs(:)
    CHARACTER(LEN=*),INTENT(IN)              :: cBeginDate,cEndDate  !Assumes cBeginDate and cEndDate are properly set for monthly average values
    REAL(8),INTENT(IN)                       :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)          :: rFlows(:,:)          !In (column,month) format
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cFlowNames(:)
    INTEGER,INTENT(OUT)                      :: iStat
    
    IF (ALLOCATED(RootZone%Me)) THEN
        CALL RootZone%Me%GetZBudget_AnnualFlows_GivenRootZone(iZBudgetType,iLUType,iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat)
    ELSE
        iStat = 0
        ALLOCATE (rFlows(0,0) , cFlowNames(0))
    END IF

  END SUBROUTINE GetZBudget_AnnualFlows_GivenRootZone
    
  
  ! -------------------------------------------------------------
  ! --- RETRIEVE ANNUAL FLOW TERMS FROM ZBUDGET FILE
  ! -------------------------------------------------------------
  SUBROUTINE GetZBudget_AnnualFlows_GivenFile(ZBudget,iZBudgetType,ZoneList,iZoneID,iLUType,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat,Logger)
    TYPE(ZBudgetType),INTENT(IN)             :: ZBudget              !Assumes ZBudget file is already open 
    TYPE(ZoneListType),INTENT(IN)            :: ZoneList
    INTEGER,INTENT(IN)                       :: iZBudgetType,iZoneID,iLUType
    CHARACTER(LEN=*),INTENT(IN)              :: cBeginDate,cEndDate  !Assumes cBeginDate and cEndDate are properly set for monthly average values
    REAL(8),INTENT(IN)                       :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)          :: rFlows(:,:)          !In (column,month) format
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cFlowNames(:)
    INTEGER,INTENT(OUT)                      :: iStat
    TYPE(MessageLoggerType),OPTIONAL,INTENT(INOUT) :: Logger
    
    !Local variables
    INTEGER            :: iLoc
    TYPE(RootZoneType) :: RootZone
    
    !Is this root zone v4.01?
    CALL FindSubStringInString('v4.01',ZBudget%Header%cSoftwareVersion,iLoc)
    IF (iLoc .GT. 0) THEN
        ALLOCATE (RootZone_v401_Type :: RootZone%Me)
        CALL RootZone%Me%GetZBudget_AnnualFlows_GivenFile(ZBudget,iZBudgetType,ZoneList,iZoneID,iLUType,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat,Logger)
        CALL RootZone%Kill()
        RETURN
    END IF

    !Is this root zone v4.11?
    CALL FindSubStringInString('v4.11',ZBudget%Header%cSoftwareVersion,iLoc)
    IF (iLoc .GT. 0) THEN
        ALLOCATE (RootZone_v411_Type :: RootZone%Me)
        CALL RootZone%Me%GetZBudget_AnnualFlows_GivenFile(ZBudget,iZBudgetType,ZoneList,iZoneID,iLUType,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat,Logger)
        CALL RootZone%Kill()
        RETURN
    END IF
    
    !Is this root zone v4.12?
    CALL FindSubStringInString('v4.12',ZBudget%Header%cSoftwareVersion,iLoc)
    IF (iLoc .GT. 0) THEN
        ALLOCATE (RootZone_v412_Type :: RootZone%Me)
        CALL RootZone%Me%GetZBudget_AnnualFlows_GivenFile(ZBudget,iZBudgetType,ZoneList,iZoneID,iLUType,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat,Logger)
        CALL RootZone%Kill()
        RETURN
    END IF
    
    !Is this root zone v4.13?
    CALL FindSubStringInString('v4.13',ZBudget%Header%cSoftwareVersion,iLoc)
    IF (iLoc .GT. 0) THEN
        ALLOCATE (RootZone_v413_Type :: RootZone%Me)
        CALL RootZone%Me%GetZBudget_AnnualFlows_GivenFile(ZBudget,iZBudgetType,ZoneList,iZoneID,iLUType,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat,Logger)
        CALL RootZone%Kill()
        RETURN
    END IF
    
    !Is this root zone v5.0?
    CALL FindSubStringInString('v5.0',ZBudget%Header%cSoftwareVersion,iLoc)
    IF (iLoc .GT. 0) THEN
        ALLOCATE (RootZone_v50_Type :: RootZone%Me)
        CALL RootZone%Me%GetZBudget_AnnualFlows_GivenFile(ZBudget,iZBudgetType,ZoneList,iZoneID,iLUType,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat,Logger)
        CALL RootZone%Kill()
        RETURN
    END IF
    
    !Otherwise, allocate all return data with null values
    iStat = 0
    ALLOCATE (rFlows(0,0) , cFlowNames(0))
    
  END SUBROUTINE GetZBudget_AnnualFlows_GivenFile
    
  
  ! -------------------------------------------------------------
  ! --- GET TIME SERIES DATA FROM ZBUDGET FILE FOR A SELECTED ZONE AND SELECTED COLUMNS
  ! -------------------------------------------------------------
  SUBROUTINE GetZBudget_TSData(RootZone,iZBudgetType,iZoneID,iCols,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate,cEndDate,cInterval,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,inActualOutput,iStat)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iZBudgetType,iZoneID,iCols(:),iZExtent,iElems(:),iLayers(:),iZoneIDs(:)
    CHARACTER(LEN=*),INTENT(IN)    :: cBeginDate,cEndDate,cInterval
    REAL(8),INTENT(IN)             :: rFactAR,rFactVL
    REAL(8),INTENT(OUT)            :: rOutputDates(:),rOutputValues(:,:)    !rOutputValues is in (timestep,column) format
    INTEGER,INTENT(OUT)            :: iDataTypes(:),inActualOutput,iStat
    
    IF (ALLOCATED(RootZone%Me)) THEN
        CALL RootZone%Me%GetZBudget_TSData(iZBudgetType,iZoneID,iCols,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate,cEndDate,cInterval,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,inActualOutput,iStat)
    ELSE
        iStat         = 0
        rOutputDates  = 0.0
        rOutputValues = 0.0
        iDataTypes    = -1
        inActualOutput = 0
    END IF
    
  END SUBROUTINE GetZBudget_TSData

  
  ! -------------------------------------------------------------
  ! --- GET WHERE THE DEMAND IS CALCULATED (ELEMENT OR SUBREGION)
  ! -------------------------------------------------------------
  PURE FUNCTION GetDemandCalcLocation(RootZone) RESULT(iCalcLocation)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER                        :: iCalcLocation
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        iCalcLocation = -1
    ELSE
        SELECT TYPE (p => RootZone%Me)
            CLASS IS (RootZone_v50_Type)
                iCalcLocation = f_iFlowDest_Subregion
            CLASS DEFAULT
                iCalcLocation = f_iFlowDest_Element
        END SELECT
    END IF    
    
  END FUNCTION GetDemandCalcLocation
  
  
  ! -------------------------------------------------------------
  ! --- GET ELEMENTAL VOLUMETRIC SOIL MOISTURE
  ! -------------------------------------------------------------
  SUBROUTINE GetElementSoilMVolume(RootZone,AppGrid,lBeginSoilM,SoilM)
    CLASS(RootZoneType),TARGET,INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)          :: AppGrid 
    LOGICAL,INTENT(IN)                    :: lBeginSoilM
    REAL(8),INTENT(OUT)                   :: SoilM(:)
    
    CALL RootZone%Me%GetElementSoilMVolume(AppGrid,lBeginSoilM,SoilM)
    
  END SUBROUTINE GetElementSoilMVolume
  
  
  ! -------------------------------------------------------------
  ! --- GET ELEMENTAL VOLUMETRIC SOIL MOISTURE FOR A SPECIFIED LAND USE TYPE AT EACH LAND USE
  ! -------------------------------------------------------------
  SUBROUTINE GetElementSoilMVolume_ForLUType_AtEachLU(RootZone,iLUType,lBeginSoilM,rSoilM)
    CLASS(RootZoneType),TARGET,INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)                    :: iLUType
    LOGICAL,INTENT(IN)                    :: lBeginSoilM
    REAL(8),INTENT(OUT)                   :: rSoilM(:,:)
    
    CALL RootZone%Me%GetElementSoilMVolume_ForLUType_AtEachLU(iLUType,lBeginSoilM,rSoilM)
    
  END SUBROUTINE GetElementSoilMVolume_ForLUType_AtEachLU
  
  
  ! -------------------------------------------------------------
  ! --- GET POND STORAGE AT ALL ELEMENTS AT EACH PONDED CROP
  ! -------------------------------------------------------------
  SUBROUTINE GetElementPondStorage_AtEachLU(RootZone,lBeginStor,rStor)
    CLASS(RootZoneType),TARGET,INTENT(IN) :: RootZone
    LOGICAL,INTENT(IN)                    :: lBeginStor
    REAL(8),INTENT(OUT)                   :: rStor(:,:)
    
    CALL RootZone%Me%GetElementPondStorage_AtEachLU(lBeginStor,rStor)
    
  END SUBROUTINE GetElementPondStorage_AtEachLU
  
  
  ! -------------------------------------------------------------
  ! --- GET ACTUAL RIPARIAN ET AT STREAM NODES 
  ! -------------------------------------------------------------
  SUBROUTINE GetActualRiparianET_AtStrmNodes(RootZone,QRVET)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    REAL(8),INTENT(OUT)            :: QRVET(:)

    SELECT TYPE (p => RootZone%Me)
        CLASS IS (RootZone_v41_Type)
            CALL p%GetActualRiparianET_AtStrmNodes(QRVET)
        CLASS DEFAULT
            QRVET = 0.0
    END SELECT
        
  END SUBROUTINE GetActualRiparianET_AtStrmNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET ELEMENT LEVEL GW INFLOWS INTO ROOT ZONE 
  ! -------------------------------------------------------------
  FUNCTION GetElementGWInflows(RootZone,NElements) RESULT(GWInflows)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: NElements
    REAL(8)                        :: GWInflows(NElements)
    
    SELECT TYPE (p => RootZone%Me)
        CLASS IS (RootZone_v41_Type)
            CALL p%GetActualETFromGW_AtElems(NElements,GWInflows) 
        CLASS DEFAULT
            GWInflows = 0.0
    END SELECT
        
  END FUNCTION GetElementGWInflows
  
  
  ! -------------------------------------------------------------
  ! --- GET TOTAL WATER SUPPLIES TO DEMAND LOCATIONS 
  ! -------------------------------------------------------------
  SUBROUTINE GetWaterSupply(RootZone,AppGrid,iSupplyFor,rSupply)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)   :: AppGrid
    INTEGER,INTENT(IN)             :: iSupplyFor
    REAL(8)                        :: rSupply(:)
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        rSupply = 0.0
    ELSE
        CALL RootZone%Me%GetWaterSupply(AppGrid,iSupplyFor,rSupply)
    END IF
        
  END SUBROUTINE GetWaterSupply      
  
  
  ! -------------------------------------------------------------
  ! --- GET RATIO OF DESTINATION SUPPLIES TO REGIONAL SUPLLIES FOR AG 
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetRatio_DestinationSupplyToRegionSupply_Ag(RootZone,Ratio)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    REAL(8),INTENT(OUT)            :: Ratio(:)
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        RETURN
    ELSE
        CALL RootZone%Me%GetRatio_DestSupplyToRegionSupply_Ag(Ratio)
    END IF
    
  END SUBROUTINE GetRatio_DestinationSupplyToRegionSupply_Ag


  ! -------------------------------------------------------------
  ! --- GET RATIO OF DESTINATION SUPPLIES TO REGIONAL SUPPLIES FOR URBAN 
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetRatio_DestinationSupplyToRegionSupply_Urb(RootZone,Ratio)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    REAL(8),INTENT(OUT)            :: Ratio(:)
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        RETURN
    ELSE
        CALL RootZone%Me%GetRatio_DestSupplyToRegionSupply_Urb(Ratio)
    END IF
    
  END SUBROUTINE GetRatio_DestinationSupplyToRegionSupply_Urb
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF DEMAND CALCULATION LOCATIONS
  ! -------------------------------------------------------------
  PURE FUNCTION GetNDemandLocations(RootZone) RESULT(NLocations)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER                        :: NLocations
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        NLocations = 0
    ELSE
        NLocations = RootZone%Me%GetNDemandLocations()
    END IF

  END FUNCTION GetNDemandLocations
  
  
  ! -------------------------------------------------------------
  ! --- GET PRECIPITATION AT EACH ELEMENT
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetElementPrecip(RootZone,rElemArea,rPrecip)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    REAL(8),INTENT(IN)             :: rElemArea(:)
    REAL(8),INTENT(OUT)            :: rPrecip(:)
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        rPrecip = 0.0
    ELSE
        CALL RootZone%Me%GetElementPrecip(rElemArea,rPrecip)
    END IF

  END SUBROUTINE GetElementPrecip
  
  
  ! -------------------------------------------------------------
  ! --- GET PRECIPITATION AT EACH ELEMENT FOR A SPECIFIED LAND USE TYPE AT EACH LAND USE
  ! -------------------------------------------------------------
  SUBROUTINE GetElementPrecip_ForLUType_AtEachLU(RootZone,iLUType,rPrecip)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iLUType
    REAL(8),INTENT(OUT)            :: rPrecip(:,:)
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        rPrecip = 0.0
    ELSE
        CALL RootZone%Me%GetElementPrecip_ForLUType_AtEachLU(iLUType,rPrecip)
    END IF

  END SUBROUTINE GetElementPrecip_ForLUType_AtEachLU
  
  
  ! -------------------------------------------------------------
  ! --- GET RUNOFF AT EACH ELEMENT
  ! -------------------------------------------------------------
  SUBROUTINE GetElementRunoff(RootZone,iElemRegions,rRunoff)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iElemRegions(:)
    REAL(8),INTENT(OUT)            :: rRunoff(:)
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        rRunoff = 0.0
    ELSE
        CALL RootZone%Me%GetElementRunoff(iElemRegions,rRunoff)
    END IF

  END SUBROUTINE GetElementRunoff
  
  
  ! -------------------------------------------------------------
  ! --- GET RUNOFF AT EACH ELEMENT FOR A SPECIFIED LAND USE TYPE AT EACH LAND USE
  ! -------------------------------------------------------------
  SUBROUTINE GetElementRunoff_ForLUType_AtEachLU(RootZone,iLUType,rRunoff)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iLUType
    REAL(8),INTENT(OUT)            :: rRunoff(:,:)
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        rRunoff = 0.0
    ELSE
        CALL RootZone%Me%GetElementRunoff_ForLUType_AtEachLU(iLUType,rRunoff)
    END IF

  END SUBROUTINE GetElementRunoff_ForLUType_AtEachLU
  
  
  ! -------------------------------------------------------------
  ! --- GET APPLIED WATER AT EACH ELEMENT
  ! -------------------------------------------------------------
  SUBROUTINE GetElementAppliedWater(RootZone,iElemRegions,rAW)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iElemRegions(:)
    REAL(8),INTENT(OUT)            :: rAW(:)
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        rAW = 0.0
    ELSE
        CALL RootZone%Me%GetElementAppliedWater(iElemRegions,rAW)
    END IF

  END SUBROUTINE GetElementAppliedWater
  
  
  ! -------------------------------------------------------------
  ! --- GET APPLIED WATER FOR A SPECIFIC LAND USE TYPE AT EACH ELEMENT
  ! -------------------------------------------------------------
  SUBROUTINE GetElementAppliedWater_ForLUType(RootZone,iLUType,rAW)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iLUType
    REAL(8),INTENT(OUT)            :: rAW(:)
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        rAW = 0.0
    ELSE
        CALL RootZone%Me%GetElementAppliedWater_ForLUType(iLUType,rAW)
    END IF

  END SUBROUTINE GetElementAppliedWater_ForLUType
  
  
  ! -------------------------------------------------------------
  ! --- GET APPLIED WATER FOR A SPECIFIC LAND USE TYPE AT EACH ELEMENT AT EACH LU
  ! -------------------------------------------------------------
  SUBROUTINE GetElementAppliedWater_ForLUType_AtEachLU(RootZone,iLUType,rAW)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iLUType
    REAL(8),INTENT(OUT)            :: rAW(:,:)
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        rAW = 0.0
    ELSE
        CALL RootZone%Me%GetElementAppliedWater_ForLUType_AtEachLU(iLUType,rAW)
    END IF

  END SUBROUTINE GetElementAppliedWater_ForLUType_AtEachLU
  
  
  ! -------------------------------------------------------------
  ! --- GET RETURN FLOW AT EACH ELEMENT
  ! -------------------------------------------------------------
  SUBROUTINE GetElementReturnFlow(RootZone,iElemRegions,rReturn)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iElemRegions(:)
    REAL(8),INTENT(OUT)            :: rReturn(:)
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        rReturn = 0.0
    ELSE
        CALL RootZone%Me%GetElementReturnFlow(iElemRegions,rReturn)
    END IF

  END SUBROUTINE GetElementReturnFlow
  
  
  ! -------------------------------------------------------------
  ! --- GET RETURN FLOW AT EACH ELEMENT FOR A SPECIFIED LAND USE TYPE
  ! -------------------------------------------------------------
  SUBROUTINE GetElementReturnFlow_ForLUType(RootZone,iLUType,rReturn)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iLUType
    REAL(8),INTENT(OUT)            :: rReturn(:)
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        rReturn = 0.0
    ELSE
        CALL RootZone%Me%GetElementReturnFlow_ForLUType(iLUType,rReturn)
    END IF

  END SUBROUTINE GetElementReturnFlow_ForLUType
  
  
  ! -------------------------------------------------------------
  ! --- GET RETURN FLOW FOR A SPECIFIC LAND USE TYPE AT EACH ELEMENT AT EACH LU
  ! -------------------------------------------------------------
  SUBROUTINE GetElementReturnFlow_ForLUType_AtEachLU(RootZone,iLUType,rReturn)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iLUType
    REAL(8),INTENT(OUT)            :: rReturn(:,:)
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        rReturn = 0.0
    ELSE
        CALL RootZone%Me%GetElementReturnFlow_ForLUType_AtEachLU(iLUType,rReturn)
    END IF

  END SUBROUTINE GetElementReturnFlow_ForLUType_AtEachLU
  
  
  ! -------------------------------------------------------------
  ! --- GET PONDED AG POND DRAIN AT ALL LOCATIONS
  ! -------------------------------------------------------------
  SUBROUTINE GetElementPondDrain(RootZone,rDrain)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    REAL(8),INTENT(OUT)            :: rDrain(:)
    
    !Return if root zone is not defined
    IF (RootZone%iComponentVersion .EQ. 0) RETURN
    
    CALL RootZone%Me%GetElementPondDrain(rDrain)
    
  END SUBROUTINE GetElementPondDrain
  
  
  ! -------------------------------------------------------------
  ! --- GET PONDED AG POND DRAIN AT ALL ELEMENTS FOR A SPECIFIED LAND USE TYPE
  ! -------------------------------------------------------------
  SUBROUTINE GetElementPondDrain_ForLUType(RootZone,iLUType,rDrain)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iLUType
    REAL(8),INTENT(OUT)            :: rDrain(:)
    
    !Return if root zone is not defined
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        rDrain = 0.0
    ELSE
        CALL RootZone%Me%GetElementPondDrain_ForLUType(iLUType,rDrain)
    END IF
    
  END SUBROUTINE GetElementPondDrain_ForLUType


  ! -------------------------------------------------------------
  ! --- GET POND DRAIN AT EACH ELEMENT FOR A SPECIFIED LAND USE TYPE AT EACH LAND USE
  ! -------------------------------------------------------------
  SUBROUTINE GetElementPondDrain_ForLUType_AtEachLU(RootZone,iLUType,rDrain)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iLUType
    REAL(8),INTENT(OUT)            :: rDrain(:,:)
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        rDrain = 0.0
    ELSE
        CALL RootZone%Me%GetElementPondDrain_ForLUType_AtEachLU(iLUType,rDrain)
    END IF

  END SUBROUTINE GetElementPondDrain_ForLUType_AtEachLU
  
  
  ! -------------------------------------------------------------
  ! --- GET PRECIPITATION INFILTRATION AT EACH ELEMENT
  ! -------------------------------------------------------------
  SUBROUTINE GetElementPrecipInfilt(RootZone,ElemRegion,PrecipInfilt)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: ElemRegion(:)
    REAL(8)                        :: PrecipInfilt(:)
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        PrecipInfilt = 0.0
    ELSE
        CALL RootZone%Me%GetElementPrecipInfilt(ElemRegion,PrecipInfilt)
    END IF

  END SUBROUTINE GetElementPrecipInfilt
  
  
  ! -------------------------------------------------------------
  ! --- GET INFILTRATION FROM PRECIP AND APPLIED WATER AT EACH ELEMENT
  ! -------------------------------------------------------------
  SUBROUTINE GetElementInfilt(RootZone,iElemRegion,rInfilt)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iElemRegion(:)
    REAL(8),INTENT(OUT)            :: rInfilt(:)
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        rInfilt = 0.0
    ELSE
        CALL RootZone%Me%GetElementInfilt(iElemRegion,rInfilt)
    END IF

  END SUBROUTINE GetElementInfilt
  
  
  ! -------------------------------------------------------------
  ! --- GET ACTUAL ET AT EACH ELEMENT
  ! -------------------------------------------------------------
  SUBROUTINE GetElementActualET(RootZone,ElemRegion,ET)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: ElemRegion(:)
    REAL(8)                        :: ET(:)
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        ET = 0.0
    ELSE
        CALL RootZone%Me%GetElementActualET(ElemRegion,ET)
    END IF

  END SUBROUTINE GetElementActualET
  
  
  ! -------------------------------------------------------------
  ! --- GET ACTUAL ET AT ALL ELEMENTS FOR A SPECIFIED LAND USE TYPE AT EACH LAND USE
  ! -------------------------------------------------------------
  SUBROUTINE GetElementActualET_ForLUType_AtEachLU(RootZone,iLUType,rET)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iLUType
    REAL(8)                        :: rET(:,:)
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        rET = 0.0
    ELSE
        CALL RootZone%Me%GetElementActualET_ForLUType_AtEachLU(iLUType,rET)
    END IF

  END SUBROUTINE GetElementActualET_ForLUType_AtEachLU
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF AGRICULTURAL CROPS
  ! -------------------------------------------------------------
  PURE FUNCTION GetNAgCrops(RootZone) RESULT(NAgCrops)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER                        :: NAgCrops
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        NAgCrops = 0
    ELSE
        NAgCrops = RootZone%Me%GetNAgCrops()
    END IF

  END FUNCTION GetNAgCrops
  
  
  ! -------------------------------------------------------------
  ! --- GET LAND USE CODES FOR A GIVEN LAND USE TYPE
  ! -------------------------------------------------------------
  PURE SUBROUTINE GetLandUseCodes(RootZone,iLUType,cCodes)
    CLASS(RootZoneType),INTENT(IN)             :: RootZone
    INTEGER,INTENT(IN)                         :: iLUType
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(INOUT) :: cCodes(:)
    
    !Local variables
    INTEGER :: iErrorCode
    
    !Deallocate array to be safe
    DEALLOCATE (cCodes , STAT=iErrorCode)
    
    !Retrieve land use codes
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        ALLOCATE (cCodes(0))
    ELSE
        CALL RootZone%Me%GetLandUseCodes(iLUType,cCodes)
    END IF

  END SUBROUTINE GetLandUseCodes
  
  
  ! -------------------------------------------------------------
  ! --- GET WATER DEMAND AT ALL DEMAND LOCATIONS
  ! -------------------------------------------------------------
  SUBROUTINE GetWaterDemandAll(RootZone,iDemandFor,rDemand)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iDemandFor
    REAL(8)                        :: rDemand(:)
    
    IF (RootZone%iComponentVersion .NE. 0) THEN
        CALL RootZone%Me%GetWaterDemandAll(iDemandFor,rDemand)
    ELSE
        rDemand = 0.0
    END IF

  END SUBROUTINE GetWaterDemandAll
  
  
  ! -------------------------------------------------------------
  ! --- GET WATER DEMAND AT SOME LOCATIONS
  ! -------------------------------------------------------------
  SUBROUTINE GetWaterDemandAtLocations(RootZone,AppGrid,iLocationTypeID,iLocationList,iDemandFor,rDemand,iStat)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)   :: AppGrid 
    INTEGER,INTENT(IN)             :: iLocationTypeID,iLocationList(:),iDemandFor
    REAL(8)                        :: rDemand(:)
    INTEGER,INTENT(OUT)            :: iStat
    
    IF (RootZone%iComponentVersion .NE. 0) THEN
        CALL RootZone%Me%GetWaterDemandAtLocations(AppGrid,iLocationTypeID,iLocationList,iDemandFor,rDemand,iStat)
    ELSE
        rDemand = 0.0
        iStat   = 0
    END IF

  END SUBROUTINE GetWaterDemandAtLocations
  
  
  ! -------------------------------------------------------------
  ! --- GET FUTURE DEMANDS AT A SPECIFIED DATE
  ! --- Note: Must be called after ReadTSData method for proper operation
  ! -------------------------------------------------------------
  SUBROUTINE GetFutureWaterDemands(RootZone,AppGrid,TimeStep,Precip,ET,cFutureDemandDate,rElemAgDemand,rElemUrbDemand,iStat)
    CLASS(RootZoneType)           :: RootZone
    TYPE(AppGridType),INTENT(IN)  :: AppGrid
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    TYPE(PrecipitationType)       :: Precip
    TYPE(ETType)                  :: ET
    CHARACTER(LEN=*),INTENT(IN)   :: cFutureDemandDate
    REAL(8),INTENT(OUT)           :: rElemAgDemand(:),rElemUrbDemand(:)  !Return data for each (element) combination
    INTEGER,INTENT(OUT)           :: iStat
    
    
    IF (RootZone%iComponentVersion .NE. 0) THEN
        CALL RootZone%Me%GetFutureDemands(AppGrid,TimeStep,Precip,ET,cFutureDemandDate,rElemAgDemand,rElemUrbDemand,iStat)
    ELSE
        iStat          = 0
        rElemAgDemand  = 0.0
        rElemUrbDemand = 0.0
    END IF
    
  END SUBROUTINE GetFutureWaterDemands
  
  
  ! -------------------------------------------------------------
  ! --- GET SUPPLY SHORTAGE AT DESTINATIONS FOR SOME SUPPLIES
  ! -------------------------------------------------------------
  SUBROUTINE GetSupplyShortAtDestination_ForSomeSupplies(RootZone,AppGrid,iSupplyList,iSupplyFor,SupplyDestConnector,rSupplyShortAtDest)
    CLASS(RootZoneType),INTENT(IN)                  :: RootZone
    TYPE(AppGridType),INTENT(IN)                    :: AppGrid
    INTEGER,INTENT(IN)                              :: iSupplyList(:),iSupplyFor
    TYPE(SupplyDestinationConnectorType),INTENT(IN) :: SupplyDestConnector
    REAL(8),INTENT(OUT)                             :: rSupplyShortAtDest(:) 
  
    IF (RootZone%iComponentVersion .NE. 0) THEN
        CALL RootZone%Me%GetSupplyShortAtDestination_ForSomeSupplies(AppGrid,iSupplyList,iSupplyFor,SupplyDestConnector,rSupplyShortAtDest)
    ELSE
        rSupplyShortAtDest = 0.0
    END IF
    
  END SUBROUTINE GetSupplyShortAtDestination_ForSomeSupplies

  
  ! -------------------------------------------------------------
  ! --- GET AREAS OF A SPECIFIED LAND USE FOR ALL ELEMENTS FOR A RANGE OF TIME WHEN AREA FILE IS NOT OPEN
  ! --- Note: This method is intended to be called outside of a Simulation run
  ! -------------------------------------------------------------
  SUBROUTINE GetLandUseAreasForTimePeriod_FileNotOpen(cRootZoneMainFileName,cWorkingDirectory,cBeginDate,cEndDate,TimeStep,AppGrid,iLUType,iLU,rLUAreas,iStat,Logger)
    CHARACTER(LEN=*),INTENT(IN)                :: cRootZoneMainFileName,cWorkingDirectory,cBeginDate,cEndDate
    TYPE(TimeStepType),INTENT(IN)              :: TimeStep
    TYPE(AppGridType),INTENT(IN)               :: AppGrid
    INTEGER,INTENT(IN)                         :: iLUType,iLU
    REAL(8),INTENT(OUT)                        :: rLUAreas(:,:)  !For each (element,time)
    INTEGER,INTENT(OUT)                        :: iStat
    TYPE(MessageLoggerType),OPTIONAL,INTENT(INOUT) :: Logger
    
    !Local variables
    CHARACTER(LEN=ModNameLen+40) :: ThisProcedure = ModName // 'GetLandUseAreasForTimePeriod_FileNotOpen'
    TYPE(RootZoneType)           :: DummyRootZone
    TYPE(GenericFileType)        :: RootZoneMainFile
    CHARACTER(:),ALLOCATABLE     :: cVersion
    
    !Return if no root zone file
    IF (cRootZoneMainFileName .EQ. '') THEN
        rLUAreas = -999.0
        iStat    = 0
        RETURN
    END IF
    
    !Open root zone file and retrieve version number
    CALL RootZoneMainFile%New(FileName=cRootZoneMainFileName,InputFile=.TRUE.,IsTSFile=.FALSE.,iStat=iStat)  ;  IF (iStat .EQ. -1) RETURN
    IF (PRESENT(Logger)) THEN
        CALL ReadVersion(RootZoneMainFile,'ROOT ZONE',cVersion,iStat,Logger)
    ELSE
        CALL ReadVersion(RootZoneMainFile,'ROOT ZONE',cVersion,iStat,DefaultLogger)
    END IF
    IF (iStat .EQ. -1) RETURN

    !Close file to reset it
    CALL RootZoneMainFile%Kill()
    
    !Allocate memory based on version
    SELECT CASE (TRIM(cVersion))
        CASE ('4.0')
            ALLOCATE(RootZone_v40_Type :: DummyRootZone%Me)
        CASE ('4.01')
            ALLOCATE(RootZone_v401_Type :: DummyRootZone%Me)
        CASE ('4.1')
            ALLOCATE(RootZone_v41_Type :: DummyRootZone%Me)
        CASE ('4.11')
            ALLOCATE(RootZone_v411_Type :: DummyRootZone%Me)
        CASE ('4.12')
            ALLOCATE(RootZone_v412_Type :: DummyRootZone%Me)
        CASE ('4.13')
            ALLOCATE(RootZone_v413_Type :: DummyRootZone%Me)
        CASE ('5.0')
            ALLOCATE(RootZone_v50_Type :: DummyRootZone%Me)
        CASE DEFAULT
            IF (PRESENT(Logger)) THEN
                CALL Logger%SetLastMessage('Root Zone Component version number is not recognized ('//TRIM(cVersion)//')!',f_iFatal,ThisProcedure)
            END IF
            iStat = -1
            RETURN
   END SELECT

   !Retrieve data
   CALL DummyRootZone%Me%GetLandUseAreasForTimePeriod_FileNotOpen(cRootZoneMainFileName,cWorkingDirectory,cBeginDate,cEndDate,TimeStep,AppGrid,iLUType,iLU,rLUAreas,iStat,Logger)
   
   !Kill dummy root zone object
   CALL DummyRootZone%Kill()
    
  END SUBROUTINE GetLandUseAreasForTimePeriod_FileNotOpen
  
  
  ! -------------------------------------------------------------
  ! --- GET AREAS OF A SPECIFIED LAND USE FOR ALL ELEMENTS FOR A RANGE OF TIME WHEN AREA FILE IS OPEN
  ! --- Note: This method is intended to be called outside of a Simulation run
  ! -------------------------------------------------------------
  SUBROUTINE GetLandUseAreasForTimePeriod_FileOpen(RootZone,cBeginDate,cEndDate,TimeStep,AppGrid,iLUType,iLU,rLUAreas,iStat)
    CLASS(RootZoneType),INTENT(INOUT) :: RootZone
    CHARACTER(LEN=*),INTENT(IN)       :: cBeginDate,cEndDate
    TYPE(TimeStepType),INTENT(IN)     :: TimeStep
    TYPE(AppGridType),INTENT(IN)      :: AppGrid
    INTEGER,INTENT(IN)                :: iLUType,iLU
    REAL(8),INTENT(OUT)               :: rLUAreas(:,:)  !For each (element,time)
    INTEGER,INTENT(OUT)               :: iStat
    
    !Retrieve data
    !No root zone (as when its file is not given, GetLandUseAreasForTimePeriod_FileNotOpen)
    IF (.NOT. ALLOCATED(RootZone%Me)) THEN
        rLUAreas = -999.0
        iStat    = 0
        RETURN
    END IF
    CALL RootZone%Me%GetLandUseAreasForTimePeriod_FileOpen(cBeginDate,cEndDate,TimeStep,AppGrid,iLUType,iLU,rLUAreas,iStat)
   
  END SUBROUTINE GetLandUseAreasForTimePeriod_FileOpen


  ! -------------------------------------------------------------
  ! --- DOES THE ROOT ZONE KEEP ITS LAND USE AREA FILES OPEN WHEN LOADED FOR INQUIRY?
  ! --- (they are always open during a simulation)
  ! -------------------------------------------------------------
  FUNCTION KeepsLandUseFilesOpenForInquiry(RootZone) RESULT(lOpen)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    LOGICAL                        :: lOpen

    IF (ALLOCATED(RootZone%Me)) THEN
        lOpen = RootZone%Me%KeepsLandUseFilesOpenForInquiry()
    ELSE
        lOpen = .FALSE.
    END IF

  END FUNCTION KeepsLandUseFilesOpenForInquiry

  
  ! -------------------------------------------------------------
  ! --- GET AREAS OF ALL LANDUSES FOR A LANDUSE CATEGORY AT ALL ELEMENTS FOR A RANGE OF TIME WHEN AREA FILE IS NOT OPEN
  ! --- Note: This method is intended to be called outside of a Simulation run
  ! -------------------------------------------------------------
  SUBROUTINE GetLandUseAreasForTimePeriod_All_FileNotOpen(cRootZoneMainFileName,cWorkingDirectory,cBeginDate,cEndDate,TimeStep,AppGrid,iLUType,rLUAreas,iStat)
    CHARACTER(LEN=*),INTENT(IN)       :: cRootZoneMainFileName,cWorkingDirectory,cBeginDate,cEndDate
    TYPE(TimeStepType),INTENT(IN)     :: TimeStep
    TYPE(AppGridType),INTENT(IN)      :: AppGrid
    INTEGER,INTENT(IN)                :: iLUType
    REAL(8),ALLOCATABLE,INTENT(INOUT) :: rLUAreas(:,:,:)  !For each (element,landuse,time)
    INTEGER,INTENT(OUT)               :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+44) :: ThisProcedure = ModName // 'GetLandUseAreasForTimePeriod_All_FileNotOpen'
    TYPE(RootZoneType)           :: DummyRootZone
    TYPE(GenericFileType)        :: RootZoneMainFile
    CHARACTER(:),ALLOCATABLE     :: cVersion
    
    !Return if no root zone file
    IF (cRootZoneMainFileName .EQ. '') THEN
        ALLOCATE(rLUAreas(0,0,0))
        iStat = 0
        RETURN
    END IF
    
    !Open root zone file and retrieve version number
    CALL RootZoneMainFile%New(FileName=cRootZoneMainFileName,InputFile=.TRUE.,IsTSFile=.FALSE.,iStat=iStat)  ;  IF (iStat .EQ. -1) RETURN
    CALL ReadVersion(RootZoneMainFile,'ROOT ZONE',cVersion,iStat,DefaultLogger)
    IF (iStat .EQ. -1) RETURN
    
    !Close file to reset it
    CALL RootZoneMainFile%Kill()
    
    !Allocate memory based on version
    SELECT CASE (TRIM(cVersion))
        CASE ('4.0')
            ALLOCATE(RootZone_v40_Type :: DummyRootZone%Me)
        CASE ('4.01')
            ALLOCATE(RootZone_v401_Type :: DummyRootZone%Me)
        CASE ('4.1')
            ALLOCATE(RootZone_v41_Type :: DummyRootZone%Me)
        CASE ('4.11')
            ALLOCATE(RootZone_v411_Type :: DummyRootZone%Me)
        CASE ('4.12')
            ALLOCATE(RootZone_v412_Type :: DummyRootZone%Me)
        CASE ('4.13')
            ALLOCATE(RootZone_v413_Type :: DummyRootZone%Me)
        CASE ('5.0')
            ALLOCATE(RootZone_v50_Type :: DummyRootZone%Me)
        CASE DEFAULT
            CALL DefaultLogger%SetLastMessage('Root Zone Component version number is not recognized ('//TRIM(cVersion)//')!',f_iFatal,ThisProcedure)
            iStat = -1
            RETURN
   END SELECT

   !Retrieve data
   CALL DummyRootZone%Me%GetLandUseAreasForTimePeriod_All_FileNotOpen(cRootZoneMainFileName,cWorkingDirectory,cBeginDate,cEndDate,TimeStep,AppGrid,iLUType,rLUAreas,iStat)
   
   !Kill dummy root zone object
   CALL DummyRootZone%Kill()
    
  END SUBROUTINE GetLandUseAreasForTimePeriod_All_FileNotOpen
  
  
  ! -------------------------------------------------------------
  ! --- GET AREAS OF ALL LANDUSES FOR A LANDUSE CATEGORY AT ALL ELEMENTS FOR A RANGE OF TIME WHEN AREA FILE IS OPEN
  ! --- Note: This method is intended to be called outside of a Simulation run
  ! -------------------------------------------------------------
  SUBROUTINE GetLandUseAreasForTimePeriod_All_FileOpen(RootZone,cBeginDate,cEndDate,TimeStep,AppGrid,iLUType,rLUAreas,iStat)
    CLASS(RootZoneType),INTENT(INOUT) :: RootZone
    CHARACTER(LEN=*),INTENT(IN)       :: cBeginDate,cEndDate
    TYPE(TimeStepType),INTENT(IN)     :: TimeStep
    TYPE(AppGridType),INTENT(IN)      :: AppGrid
    INTEGER,INTENT(IN)                :: iLUType
    REAL(8),ALLOCATABLE,INTENT(INOUT) :: rLUAreas(:,:,:)  !For each (element,landuse,time)
    INTEGER,INTENT(OUT)               :: iStat
    
    !Retrieve data
    CALL RootZone%Me%GetLandUseAreasForTimePeriod_All_FileOpen(cBeginDate,cEndDate,TimeStep,AppGrid,iLUType,rLUAreas,iStat)
   
  END SUBROUTINE GetLandUseAreasForTimePeriod_All_FileOpen
  
  
  ! -------------------------------------------------------------
  ! --- GET ELEMENTAL AG AREAS
  ! -------------------------------------------------------------
  SUBROUTINE GetElementAgAreas(RootZone,Areas)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    REAL(8),INTENT(OUT)            :: Areas(:)
    
    IF (RootZone%iComponentVersion .NE. 0) THEN
        CALL RootZone%Me%GetElementAgAreas(Areas)
    ELSE
        Areas = 0.0
    END IF
    
  END SUBROUTINE GetElementAgAreas
  
  
  ! -------------------------------------------------------------
  ! --- GET ELEMENTAL URBAN AREAS
  ! -------------------------------------------------------------
  SUBROUTINE GetElementUrbanAreas(RootZone,Areas)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    REAL(8),INTENT(OUT)            :: Areas(:)
    
    CALL RootZone%Me%GetElementUrbanAreas(Areas)
    
  END SUBROUTINE GetElementUrbanAreas
  
  
  ! -------------------------------------------------------------
  ! --- GET ELEMENTAL NATIVE VEGETATION AREAS
  ! -------------------------------------------------------------
  SUBROUTINE GetElementNativeVegAreas(RootZone,Areas)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    REAL(8),INTENT(OUT)            :: Areas(:)
    
    CALL RootZone%Me%GetElementNativeVegAreas(Areas)
    
  END SUBROUTINE GetElementNativeVegAreas
  
  
  ! -------------------------------------------------------------
  ! --- GET ELEMENTAL RIPARIAN VEGETATION AREAS
  ! -------------------------------------------------------------
  SUBROUTINE GetElementRiparianVegAreas(RootZone,Areas)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    REAL(8),INTENT(OUT)            :: Areas(:)
    
    CALL RootZone%Me%GetElementRiparianVegAreas(Areas)
    
  END SUBROUTINE GetElementRiparianVegAreas
  
  
  ! -------------------------------------------------------------
  ! --- GET SUBREGIONAL AG AREAS
  ! -------------------------------------------------------------
  SUBROUTINE GetSubregionAgAreas(RootZone,AppGrid,Areas)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)   :: AppGrid
    REAL(8),INTENT(OUT)            :: Areas(:)
    
    IF (RootZone%iComponentVersion .NE. 0) THEN
        CALL RootZone%Me%GetSubregionAgAreas(AppGrid,Areas)
    ELSE
        Areas = 0.0
    END IF
    
  END SUBROUTINE GetSubregionAgAreas
  
  
  ! -------------------------------------------------------------
  ! --- GET SUBREGIONAL URBAN AREAS
  ! -------------------------------------------------------------
  SUBROUTINE GetSubregionUrbanAreas(RootZone,AppGrid,Areas)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)   :: AppGrid
    REAL(8),INTENT(OUT)            :: Areas(:)
    
    CALL RootZone%Me%GetSubregionUrbanAreas(AppGrid,Areas)
    
  END SUBROUTINE GetSubregionUrbanAreas
  
  
  ! -------------------------------------------------------------
  ! --- GET SUBREGIONAL NATIVE VEGETATION AREAS
  ! -------------------------------------------------------------
  SUBROUTINE GetSubregionNativeVegAreas(RootZone,AppGrid,Areas)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)   :: AppGrid
    REAL(8),INTENT(OUT)            :: Areas(:)
    
    CALL RootZone%Me%GetSubregionNativeVegAreas(AppGrid,Areas)
    
  END SUBROUTINE GetSubregionNativeVegAreas
  
  
  ! -------------------------------------------------------------
  ! --- GET SUBREGIONAL RIPARIAN VEGETATION AREAS
  ! -------------------------------------------------------------
  SUBROUTINE GetSubregionRiparianVegAreas(RootZone,AppGrid,Areas)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)   :: AppGrid
    REAL(8),INTENT(OUT)            :: Areas(:)
    
    CALL RootZone%Me%GetSubregionRiparianVegAreas(AppGrid,Areas)
    
  END SUBROUTINE GetSubregionRiparianVegAreas
  
  
  ! -------------------------------------------------------------
  ! --- GET AG AREAS AT DEMAND LOCATIONS (ELEMENTS OR SUBREGIONS)
  ! -------------------------------------------------------------
  SUBROUTINE GetDemandAgAreas(RootZone,Areas)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    REAL(8),ALLOCATABLE            :: Areas(:)
    
    CALL RootZone%Me%GetDemandAgAreas(Areas)
    
  END SUBROUTINE GetDemandAgAreas
  
  
  ! -------------------------------------------------------------
  ! --- GET URBAN AREAS AT DEMAND LOCATIONS (ELEMENTS OR SUBREGIONS)
  ! -------------------------------------------------------------
  SUBROUTINE GetDemandUrbanAreas(RootZone,Areas)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    REAL(8),ALLOCATABLE            :: Areas(:)
    
    CALL RootZone%Me%GetDemandUrbanAreas(Areas)
    
  END SUBROUTINE GetDemandUrbanAreas
  
  
  ! -------------------------------------------------------------
  ! --- GET SURFACE FLOW DESTINATIONS
  ! -------------------------------------------------------------
  SUBROUTINE GetSurfaceFlowDestinations(RootZone,iLUType,NLocations,Dest)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iLUType,NLocations
    INTEGER,INTENT(OUT)            :: Dest(NLocations)
    
    IF (RootZone%iComponentVersion .NE. 0) THEN
        CALL RootZone%Me%GetSurfaceFlowDestinations(iLUType,NLocations,Dest)
    ELSE
        Dest = 0
    END IF

  END SUBROUTINE GetSurfaceFlowDestinations
  
  
  ! -------------------------------------------------------------
  ! --- GET SURFACE FLOW DESTINATION TYPES
  ! -------------------------------------------------------------
  SUBROUTINE GetSurfaceFlowDestinationTypes(RootZone,iLUType,NLocations,DestTypes)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iLUType,NLocations
    INTEGER,INTENT(OUT)            :: DestTypes(NLocations)
    
    IF (RootZone%iComponentVersion .NE. 0) THEN
        CALL RootZone%Me%GetSurfaceFlowDestinationTypes(iLUType,NLocations,DestTypes)
    ELSE
        DestTypes = 0
    END IF
    
  END SUBROUTINE GetSurfaceFlowDestinationTypes
  
  
  ! -------------------------------------------------------------
  ! --- GET PERCOLATION AT ALL LOCATIONS
  ! -------------------------------------------------------------
  SUBROUTINE GetElementPerc(RootZone,iElemRegions,rPerc)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iElemRegions(:)
    REAL(8),INTENT(OUT)            :: rPerc(:)
    
    !Return if root zone is not defined
    IF (RootZone%iComponentVersion .EQ. 0) RETURN
    
    !Print progress
    IF (ASSOCIATED(RootZone%Logger)) THEN
        CALL RootZone%Logger%EchoProgress('Retrieving percolation at all elements')
    ELSE
        CALL RootZone%Logger%EchoProgress('Retrieving percolation at all elements')
    END IF

    CALL RootZone%Me%GetElementPerc(iElemRegions,rPerc)
    
  END SUBROUTINE GetElementPerc


  ! -------------------------------------------------------------
  ! --- GET PERCOLATION AT EACH ELEMENT FOR A SPECIFIED LAND USE TYPE AT EACH LAND USE
  ! -------------------------------------------------------------
  SUBROUTINE GetElementPerc_ForLUType_AtEachLU(RootZone,iLUType,rPerc)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iLUType
    REAL(8),INTENT(OUT)            :: rPerc(:,:)
    
    IF (RootZone%iComponentVersion .EQ. 0) THEN
        rPerc = 0.0
    ELSE
        CALL RootZone%Me%GetElementPerc_ForLUType_AtEachLU(iLUType,rPerc)
    END IF

  END SUBROUTINE GetElementPerc_ForLUType_AtEachLU
  
  
  ! -------------------------------------------------------------
  ! --- GET PERCOLATION AT AN INDIVIDUAL LOCATIONS
  ! -------------------------------------------------------------
  FUNCTION GetPercElement(RootZone,iLocation) RESULT(Perc)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER,INTENT(IN)             :: iLocation
    REAL(8)                        :: Perc
  
    !Return if root zone is not defined
    IF (RootZone%iComponentVersion .EQ. 0) RETURN

    !Print progress
    IF (ASSOCIATED(RootZone%Logger)) THEN
        CALL RootZone%Logger%EchoProgress('Retrieving percolation at a specified element')
    ELSE
        CALL RootZone%Logger%EchoProgress('Retrieving percolation at a specified element')
    END IF

    Perc = RootZone%Me%GetPercElement(iLocation)
    
  END FUNCTION GetPercElement
  
  
  ! -------------------------------------------------------------
  ! --- GET DIRECT RUNOFF AND RETURN FLOW TO STREAMS
  ! -------------------------------------------------------------
  SUBROUTINE GetFlowsToStreams(RootZone,AppGrid,DirectRunoff,ReturnFlow,PondDrain,RiparianET)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)   :: AppGrid
    REAL(8),INTENT(OUT)            :: DirectRunoff(:),ReturnFlow(:),PondDrain(:)
    REAL(8),INTENT(INOUT)          :: RiparianET(:)
    
    IF (RootZone%iComponentVersion .NE. 0) CALL RootZone%Me%GetFlowsToStreams(AppGrid,DirectRunoff,ReturnFlow,PondDrain,RiparianET)
    
  END SUBROUTINE GetFlowsToStreams
  
  
  ! -------------------------------------------------------------
  ! --- GET DIRECT RUNOFF AND RETURN FLOW TO LAKES
  ! -------------------------------------------------------------
  SUBROUTINE GetFlowsToLakes(RootZone,AppGrid,DirectRunoff,ReturnFlow,PondDrain)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)   :: AppGrid
    REAL(8),INTENT(OUT)            :: DirectRunoff(:),ReturnFlow(:),PondDrain(:)
    
    IF (RootZone%iComponentVersion .NE. 0) CALL RootZone%Me%GetFlowsToLakes(AppGrid,DirectRunoff,ReturnFlow,PondDrain)
    
  END SUBROUTINE GetFlowsToLakes
  
  
  ! -------------------------------------------------------------
  ! --- GET THE VERSION NUMBER OF THE CURRENT ROOT ZONE OBJECT
  ! -------------------------------------------------------------
  FUNCTION GetActiveVersion(RootZone) RESULT(iVersion)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    INTEGER                        :: iVersion
    
    iVersion = RootZone%iComponentVersion
    
  END FUNCTION GetActiveVersion
  
  
  ! -------------------------------------------------------------
  ! --- GET SUBREGIONAL TOTAL PERCOLATION FROM ALL LAND USES
  ! -------------------------------------------------------------
  FUNCTION GetRegionalPerc(RootZone,AppGrid) RESULT(RPERC)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)   :: AppGrid
    REAL(8)                        :: RPERC(AppGrid%NSubregions+1)
    
    IF (RootZone%iComponentVersion .EQ. 0.0) THEN
        RPERC = 0.0
    ELSE
        RPERC = RootZone%Me%RegionalPerc(AppGrid)
    END IF
 
  END FUNCTION GetRegionalPerc

  
  ! -------------------------------------------------------------
  ! --- GET SUBREGIONAL RETURN FLOW FROM AG LANDS
  ! -------------------------------------------------------------
  SUBROUTINE GetRegionalReturnFlow_Ag(RootZone,AppGrid,RReturnFlow)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)   :: AppGrid
    REAL(8),INTENT(OUT)            :: RReturnFlow(AppGrid%NSubregions+1)
    
    IF (RootZone%iComponentVersion .EQ. 0.0) THEN
        RReturnFlow = 0.0
    ELSE
        CALL RootZone%Me%RegionalReturnFlow_Ag(AppGrid,RReturnFlow)
    END IF
 
  END SUBROUTINE GetRegionalReturnFlow_Ag

  
  ! -------------------------------------------------------------
  ! --- GET SUBREGIONAL RETURN FLOW FROM URBAN LANDS
  ! -------------------------------------------------------------
  SUBROUTINE GetRegionalReturnFlow_Urb(RootZone,AppGrid,RReturnFlow)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    TYPE(AppGridType),INTENT(IN)   :: AppGrid
    REAL(8),INTENT(OUT)            :: RReturnFlow(AppGrid%NSubregions+1)
    
    IF (RootZone%iComponentVersion .EQ. 0.0) THEN
        RReturnFlow = 0.0
    ELSE
        CALL RootZone%Me%RegionalReturnFlow_Urb(AppGrid,RReturnFlow)
    END IF
 
  END SUBROUTINE GetRegionalReturnFlow_Urb


  
  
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
  ! --- SET THE LAKE ELEMENT FLAG
  ! -------------------------------------------------------------
  SUBROUTINE SetLakeElemFlag(RootZone,iLakeElem)
    CLASS(RootZoneType) :: RootZone
    INTEGER,INTENT(IN)  :: iLakeElem(:)
    
    IF (RootZone%iComponentVersion .NE. 0) CALL RootZone%Me%SetLakeElemFlag(iLakeElem)

  END SUBROUTINE SetLakeElemFlag
  
  
  ! -------------------------------------------------------------
  ! --- SET SUPPLY TO DEMAND LOCATIONS
  ! -------------------------------------------------------------
  SUBROUTINE SetSupply(RootZone,rSupply,iSupplyType,iSupplyFor)
    CLASS(RootZoneType) :: RootZone
    REAL(8),INTENT(IN)  :: rSupply(:)
    INTEGER,INTENT(IN)  :: iSupplyType,iSupplyFor
    
    IF (RootZone%iComponentVersion .EQ. 0) RETURN
    
    CALL RootZone%Me%SetSupply(rSupply,iSupplyType,iSupplyFor)
    
  END SUBROUTINE SetSupply
  
  
  ! -------------------------------------------------------------
  ! --- SET ACTUAL RIPARIAN ET TAKEN OUT FROM STREAMS
  ! -------------------------------------------------------------
  SUBROUTINE SetActualRiparianET_AtStrmNodes(RootZone,RiparianETFrac)
    CLASS(RootZoneType) :: RootZone
    REAL(8),INTENT(IN)  :: RiparianETFrac(:)
    
    SELECT TYPE (p => RootZone%Me)
        CLASS IS (RootZone_v41_Type)
            CALL p%SetActualRiparianET_AtStrmNodes(RiparianETFrac)
        CLASS DEFAULT 
            RETURN
    END SELECT
  
  END SUBROUTINE SetActualRiparianET_AtStrmNodes
  
  
  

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
  SUBROUTINE ReadRestartData(RootZone,InFile,lConvertMoistToDepth,iStat)
    CLASS(RootZoneType)   :: RootZone
    TYPE(GenericFileType) :: InFile
    LOGICAL,INTENT(IN)    :: lConvertMoistToDepth
    INTEGER,INTENT(OUT)   :: iStat
    
    CALL RootZone%Me%ReadRestartData(InFile,lConvertMoistToDepth,iStat)

  END SUBROUTINE ReadRestartData


  ! -------------------------------------------------------------
  ! --- READ SOIL MOISTURE DEPTHS FROM THE RESTART FILE
  ! -------------------------------------------------------------
  SUBROUTINE ReadRestartMoistDepths(RootZone,InFile,iStat)
    CLASS(RootZoneType)   :: RootZone
    TYPE(GenericFileType) :: InFile
    INTEGER,INTENT(OUT)   :: iStat

    CALL RootZone%Me%ReadRestartMoistDepths(InFile,iStat)

  END SUBROUTINE ReadRestartMoistDepths
  
  
  ! -------------------------------------------------------------
  ! --- READ ROOT ZONE RELATED TIME SERIES DATA
  ! -------------------------------------------------------------
  SUBROUTINE ReadTSData(RootZone,AppGrid,TimeStep,Precip,ETData,iStat,RegionLUAreas)
    CLASS(RootZoneType)                :: RootZone
    TYPE(AppGridType),INTENT(IN)       :: AppGrid
    TYPE(TimeStepType),INTENT(IN)      :: TimeStep
    TYPE(PrecipitationType),INTENT(IN) :: Precip
    TYPE(ETType),INTENT(IN)            :: ETData
    INTEGER,INTENT(OUT)                :: iStat
    REAL(8),OPTIONAL,INTENT(IN)        :: RegionLUAreas(:,:)  !Should come as (region,land use) format. If provided, will overwrite regional land-use areas (for cell-level calculations regional areas will be distributed to cells)
    
    !Local variables
    INTEGER             :: indxRegion,indxElem,iElem
    REAL(8)             :: rLandArea
    REAL(8),ALLOCATABLE :: RegionLUAreas_Work(:,:)

    !Initialize
    iStat = 0

    IF (RootZone%iComponentVersion .NE. 0) THEN
        IF (PRESENT(RegionLUAreas)) THEN
            !First, compute regional land-use areas based on normalized fractions for subregional areas to avoid any inconsistencies;
            !lake elements have no land use, so the land uses cover the rest of the subregion
            ALLOCATE (RegionLUAreas_Work(SIZE(RegionLUAreas,DIM=1),SIZE(RegionLUAreas,DIM=2)))
            RegionLUAreas_Work = RegionLUAreas
            DO indxRegion=1,AppGrid%NSubregions
                rLandArea = AppGrid%AppSubregion(indxRegion)%Area
                IF (ALLOCATED(RootZone%Me%Flags%lLakeElems)) THEN
                    DO indxElem=1,SIZE(AppGrid%AppSubregion(indxRegion)%RegionElements)
                        iElem = AppGrid%AppSubregion(indxRegion)%RegionElements(indxElem)
                        IF (RootZone%Me%Flags%lLakeElems(iElem)) rLandArea = rLandArea - AppGrid%AppElement(iElem)%Area
                    END DO
                END IF
                CALL NormalizeArray(RegionLUAreas_Work(indxRegion,:))
                RegionLUAreas_Work(indxRegion,:) = RegionLUAreas_Work(indxRegion,:) * rLandArea
            END DO
            CALL RootZone%Me%ReadTSData(AppGrid,TimeStep,Precip,ETData,iStat,RegionLUAreas_Work)
        ELSE
            CALL RootZone%Me%ReadTSData(AppGrid,TimeStep,Precip,ETData,iStat)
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
  SUBROUTINE PrintRestartData(RootZone,OutFile)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    TYPE(GenericFileType)          :: OutFile
    
    CALL RootZone%Me%PrintRestartData(OutFile)

  END SUBROUTINE PrintRestartData


  ! -------------------------------------------------------------
  ! --- PRINT SOIL MOISTURE DEPTHS TO THE RESTART FILE
  ! -------------------------------------------------------------
  SUBROUTINE PrintRestartMoistDepths(RootZone,OutFile)
    CLASS(RootZoneType),INTENT(IN) :: RootZone
    TYPE(GenericFileType)          :: OutFile

    CALL RootZone%Me%PrintRestartMoistDepths(OutFile)

  END SUBROUTINE PrintRestartMoistDepths
  
  
  ! -------------------------------------------------------------
  ! --- GATEWAY PROCEDURE TO PRINT OUT RESULTS
  ! -------------------------------------------------------------
  SUBROUTINE PrintResults(RootZone,AppGrid,ETData,TimeStep,lEndOfSimulation)
    CLASS(RootZoneType)           :: RootZone
    TYPE(AppGridType),INTENT(IN)  :: AppGrid
    TYPE(ETType),INTENT(IN)       :: ETData
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    LOGICAL,INTENT(IN)            :: lEndOfSimulation
    
    IF (RootZone%iComponentVersion .NE. 0) CALL RootZone%Me%PrintResults(AppGrid,ETData,TimeStep,lEndOfSimulation)
    
  END SUBROUTINE PrintResults

    
    
    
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
  SUBROUTINE ComputeWaterDemand(RootZone,AppGrid,TimeStep,ETData,iStat)
    CLASS(RootZoneType)           :: RootZone
    TYPE(AppGridType),INTENT(IN)  :: AppGrid
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    TYPE(ETType),INTENT(IN)       :: ETData
    INTEGER,INTENT(OUT)           :: iStat
    
    iStat = 0
    CALL RootZone%Me%ComputeWaterDemand(AppGrid,TimeStep,ETData,iStat)
    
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
  ! --- CONVERT TIME UNIT OF ROOT ZONE RELATED ENTITIES
  ! -------------------------------------------------------------
  SUBROUTINE ConvertTimeUnit(RootZone,NewUnit)
    CLASS(RootZoneType)         :: RootZone
    CHARACTER(LEN=*),INTENT(IN) :: NewUnit

    IF (RootZone%iComponentVersion .NE. 0) CALL RootZone%Me%ConvertTimeUnit(NewUnit)
    
  END SUBROUTINE ConvertTimeUnit
  
  
  ! -------------------------------------------------------------
  ! --- ADVANCE STATE OF ROOT ZONE IN TIME
  ! -------------------------------------------------------------
  SUBROUTINE AdvanceState(RootZone)
    CLASS(RootZoneType) :: RootZone
    
    IF (RootZone%iComponentVersion .NE. 0) CALL RootZone%Me%AdvanceState()
  
  END SUBROUTINE AdvanceState
  
  
  ! -------------------------------------------------------------
  ! --- ZERO OUT WATER SUPPLY
  ! -------------------------------------------------------------
  SUBROUTINE ZeroSupply(RootZone)
    CLASS(RootZoneType) :: RootZone
  
    CALL RootZone%Me%ZeroSupply()
    
  END SUBROUTINE ZeroSupply
  
  
  ! -------------------------------------------------------------
  ! --- ZERO OUT SURFACE FLOWS
  ! -------------------------------------------------------------
  SUBROUTINE ZeroSurfaceFlows(RootZone)
    CLASS(RootZoneType) :: RootZone
  
    CALL RootZone%Me%ZeroSurfaceFlows()
    
  END SUBROUTINE ZeroSurfaceFlows
  
  
  ! -------------------------------------------------------------
  ! --- SIMULATE SOIL MOISTURE IN ROOT ZONE
  ! -------------------------------------------------------------
  SUBROUTINE Simulate(RootZone,AppGrid,TimeStep,ETData,iStat)
    CLASS(RootZoneType)           :: RootZone
    TYPE(AppGridType),INTENT(IN)  :: AppGrid
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    TYPE(ETType),INTENT(IN)       :: ETData
    INTEGER,INTENT(OUT)           :: iStat
     
    iStat = 0
    IF (RootZone%iComponentVersion .NE. 0) CALL RootZone%Me%Simulate(AppGrid,TimeStep,ETData,iStat)
    
  END SUBROUTINE Simulate
  
  
  ! -------------------------------------------------------------
  ! --- COMPUTE GW INFLOW TO ROOT ZONE
  ! -------------------------------------------------------------
  SUBROUTINE ComputeGWInflow(RootZone,DepthToGW,Sy)
    CLASS(RootZoneType) :: RootZone
    REAL(8),INTENT(IN)  :: DepthToGW(:),Sy(:)
    
    SELECT TYPE (p => RootZone%Me)
        CLASS IS (RootZone_v41_Type)
            CALL p%ComputeETFromGW_Max(DepthToGW,Sy)
        CLASS DEFAULT
            RETURN
    END SELECT
       
  END SUBROUTINE ComputeGWInflow


  ! -------------------------------------------------------------
  ! --- COMPUTE FUTURE DEMANDS NTIL A SPECIFIED DATE
  ! --- Note: Must be called after ReadTSData method for proper operation
  ! -------------------------------------------------------------
  SUBROUTINE ComputeFutureWaterDemands(RootZone,AppGrid,TimeStep,Precip,ET,cEndFutureDemandDate,iStat)
    CLASS(RootZoneType)           :: RootZone
    TYPE(AppGridType),INTENT(IN)  :: AppGrid
    TYPE(TimeStepType),INTENT(IN) :: TimeStep
    TYPE(PrecipitationType)       :: Precip
    TYPE(ETType)                  :: ET
    CHARACTER(LEN=*),INTENT(IN)   :: cEndFutureDemandDate
    INTEGER,INTENT(OUT)           :: iStat
    
    
    IF (RootZone%iComponentVersion .NE. 0) THEN
        CALL RootZone%Me%ComputeFutureWaterDemand(AppGrid,TimeStep,Precip,ET,cEndFutureDemandDate,iStat)
    ELSE
        iStat = 0
    END IF
    
  END SUBROUTINE ComputeFutureWaterDemands
    
END MODULE


