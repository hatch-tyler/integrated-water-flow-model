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
MODULE Class_StrmNodeBudget
  USE MessageLogger       , ONLY: MessageArray                   , &
                                  MessageLoggerType              , &
                                  f_iFatal
  USE IOInterface         , ONLY: GenericFileType                                                
  USE TimeSeriesUtilities , ONLY: TimeStepType                                       
  USE GeneralUtilities    , ONLY: GetUniqueArrayComponents       , &
                                  StripTextUntilCharacter        , &
                                  CleanSpecialCharacters         , &
                                  EstablishAbsolutePathFileName  , &
                                  IntToText                      , &
                                  ConvertID_To_Index             , &
                                  LocateInList, &
                                   f_cInlineCommentChar
  USE Package_Budget      , ONLY: BudgetType                     , &
                                  BudgetHeaderType               , &
                                  f_iMaxLocationNameLen          , &
                                  f_iColumnHeaderLen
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
  PUBLIC :: StrmNodeBudgetType


  ! -------------------------------------------------------------
  ! --- STREAM NODE BUDGET DATA TYPE
  ! -------------------------------------------------------------
  TYPE StrmNodeBudgetType
    TYPE(MessageLoggerType),POINTER :: Logger => NULL()
    INTEGER             :: NBudNodes                      = 0        !Number of nodes for budget printing
    INTEGER,ALLOCATABLE :: iBudNodes(:)                              !Stream nodes for budget output
    LOGICAL             :: StrmNodeBudRawFile_Defined     = .FALSE.  !Flag to see if a budget output will be created
    TYPE(BudgetType)    :: StrmNodeBudRawFile                        !Output file
  CONTAINS 
    PROCEDURE,PASS   :: New         => StrmNodeBudget_New
    PROCEDURE,PASS   :: Kill        => StrmNodeBudget_Kill
    PROCEDURE,PASS   :: GetBudNodes
    PROCEDURE,PASS   :: GetBudget_NColumns
    PROCEDURE,PASS   :: GetBudget_ColumnTitles
    PROCEDURE,NOPASS :: GetBudget_MonthlyFlows_GivenFile
    PROCEDURE,PASS   :: GetBudget_MonthlyFlows_GivenStrmNodeBudget
    PROCEDURE,PASS   :: GetBudget_TSData
    GENERIC          :: GetBudget_MonthlyFlows  => GetBudget_MonthlyFlows_GivenFile           , &
                                                   GetBudget_MonthlyFlows_GivenStrmNodeBudget
  END TYPE StrmNodeBudgetType
  

  ! -------------------------------------------------------------
  ! --- ABSTRACT PROCEDURE INTERFACES
  ! -------------------------------------------------------------
  ABSTRACT INTERFACE

     FUNCTION Abstract_PrepareStreamNodeBudgetHeader(NLocations,iPrintReachBudgetOrder,iReachIDs,iStrmNodeIDs,NTIME,TimeStep,cVersion,cReachNames,iBudNodes) RESULT(Header)
        IMPORT                               :: TimeStepType,BudgetHeaderType
        INTEGER,INTENT(IN)                   :: NLocations,iPrintReachBudgetOrder(:),iReachIDs(:),iStrmNodeIDs(:),NTIME
        TYPE(TimeStepType),INTENT(IN)        :: TimeStep
        CHARACTER(LEN=*),INTENT(IN)          :: cVersion
        CHARACTER(LEN=*),OPTIONAL,INTENT(IN) :: cReachNames(:)
        INTEGER,OPTIONAL,INTENT(IN)          :: iBudNodes(:)
        TYPE(BudgetHeaderType)               :: Header
     END FUNCTION Abstract_PrepareStreamNodeBudgetHeader

  END INTERFACE  
  
  
  ! -------------------------------------------------------------
  ! --- MISC. ENTITIES
  ! -------------------------------------------------------------
  INTEGER,PARAMETER                   :: ModNameLen = 22
  CHARACTER(LEN=ModNameLen),PARAMETER :: ModName    = 'Class_StrmNodeBudget::'
  
  
  
  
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
  ! --- NEW STREAM NODE BUDGET DATA
  ! -------------------------------------------------------------
  SUBROUTINE StrmNodeBudget_New(StrmNodeBudget,Logger,IsRoutedStreams,IsForInquiry,cWorkingDirectory,iReachIDs,iStrmNodeIDs,NTIME,TimeStep,cVersion,pProcPrepareHeader,InFile,iStat)
    CLASS(StrmNodeBudgetType),INTENT(OUT)             :: StrmNodeBudget
    TYPE(MessageLoggerType),POINTER,INTENT(IN)        :: Logger
    LOGICAL,INTENT(IN)                                :: IsRoutedStreams,IsForInquiry
    CHARACTER(LEN=*),INTENT(IN)                       :: cWorkingDirectory
    INTEGER,INTENT(IN)                                :: iReachIDs(:),iStrmNodeIDs(:),NTIME
    TYPE(TimeStepType),INTENT(IN)                     :: TimeStep
    CHARACTER(LEN=*),INTENT(IN)                       :: cVersion
    PROCEDURE(Abstract_PrepareStreamNodeBudgetHeader) :: pProcPrepareHeader
    TYPE(GenericFileType)                             :: InFile
    INTEGER,INTENT(OUT)                               :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+18),PARAMETER :: ThisProcedure = ModName // 'StrmNodeBudget_New'
    INTEGER                                :: NBudNodes,ErrorCode,indxNode,iStrmNodeID,iDummyArray(0)
    CHARACTER                              :: BudFileName*1000
    TYPE(BudgetHeaderType)                 :: BudHeader
    INTEGER,ALLOCATABLE                    :: iArrayOut(:)
    CHARACTER(:),ALLOCATABLE               :: cAbsPathFileName
    
    !Set Logger
    StrmNodeBudget%Logger => Logger

    !Number of nodes for which budget output is desired
    CALL InFile%ReadData(NBudNodes,iStat)  ;  IF (iStat .EQ. -1) RETURN
    IF (IsRoutedStreams) THEN
        StrmNodeBudget%NBudNodes = NBudNodes
        ALLOCATE (StrmNodeBudget%iBudNodes(NBudNodes))
    END IF
    
    !Budget binary output filename
    CALL InFile%ReadData(BudFileName,iStat)  ;  IF (iStat .EQ. -1) RETURN
    BudFileName = StripTextUntilCharacter(BudFileName,f_cInlineCommentChar) 
    CALL CleanSpecialCharacters(BudFileName)
    
    !Stream nodes for budget output
    IF (IsRoutedStreams) THEN
        DO indxNode=1,NBudNodes
           CALL InFile%ReadData(iStrmNodeID,iStat)  
           IF (iStat .EQ. -1) RETURN
           CALL ConvertID_To_Index(iStrmNodeID,iStrmNodeIDs,StrmNodeBudget%iBudNodes(indxNode))
           IF (StrmNodeBudget%iBudNodes(indxNode) .EQ. 0) THEN
               CALL StrmNodeBudget%Logger%SetLastMessage('Stream node ID '//TRIM(IntToText(iStrmNodeID))//' listed for stream node budget printing is not in the model!',f_iFatal,ThisProcedure)
               iStat = -1
               RETURN
           END IF
        END DO
        
        !Make sure that stream nodes for budget are not repeated
        IF (NBudNodes .GT. 0) THEN
            CALL GetUniqueArrayComponents(StrmNodeBudget%iBudNodes,iArrayOut)
            IF (SIZE(iArrayOut) .NE. NBudNodes) THEN
                MessageArray(1) = "Some stream node numbers listed for stream node budget print-out are repeated!"
                MessageArray(2) = "Make sure repeated node numbers are deleted."
                CALL StrmNodeBudget%Logger%SetLastMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
                iStat = -1
                RETURN
            END IF
        END IF
    ELSE
        !If streams are not simulated, burn through the entries
        DO indxNode=1,nBudNodes
           CALL InFile%ReadData(iStrmNodeID,iStat)  
        END DO
        RETURN
    END IF
    
    
    !Return if no node budget output is desired
    IF (NBudNodes.EQ.0  .OR. BudFileName.EQ.'') THEN
      StrmNodeBudget%NBudNodes = 0
      DEALLOCATE (StrmNodeBudget%iBudNodes , STAT=ErrorCode)
      RETURN
    END IF
    
    !Otherwise, open the budget binary file
    IF (IsRoutedStreams) THEN
        CALL EstablishAbsolutePathFileName(TRIM(ADJUSTL(BudFileName)),cWorkingDirectory,cAbsPathFileName)
        IF (IsForInquiry) THEN
            CALL StrmNodeBudget%StrmNodeBudRawFile%New(StrmNodeBudget%Logger,cAbsPathFileName,iStat)
            IF (iStat .EQ. -1) RETURN
        ELSE
            BudHeader = pProcPrepareHeader(NBudNodes,iDummyArray,iReachIDs,iStrmNodeIDs,NTIME,TimeStep,cVersion,iBudNodes=StrmNodeBudget%iBudNodes)
            CALL StrmNodeBudget%StrmNodeBudRawFile%New(StrmNodeBudget%Logger,cAbsPathFileName,BudHeader,iStat)
            IF (iStat .EQ. -1) RETURN
            CALL BudHeader%Kill()
        END IF
        StrmNodeBudget%StrmNodeBudRawFile_Defined = .TRUE.
    END IF
    
  END SUBROUTINE StrmNodeBudget_New

  
    
    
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
  ! --- KILL STREAM NODE BUDGET OUTPUT OBJECT
  ! -------------------------------------------------------------
  SUBROUTINE StrmNodeBudget_Kill(StrmNodeBudget)
    CLASS(StrmNodeBudgetType) :: StrmNodeBudget
    
    !Local variables
    INTEGER                  :: ErrorCode
    TYPE(StrmNodeBudgetType) :: Dummy
    
    !Deallocate array attributes
    DEALLOCATE (StrmNodeBudget%iBudNodes , STAT=ErrorCode)
    
    !Close output file
    CALL StrmNodeBudget%StrmNodeBudRawFile%Kill()
    
    !Set attributes to their default values
    SELECT TYPE (p => StrmNodeBudget)
        TYPE IS (StrmNodeBudgetType)
            p = Dummy
    END SELECT
    
  END SUBROUTINE StrmNodeBudget_Kill
    


    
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
  ! --- GET THE NODE NUMBERS WITH BUDGET OUTPUT
  ! -------------------------------------------------------------
  SUBROUTINE GetBudNodes(StrmNodeBudget,iBudNodes)
    CLASS(StrmNodeBudgetType),INTENT(IN) :: StrmNodeBudget
    INTEGER,ALLOCATABLE,INTENT(OUT)      :: iBudNodes(:)
    
    ALLOCATE (iBudNodes(StrmNodeBudget%NBudNodes))
    iBudNodes = StrmNodeBudget%iBudNodes
    
  END SUBROUTINE GetBudNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF COLUMNS IN BUDGET FILE (EXCLUDING TIME COLUMN) 
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_NColumns(StrmNodeBudget,iBudIndex,iNCols,iStat)
    CLASS(StrmNodeBudgetType),INTENT(IN) :: StrmNodeBudget
    INTEGER,INTENT(IN)                   :: iBudIndex
    INTEGER,INTENT(OUT)                  :: iNCols,iStat  
    
    !Local variables
    CHARACTER(LEN=ModNameLen+18) :: ThisProcedure = ModName // 'GetBudget_NColumns'
    
    !Check if a budget file is defined
    IF (.NOT. StrmNodeBudget%StrmNodeBudRawFile_Defined) THEN
        CALL StrmNodeBudget%Logger%SetLastMessage('Stream node budget file does not exist to retrieve the number of budget columns!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    
    !Get number of columns (includes Time column)
    CALL StrmNodeBudget%StrmNodeBudRawFile%GetNDataColumns(iBudIndex,iNCols,iStat) 
        
    !Exclude Time column
    iNCols = iNCols - 1
        
  END SUBROUTINE GetBudget_NColumns

  
  ! -------------------------------------------------------------
  ! --- GET BUDGET COLUMN TITLES (EXCLUDING TIME COLUMN) 
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_ColumnTitles(StrmNodeBudget,iBudIndex,cUnitLT,cUnitAR,cUnitVL,cColTitles,iStat)
    CLASS(StrmNodeBudgetType),INTENT(IN)     :: StrmNodeBudget
    INTEGER,INTENT(IN)                       :: iBudIndex
    CHARACTER(LEN=*),INTENT(IN)              :: cUnitLT,cUnitAR,cUnitVL
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cColTitles(:)       
    INTEGER,INTENT(OUT)                      :: iStat
        
    !Local variables
    CHARACTER(LEN=ModNameLen+22)                  :: ThisProcedure = ModName // 'GetBudget_ColumnTitles'
    INTEGER                                       :: iNCols,iErrorCode
    CHARACTER(LEN=f_iColumnHeaderLen),ALLOCATABLE :: cColTitles_Local(:)
    
    !Check if a budget file is defined
    IF (.NOT. StrmNodeBudget%StrmNodeBudRawFile_Defined) THEN
        CALL StrmNodeBudget%Logger%SetLastMessage('Stream node budget file does not exist to retrieve the budget column titles!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    
    !Number of columns (includes Time column)
    CALL StrmNodeBudget%StrmNodeBudRawFile%GetNDataColumns(iBudIndex,iNCols,iStat)
    IF (iStat .NE. 0) RETURN
    
    !Get column titles (includes Time column)
    ALLOCATE (cColTitles_Local(iNCols))
    cColTitles_Local = StrmNodeBudget%StrmNodeBudRawFile%GetFullColumnHeaders(iBudIndex,iNCols)
    
    !Insert units
    CALL StrmNodeBudget%StrmNodeBudRawFile%ModifyFullColumnHeaders(cUnitLT,cUnitAR,cUnitVL,cColTitles_Local)
    
    !Remove Time column
    iNCols = iNCols - 1
    ALLOCATE (cColTitles(iNCols))
    cColTitles = ADJUSTL(cColTitles_Local(2:))
    
    !Clear memory
    DEALLOCATE (cColTitles_Local , STAT=iErrorCode)

  END SUBROUTINE GetBudget_ColumnTitles

  
  ! -------------------------------------------------------------
  ! --- GET MONTHLY BUDGET FLOWS FROM StrmNodeBudget OBJECT 
  ! --- (Assumes cBeginDate and cEndDate are adjusted properly)
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_MonthlyFlows_GivenStrmNodeBudget(StrmNodeBudget,iStrmNodeWithBudget,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat)
    CLASS(StrmNodeBudgetType),INTENT(IN)     :: StrmNodeBudget
    CHARACTER(LEN=*),INTENT(IN)              :: cBeginDate,cEndDate
    INTEGER,INTENT(IN)                       :: iStrmNodeWithBudget
    REAL(8),INTENT(IN)                       :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)          :: rFlows(:,:)  !In (column,month) format
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cFlowNames(:)
    INTEGER,INTENT(OUT)                      :: iStat
    
    !Local variables
    CHARACTER(LEN=ModNameLen+42) :: ThisProcedure = ModName // 'GetBudget_MonthlyFlows_GivenStrmNodeBudget'
    
    !Check if a budget file is defined
    IF (.NOT. StrmNodeBudget%StrmNodeBudRawFile_Defined) THEN
        CALL StrmNodeBudget%Logger%SetLastMessage('Stream node budget file does not exist to retrieve monthly budget flows!',f_iFatal,ThisProcedure)
        iStat = -1
        RETURN
    END IF
    
    !Retrieve flows
    CALL GetBudget_MonthlyFlows_GivenFile(StrmNodeBudget%StrmNodeBudRawFile,iStrmNodeWithBudget,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat)
        
  END SUBROUTINE GetBudget_MonthlyFlows_GivenStrmNodeBudget

  
  ! -------------------------------------------------------------
  ! --- GET MONTHLY BUDGET FLOWS FROM A DEFINED BUDGET FILE
  ! --- (Assumes cBeginDate and cEndDate are adjusted properly)
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_MonthlyFlows_GivenFile(Budget,iStrmNodeWithBudget,cBeginDate,cEndDate,rFactVL,rFlows,cFlowNames,iStat)
    TYPE(BudgetType),INTENT(IN)              :: Budget      !Assumes Budget file is already open
    CHARACTER(LEN=*),INTENT(IN)              :: cBeginDate,cEndDate
    INTEGER,INTENT(IN)                       :: iStrmNodeWithBudget
    REAL(8),INTENT(IN)                       :: rFactVL
    REAL(8),ALLOCATABLE,INTENT(OUT)          :: rFlows(:,:)  !In (column,month) format
    CHARACTER(LEN=*),ALLOCATABLE,INTENT(OUT) :: cFlowNames(:)
    INTEGER,INTENT(OUT)                      :: iStat
    
    !Local variables
    INTEGER             :: iDimActual,iNTimeSteps,iNCols,indx
    INTEGER,ALLOCATABLE :: iReadCols(:)
    REAL(8),ALLOCATABLE :: rValues(:,:)
    
    !Number of columns available in the Budget file (includes Time column)
    CALL Budget%GetNDataColumns(1,iNCols,iStat)
    IF (iStat .NE. 0) RETURN
    
    !BACKWARD COMPATIBILITY: 
    ! 17 columns: Original number of columns
    ! 18 columns: Diversion Spills column is added
    ! 19 columns: GW Return Flow column is added
    ALLOCATE (iReadCols(iNCols-3))  !Remove Time, Discrepancy and Diversion Shortage columns
    iReadCols = [(indx,indx=1,iNCols-3)]
    
    !Get simulation time steps and allocate array to read data
    iNTimeSteps = Budget%GetNTimeSteps()
    ALLOCATE (rValues(SIZE(iReadCols)+1,iNTimeSteps)) !Adding 1 to the first dimension for Time column; it will be removed later
    
    !Read data
    CALL Budget%ReadData(iStrmNodeWithBudget,iReadCols,'1MON',cBeginDate,cEndDate,0d0,0d0,0d0,1d0,1d0,rFactVL,iDimActual,rValues,iStat)
    IF (iStat .NE. 0) RETURN
    
    !Store values in return argument
    ALLOCATE (rFlows(iNCols-4,iDimActual) , cFlowNames(iNCols-4))
    !Original budget columns
    IF (iNCols .EQ. 17) THEN
    rFlows(1,:)  = rValues(2,1:iDimActual)                             !Upstream Inflow              
    rFlows(2,:)  = -rValues(3,1:iDimActual)                            !Downstream Outflow          
    rFlows(3,:)  = rValues(4,1:iDimActual)                             !Tributary Inflow            
    rFlows(4,:)  = rValues(5,1:iDimActual)                             !Tile Drain                  
    rFlows(5,:)  = rValues(6,1:iDimActual)                             !Runoff                      
    rFlows(6,:)  = rValues(7,1:iDimActual)                             !Return Flow                  
    rFlows(7,:)  = rValues(8,1:iDimActual)                             !Pond drain                 
    rFlows(8,:)  = rValues(9,1:iDimActual) + rValues(10,1:iDimActual)  !Gain from GW    
    rFlows(9,:)  = rValues(11,1:iDimActual)                            !Gain from Lake               
    rFlows(10,:) = -rValues(12,1:iDimActual)                           !Riparian ET 
    rFlows(11,:) = -rValues(13,1:iDimActual)                           !Surface evaporation 
    rFlows(12,:) = -rValues(14,1:iDimActual)                           !Diversion                    
    rFlows(13,:) = -rValues(15,1:iDimActual)                           !By-pass Flow                 
    
    !Flow names
    cFlowNames     = ''
    cFlowNames(1)  = 'Upstream Inflow'    
    cFlowNames(2)  = 'Downstream Outflow' 
    cFlowNames(3)  = 'Tributary Inflow'   
    cFlowNames(4)  = 'Tile Drain'         
    cFlowNames(5)  = 'Runoff'             
    cFlowNames(6)  = 'Return Flow'        
    cFlowNames(7)  = 'Pond Drain'        
    cFlowNames(8)  = 'Gain from GW'    
    cFlowNames(9)  = 'Gain from Lake'     
    cFlowNames(10) = 'Riparian ET'
    cFlowNames(11) = 'Surface Evaporation'
    cFlowNames(12) = 'Diversion'          
    cFlowNames(13) = 'Bypass Flow'       
    
    !Diversion Spills column is included
    ELSE IF (iNCols .EQ. 18) THEN
        rFlows(1,:)  =  rValues(2,1:iDimActual)                             !Upstream Inflow              
        rFlows(2,:)  = -rValues(3,1:iDimActual)                             !Downstream Outflow          
        rFlows(3,:)  =  rValues(4,1:iDimActual)                             !Tributary Inflow            
        rFlows(4,:)  =  rValues(5,1:iDimActual)                             !Tile Drain  
        rFlows(5,:)  =  rValues(6,1:iDimActual)                             !Runoff                      
        rFlows(6,:)  =  rValues(7,1:iDimActual)                             !Return Flow 
        rFlows(7,:)  =  rValues(8,1:iDimActual)                             !Diversion spills
        rFlows(8,:)  =  rValues(9,1:iDimActual)                             !Pond drain                  
        rFlows(9,:)  =  rValues(10,1:iDimActual) + rValues(11,1:iDimActual) !Gain from GW    
        rFlows(10,:) =  rValues(12,1:iDimActual)                            !Gain from Lake               
        rFlows(11,:) = -rValues(13,1:iDimActual)                            !Riparian ET                  
        rFlows(12,:) = -rValues(14,1:iDimActual)                            !Surface evaporation                  
        rFlows(13,:) = -rValues(15,1:iDimActual)                            !Diversion                    
        rFlows(14,:) = -rValues(16,1:iDimActual)                            !By-pass Flow                 
        
        !Flow names
        cFlowNames     = ''
        cFlowNames(1)  = 'Upstream Inflow'    
        cFlowNames(2)  = 'Downstream Outflow' 
        cFlowNames(3)  = 'Tributary Inflow'   
        cFlowNames(4)  = 'Tile Drain'
        cFlowNames(5)  = 'Runoff'             
        cFlowNames(6)  = 'Return Flow' 
        cFlowNames(7)  = 'Diversion Spills'
        cFlowNames(8)  = 'Pond Drain'        
        cFlowNames(9)  = 'Gain from GW'    
        cFlowNames(10) = 'Gain from Lake'     
        cFlowNames(11) = 'Riparian ET'        
        cFlowNames(12) = 'Surface Evaporation'          
        cFlowNames(13) = 'Diversion'          
        cFlowNames(14) = 'Bypass Flow'
        
    ! Stream component v5.0: Change in Storage column after Downstream Outflow
    ELSE IF (iNCols .EQ. 20) THEN
        rFlows(1,:)  =  rValues(2,1:iDimActual)                             !Upstream Inflow
        rFlows(2,:)  = -rValues(3,1:iDimActual)                             !Downstream Outflow
        rFlows(3,:)  = -rValues(4,1:iDimActual)                             !Change in Storage
        rFlows(4,:)  =  rValues(5,1:iDimActual)                             !Tributary Inflow
        rFlows(5,:)  =  rValues(6,1:iDimActual)                             !Tile Drain
        rFlows(6,:)  =  rValues(7,1:iDimActual)                             !GW Return Flow
        rFlows(7,:)  =  rValues(8,1:iDimActual)                             !Runoff
        rFlows(8,:)  =  rValues(9,1:iDimActual)                             !Return Flow
        rFlows(9,:)  =  rValues(10,1:iDimActual)                            !Diversion spills
        rFlows(10,:) =  rValues(11,1:iDimActual)                            !Pond drain
        rFlows(11,:) =  rValues(12,1:iDimActual) + rValues(13,1:iDimActual) !Gain from GW
        rFlows(12,:) =  rValues(14,1:iDimActual)                            !Gain from Lake
        rFlows(13,:) = -rValues(15,1:iDimActual)                            !Riparian ET
        rFlows(14,:) = -rValues(16,1:iDimActual)                            !Surface evaporation
        rFlows(15,:) = -rValues(17,1:iDimActual)                            !Diversion
        rFlows(16,:) = -rValues(18,1:iDimActual)                            !By-pass Flow

        !Flow names
        cFlowNames     = ''
        cFlowNames(1)  = 'Upstream Inflow'
        cFlowNames(2)  = 'Downstream Outflow'
        cFlowNames(3)  = 'Change in Storage'
        cFlowNames(4)  = 'Tributary Inflow'
        cFlowNames(5)  = 'Tile Drain'
        cFlowNames(6)  = 'Groundwater Return Flow'
        cFlowNames(7)  = 'Runoff'
        cFlowNames(8)  = 'Return Flow'
        cFlowNames(9)  = 'Diversion Spills'
        cFlowNames(10) = 'Pond Drain'
        cFlowNames(11) = 'Gain from GW'
        cFlowNames(12) = 'Gain from Lake'
        cFlowNames(13) = 'Riparian ET'
        cFlowNames(14) = 'Surface Evaporation'
        cFlowNames(15) = 'Diversion'
        cFlowNames(16) = 'Bypass Flow'

    ! Diversion Spills and GW Return columns are included
    ELSE
        rFlows(1,:)  =  rValues(2,1:iDimActual)                             !Upstream Inflow
        rFlows(2,:)  = -rValues(3,1:iDimActual)                             !Downstream Outflow          
        rFlows(3,:)  =  rValues(4,1:iDimActual)                             !Tributary Inflow            
        rFlows(4,:)  =  rValues(5,1:iDimActual)                             !Tile Drain  
        rFlows(5,:)  =  rValues(6,1:iDimActual)                             !GW Return Flow
        rFlows(6,:)  =  rValues(7,1:iDimActual)                             !Runoff                      
        rFlows(7,:)  =  rValues(8,1:iDimActual)                             !Return Flow 
        rFlows(8,:)  =  rValues(9,1:iDimActual)                             !Diversion spills
        rFlows(9,:)  =  rValues(10,1:iDimActual)                            !Pond drain                  
        rFlows(10,:) =  rValues(11,1:iDimActual) + rValues(12,1:iDimActual) !Gain from GW    
        rFlows(11,:) =  rValues(13,1:iDimActual)                            !Gain from Lake               
        rFlows(12,:) = -rValues(14,1:iDimActual)                            !Riparian ET                  
        rFlows(13,:) = -rValues(15,1:iDimActual)                            !Surface evaporation                  
        rFlows(14,:) = -rValues(16,1:iDimActual)                            !Diversion                    
        rFlows(15,:) = -rValues(17,1:iDimActual)                            !By-pass Flow                 
        
        !Flow names
        cFlowNames     = ''
        cFlowNames(1)  = 'Upstream Inflow'    
        cFlowNames(2)  = 'Downstream Outflow' 
        cFlowNames(3)  = 'Tributary Inflow'   
        cFlowNames(4)  = 'Tile Drain'
        cFlowNames(5)  = 'Groundwater Return Flow'
        cFlowNames(6)  = 'Runoff'             
        cFlowNames(7)  = 'Return Flow' 
        cFlowNames(8)  = 'Diversion Spills'
        cFlowNames(9)  = 'Pond Drain'        
        cFlowNames(10) = 'Gain from GW'    
        cFlowNames(11) = 'Gain from Lake'     
        cFlowNames(12) = 'Riparian ET'        
        cFlowNames(13) = 'Surface Evaporation'          
        cFlowNames(14) = 'Diversion'          
        cFlowNames(15) = 'Bypass Flow'
    END IF
    
  END SUBROUTINE GetBudget_MonthlyFlows_GivenFile

  
  ! -------------------------------------------------------------
  ! --- GET BUDGET TIME SERIES DATA FOR A SET OF COLUMNS 
  ! -------------------------------------------------------------
  SUBROUTINE GetBudget_TSData(StrmNodeBudget,iStrmNodeWithBudget,iCols,cBeginDate,cEndDate,cInterval,rFactLT,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,inActualOutput,iStat)
    CLASS(StrmNodeBudgetType),INTENT(IN) :: StrmNodeBudget
    INTEGER,INTENT(IN)                   :: iStrmNodeWithBudget,iCols(:)
    CHARACTER(LEN=*),INTENT(IN)          :: cBeginDate,cEndDate,cInterval
    REAL(8),INTENT(IN)                   :: rFactLT,rFactAR,rFactVL
    REAL(8),INTENT(OUT)                  :: rOutputDates(:),rOutputValues(:,:)    !rOutputValues is in (timestep,column) format
    INTEGER,INTENT(OUT)                  :: iDataTypes(:),inActualOutput,iStat
    
    !Local variables
    INTEGER :: indx
    
    IF (StrmNodeBudget%StrmNodeBudRawFile_Defined) THEN
        DO indx=1,SIZE(iCols)
            CALL StrmNodeBudget%StrmNodeBudRawFile%ReadData(iStrmNodeWithBudget,iCols(indx),cInterval,cBeginDate,cEndDate,1d0,0d0,0d0,rFactLT,rFactAR,rFactVL,iDataTypes(indx),inActualOutput,rOutputDates,rOutputValues(:,indx),iStat)
        END DO
    ELSE
        iStat          = 0
        inActualOutput = 0
        iDataTypes     = -1
        rOutputDates   = 0.0
        rOutputValues  = 0.0
    END IF
    
  END SUBROUTINE GetBudget_TSData
    
END MODULE
