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
MODULE IWFM_Model_Exports
  !$ USE OMP_LIB
  USE,INTRINSIC :: ISO_C_BINDING  , ONLY: C_INT                                    , &
                                          C_DOUBLE                                 , &
                                          C_CHAR
  USE MessageLogger               , ONLY: DefaultLogger                            , &
                                          f_iWarn                                  , &
                                          f_iFatal
  USE GeneralUtilities            , ONLY: FirstLocation                            , &
                                          NThreadsSetByUser                        , &
                                          GetFileDirectory                         , &
                                          String_Copy_C_F                          , &
                                          String_Copy_F_C                          , &
                                          CString_Len                              , &
                                          ConvertID_To_Index                       , &
                                          IntToText
  USE TimeSeriesUtilities         , ONLY: TimeStepType                             , &
                                          IncrementTimeStamp                       , &
                                          IsTimeIntervalValid                      , &
                                          f_cRecognizedIntervals                   , &
                                          f_iTimeStampLength                          
  USE Package_Misc                , ONLY: f_iLandUse_Ag                            , &
                                          f_iLandUse_Urb                           , &
                                          f_iLocationType_StrmNode                 , &
                                          f_iLocationType_Element                  , &
                                          f_iLocationType_Lake                     , &
                                          f_iLocationType_Subregion                , &
                                          f_iLocationType_Zone                     , &
                                          f_iLocationType_Node                     , &
                                          f_iLocationType_GWHeadObs                , &
                                          f_iLocationType_SubsidenceObs            , &
                                          f_iLocationType_StrmReach                , &
                                          f_iLocationType_StrmHydObs               , &
                                          f_iLocationType_TileDrainObs             , &
                                          f_iLocationType_SmallWatershed  
  USE Package_AppSmallWatershed   , ONLY: f_iSWShedBudComp_RZ                      , &
                                          f_iSWShedBudComp_GW 
  USE Package_Model               , ONLY: ModelType, DeleteModelInquiryDataFile
  IMPLICIT NONE


  ! -------------------------------------------------------------
  ! --- PUBLIC VARIABLES
  ! -------------------------------------------------------------
  PUBLIC


  ! -------------------------------------------------------------
  ! --- VARIABLES
  ! --- Models are heap-allocated via POINTER slots instead of
  ! --- stored as values in a fixed SAVE array. This eliminates
  ! --- pre-allocated memory for unused slots and ensures clean
  ! --- deallocation on Kill.
  ! -------------------------------------------------------------
  INTEGER,PRIVATE,PARAMETER :: MAX_MODEL_SLOTS = 64

  TYPE,PRIVATE :: ModelSlotType
      TYPE(ModelType),POINTER :: ptr => NULL()
  END TYPE ModelSlotType

  TYPE(ModelSlotType),PRIVATE,SAVE   :: ModelSlots(MAX_MODEL_SLOTS)


  ! -------------------------------------------------------------
  ! --- MISC. DATA
  ! -------------------------------------------------------------
  INTEGER,PRIVATE,PARAMETER                    :: iModNameLen = 20
  CHARACTER(LEN=iModNameLen),PRIVATE,PARAMETER :: cModName    = 'IWFM_Model_Exports::'


CONTAINS


  ! -------------------------------------------------------------
  ! --- GET MODEL POINTER BY ID (handle-based, stateless)
  ! -------------------------------------------------------------
  FUNCTION GetModelByID(iModelID) RESULT(pMdl)
    INTEGER,INTENT(IN)      :: iModelID
    TYPE(ModelType),POINTER :: pMdl
    IF (iModelID .GE. 1 .AND. iModelID .LE. MAX_MODEL_SLOTS) THEN
        pMdl => ModelSlots(iModelID)%ptr
    ELSE
        pMdl => NULL()
    END IF
  END FUNCTION GetModelByID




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
  ! --- INSTANTIATE MODEL DATA INCLUDING WSA
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_WSA_New(LenPPFileName,cPPFileName,LenSimFileName,cSimFileName,LenWSAFileName,cWSAFileName,IsRoutedStreams,IsForInquiry,iModelIndex,iStat) BIND(C,NAME='IW_Model_WSA_New')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_WSA_New
    INTEGER(C_INT),INTENT(IN)         :: LenPPFileName,LenSimFileName,LenWSAFileName,IsRoutedStreams,IsForInquiry
    CHARACTER(KIND=C_CHAR),INTENT(IN) :: cPPFileName(LenPPFileName),cSimFileName(LenSimFileName),cWSAFileName(LenWSAFileName)
    INTEGER(C_INT),INTENT(OUT)        :: iModelIndex,iStat

    !Local variables
    INTEGER             :: indx,iNewID
    CHARACTER           :: cPPFileName_F*(LenPPFileName),cSimFileName_F*(LenSimFileName),cWSAFileName_F*(LenWSAFileName)
    LOGICAL             :: lRoutedStreams,lForInquiry

    !Set environment for parallel processing
    !$ CALL KMP_SET_BLOCKTIME(0)                                  !Let threads sleep right away
    !$ IF (.NOT. NThreadsSetByUser()) CALL OMP_SET_NUM_THREADS(MIN(OMP_GET_NUM_PROCS()-1 , 16))  !Unless OMP_NUM_THREADS is set: minimum of 16 and the number of processors
    !$ CALL OMP_SET_MAX_ACTIVE_LEVELS(2)                          !Maximum 2 levels of nested paralellization
    !$ CALL KMP_SET_STACKSIZE_S(16777216)                         !Set thread stack size to 16MB

    !Initialize
    iStat = 0

    !Logical variables
    IF (IsRoutedStreams .EQ. 0) THEN
        lRoutedStreams = .FALSE.
    ELSE
        lRoutedStreams = .TRUE.
    END IF
    IF (IsForInquiry .EQ. 0) THEN
        lForInquiry = .FALSE.
    ELSE
        lForInquiry = .TRUE.
    END IF

    !C strings to Fortran strings
    CALL String_Copy_C_F(cPPFileName,cPPFileName_F)
    CALL String_Copy_C_F(cSimFileName,cSimFileName_F)
    CALL String_Copy_C_F(cWSAFileName,cWSAFileName_F)

    !Find an available slot and instantiate model (O(1) direct scan of pointer association)
    !$OMP CRITICAL(IWFM_MODEL_MGMT)
    iNewID = 0
    DO indx=1,MAX_MODEL_SLOTS
        IF (.NOT. ASSOCIATED(ModelSlots(indx)%ptr)) THEN
            iNewID = indx
            EXIT
        END IF
    END DO
    IF (iNewID .NE. 0) THEN
        !Heap-allocate a new model instance
        ALLOCATE(ModelSlots(iNewID)%ptr)

        !Read main control data for pre-processor and simulation (if filename is specified) and
        !  instantiate model components
        IF (LEN(cSimFileName_F).EQ.0  .AND. LEN(cWSAFileName_F).EQ.0) THEN
            CALL ModelSlots(iNewID)%ptr%New(cPPFileName_F,lRoutedStreams=lRoutedStreams,lPrintBinFile=.FALSE.,iStat=iStat)
        ELSE
            CALL ModelSlots(iNewID)%ptr%New('IWFM',cPPFileName_F,cSimFileName_F,cWSAFileName_F,lRoutedStreams,lForInquiry,iStat=iStat)
        END IF
        IF (iStat .NE. 0) THEN
            DEALLOCATE(ModelSlots(iNewID)%ptr)
            iNewID = 0
        ELSE
            iModelIndex = iNewID
        END IF
    END IF
    !$OMP END CRITICAL(IWFM_MODEL_MGMT)

    !No slot available — emit error outside critical section
    IF (iNewID .EQ. 0 .AND. iStat .EQ. 0) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Maximum number of concurrent models reached!',f_iWarn,cModName)
        iStat = -1
    END IF

  END SUBROUTINE IW_Model_WSA_New

  
  ! -------------------------------------------------------------
  ! --- INSTANTIATE MODEL DATA
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_New(LenPPFileName,cPPFileName,LenSimFileName,cSimFileName,IsRoutedStreams,IsForInquiry,iModelID,iStat) BIND(C,NAME='IW_Model_New')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_New
    INTEGER(C_INT),INTENT(IN)         :: LenPPFileName,LenSimFileName,IsRoutedStreams,IsForInquiry
    CHARACTER(KIND=C_CHAR),INTENT(IN) :: cPPFileName(LenPPFileName),cSimFileName(LenSimFileName)
    INTEGER(C_INT),INTENT(OUT)        :: iModelID,iStat

    !Local variables
    INTEGER             :: indx,iNewID
    CHARACTER           :: cPPFileName_F*(LenPPFileName),cSimFileName_F*(LenSimFileName)
    LOGICAL             :: lRoutedStreams,lForInquiry

    !Set environment for parallel processing
    !$ CALL KMP_SET_BLOCKTIME(0)                                  !Let threads sleep right away
    !$ IF (.NOT. NThreadsSetByUser()) CALL OMP_SET_NUM_THREADS(MIN(OMP_GET_NUM_PROCS()-1 , 16))  !Unless OMP_NUM_THREADS is set: minimum of 16 and the number of processors
    !$ CALL OMP_SET_MAX_ACTIVE_LEVELS(2)                          !Maximum 2 levels of nested paralellization
    !$ CALL KMP_SET_STACKSIZE_S(16777216)                         !Set thread stack size to 16MB

    !Initialize
    iStat = 0

    !Logical variables
    IF (IsRoutedStreams .EQ. 0) THEN
        lRoutedStreams = .FALSE.
    ELSE
        lRoutedStreams = .TRUE.
    END IF
    IF (IsForInquiry .EQ. 0) THEN
        lForInquiry = .FALSE.
    ELSE
        lForInquiry = .TRUE.
    END IF

    !C strings to Fortran strings
    CALL String_Copy_C_F(cPPFileName,cPPFileName_F)
    CALL String_Copy_C_F(cSimFileName,cSimFileName_F)

    !Find an available slot and instantiate model (O(1) direct scan of pointer association)
    !$OMP CRITICAL(IWFM_MODEL_MGMT)
    iNewID = 0
    DO indx=1,MAX_MODEL_SLOTS
        IF (.NOT. ASSOCIATED(ModelSlots(indx)%ptr)) THEN
            iNewID = indx
            EXIT
        END IF
    END DO
    IF (iNewID .NE. 0) THEN
        !Heap-allocate a new model instance
        ALLOCATE(ModelSlots(iNewID)%ptr)

        !Read main control data for pre-processor and simulation (if filename is specified) and
        !  instantiate model components
        IF (LEN(cSimFileName_F) .EQ. 0) THEN
            CALL ModelSlots(iNewID)%ptr%New(cPPFileName_F,lRoutedStreams=lRoutedStreams,lPrintBinFile=.FALSE.,iStat=iStat)
        ELSE
            CALL ModelSlots(iNewID)%ptr%New('IWFM',cPPFileName_F,cSimFileName_F,'',lRoutedStreams,lForInquiry,iStat=iStat)
        END IF
        IF (iStat .NE. 0) THEN
            DEALLOCATE(ModelSlots(iNewID)%ptr)
            iNewID = 0
        ELSE
            iModelID = iNewID
        END IF
    END IF
    !$OMP END CRITICAL(IWFM_MODEL_MGMT)

    !No slot available — emit error outside critical section
    IF (iNewID .EQ. 0 .AND. iStat .EQ. 0) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Maximum number of concurrent models reached!',f_iWarn,cModName)
        iStat = -1
    END IF

  END SUBROUTINE IW_Model_New
  
  
  
  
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
  SUBROUTINE IW_Model_Kill(iModelID,iStat) BIND(C,NAME='IW_Model_Kill')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_Kill
    INTEGER(C_INT),INTENT(IN)  :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: iStat

    !Initialize
    iStat = 0

    !Return if model ID is out of range or slot is empty (idempotent)
    IF (iModelID .LT. 1 .OR. iModelID .GT. MAX_MODEL_SLOTS) RETURN
    IF (.NOT. ASSOCIATED(ModelSlots(iModelID)%ptr)) RETURN

    !Kill model and deallocate heap memory (thread-safe)
    !$OMP CRITICAL(IWFM_MODEL_MGMT)
    CALL ModelSlots(iModelID)%ptr%Kill()
    DEALLOCATE(ModelSlots(iModelID)%ptr)
    !$OMP END CRITICAL(IWFM_MODEL_MGMT)

  END SUBROUTINE IW_Model_Kill
  


  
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
  ! --- GET NUMBER OF WELLS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNWells(iModelID,iNWells,iStat) BIND(C,NAME='IW_Model_GetNWells')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNWells
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: iNWells,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iNWells = pMdl%GetNWells()
    iStat   = 0
    
  END SUBROUTINE IW_Model_GetNWells
  
   
  ! -------------------------------------------------------------
  ! --- GET WELL IDs
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetWellIDs(iModelID,iNWells,IDs,iStat) BIND(C,NAME='IW_Model_GetWellIDs')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetWellIDs
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNWells
    INTEGER(C_INT),INTENT(OUT) :: IDs(iNWells),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetWellIDs(IDs)
    iStat = 0
    
  END SUBROUTINE IW_Model_GetWellIDs
  
   
  ! -------------------------------------------------------------
  ! --- GET WELL COORDINATES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetWellCoordinates(iModelID,iNWells,rX,rY,iStat) BIND(C,NAME='IW_Model_GetWellCoordinates')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetWellCoordinates
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNWells
    REAL(C_DOUBLE),INTENT(OUT) :: rX(iNWells),rY(iNWells)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetWellCoordinates(rX,rY)
    iStat = 0
    
  END SUBROUTINE IW_Model_GetWellCoordinates
  
   
  ! -------------------------------------------------------------
  ! --- GET WELL PERFORATION TOP AND BOTTOM ELEVATIONS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetWellPerfTopBottom(iModelID,iNWells,rTop,rBottom,iStat) BIND(C,NAME='IW_Model_GetWellPerfTopBottom')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetWellPerfTopBottom
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNWells
    REAL(C_DOUBLE),INTENT(OUT) :: rTop(iNWells),rBottom(iNWells)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetWellPerfTopBottom(rTop,rBottom)
    iStat = 0
    
  END SUBROUTINE IW_Model_GetWellPerfTopBottom
  
   
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF ELEMENTS SERVED BY A WELL
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetWellNElems(iModelID,iWell,iNElems,iStat) BIND(C,NAME='IW_Model_GetWellNElems')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetWellNElems
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iWell
    INTEGER(C_INT),INTENT(OUT) :: iNElems,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat   = 0
    iNElems = pMdl%GetWellNElems(iWell)
    
  END SUBROUTINE IW_Model_GetWellNElems


  ! -------------------------------------------------------------
  ! --- GET INDICES OF ELEMENTS SERVED BY A WELL
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetWellElems(iModelID,iWell,iNElems,iElems,iStat) BIND(C,NAME='IW_Model_GetWellElems')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetWellElems
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iwell,iNElems
    INTEGER(C_INT),INTENT(OUT) :: iElems(iNElems),iStat
    
    !Local variables
    INTEGER,ALLOCATABLE :: iElems_Local(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetWellElems(iWell,iElems_Local)
    iElems = iElems_Local
    
  END SUBROUTINE IW_Model_GetWellElems


  ! -------------------------------------------------------------
  ! --- GET NUMBER OF ELEMENT PUMPING 
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNElemPumps(iModelID,iNElemPumps,iStat) BIND(C,NAME='IW_Model_GetNElemPumps')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNElemPumps
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: iNElemPumps,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iNElemPumps = pMdl%GetNElemPumps()
    iStat       = 0
    
  END SUBROUTINE IW_Model_GetNElemPumps
  
   
  ! -------------------------------------------------------------
  ! --- GET ELEMENT PUMPING IDs
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetElemPumpIDs(iModelID,iNElemPumps,IDs,iStat) BIND(C,NAME='IW_Model_GetElemPumpIDs')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetElemPumpIDs
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNElemPumps
    INTEGER(C_INT),INTENT(OUT) :: IDs(iNElemPumps),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetElemPumpIDs(IDs)
    iStat = 0
    
  END SUBROUTINE IW_Model_GetElemPumpIDs


  ! -------------------------------------------------------------
  ! --- GET ACTUAL PUMPING AT ALL WELLS OR ELEMENT PUMPS FOR THE CURRENT TIME STEP
  ! --- iPumpType: supply type ID of wells or element pumps
  ! ---            (IW_GetSupplyTypeID_Well, IW_GetSupplyTypeID_ElemPump)
  ! --- rPumping : negative for pumping, positive for recharge
  ! --- Call after the time step is simulated; available only for a model
  ! --- instantiated for simulation
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetPumpingActual(iModelID,iPumpType,iNPumps,rPumping,iStat) BIND(C,NAME='IW_Model_GetPumpingActual')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetPumpingActual
    INTEGER(C_INT),INTENT(IN)  :: iModelID,iPumpType,iNPumps
    REAL(C_DOUBLE),INTENT(OUT) :: rPumping(iNPumps)
    INTEGER(C_INT),INTENT(OUT) :: iStat

    CALL GetPumping_C(iModelID,iPumpType,.FALSE.,iNPumps,rPumping,iStat)

  END SUBROUTINE IW_Model_GetPumpingActual


  ! -------------------------------------------------------------
  ! --- GET REQUIRED PUMPING AT ALL WELLS OR ELEMENT PUMPS FOR THE CURRENT TIME STEP
  ! --- The pumping after supply adjustment, before reductions for
  ! --- insufficient water in the aquifer: the values a pumping data file
  ! --- must specify to reproduce the time step without supply adjustment.
  ! --- Arguments as for IW_Model_GetPumpingActual.
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetPumpingRequired(iModelID,iPumpType,iNPumps,rPumping,iStat) BIND(C,NAME='IW_Model_GetPumpingRequired')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetPumpingRequired
    INTEGER(C_INT),INTENT(IN)  :: iModelID,iPumpType,iNPumps
    REAL(C_DOUBLE),INTENT(OUT) :: rPumping(iNPumps)
    INTEGER(C_INT),INTENT(OUT) :: iStat

    CALL GetPumping_C(iModelID,iPumpType,.TRUE.,iNPumps,rPumping,iStat)

  END SUBROUTINE IW_Model_GetPumpingRequired


  ! -------------------------------------------------------------
  ! --- SHARED BODY OF IW_Model_GetPumpingActual AND IW_Model_GetPumpingRequired
  ! -------------------------------------------------------------
  SUBROUTINE GetPumping_C(iModelID,iPumpType,lRequired,iNPumps,rPumping,iStat)
    INTEGER(C_INT),INTENT(IN)  :: iModelID,iPumpType,iNPumps
    LOGICAL,INTENT(IN)         :: lRequired
    REAL(C_DOUBLE),INTENT(OUT) :: rPumping(iNPumps)
    INTEGER(C_INT),INTENT(OUT) :: iStat

    !Local variables
    REAL(8),ALLOCATABLE :: rPumping_Local(:)

    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF

    CALL pMdl%GetPumping(iPumpType,lRequired,rPumping_Local,iStat)
    IF (iStat .NE. 0) RETURN
    IF (SIZE(rPumping_Local) .NE. iNPumps) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Number of pumps does not match the model!',f_iFatal,cModName)
        iStat = -1
        RETURN
    END IF
    rPumping = rPumping_Local

  END SUBROUTINE GetPumping_C


  ! -------------------------------------------------------------
  ! --- GET THE GROUNDWATER HEADS THAT PUMPING WAS LAST SPLIT AMONG ELEMENT NODES WITH
  ! --- IN THE CURRENT TIME STEP
  ! --- Within each layer, pumping is split among the nodes of its element by
  ! --- vertex area fraction x horizontal hydraulic conductivity x saturated
  ! --- thickness. iFlag is 0 if the split used the heads at the start of the
  ! --- time step and 1 otherwise (supply adjustment splits pumping again with
  ! --- the heads of each adjustment iteration). rHeads(iNNodes,iNLayers),
  ! --- in column-major order; available for a model instantiated for
  ! --- simulation after IW_Model_SimulateForOneTimeStep.
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetPumpingDistributionHeads(iModelID,iNNodes,iNLayers,iFlag,rHeads,iStat) BIND(C,NAME='IW_Model_GetPumpingDistributionHeads')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetPumpingDistributionHeads
    INTEGER(C_INT),INTENT(IN)  :: iModelID,iNNodes,iNLayers
    INTEGER(C_INT),INTENT(OUT) :: iFlag
    REAL(C_DOUBLE),INTENT(OUT) :: rHeads(iNNodes,iNLayers)
    INTEGER(C_INT),INTENT(OUT) :: iStat

    !Local variables
    INTEGER :: iFlag_Local

    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF

    CALL pMdl%GetPumpDistHeads(iFlag_Local,rHeads,iStat)
    iFlag = iFlag_Local

  END SUBROUTINE IW_Model_GetPumpingDistributionHeads


  ! -------------------------------------------------------------
  ! --- GET THE NUMBER OF COLUMNS OF THE DIVERSION DATA FILE
  ! --- (0 if there is none; available only for a model instantiated for simulation)
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmDiversionDataNColumns(iModelID,iNCols,iStat) BIND(C,NAME='IW_Model_GetStrmDiversionDataNColumns')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmDiversionDataNColumns
    INTEGER(C_INT),INTENT(IN)  :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: iNCols,iStat

    !Local variables
    REAL(8),ALLOCATABLE :: rValues(:)

    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF

    iNCols = 0
    CALL pMdl%GetStrmDiversionDataValues(rValues,iStat)
    IF (iStat .EQ. 0) iNCols = SIZE(rValues)

  END SUBROUTINE IW_Model_GetStrmDiversionDataNColumns


  ! -------------------------------------------------------------
  ! --- GET THE VALUES OF ALL COLUMNS OF THE DIVERSION DATA FILE FOR THE CURRENT TIME STEP
  ! --- In model units per simulation time step, as the model uses them: after
  ! --- the file's conversion factor and the conversion of rates to the
  ! --- simulation time step. Call after the time series data are read.
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmDiversionDataValues(iModelID,iNCols,rValues,iStat) BIND(C,NAME='IW_Model_GetStrmDiversionDataValues')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmDiversionDataValues
    INTEGER(C_INT),INTENT(IN)  :: iModelID,iNCols
    REAL(C_DOUBLE),INTENT(OUT) :: rValues(iNCols)
    INTEGER(C_INT),INTENT(OUT) :: iStat

    !Local variables
    REAL(8),ALLOCATABLE :: rValues_Local(:)

    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF

    CALL pMdl%GetStrmDiversionDataValues(rValues_Local,iStat)
    IF (iStat .NE. 0) RETURN
    IF (SIZE(rValues_Local) .NE. iNCols) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Number of columns does not match the diversion data file!',f_iFatal,cModName)
        iStat = -1
        RETURN
    END IF
    rValues = rValues_Local

  END SUBROUTINE IW_Model_GetStrmDiversionDataValues
  
   
  ! -------------------------------------------------------------
  ! --- GET FUTURE WATER DEMANDS FOR A DIVERSION AT A SPECIFIED DATE
  ! --- NOTE: This must be called after IW_ReadTSData or 
  ! ---       IW_ReadTSData_Overwrite procedures
  ! ---       for consistent operation because the TS files  
  ! ---       are rewound back to where they were after  
  ! ---       ReadTSData method was called. 
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetFutureWaterDemand_ForDiversion(iModelID,iDiversion,iLenDate,cDemandDate,rFactor,rDemand,iStat) BIND(C,NAME='IW_Model_GetFutureWaterDemand_ForDiversion')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetFutureWaterDemand_ForDiversion
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)         :: iDiversion,iLenDate
    CHARACTER(KIND=C_CHAR),INTENT(IN) :: cDemandDate(iLenDate)
    REAL(C_DOUBLE),INTENT(IN)         :: rFactor
    REAL(C_DOUBLE),INTENT(OUT)        :: rDemand
    INTEGER(C_INT),INTENT(OUT)        :: iStat
    
    !Local variables
    CHARACTER :: cDemandDate_F*(iLenDate)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Convert C strings to F strings
    CALL String_Copy_C_F(cDemandDate,cDemandDate_F)
    
    !Retrieve
    CALL pMdl%GetFutureWaterDemand_ForDiversion(iDiversion,cDemandDate_F,rDemand,iStat)
    rDemand = rDemand * rFactor
    
  END SUBROUTINE IW_Model_GetFutureWaterDemand_ForDiversion

  
  ! -------------------------------------------------------------
  ! --- GET CURRENT SIMULATION DATE AND TIME
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetCurrentDateAndTime(iModelID,iLenDateTime,cCurrentDateAndTime,iStat) BIND(C,NAME='IW_Model_GetCurrentDateAndTime')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetCurrentDateAndTime
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)          :: iLenDateTime
    CHARACTER(KIND=C_CHAR),INTENT(OUT) :: cCurrentDateAndTime(iLenDateTime)
    INTEGER(C_INT),INTENT(OUT)         :: iStat
    
    !Local variables
    CHARACTER :: cCurrentDateAndTime_F*(f_iTimeStampLength)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Initialize
    iStat = 0
    
    !Get the current date and time
    CALL pMdl%GetCurrentDateAndTime(cCurrentDateAndTime_F)
    
    !Fortran strings to C strings
    CALL String_Copy_F_C(cCurrentDateAndTime_F , cCurrentDateAndTime)
    
  END SUBROUTINE IW_Model_GetCurrentDateAndTime
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF TIMESTEPS IN THE SIMULATION
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNTimeSteps(iModelID,NTimeSteps,iStat) BIND(C,NAME='IW_Model_GetNTimeSteps')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNTimeSteps
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: NTimeSteps,iStat
    
    !Local variables
    TYPE(TimeStepType) :: TimeStep
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Initialize
    iStat = 0
    
    !Get the number of time steps
    CALL pMdl%GetTimeSpecs(TimeStep,NTimeSteps)
        
  END SUBROUTINE IW_Model_GetNTimeSteps
  
  
  ! -------------------------------------------------------------
  ! --- GET SIMULATION TIME RELATED DATA FROM Model OBJECT
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetTimeSpecs(iModelID,cDataDatesAndTimes,iLenDates,cInterval,iLenInterval,NData,iLocArray,iStat) BIND(C,NAME='IW_Model_GetTimeSpecs')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetTimeSpecs
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)          :: iLenDates,iLenInterval,NData
    CHARACTER(KIND=C_CHAR),INTENT(OUT) :: cDataDatesAndTimes(iLenDates),cInterval(iLenInterval)
    INTEGER(C_INT),INTENT(OUT)         :: iLocArray(NData),iStat
    
    !Local variables
    TYPE(TimeStepType) :: TimeStep
    CHARACTER          :: cDateAndTime*(f_iTimeStampLength),cDataDatesAndTimes_F*(iLenDates),cInterval_F*(iLenInterval)
    INTEGER            :: indx,nTime
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Initialize
    iStat                = 0
    cDataDatesAndTimes_F = ''
    
    !Get the time step data
    CALL pMdl%GetTimeSpecs(TimeStep,nTime)
    
    !Data interval
    cInterval_F = TimeStep%Unit
    
    !First entry
    cDataDatesAndTimes_F = IncrementTimeStamp(TimeStep%CurrentDateAndTime,TimeStep%DeltaT_InMinutes,1)
    iLocArray(1)         = 1
    
    !Compile data
    cDateAndTime = TRIM(cDataDatesAndTimes_F)
    DO indx=2,NData
        iLocArray(indx)      = LEN_TRIM(cDataDatesAndTimes_F) + 1
        cDateAndTime         = IncrementTimeStamp(cDateAndTime,TimeStep%DeltaT_InMinutes,1)
        cDataDatesAndTimes_F = TRIM(cDataDatesAndTimes_F) // TRIM(cDateAndTime)
    END DO
    
    !Fortran strings to C strings
    CALL String_Copy_F_C(cDataDatesAndTimes_F,cDataDatesAndTimes)
    CALL String_Copy_F_C(cInterval_F,cInterval)
    
  END SUBROUTINE IW_Model_GetTimeSpecs
  
  
  ! -------------------------------------------------------------
  ! --- GET THE POSSIBLE RESULTS OUTPUT INTERVALS BASED ON SIMULATION TIME STEP
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetOutputIntervals(iModelID,cOutputIntervals,iLenOutputIntervals,iLocArray,iDim_LocArray_In,iDim_LocArray_Out,iStat) BIND(C,NAME='IW_Model_GetOutputIntervals')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetOutputIntervals
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)          :: iLenOutputIntervals,iDim_LocArray_In
    CHARACTER(KIND=C_CHAR),INTENT(OUT) :: cOutputIntervals(iLenOutputIntervals)
    INTEGER(C_INT),INTENT(OUT)         :: iDim_LocArray_Out
    INTEGER(C_INT),INTENT(OUT)         :: iLocArray(iDim_LocArray_In),iStat
    
    !Local variables
    INTEGER                      :: indx,iDim,iCount,nTime
    CHARACTER(LEN=6),ALLOCATABLE :: cOutputIntervals_Local(:)
    TYPE(TimeStepType)           :: TimeStep
    CHARACTER                    :: cOutputIntervals_F*(iLenOutputIntervals)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Initialize
    iStat  = 0
    iDim   = SIZE(f_cRecognizedIntervals)
    iCount = 1
    
    !Get model time specs
    CALL pMdl%GetTimeSpecs(TimeStep,nTime)
    
    !Find the index of simulation time unit in RecognizedIntervals array
    indx              = IsTimeIntervalValid(TimeStep%Unit)  
    iDim_LocArray_Out = iDim - indx + 1

    !Allocate character array to work with
    ALLOCATE (cOutputIntervals_Local(iDim_LocArray_Out))
    cOutputIntervals_Local = ''
    
    !Populate output intervals array
    DO indx=iDim-iDim_LocArray_Out+1,iDim
        cOutputIntervals_Local(iCount) = f_cRecognizedIntervals(indx)
        iCount                         = iCount + 1
    END DO
    
    !Convert array of strings to scalar string
    CALL StringArray_To_StringScalar(cOutputIntervals_Local,cOutputIntervals_F,iLocArray(1:iDim_LocArray_Out))
    
    !Fortran string to C string
    CALL String_Copy_F_C(cOutputIntervals_F,cOutputIntervals)    
    
  END SUBROUTINE IW_Model_GetOutputIntervals
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF AVAILABLE BUDGET OUTPUTS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetBudget_N(iModelID,iNBudgets,iStat) BIND(C,NAME='IW_Model_GetBudget_N')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetBudget_N
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: iNBudgets,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat     = 0
    iNBudgets = pMdl%GetBudget_N()

  END SUBROUTINE IW_Model_GetBudget_N
  
  
  ! -------------------------------------------------------------
  ! --- GET A LIST OF AVAILABLE BUDGET OUTPUTS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetBudget_List(iModelID,iNBudgets,iLocArray,iLenBudgetList,cBudgetList,iBudgetTypeList,iBudgetLocationTypeList,iStat) BIND(C,NAME='IW_Model_GetBudget_List')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetBudget_List
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)          :: iNBudgets,iLenBudgetList
    INTEGER(C_INT),INTENT(OUT)         :: iLocArray(iNBudgets),iBudgetTypeList(iNBudgets),iBudgetLocationTypeList(iNBudgets),iStat
    CHARACTER(KIND=C_CHAR),INTENT(OUT) :: cBudgetList(iLenBudgetList)
    
    !Local variables
    CHARACTER                      :: cBudgetList_F*(iLenBudgetList)
    INTEGER,ALLOCATABLE            :: iBudgetLocationTypeList_Local(:),iBudgetTypeList_Local(:),iBudgetCompList_Local(:)
    CHARACTER(LEN=100),ALLOCATABLE :: cBudgetList_Local(:)
    CHARACTER(LEN=500),ALLOCATABLE :: cFilesDummy(:)
    
    !Initialize
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    iStat = 0
    
    !Return if number of Budgets is zero
    IF (iNBudgets .EQ. 0) THEN
        cBudgetList = ''
        RETURN
    END IF
    
    !Make sure we have an active model
    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Get the list
    CALL pMdl%GetBudget_List(cBudgetList_Local,iBudgetTypeList_Local,iBudgetCompList_Local,iBudgetLocationTypeList_Local,cFilesDummy)
    
    !Budget location and hydrologic component list
    iBudgetLocationTypeList = iBudgetLocationTypeList_Local
    iBudgetTypeList         = iBudgetTypeList_Local
        
    !Compile the Budget names list in a single string variable
    CALL StringArray_To_StringScalar(cBudgetList_Local,cBudgetList_F,iLocArray)
    CALL String_Copy_F_C(cBudgetList_F,cBudgetList)
        
  END SUBROUTINE IW_Model_GetBudget_List
  
    
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF COLUMNS FOR A SELECTED BUDGET (EXCLUDES TIME COLUMN)
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetBudget_NColumns(iModelID,iBudgetType,iLocIndex,iNCols,iStat) BIND(C,NAME='IW_Model_GetBudget_NColumns')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetBudget_NColumns
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iBudgetType,iLocIndex
    INTEGER(C_INT),INTENT(OUT) :: iNCols,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetBudget_NColumns(iBudgetType,iLocIndex,iNCols,iStat)

  END SUBROUTINE IW_Model_GetBudget_NColumns  
    
  
  ! -------------------------------------------------------------
  ! --- GET COLUMN TITLES FOR A SELECTED BUDGET (EXCLUDES TIME COLUMN)
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetBudget_ColumnTitles(iModelID,iBudgetType,iLocIndex,iLenUnit,cUnitLT,cUnitAR,cUnitVL,iNCols,iLocArray,iLenTitles,cColTitles,iStat) BIND(C,NAME='IW_Model_GetBudget_ColumnTitles')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetBudget_ColumnTitles
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)          :: iBudgetType,iLocIndex,iLenUnit,iNCols,iLenTitles
    CHARACTER(KIND=C_CHAR),INTENT(IN)  :: cUnitLT(iLenUnit),cUnitAR(iLenUnit),cUnitVL(iLenUnit)
    CHARACTER(KIND=C_CHAR),INTENT(OUT) :: cColTitles(iLenTitles)
    INTEGER(C_INT),INTENT(OUT)         :: iLocArray(iNCols),iStat
    
    !Local variables
    CHARACTER(LEN=200),ALLOCATABLE :: cColTitles_Local(:)
    CHARACTER(LEN=iLenTitles)      :: cColTitles_F*(iLenTitles),cUnitLT_F*(iLenUnit),cUnitAR_F*(iLenUnit),cUnitVL_F*(iLenUnit)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Convert C-type units to F-type 
    CALL String_Copy_C_F(cUnitLT , cUnitLT_F)
    CALL String_Copy_C_F(cUnitAR , cUnitAR_F)
    CALL String_Copy_C_F(cUnitVL , cUnitVL_F)
    
    !Retrieve column titles
    CALL pMdl%GetBudget_ColumnTitles(iBudgetType,iLocIndex,cUnitLT_F,cUnitAR_F,cUnitVL_F,cColTitles_Local,iStat)
    IF (iStat .NE. 0) RETURN

    !Concatenate title array into a string scalar
    CALL StringArray_To_StringScalar(cColTitles_Local,cColTitles_F,iLocArray)
    
    !Convert F-type titles to C-type
    CALL String_Copy_F_C(cColTitles_F , cColTitles)
    
  END SUBROUTINE IW_Model_GetBudget_ColumnTitles 
    
  
  ! -------------------------------------------------------------
  ! --- GET FULL MONTHLY AVERAGE BUDGET FOR A SELECTED BUDGET TYPE AND LOCATION 
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetBudget_MonthlyAverageFlows(iModelID,iBudgetType,iLocationIndex,iLUType,iSWShedBudCompRZ,iLenDate,cBeginDate,cEndDate,rFactVL,iNFlows_In,rFlows,rSDFlows,iNFlows_Out,iLenFlowNames,cFlowNames,iLocArray,iStat) BIND(C,NAME='IW_Model_GetBudget_MonthlyAverageFlows')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetBudget_MonthlyAverageFlows
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)          :: iBudgetType,iLocationIndex,iLUType,iSWShedBudCompRZ,iLenDate,iNFlows_In,iLenFlowNames
    CHARACTER(KIND=C_CHAR),INTENT(IN)  :: cBeginDate(iLenDate),cEndDate(iLenDate)
    REAL(C_DOUBLE),INTENT(IN)          :: rFactVL
    REAL(C_DOUBLE),INTENT(OUT)         :: rFlows(iNFlows_In,12),rSDFlows(iNFlows_In,12)
    CHARACTER(KIND=C_CHAR),INTENT(OUT) :: cFlowNames(iLenFlowNames)
    INTEGER(C_INT),INTENT(OUT)         :: iNFlows_Out,iLocArray(iNFlows_In),iStat
    
    !Local variables
    INTEGER                       :: indxMon,iSWShedBudType
    CHARACTER                     :: cBeginDate_F*(iLenDate),cEndDate_F*(iLenDate),cFlowNames_F*(iLenFlowNames)
    REAL(8),ALLOCATABLE           :: rFlows_Local(:,:),rSDFlows_Local(:,:)
    CHARACTER(LEN=50),ALLOCATABLE :: cFlowNames_Local(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Convert C-type characters to F-type
    CALL String_Copy_C_F(cBeginDate , cBeginDate_F)
    CALL String_Copy_C_F(cEndDate , cEndDate_F)
    
    !Small watershed budget type
    IF (iSWShedBudCompRZ .EQ. 1) THEN
        iSWShedBudType = f_iSWShedBudComp_RZ
    ELSE
        iSWShedBudType = f_iSWShedBudComp_GW
    END IF    
    
    !Get full budget
    CALL pMdl%GetBudget_MonthlyAverageFlows(iBudgetType,iLocationIndex,iLUType,iSWShedBudType,cBeginDate_F,cEndDate_F,rFactVL,rFlows_Local,rSDFlows_Local,cFlowNames_Local,iStat)
    IF (iStat .NE. 0) RETURN
    
    !Make sure the results fit in the return arguments (writing past them corrupts the caller's memory)
    IF (SIZE(rFlows_Local,DIM=1).GT.iNFlows_In .OR. SIZE(rFlows_Local,DIM=2).NE.12 .OR. SIZE(cFlowNames_Local).GT.iNFlows_In) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Monthly average flows do not fit in the arrays provided!',f_iFatal,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Transfer flows to return arguments
    iNFlows_Out = SIZE(rFlows_Local,DIM=1)
    DO indxMon=1,12
        rFlows(1:iNFlows_Out,indxMon)   = rFlows_Local(:,indxMon)
        rSDFlows(1:iNFlows_Out,indxMon) = rSDFlows_Local(:,indxMon)
    END DO
    
    !Concatonate flow names into string scalar and convert to C-Type
    CALL StringArray_To_StringScalar(cFlowNames_Local,cFlowNames_F,iLocArray)
    CALL String_Copy_F_C(cFlowNames_F , cFlowNames)
    
  END SUBROUTINE IW_Model_GetBudget_MonthlyAverageFlows
  
  
  ! -------------------------------------------------------------
  ! --- GET FULL ANNUAL BUDGET FOR A SELECTED BUDGET TYPE AND LOCATION FOR EACH WATER YEAR 
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetBudget_AnnualFlows(iModelID,iBudgetType,iLocationIndex,iLUType,iSWShedBudCompRZ,iLenDate,cBeginDate,cEndDate,rFactVL,iNFlows_In,iNTimes_In,rFlows,iNFlows_Out,iNTimes_Out,iLenFlowNames,cFlowNames,iLocArray,iWaterYears,iStat) BIND(C,NAME='IW_Model_GetBudget_AnnualFlows')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetBudget_AnnualFlows
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)          :: iBudgetType,iLocationIndex,iLUType,iSWShedBudCompRZ,iLenDate,iNFlows_In,iNTimes_In,iLenFlowNames
    CHARACTER(KIND=C_CHAR),INTENT(IN)  :: cBeginDate(iLenDate),cEndDate(iLenDate)
    REAL(C_DOUBLE),INTENT(IN)          :: rFactVL
    REAL(C_DOUBLE),INTENT(OUT)         :: rFlows(iNFlows_In,iNTimes_In)
    CHARACTER(KIND=C_CHAR),INTENT(OUT) :: cFlowNames(iLenFlowNames)
    INTEGER(C_INT),INTENT(OUT)         :: iNFlows_Out,iNTimes_Out,iLocArray(iNFlows_In),iWaterYears(iNTimes_In),iStat
    
    !Local variables
    INTEGER                       :: iSWShedBudType,indxYear
    CHARACTER                     :: cBeginDate_F*(iLenDate),cEndDate_F*(iLenDate),cFlowNames_F*(iLenFlowNames)
    LOGICAL                       :: lForCalendarYear
    INTEGER,ALLOCATABLE           :: iWaterYears_Local(:)
    REAL(8),ALLOCATABLE           :: rFlows_Local(:,:)
    CHARACTER(LEN=50),ALLOCATABLE :: cFlowNames_Local(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Convert C-type characters to F-type
    CALL String_Copy_C_F(cBeginDate , cBeginDate_F)
    CALL String_Copy_C_F(cEndDate , cEndDate_F)
    
    !Small watershed budget type
    IF (iSWShedBudCompRZ .EQ. 1) THEN
        iSWShedBudType = f_iSWShedBudComp_RZ
    ELSE
        iSWShedBudType = f_iSWShedBudComp_GW
    END IF    
    
    !Will the annual flows be for calendar years?
    lForCalendarYear = .FALSE.
    
    !Get full budget
    CALL pMdl%GetBudget_AnnualFlows(iBudgetType,iLocationIndex,iLUType,iSWShedBudType,cBeginDate_F,cEndDate_F,lForCalendarYear,rFactVL,rFlows_Local,cFlowNames_Local,iWaterYears_Local,iStat)
    IF (iStat .NE. 0) RETURN
    
    !Make sure the results fit in the return arguments (writing past them corrupts the caller's memory)
    IF (SIZE(rFlows_Local,DIM=1).GT.iNFlows_In .OR. SIZE(rFlows_Local,DIM=2).GT.iNTimes_In .OR. SIZE(cFlowNames_Local).GT.iNFlows_In .OR. SIZE(iWaterYears_Local).LT.SIZE(rFlows_Local,DIM=2)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Annual flows do not fit in the arrays provided or do not match the output years!',f_iFatal,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Transfer flows and water years to return arguments
    iNFlows_Out = SIZE(rFlows_Local,DIM=1)
    iNTimes_Out = SIZE(rFlows_Local,DIM=2)
    DO indxYear=1,iNTimes_Out
        rFlows(1:iNFlows_Out,indxYear) = rFlows_Local(:,indxYear)
        iWaterYears(indxYear)          = iWaterYears_Local(indxYear)
    END DO
    
    !Concatonate flow names into string scalar and convert to C-Type
    CALL StringArray_To_StringScalar(cFlowNames_Local,cFlowNames_F,iLocArray)
    CALL String_Copy_F_C(cFlowNames_F , cFlowNames)
    
  END SUBROUTINE IW_Model_GetBudget_AnnualFlows
  
  
  ! -------------------------------------------------------------
  ! --- GET FULL ANNUAL BUDGET FOR A SELECTED BUDGET TYPE AND LOCATION FOR EITHER CALENDAR YEARS OR WATER YEARS 
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetBudget_AnnualFlows_1(iModelID,iBudgetType,iLocationIndex,iLUType,iSWShedBudCompRZ,iLenDate,cBeginDate,cEndDate,iForCalendarYear,rFactVL,iNFlows_In,iNTimes_In,rFlows,iNFlows_Out,iNTimes_Out,iLenFlowNames,cFlowNames,iLocArray,iOutputYears,iStat) BIND(C,NAME='IW_Model_GetBudget_AnnualFlows_1')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetBudget_AnnualFlows_1
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)          :: iBudgetType,iLocationIndex,iLUType,iSWShedBudCompRZ,iLenDate,iNFlows_In,iNTimes_In,iLenFlowNames,iForCalendarYear
    CHARACTER(KIND=C_CHAR),INTENT(IN)  :: cBeginDate(iLenDate),cEndDate(iLenDate)
    REAL(C_DOUBLE),INTENT(IN)          :: rFactVL
    REAL(C_DOUBLE),INTENT(OUT)         :: rFlows(iNFlows_In,iNTimes_In)
    CHARACTER(KIND=C_CHAR),INTENT(OUT) :: cFlowNames(iLenFlowNames)
    INTEGER(C_INT),INTENT(OUT)         :: iNFlows_Out,iNTimes_Out,iLocArray(iNFlows_In),iOutputYears(iNTimes_In),iStat
    
    !Local variables
    INTEGER                       :: iSWShedBudType,indxYear
    CHARACTER                     :: cBeginDate_F*(iLenDate),cEndDate_F*(iLenDate),cFlowNames_F*(iLenFlowNames)
    LOGICAL                       :: lForCalendarYear
    INTEGER,ALLOCATABLE           :: iOutputYears_Local(:)
    REAL(8),ALLOCATABLE           :: rFlows_Local(:,:)
    CHARACTER(LEN=50),ALLOCATABLE :: cFlowNames_Local(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Convert C-type characters to F-type
    CALL String_Copy_C_F(cBeginDate , cBeginDate_F)
    CALL String_Copy_C_F(cEndDate , cEndDate_F)
    
    !Small watershed budget type
    IF (iSWShedBudCompRZ .EQ. 1) THEN
        iSWShedBudType = f_iSWShedBudComp_RZ
    ELSE
        iSWShedBudType = f_iSWShedBudComp_GW
    END IF    
    
    !Will the annual flows be for calendar years?
    IF (iForCalendarYear .EQ. 1) THEN
        lForCalendarYear = .TRUE.
    ELSE
        lForCalendarYear = .FALSE.
    END IF
    
    !Get full budget
    CALL pMdl%GetBudget_AnnualFlows(iBudgetType,iLocationIndex,iLUType,iSWShedBudType,cBeginDate_F,cEndDate_F,lForCalendarYear,rFactVL,rFlows_Local,cFlowNames_Local,iOutputYears_Local,iStat)
    IF (iStat .NE. 0) RETURN
    
    !Make sure the results fit in the return arguments (writing past them corrupts the caller's memory)
    IF (SIZE(rFlows_Local,DIM=1).GT.iNFlows_In .OR. SIZE(rFlows_Local,DIM=2).GT.iNTimes_In .OR. SIZE(cFlowNames_Local).GT.iNFlows_In .OR. SIZE(iOutputYears_Local).LT.SIZE(rFlows_Local,DIM=2)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Annual flows do not fit in the arrays provided or do not match the output years!',f_iFatal,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Transfer flows and water years to return arguments
    iNFlows_Out = SIZE(rFlows_Local,DIM=1)
    iNTimes_Out = SIZE(rFlows_Local,DIM=2)
    DO indxYear=1,iNTimes_Out
        rFlows(1:iNFlows_Out,indxYear) = rFlows_Local(:,indxYear)
        iOutputYears(indxYear)         = iOutputYears_Local(indxYear)
    END DO
    
    !Concatonate flow names into string scalar and convert to C-Type
    CALL StringArray_To_StringScalar(cFlowNames_Local,cFlowNames_F,iLocArray)
    CALL String_Copy_F_C(cFlowNames_F , cFlowNames)
    
  END SUBROUTINE IW_Model_GetBudget_AnnualFlows_1
  
  
  ! -------------------------------------------------------------
  ! --- GET BUDGET TIME SERIES DATA FROM A BUDGET FILE FOR A SELECTED LOCATION AND SELECTED COLUMNS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetBudget_TSData(iModelID,iBudgetType,iLocationIndex,iNCols,iCols,iLenDate,cBeginDate,cEndDate,iLenInterval,cInterval,rFactLT,rFactAR,rFactVL,rOutputDates,iNTimes_In,rOutputValues,iDataTypes,iNTimes_Out,iStat) BIND(C,NAME="IW_Model_GetBudget_TSData")
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetBudget_TSData
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)         :: iBudgetType,iLocationIndex,iNCols,iCols(iNCols),iNTimes_In,iLenDate,iLenInterval
    CHARACTER(KIND=C_CHAR),INTENT(IN) :: cBeginDate(iLenDate),cEndDate(iLenDate),cInterval(iLenInterval)
    REAL(C_DOUBLE),INTENT(IN)         :: rFactLT,rFactAR,rFactVL
    REAL(C_DOUBLE),INTENT(OUT)        :: rOutputDates(iNTimes_In),rOutputValues(iNTimes_In,iNCols)    
    INTEGER,INTENT(OUT)               :: iDataTypes(iNCols),iNTimes_Out,iStat
    
    !Local variables
    CHARACTER :: cBeginDate_F*(iLenDate),cEndDate_F*(iLenDate),cInterval_F*(iLenInterval)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Convert C-type strings to F-type strings
    CALL String_Copy_C_F(cBeginDate,cBeginDate_F)
    CALL String_Copy_C_F(cEndDate,cEndDate_F)
    CALL String_Copy_C_F(cInterval,cInterval_F)
    
    !Get the data
    CALL pMdl%GetBudget_TSData(iBudgetType,iLocationIndex,iCols,cBeginDate_F,cEndDate_F,cInterval_F,rFactLT,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,iNTimes_Out,iStat)
    IF (iStat .NE. 0) RETURN
    
    !Convert Julian time to Excel-style Julian time
    rOutputDates(1:iNTimes_Out) = rOutputDates(1:iNTimes_Out) - REAL(2415020d0,C_DOUBLE)
   
  END SUBROUTINE IW_Model_GetBudget_TSData
  
  
  ! -------------------------------------------------------------
  ! --- GET CUMULATIVE CHANGE IN GW STORAGE FROM BUDGET OUTPUT FOR A SELECTED SUBREGION
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetBudget_CumGWStorChange(iModelID,iSubregionIndex,iLenDate,cBeginDate,cEndDate,iLenInterval,cInterval,rFactVL,rOutputDates,iNTimes_In,rCumGWStorChange,iNTimes_Out,iStat) BIND(C,NAME='IW_Model_GetBudget_CumGWStorChange')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetBudget_CumGWStorChange
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)         :: iSubregionIndex,iNTimes_In,iLenDate,iLenInterval
    CHARACTER(KIND=C_CHAR),INTENT(IN) :: cBeginDate(iLenDate),cEndDate(iLenDate),cInterval(iLenInterval)
    REAL(C_DOUBLE),INTENT(IN)         :: rFactVL
    REAL(C_DOUBLE),INTENT(OUT)        :: rOutputDates(iNTimes_In),rCumGWStorChange(iNTimes_In)    
    INTEGER,INTENT(OUT)               :: iNTimes_Out,iStat
    
    !Local variables
    CHARACTER           :: cBeginDate_F*(iLenDate),cEndDate_F*(iLenDate),cInterval_F*(iLenInterval)
    REAL(8),ALLOCATABLE :: rDates(:),rStorChange(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Convert C-type strings to F-type strings
    CALL String_Copy_C_F(cBeginDate,cBeginDate_F)
    CALL String_Copy_C_F(cEndDate,cEndDate_F)
    CALL String_Copy_C_F(cInterval,cInterval_F)
    
    !Get the data
    CALL pMdl%GetBudget_CumGWStorChange(iSubregionIndex,cBeginDate_F,cEndDate_F,cInterval_F,rFactVL,rDates,rStorChange,iStat)
    IF (iStat .NE. 0) RETURN
    
    !Copy data to return arguments
    iNTimes_Out                     = SIZE(rDates)
    rOutputDates(1:iNTimes_Out)     = rDates
    rCumGWStorChange(1:iNTimes_Out) = rStorChange
    
    !Convert Julian time to Excel-style Julian time
    rOutputDates(1:iNTimes_Out) = rOutputDates(1:iNTimes_Out) - REAL(2415020d0,C_DOUBLE)
   
  END SUBROUTINE IW_Model_GetBudget_CumGWStorChange
  
  
  ! -------------------------------------------------------------
  ! --- GET ANNUAL CUMULATIVE CHANGE IN GW STORAGE FROM BUDGET OUTPUT FOR A SELECTED SUBREGION FOR WATER YEARS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetBudget_AnnualCumGWStorChange(iModelID,iSubregionIndex,iLenDate,cBeginDate,cEndDate,rFactVL,iNTimes_In,rCumGWStorChange,iWaterYears,iNTimes_Out,iStat) BIND(C,NAME='IW_Model_GetBudget_AnnualCumGWStorChange')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetBudget_AnnualCumGWStorChange
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)         :: iSubregionIndex,iNTimes_In,iLenDate
    CHARACTER(KIND=C_CHAR),INTENT(IN) :: cBeginDate(iLenDate),cEndDate(iLenDate)
    REAL(C_DOUBLE),INTENT(IN)         :: rFactVL
    REAL(C_DOUBLE),INTENT(OUT)        :: rCumGWStorChange(iNTimes_In)    
    INTEGER,INTENT(OUT)               :: iWaterYears(iNTimes_In),iNTimes_Out,iStat
    
    !Local variables
    CHARACTER           :: cBeginDate_F*(iLenDate),cEndDate_F*(iLenDate)
    LOGICAL             :: lForCalendarYear
    INTEGER,ALLOCATABLE :: iWaterYears_Local(:)
    REAL(8),ALLOCATABLE :: rStorChange(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Convert C-type strings to F-type strings
    CALL String_Copy_C_F(cBeginDate,cBeginDate_F)
    CALL String_Copy_C_F(cEndDate,cEndDate_F)
    
    !The data will be retrieved for water years
    lForCalendarYear = .FALSE.
    
    !Get the data
    CALL pMdl%GetBudget_AnnualCumGWStorChange(iSubregionIndex,cBeginDate_F,cEndDate_F,lForCalendarYear,rFactVL,rStorChange,iWaterYears_Local,iStat)
    IF (iStat .NE. 0) RETURN
    
    !Copy data to return arguments (the kernel can return fewer values than years)
    iNTimes_Out                     = MIN(SIZE(iWaterYears_Local) , SIZE(rStorChange))
    iWaterYears(1:iNTimes_Out)      = iWaterYears_Local(1:iNTimes_Out)
    rCumGWStorChange(1:iNTimes_Out) = rStorChange(1:iNTimes_Out)
    
  END SUBROUTINE IW_Model_GetBudget_AnnualCumGWStorChange
  
  
  ! -------------------------------------------------------------
  ! --- GET ANNUAL CUMULATIVE CHANGE IN GW STORAGE FROM BUDGET OUTPUT FOR A SELECTED SUBREGION FOR CALENDAR OR WATER YEARS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetBudget_AnnualCumGWStorChange_1(iModelID,iSubregionIndex,iLenDate,cBeginDate,cEndDate,iForCalendarYear,rFactVL,iNTimes_In,rCumGWStorChange,iOutputYears,iNTimes_Out,iStat) BIND(C,NAME='IW_Model_GetBudget_AnnualCumGWStorChange_1')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetBudget_AnnualCumGWStorChange_1
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)         :: iSubregionIndex,iNTimes_In,iLenDate,iForCalendarYear
    CHARACTER(KIND=C_CHAR),INTENT(IN) :: cBeginDate(iLenDate),cEndDate(iLenDate)
    REAL(C_DOUBLE),INTENT(IN)         :: rFactVL
    REAL(C_DOUBLE),INTENT(OUT)        :: rCumGWStorChange(iNTimes_In)    
    INTEGER,INTENT(OUT)               :: iOutputYears(iNTimes_In),iNTimes_Out,iStat
    
    !Local variables
    CHARACTER           :: cBeginDate_F*(iLenDate),cEndDate_F*(iLenDate)
    LOGICAL             :: lForCalendarYear
    INTEGER,ALLOCATABLE :: iOutputYears_Local(:)
    REAL(8),ALLOCATABLE :: rStorChange(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Convert C-type strings to F-type strings
    CALL String_Copy_C_F(cBeginDate,cBeginDate_F)
    CALL String_Copy_C_F(cEndDate,cEndDate_F)
    
    !Will data be retrieved for calendar or water years
    IF (iForCalendarYear .EQ. 1) THEN
        lForCalendarYear = .TRUE.
    ELSE
        lForCalendarYear = .FALSE.
    END IF
    
    !Get the data
    CALL pMdl%GetBudget_AnnualCumGWStorChange(iSubregionIndex,cBeginDate_F,cEndDate_F,lForCalendarYear,rFactVL,rStorChange,iOutputYears_Local,iStat)
    IF (iStat .NE. 0) RETURN
    
    !Copy data to return arguments (the kernel can return fewer values than years)
    iNTimes_Out                     = MIN(SIZE(iOutputYears_Local) , SIZE(rStorChange))
    iOutputYears(1:iNTimes_Out)     = iOutputYears_Local(1:iNTimes_Out)
    rCumGWStorChange(1:iNTimes_Out) = rStorChange(1:iNTimes_Out)
    
  END SUBROUTINE IW_Model_GetBudget_AnnualCumGWStorChange_1
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF AVAILABLE ZBUDGET OUTPUTS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetZBudget_N(iModelID,iNZBudgets,iStat) BIND(C,NAME='IW_Model_GetZBudget_N')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetZBudget_N
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: iNZBudgets,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat      = 0
    iNZBudgets = pMdl%GetZBudget_N()

  END SUBROUTINE IW_Model_GetZBudget_N
  
  
  ! -------------------------------------------------------------
  ! --- GET A LIST OF AVAILABLE ZBUDGET OUTPUTS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetZBudget_List(iModelID,iNZBudgets,iLocArray,iLenZBudgetList,cZBudgetList,iZBudgetTypeList,iStat) BIND(C,NAME='IW_Model_GetZBudget_List')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetZBudget_List
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)          :: iNZBudgets,iLenZBudgetList
    INTEGER(C_INT),INTENT(OUT)         :: iLocArray(iNZBudgets),iZBudgetTypeList(iNZBudgets),iStat
    CHARACTER(KIND=C_CHAR),INTENT(OUT) :: cZBudgetList(iLenZBudgetList)
    
    !Local variables
    CHARACTER                      :: cZBudgetList_F*(iLenZBudgetList)
    INTEGER,ALLOCATABLE            :: iZBudgetTypeList_Local(:)
    CHARACTER(LEN=200),ALLOCATABLE :: cZBudgetList_Local(:)
    CHARACTER(LEN=500),ALLOCATABLE :: cFilesDummy(:)
    
    !Initialize
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    iStat = 0
    
    !Return if number of ZBudgets is zero
    IF (iNZBudgets .EQ. 0) THEN
        cZBudgetList = ''
        RETURN
    END IF
    
    !Make sure we have an active model
    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Get the list
    CALL pMdl%GetZBudget_List(cZBudgetList_Local,iZBudgetTypeList_Local,cFilesDummy)
    
    !ZBudget type list
    iZBudgetTypeList = iZBudgetTypeList_Local
        
    !Compile the list in a single string variable
    CALL StringArray_To_StringScalar(cZBudgetList_Local,cZBudgetList_F,iLocArray)
    CALL String_Copy_F_C(cZBudgetList_F,cZBudgetList)
        
  END SUBROUTINE IW_Model_GetZBudget_List
  
    
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF COLUMNS FOR A SELECTED Z-BUDGET FOR A ZONE (EXCLUDES TIME COLUMN)
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetZBudget_NColumns(iModelID,iZBudgetType,iZoneID,iZExtent,iDimZones,iElems,iLayers,iZoneIDs,iNCols,iStat) BIND(C,NAME='IW_Model_GetZBudget_NColumns')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetZBudget_NColumns
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iZBudgetType,iZoneID,iZExtent,iDimZones,iElems(iDimZones),iLayers(iDimZones),iZoneIDs(iDimZones)
    INTEGER(C_INT),INTENT(OUT) :: iNCols,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetZBudget_NColumns(iZBudgetType,iZoneID,iZExtent,iElems,iLayers,iZoneIDs,iNCols,iStat)

  END SUBROUTINE IW_Model_GetZBudget_NColumns  
    
  
  ! -------------------------------------------------------------
  ! --- GET COLUMN TITLES FOR A SELECTED Z-BUDGET FOR A ZONE (EXCLUDES TIME COLUMN)
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetZBudget_ColumnTitles(iModelID,iZBudgetType,iZoneID,iZExtent,iDimZones,iElems,iLayers,iZoneIDs,iLenUnit,cUnitAR,cUnitVL,iNCols,iLocArray,iLenTitles,cColTitles,iStat) BIND(C,NAME='IW_Model_GetZBudget_ColumnTitles')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetZBudget_ColumnTitles
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)          :: iZBudgetType,iZoneID,iZExtent,iDimZones,iElems(iDimZones),iLayers(iDimZones),iZoneIDs(iDimZones),iLenUnit,iNCols,iLenTitles
    CHARACTER(KIND=C_CHAR),INTENT(IN)  :: cUnitAR(iLenUnit),cUnitVL(iLenUnit)
    CHARACTER(KIND=C_CHAR),INTENT(OUT) :: cColTitles(iLenTitles)
    INTEGER(C_INT),INTENT(OUT)         :: iLocArray(iNCols),iStat
    
    !Local variables
    CHARACTER(LEN=200),ALLOCATABLE :: cColTitles_Local(:)
    CHARACTER(LEN=iLenTitles)      :: cColTitles_F*(iLenTitles),cUnitAR_F*(iLenUnit),cUnitVL_F*(iLenUnit)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Convert C-type units to F-type 
    CALL String_Copy_C_F(cUnitAR , cUnitAR_F)
    CALL String_Copy_C_F(cUnitVL , cUnitVL_F)
    
    !Retrieve column titles
    CALL pMdl%GetZBudget_ColumnTitles(iZBudgetType,iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cUnitAR_F,cUnitVL_F,cColTitles_Local,iStat)
    IF (iStat .NE. 0) RETURN

    !Make sure the titles fit in the return arguments
    IF (SIZE(cColTitles_Local) .GT. iNCols) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Z-Budget column titles do not fit in the arrays provided!',f_iFatal,cModName)
        iStat = -1
        RETURN
    END IF

    !Concatenate title array into a string scalar
    CALL StringArray_To_StringScalar(cColTitles_Local,cColTitles_F,iLocArray)
    
    !Convert F-type titles to C-type
    CALL String_Copy_F_C(cColTitles_F , cColTitles)
    
  END SUBROUTINE IW_Model_GetZBudget_ColumnTitles 
    
  
  ! -------------------------------------------------------------
  ! --- GET FULL MONTHLY AVERAGE ZONE BUDGET FOR A SELECTED ZONE 
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetZBudget_MonthlyAverageFlows(iModelID,iZBudgetType,iZoneID,iLUType,iZExtent,iNZones,iElems,iLayers,iZoneIDs,iLenDate,cBeginDate,cEndDate,rFactVL,iNFlows_In,rFlows,rSDFlows,iNFlows_Out,iLenFlowNames,cFlowNames,iLocArray,iStat) BIND(C,NAME='IW_Model_GetZBudget_MonthlyAverageFlows')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetZBudget_MonthlyAverageFlows
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)          :: iZBudgetType,iZoneID,iLUType,iZExtent,iNZones,iElems(iNZones),iLayers(iNZones),iZoneIDs(iNZones),iLenDate,iNFlows_In,iLenFlowNames
    CHARACTER(KIND=C_CHAR),INTENT(IN)  :: cBeginDate(iLenDate),cEndDate(iLenDate)
    REAL(C_DOUBLE),INTENT(IN)          :: rFactVL
    REAL(C_DOUBLE),INTENT(OUT)         :: rFlows(iNFlows_In,12),rSDFlows(iNFlows_In,12)
    CHARACTER(KIND=C_CHAR),INTENT(OUT) :: cFlowNames(iLenFlowNames)
    INTEGER(C_INT),INTENT(OUT)         :: iNFlows_Out,iLocArray(iNFlows_In),iStat
    
    !Local variables
    INTEGER                       :: indxMon
    CHARACTER                     :: cBeginDate_F*(iLenDate),cEndDate_F*(iLenDate),cFlowNames_F*(iLenFlowNames)
    REAL(8),ALLOCATABLE           :: rFlows_Local(:,:),rSDFlows_Local(:,:)
    CHARACTER(LEN=50),ALLOCATABLE :: cFlowNames_Local(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Convert C-type characters to F-type
    CALL String_Copy_C_F(cBeginDate , cBeginDate_F)
    CALL String_Copy_C_F(cEndDate , cEndDate_F)
    
    !Get full budget
    CALL pMdl%GetZBudget_MonthlyAverageFlows(iZBudgetType,iZoneID,iLUType,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate_F,cEndDate_F,rFactVL,rFlows_Local,rSDFlows_Local,cFlowNames_Local,iStat)
    
    IF (iStat .NE. 0) RETURN
    
    !Make sure the results fit in the return arguments (writing past them corrupts the caller's memory)
    IF (SIZE(rFlows_Local,DIM=1).GT.iNFlows_In .OR. SIZE(rFlows_Local,DIM=2).NE.12 .OR. SIZE(cFlowNames_Local).GT.iNFlows_In) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Monthly average flows do not fit in the arrays provided!',f_iFatal,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Transfer flows to return arguments
    iNFlows_Out = SIZE(rFlows_Local,DIM=1)
    DO indxMon=1,12
        rFlows(1:iNFlows_Out,indxMon)   = rFlows_Local(:,indxMon)
        rSDFlows(1:iNFlows_Out,indxMon) = rSDFlows_Local(:,indxMon)
    END DO
    
    !Concatonate flow names into string scalar and convert to C-Type
    CALL StringArray_To_StringScalar(cFlowNames_Local,cFlowNames_F,iLocArray)
    CALL String_Copy_F_C(cFlowNames_F , cFlowNames)
    
  END SUBROUTINE IW_Model_GetZBudget_MonthlyAverageFlows
  
  
  ! -------------------------------------------------------------
  ! --- GET ANNUAL ZONE BUDGET FLOWS FOR A SELECTED ZONE 
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetZBudget_AnnualFlows(iModelID,iZBudgetType,iZoneID,iLUType,iZExtent,iNZones,iElems,iLayers,iZoneIDs,iLenDate,cBeginDate,cEndDate,rFactVL,iNFlows_In,iNTimes_In,rFlows,iNFlows_Out,iNTimes_Out,iLenFlowNames,cFlowNames,iLocArray,iOutputYears,iStat) BIND(C,NAME='IW_Model_GetZBudget_AnnualFlows')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetZBudget_AnnualFlows
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)          :: iZBudgetType,iZoneID,iLUType,iZExtent,iNZones,iElems(iNZones),iLayers(iNZones),iZoneIDs(iNZones),iLenDate,iNFlows_In,iNTimes_In,iLenFlowNames
    CHARACTER(KIND=C_CHAR),INTENT(IN)  :: cBeginDate(iLenDate),cEndDate(iLenDate)
    REAL(C_DOUBLE),INTENT(IN)          :: rFactVL
    REAL(C_DOUBLE),INTENT(OUT)         :: rFlows(iNFlows_In,iNTimes_In)
    CHARACTER(KIND=C_CHAR),INTENT(OUT) :: cFlowNames(iLenFlowNames)
    INTEGER(C_INT),INTENT(OUT)         :: iNFlows_Out,iNTimes_Out,iLocArray(iNFlows_In),iOutputYears(iNTimes_In),iStat
    
    !Local variables
    INTEGER                       :: indxYear
    CHARACTER                     :: cBeginDate_F*(iLenDate),cEndDate_F*(iLenDate),cFlowNames_F*(iLenFlowNames)
    LOGICAL                       :: lForCalendarYear 
    INTEGER,ALLOCATABLE           :: iOutputYears_Local(:)
    REAL(8),ALLOCATABLE           :: rFlows_Local(:,:)
    CHARACTER(LEN=50),ALLOCATABLE :: cFlowNames_Local(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Convert C-type characters to F-type
    CALL String_Copy_C_F(cBeginDate , cBeginDate_F)
    CALL String_Copy_C_F(cEndDate , cEndDate_F)
    
    !Will the flows be calculated for calendar years or water years?
    lForCalendarYear = .FALSE.
    
    !Get full budget
    CALL pMdl%GetZBudget_AnnualFlows(iZBudgetType,iZoneID,iLUType,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate_F,cEndDate_F,lForCalendarYear,rFactVL,rFlows_Local,cFlowNames_Local,iOutputYears_Local,iStat)
    
    IF (iStat .NE. 0) RETURN
    
    !Make sure the results fit in the return arguments (writing past them corrupts the caller's memory)
    IF (SIZE(rFlows_Local,DIM=1).GT.iNFlows_In .OR. SIZE(rFlows_Local,DIM=2).GT.iNTimes_In .OR. SIZE(cFlowNames_Local).GT.iNFlows_In .OR. SIZE(iOutputYears_Local).LT.SIZE(rFlows_Local,DIM=2)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Annual flows do not fit in the arrays provided or do not match the output years!',f_iFatal,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Transfer flows and ouput years to return arguments
    iNFlows_Out = SIZE(rFlows_Local,DIM=1)
    iNTimes_Out = SIZE(rFlows_Local,DIM=2)
    DO indxYear=1,iNTimes_Out
        rFlows(1:iNFlows_Out,indxYear) = rFlows_Local(:,indxYear)
        iOutputYears(indxYear)         = iOutputYears_Local(indxYear)
    END DO
    
    !Concatonate flow names into string scalar and convert to C-Type
    CALL StringArray_To_StringScalar(cFlowNames_Local,cFlowNames_F,iLocArray)
    CALL String_Copy_F_C(cFlowNames_F , cFlowNames)
    
  END SUBROUTINE IW_Model_GetZBudget_AnnualFlows
  
  
  ! -------------------------------------------------------------
  ! --- GET ANNUAL ZONE BUDGET FLOWS FOR A SELECTED ZONE (FOR WATER YEARS OR CALANDER YEARS) 
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetZBudget_AnnualFlows_1(iModelID,iZBudgetType,iZoneID,iLUType,iZExtent,iNZones,iElems,iLayers,iZoneIDs,iLenDate,cBeginDate,cEndDate,iForCalendarYear,rFactVL,iNFlows_In,iNTimes_In,rFlows,iNFlows_Out,iNTimes_Out,iLenFlowNames,cFlowNames,iLocArray,iOutputYears,iStat) BIND(C,NAME='IW_Model_GetZBudget_AnnualFlows_1')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetZBudget_AnnualFlows_1
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)          :: iZBudgetType,iZoneID,iLUType,iZExtent,iNZones,iElems(iNZones),iLayers(iNZones),iZoneIDs(iNZones),iLenDate,iNFlows_In,iNTimes_In,iLenFlowNames,iForCalendarYear
    CHARACTER(KIND=C_CHAR),INTENT(IN)  :: cBeginDate(iLenDate),cEndDate(iLenDate)
    REAL(C_DOUBLE),INTENT(IN)          :: rFactVL
    REAL(C_DOUBLE),INTENT(OUT)         :: rFlows(iNFlows_In,iNTimes_In)
    CHARACTER(KIND=C_CHAR),INTENT(OUT) :: cFlowNames(iLenFlowNames)
    INTEGER(C_INT),INTENT(OUT)         :: iNFlows_Out,iNTimes_Out,iLocArray(iNFlows_In),iOutputYears(iNTimes_In),iStat
    
    !Local variables
    INTEGER                       :: indxYear
    CHARACTER                     :: cBeginDate_F*(iLenDate),cEndDate_F*(iLenDate),cFlowNames_F*(iLenFlowNames)
    LOGICAL                       :: lForCalendarYear 
    INTEGER,ALLOCATABLE           :: iOutputYears_Local(:)
    REAL(8),ALLOCATABLE           :: rFlows_Local(:,:)
    CHARACTER(LEN=50),ALLOCATABLE :: cFlowNames_Local(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Convert C-type characters to F-type
    CALL String_Copy_C_F(cBeginDate , cBeginDate_F)
    CALL String_Copy_C_F(cEndDate , cEndDate_F)
    
    !Will the flows be calculated for calendar years or water years?
    IF (iForCalendarYear .EQ. 1) THEN
        lForCalendarYear = .TRUE.
    ELSE
        lForCalendarYear = .FALSE.
    END IF
    
    !Get full budget
    CALL pMdl%GetZBudget_AnnualFlows(iZBudgetType,iZoneID,iLUType,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate_F,cEndDate_F,lForCalendarYear,rFactVL,rFlows_Local,cFlowNames_Local,iOutputYears_Local,iStat)
    
    IF (iStat .NE. 0) RETURN
    
    !Make sure the results fit in the return arguments (writing past them corrupts the caller's memory)
    IF (SIZE(rFlows_Local,DIM=1).GT.iNFlows_In .OR. SIZE(rFlows_Local,DIM=2).GT.iNTimes_In .OR. SIZE(cFlowNames_Local).GT.iNFlows_In .OR. SIZE(iOutputYears_Local).LT.SIZE(rFlows_Local,DIM=2)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Annual flows do not fit in the arrays provided or do not match the output years!',f_iFatal,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Transfer flows and ouput years to return arguments
    iNFlows_Out = SIZE(rFlows_Local,DIM=1)
    iNTimes_Out = SIZE(rFlows_Local,DIM=2)
    DO indxYear=1,iNTimes_Out
        rFlows(1:iNFlows_Out,indxYear) = rFlows_Local(:,indxYear)
        iOutputYears(indxYear)         = iOutputYears_Local(indxYear)
    END DO
    
    !Concatonate flow names into string scalar and convert to C-Type
    CALL StringArray_To_StringScalar(cFlowNames_Local,cFlowNames_F,iLocArray)
    CALL String_Copy_F_C(cFlowNames_F , cFlowNames)
    
  END SUBROUTINE IW_Model_GetZBudget_AnnualFlows_1
  
  
  ! -------------------------------------------------------------
  ! --- GET ZONE BUDGET TIME SERIES DATA FROM A ZBUDGET FILE FOR A SELECTED ZONE AND SELECTED COLUMNS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetZBudget_TSData(iModelID,iZBudgetType,iZoneID,iNCols,iCols,iZExtent,iNZones,iElems,iLayers,iZoneIDs,iLenDate,cBeginDate,cEndDate,iLenInterval,cInterval,rFactAR,rFactVL,rOutputDates,iNTimes_In,rOutputValues,iDataTypes,iNTimes_Out,iStat) BIND(C,NAME="IW_Model_GetZBudget_TSData")
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetZBudget_TSData
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)         :: iZBudgetType,iZoneID,iNCols,iCols(iNCols),iZExtent,iNZones,iElems(iNZones),iLayers(iNZones),iZoneIDs(iNZones),iNTimes_In,iLenDate,iLenInterval
    CHARACTER(KIND=C_CHAR),INTENT(IN) :: cBeginDate(iLenDate),cEndDate(iLenDate),cInterval(iLenInterval)
    REAL(C_DOUBLE),INTENT(IN)         :: rFactAR,rFactVL
    REAL(C_DOUBLE),INTENT(OUT)        :: rOutputDates(iNTimes_In),rOutputValues(iNTimes_In,iNCols)    
    INTEGER,INTENT(OUT)               :: iDataTypes(iNCols),iNTimes_Out,iStat
    
    !Local variables
    CHARACTER :: cBeginDate_F*(iLenDate),cEndDate_F*(iLenDate),cInterval_F*(iLenInterval)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Convert C-type strings to F-type strings
    CALL String_Copy_C_F(cBeginDate,cBeginDate_F)
    CALL String_Copy_C_F(cEndDate,cEndDate_F)
    CALL String_Copy_C_F(cInterval,cInterval_F)
    
    !Get the data
    CALL pMdl%GetZBudget_TSData(iZBudgetType,iZoneID,iCols,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate_F,cEndDate_F,cInterval_F,rFactAR,rFactVL,rOutputDates,rOutputValues,iDataTypes,iNTimes_Out,iStat)
    IF (iStat .NE. 0) RETURN
    
    !Convert Julian time to Excel-style Julian time
    rOutputDates(1:iNTimes_Out) = rOutputDates(1:iNTimes_Out) - REAL(2415020d0,C_DOUBLE)
   
  END SUBROUTINE IW_Model_GetZBudget_TSData
  
  
  ! -------------------------------------------------------------
  ! --- GET CUMULATIVE CHANGE IN GW STORAGE FROM Z-BUDGET OUTPUT FOR A SELECTED ZONE
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetZBudget_CumGWStorChange(iModelID,iZoneID,iZExtent,iNZones,iElems,iLayers,iZoneIDs,iLenDate,cBeginDate,cEndDate,iLenInterval,cInterval,rFactVL,rOutputDates,iNTimes_In,rCumGWStorChange,iNTimes_Out,iStat) BIND(C,NAME='IW_Model_GetZBudget_CumGWStorChange')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetZBudget_CumGWStorChange
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)         :: iZoneID,iZExtent,iNZones,iElems(iNZones),iLayers(iNZones),iZoneIDs(iNZones),iNTimes_In,iLenDate,iLenInterval
    CHARACTER(KIND=C_CHAR),INTENT(IN) :: cBeginDate(iLenDate),cEndDate(iLenDate),cInterval(iLenInterval)
    REAL(C_DOUBLE),INTENT(IN)         :: rFactVL
    REAL(C_DOUBLE),INTENT(OUT)        :: rOutputDates(iNTimes_In),rCumGWStorChange(iNTimes_In)    
    INTEGER,INTENT(OUT)               :: iNTimes_Out,iStat
    
    !Local variables
    CHARACTER           :: cBeginDate_F*(iLenDate),cEndDate_F*(iLenDate),cInterval_F*(iLenInterval)
    REAL(8),ALLOCATABLE :: rDates(:),rStorChange(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Convert C-type strings to F-type strings
    CALL String_Copy_C_F(cBeginDate,cBeginDate_F)
    CALL String_Copy_C_F(cEndDate,cEndDate_F)
    CALL String_Copy_C_F(cInterval,cInterval_F)
    
    !Get the data
    CALL pMdl%GetZBudget_CumGWStorChange(iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate_F,cEndDate_F,cInterval_F,rFactVL,rDates,rStorChange,iStat)
    IF (iStat .NE. 0) RETURN
    
    !Copy data to return arguments
    iNTimes_Out                     = SIZE(rDates)
    rOutputDates(1:iNTimes_Out)     = rDates
    rCumGWStorChange(1:iNTimes_Out) = rStorChange
    
    !Convert Julian time to Excel-style Julian time
    rOutputDates(1:iNTimes_Out) = rOutputDates(1:iNTimes_Out) - REAL(2415020d0,C_DOUBLE)
   
  END SUBROUTINE IW_Model_GetZBudget_CumGWStorChange
  
  
  ! -------------------------------------------------------------
  ! --- GET ANNUAL (FOR WATER YEARS) CUMULATIVE CHANGE IN GW STORAGE FROM BUDGET OUTPUT FOR A SELECTED SUBREGION
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetZBudget_AnnualCumGWStorChange(iModelID,iZoneID,iZExtent,iNZones,iElems,iLayers,iZoneIDs,iLenDate,cBeginDate,cEndDate,rFactVL,iNTimes_In,rCumGWStorChange,iOutputYears,iNTimes_Out,iStat) BIND(C,NAME='IW_Model_GetZBudget_AnnualCumGWStorChange')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetZBudget_AnnualCumGWStorChange
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)         :: iZoneID,iZExtent,iNZones,iElems(iNZones),iLayers(iNZones),iZoneIDs(iNZones),iNTimes_In,iLenDate
    CHARACTER(KIND=C_CHAR),INTENT(IN) :: cBeginDate(iLenDate),cEndDate(iLenDate)
    REAL(C_DOUBLE),INTENT(IN)         :: rFactVL
    REAL(C_DOUBLE),INTENT(OUT)        :: rCumGWStorChange(iNTimes_In)    
    INTEGER,INTENT(OUT)               :: iOutputYears(iNTimes_In),iNTimes_Out,iStat
    
    !Local variables
    CHARACTER           :: cBeginDate_F*(iLenDate),cEndDate_F*(iLenDate)
    LOGICAL             :: lForCalendarYear
    INTEGER,ALLOCATABLE :: iOutputYears_Local(:)
    REAL(8),ALLOCATABLE :: rStorChange(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Convert C-type strings to F-type strings
    CALL String_Copy_C_F(cBeginDate,cBeginDate_F)
    CALL String_Copy_C_F(cEndDate,cEndDate_F)
    
    !Will the flows be calculated for calendar years or water years?
    lForCalendarYear = .FALSE.
    
    !Get the data
    CALL pMdl%GetZBudget_AnnualCumGWStorChange(iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate_F,cEndDate_F,lForCalendarYear,rFactVL,rStorChange,iOutputYears_Local,iStat) 
    IF (iStat .NE. 0) RETURN
    
    !Copy data to return arguments (the kernel can return fewer values than years)
    iNTimes_Out                     = MIN(SIZE(iOutputYears_Local) , SIZE(rStorChange))
    iOutputYears(1:iNTimes_Out)     = iOutputYears_Local(1:iNTimes_Out)
    rCumGWStorChange(1:iNTimes_Out) = rStorChange(1:iNTimes_Out)
    
  END SUBROUTINE IW_Model_GetZBudget_AnnualCumGWStorChange
  
  
  ! -------------------------------------------------------------
  ! --- GET ANNUAL (EITHER FOR CALENDAR YEARS OR WATER YEARS) CUMULATIVE CHANGE IN GW STORAGE FROM BUDGET OUTPUT FOR A SELECTED SUBREGION
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetZBudget_AnnualCumGWStorChange_1(iModelID,iZoneID,iZExtent,iNZones,iElems,iLayers,iZoneIDs,iLenDate,cBeginDate,cEndDate,iForCalendarYear,rFactVL,iNTimes_In,rCumGWStorChange,iOutputYears,iNTimes_Out,iStat) BIND(C,NAME='IW_Model_GetZBudget_AnnualCumGWStorChange_1')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetZBudget_AnnualCumGWStorChange_1
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)         :: iZoneID,iZExtent,iNZones,iElems(iNZones),iLayers(iNZones),iZoneIDs(iNZones),iNTimes_In,iLenDate,iForCalendarYear
    CHARACTER(KIND=C_CHAR),INTENT(IN) :: cBeginDate(iLenDate),cEndDate(iLenDate)
    REAL(C_DOUBLE),INTENT(IN)         :: rFactVL
    REAL(C_DOUBLE),INTENT(OUT)        :: rCumGWStorChange(iNTimes_In)    
    INTEGER,INTENT(OUT)               :: iOutputYears(iNTimes_In),iNTimes_Out,iStat
    
    !Local variables
    CHARACTER           :: cBeginDate_F*(iLenDate),cEndDate_F*(iLenDate)
    LOGICAL             :: lForCalendarYear
    INTEGER,ALLOCATABLE :: iOutputYears_Local(:)
    REAL(8),ALLOCATABLE :: rStorChange(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Convert C-type strings to F-type strings
    CALL String_Copy_C_F(cBeginDate,cBeginDate_F)
    CALL String_Copy_C_F(cEndDate,cEndDate_F)
    
    !Will the flows be calculated for calendar years or water years?
    IF (iForCalendarYear .EQ. 1) THEN
        lForCalendarYear = .TRUE.
    ELSE
        lForCalendarYear = .FALSE.
    END IF
    
    !Get the data
    CALL pMdl%GetZBudget_AnnualCumGWStorChange(iZoneID,iZExtent,iElems,iLayers,iZoneIDs,cBeginDate_F,cEndDate_F,lForCalendarYear,rFactVL,rStorChange,iOutputYears_Local,iStat) 
    IF (iStat .NE. 0) RETURN
    
    !Copy data to return arguments (the kernel can return fewer values than years)
    iNTimes_Out                     = MIN(SIZE(iOutputYears_Local) , SIZE(rStorChange))
    iOutputYears(1:iNTimes_Out)     = iOutputYears_Local(1:iNTimes_Out)
    rCumGWStorChange(1:iNTimes_Out) = rStorChange(1:iNTimes_Out)
    
  END SUBROUTINE IW_Model_GetZBudget_AnnualCumGWStorChange_1
  
  
  ! -------------------------------------------------------------
  ! --- GET NAME LIST FOR A SELECTED LOCATION TYPE
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNames(iModelID,iLocationType,iDimLocArray,iLocArray,iLenNamesList,cNamesList,iStat) BIND(C,NAME='IW_Model_GetNames')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNames
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)          :: iLocationType,iDimLocArray,iLenNamesList
    INTEGER(C_INT),INTENT(OUT)         :: iLocArray(iDimLocArray),iStat
    CHARACTER(KIND=C_CHAR),INTENT(OUT) :: cNamesList(iLenNamesList)
    
    !Local variables
    CHARACTER(LEN=250) :: cLocalNamesList(iDimLocArray)
    CHARACTER          :: cNamesList_F*(iLenNamesList)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Get names
    CALL pMdl%GetNames(iLocationType,cLocalNamesList,iStat)
    
    !Compile the list in a single string variable
    CALL StringArray_To_StringScalar(cLocalNamesList,cNamesList_F,iLocArray)
    CALL String_Copy_F_C(cNamesList_F,cNamesList)
    
  END SUBROUTINE IW_Model_GetNames
  
  
  ! -------------------------------------------------------------
  ! --- GET INITIAL GW HEADS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetGWHeadsIC(iModelID,iNNodes,iNLayers,rGWHeadsIC,iStat) BIND(C,NAME='IW_Model_GetGWHeadsIC')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetGWHeadsIC
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)         :: iNNodes,iNLayers
    REAL(C_DOUBLE),INTENT(OUT)        :: rGWHeadsIC(iNNodes,iNLayers)
    INTEGER(C_INT),INTENT(OUT)        :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Get data
    CALL pMdl%GetGWHeadsIC(rGWHeadsIC,iStat)
    
  END SUBROUTINE IW_Model_GetGWHeadsIC
  
    
  ! -------------------------------------------------------------
  ! --- GET ALL GW HEADS AT A LAYER FOR POST-PROCESSING
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetGWHeads_ForALayer(iModelID,iLayer,cOutputBeginDateAndTime,cOutputEndDateAndTime,iLenDateAndTime,rFact_LT,iNNodes,iNTime,rOutputDates,rGWHeads,iStat) BIND(C,NAME='IW_Model_GetGWHeads_ForALayer')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetGWHeads_ForALayer
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)         :: iLayer,iLenDateAndTime,iNNodes,iNTime
    CHARACTER(KIND=C_CHAR),INTENT(IN) :: cOutputBeginDateAndTime(iLenDateAndTime),cOutputEndDateAndTime(iLenDateAndTime)
    REAL(C_DOUBLE),INTENT(IN)         :: rFact_LT
    REAL(C_DOUBLE),INTENT(OUT)        :: rOutputDates(iNTime),rGWHeads(iNNodes,iNTime)
    INTEGER(C_INT),INTENT(OUT)        :: iStat
    
    !Local variables
    CHARACTER :: cOutputBeginDateAndTime_F*(iLenDateAndTime),cOutputEndDateAndTime_F*(iLenDateAndTime)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Initialize
    iStat = 0
    
    !C strings to F strings
    CALL String_Copy_C_F(cOutputBeginDateAndTime,cOutputBeginDateAndTime_F)
    CALL String_Copy_C_F(cOutputEndDateAndTime,cOutputEndDateAndTime_F)
    
    !Get data
    CALL pMdl%GetGWHeads_ForALayer(iLayer,cOutputBeginDateAndTime_F,cOutputEndDateAndTime_F,rFact_LT,rOutputDates,rGWHeads,iStat)
    IF (iStat .EQ. -1) RETURN
    
    !Convert Julian time to Excel-style Julian time
    rOutputDates = rOutputDates - REAL(2415020d0,C_DOUBLE)

  END SUBROUTINE IW_Model_GetGWHeads_ForALayer
  
    
  ! -------------------------------------------------------------
  ! --- GET ALL GW HEADS AT EACH (node,layer) COMBINATION
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetGWHeads_All(iModelID,iNNodes,iNLayers,iPrevious,rFact,Heads,iStat) BIND (C,NAME='IW_Model_GetGWHeads_All')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetGWHeads_All
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNNodes,iNLayers,iPrevious
    REAL(C_DOUBLE),INTENT(IN)  :: rFact
    REAL(C_DOUBLE),INTENT(OUT) :: Heads(iNNodes,iNLayers)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    !Make sure we have an active model
    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF

    !Initialize
    iStat = 0

    IF (iPrevious .EQ. 0) THEN
        CALL pMdl%GetGWHeads_All(.FALSE. , Heads)
    ELSE
        CALL pMdl%GetGWHeads_All(.TRUE. , Heads)
    END IF
    IF (rFact .NE. 1.0) Heads = Heads * rFact

  END SUBROUTINE IW_Model_GetGWHeads_All
  
  
  ! -------------------------------------------------------------
  ! --- GET ALL SUBSIDENCE AT EACH (node,layer) COMBINATION
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetSubsidence_All(iModelID,iNNodes,iNLayers,rFact,Subs,iStat) BIND (C,NAME='IW_Model_GetSubsidence_All')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetSubsidence_All
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNNodes,iNLayers
    REAL(C_DOUBLE),INTENT(IN)  :: rFact
    REAL(C_DOUBLE),INTENT(OUT) :: Subs(iNNodes,iNLayers)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    !Make sure we have an active model
    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF

    !Initialize
    iStat = 0

    CALL pMdl%GetSubsidence_All(Subs)
    IF (rFact .NE. 1.0) Subs = Subs * rFact

  END SUBROUTINE IW_Model_GetSubsidence_All
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM FLOW AT A STREAM NODE INDEX
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmFlow(iModelID,iStrmNode,rFact,rFlow,iStat) BIND (C,NAME='IW_Model_GetStrmFlow')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmFlow
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iStrmNode
    REAL(C_DOUBLE),INTENT(IN)  :: rFact
    REAL(C_DOUBLE),INTENT(OUT) :: rFlow
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    !Make sure we have an active model
    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF

    iStat = 0
    rFlow = pMdl%GetStrmFlow(iStrmNode) * rFact

  END SUBROUTINE IW_Model_GetStrmFlow
  
  
  ! -------------------------------------------------------------
  ! --- GET ALL STREAM FLOWS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmFlows(iModelID,iNStrmNodes,rFact,Flows,iStat) BIND (C,NAME='IW_Model_GetStrmFlows')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmFlows
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNStrmNodes
    REAL(C_DOUBLE),INTENT(IN)  :: rFact
    REAL(C_DOUBLE),INTENT(OUT) :: Flows(iNStrmNodes)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    !Make sure we have an active model
    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF

    !Initialize
    iStat = 0

    CALL pMdl%GetStrmFlows(Flows)
    IF (rFact .NE. 1.0) Flows = Flows * rFact

  END SUBROUTINE IW_Model_GetStrmFlows
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF STREAM INFLOWS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmNInflows(iModelID,iNInflows,iStat) BIND(C,NAME='IW_Model_GetStrmNInflows')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmNInflows
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: iNInflows,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat     = 0 
    iNInflows = pMdl%GetStrmNInflows()
    
  END SUBROUTINE IW_Model_GetStrmNInflows
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM INFLOW NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmInflowNodes(iModelID,iNNodes,iNodes,iStat) BIND(C,NAME='IW_Model_GetStrmInflowNodes')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmInflowNodes
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNNodes
    INTEGER(C_INT),INTENT(OUT) :: iNodes(iNNodes),iStat
    
    !Local variables
    INTEGER,ALLOCATABLE :: iNodes_Local(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetStrmInflowNodes(iNodes_Local)
    iNodes = iNodes_Local
    
  END SUBROUTINE IW_Model_GetStrmInflowNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM INFLOW IDs
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmInflowIDs(iModelID,iNNodes,IDs,iStat) BIND(C,NAME='IW_Model_GetStrmInflowIDs')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmInflowIDs
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNNodes
    INTEGER(C_INT),INTENT(OUT) :: IDs(iNNodes),iStat
    
    !Local variables
    INTEGER,ALLOCATABLE :: IDs_Local(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetStrmInflowIDs(IDs_Local)
    IDs = IDs_Local
    
  END SUBROUTINE IW_Model_GetStrmInflowIDs
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM INFLOWS AT A SET OF INFLOWS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmInflows_AtSomeInflows(iModelID,iNInflows,iInflows,rConvFactor,rInflows,iStat) BIND(C,NAME='IW_Model_GetStrmInflows_AtSomeInflows')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmInflows_AtSomeInflows
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNInflows,iInflows(iNInflows) 
    REAL(C_DOUBLE),INTENT(IN)  :: rConvFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rInflows(iNInflows)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Make sure the inflows are simulated (the inflows are picked by index from the model's list)
    IF (iNInflows .GT. 0) THEN
        IF (ANY(iInflows.LT.1)  .OR.  ANY(iInflows.GT.pMdl%GetStrmNInflows())) THEN
            CALL DefaultLogger%SetLastMessage_ThreadSafe('Stream inflow index is not in the model!',f_iFatal,cModName)
            rInflows = 0.0
            iStat    = -1
            RETURN
        END IF
    END IF
    
    iStat = 0
    CALL pMdl%GetStrmInflows_AtSomeInflows(iInflows,rInflows) 
    rInflows = rInflows * rConvFactor
    
  END SUBROUTINE IW_Model_GetStrmInflows_AtSomeInflows
  

  ! -------------------------------------------------------------
  ! --- GET ALL STREAM STAGES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmStages(iModelID,iNStrmNodes,rFact,Stages,iStat) BIND (C,NAME='IW_Model_GetStrmStages')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmStages
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNStrmNodes
    REAL(C_DOUBLE),INTENT(IN)  :: rFact
    REAL(C_DOUBLE),INTENT(OUT) :: Stages(iNStrmNodes)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    !Make sure we have an active model
    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF

    CALL pMdl%GetStrmStages(Stages,iStat)
    IF (rFact .NE. 1.0) Stages = Stages * rFact

  END SUBROUTINE IW_Model_GetStrmStages
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF AVAILABLE HYDROGRAPH TYPES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNHydrographTypes(iModelID,iNHydTypes,iStat) BIND(C,NAME='IW_Model_GetNHydrographTypes')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNHydrographTypes
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: iNHydTypes,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat      = 0
    iNHydTypes = pMdl%GetNHydrographTypes()
    
  END SUBROUTINE IW_Model_GetNHydrographTypes
  
  
  ! -------------------------------------------------------------
  ! --- GET A LIST OF AVAILABLE HYDROGRAPH TYPES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetHydrographTypeList(iModelID,iNHydTypes,iLocArray,iLenHydTypeList,cHydTypeList,iHydLocationTypeList,iStat) BIND(C,NAME='IW_Model_GetHydrographTypeList')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetHydrographTypeList
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)          :: iNHydTypes,iLenHydTypeList
    CHARACTER(KIND=C_CHAR),INTENT(OUT) :: cHydTypeList(iLenHydTypeList)
    INTEGER(C_INT),INTENT(OUT)         :: iLocArray(iNHydTypes),iHydLocationTypeList(iNHydTypes),iStat
    
    !Local variables
    INTEGER,ALLOCATABLE            :: iHydLocTypeList_Local(:),iHydCompList_Local(:) 
    CHARACTER                      :: cHydTypeList_F*(iLenHydTypeList)
    CHARACTER(LEN=100),ALLOCATABLE :: cHydTypeList_Local(:)
    CHARACTER(LEN=500),ALLOCATABLE :: cHydFileList_Local(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Initialize
    iStat = 0
    
    !Retrieve data
    CALL pMdl%GetHydrographTypeList(cHydTypeList_Local , iHydLocTypeList_Local , iHydCompList_Local , cHydFileList_Local)
    
    !Convert string array to string scalar
    CALL StringArray_To_StringScalar(cHydTypeList_Local,cHydTypeList_F,iLocArray)
    
    !Copy local data to return arguments
    CALL String_Copy_F_C(cHydTypeList_F,cHydTypeList)
    iHydLocationTypeList = iHydLocTypeList_Local
    
  END SUBROUTINE IW_Model_GetHydrographTypeList
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF PRINTED HYDROGRAPHS FOR A SPECIFIC HYDROGRAPH TYPE
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNHydrographs(iModelID,iLocationType,NHydrographs,iStat) BIND(C,NAME='IW_Model_GetNHydrographs')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNHydrographs
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iLocationType
    INTEGER(C_INT),INTENT(OUT) :: NHydrographs,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat        = 0
    NHydrographs = pMdl%GetNHydrographs(iLocationType)
    
  END SUBROUTINE IW_Model_GetNHydrographs
  
  
  ! -------------------------------------------------------------
  ! --- GET HYDROGRAPH IDS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetHydrographIDs(iModelID,iLocationType,NHydrographs,IDs,iStat) BIND(C,NAME='IW_Model_GetHydrographIDs')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetHydrographIDs
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iLocationType,NHydrographs
    INTEGER(C_INT),INTENT(OUT) :: IDs(NHydrographs),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetHydrographIDs(iLocationType,IDs)
    
  END SUBROUTINE IW_Model_GetHydrographIDs
  
  
  ! -------------------------------------------------------------
  ! --- GET COORDINATES OF PRINTED HYDROGRAPHS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetHydrographCoordinates(iModelID,iLocationType,NHydrographs,X,Y,iStat) BIND(C,NAME='IW_Model_GetHydrographCoordinates')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetHydrographCoordinates
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iLocationType,NHydrographs
    REAL(C_DOUBLE),INTENT(OUT) :: X(NHydrographs),Y(NHydrographs)
    INTEGER(C_INT),INTENT(OUT) :: iStat
      
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetHydrographCoordinates(iLocationType,X,Y,iStat)
    
  END SUBROUTINE IW_Model_GetHydrographCoordinates
  
  
  ! -------------------------------------------------------------
  ! --- GET HYDROGRAPH FOR A GIVEN HYDROGRAPH INDEX 
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetHydrograph(iModelID,iHydType,iHydIndex,iLayer,iLenDate,cBeginDate,cEndDate,iLenInterval,cInterval,rFactLT,rFactVL,iNTimes_In,rOutputDates,rOutputValues,iDataUnitType,iNTimes_Out,iStat) BIND(C,NAME='IW_Model_GetHydrograph')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetHydrograph
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)         :: iHydType,iHydIndex,iLayer,iLenDate,iLenInterval,iNTimes_In
    CHARACTER(KIND=C_CHAR),INTENT(IN) :: cBeginDate(iLenDate),cEndDate(iLenDate),cInterval(iLenInterval)
    REAL(C_DOUBLE),INTENT(IN)         :: rFactLT,rFactVL
    REAL(C_DOUBLE),INTENT(OUT)        :: rOutputDates(iNTimes_In),rOutputValues(iNTimes_In)
    INTEGER(C_INT),INTENT(OUT)        :: iDataUnitType,iNTimes_Out,iStat
    
    !Local variables
    CHARACTER           :: cBeginDate_F*(iLenDate),cEndDate_F*(iLenDate),cInterval_F*(iLenInterval)
    REAL(8),ALLOCATABLE :: rDates_Local(:),rValues_Local(:) 
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Convert C strings to F strings
    CALL String_Copy_C_F(cBeginDate , cBeginDate_F)
    CALL String_Copy_C_F(cEndDate , cEndDate_F)
    CALL String_Copy_C_F(cInterval , cInterval_F)
    
    !Get data
    CALL pMdl%GetHydrograph(iHydType,iHydIndex,iLayer,rFactLT,rFactVL,cBeginDate_F,cEndDate_F,cInterval_F,iDataUnitType,rDates_Local,rValues_Local,iStat)
    IF (iStat .NE. 0) RETURN

    !Make sure the results fit in the return arguments (writing past them corrupts the caller's memory)
    IF (SIZE(rDates_Local) .GT. iNTimes_In) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Hydrograph does not fit in the arrays provided!',f_iFatal,cModName)
        iStat = -1
        RETURN
    END IF

    !Copy local data to return arguments; also convert Julian date to Excel-style Julian date
    iNTimes_Out                  = SIZE(rDates_Local)
    rOutputDates(1:iNTimes_Out)  = rDates_Local - REAL(2415020d0,C_DOUBLE)
    rOutputValues(1:iNTimes_Out) = rValues_Local
    
  END SUBROUTINE IW_Model_GetHydrograph  
    
  
  ! -------------------------------------------------------------
  ! --- GET NODE IDs
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNodeIDs(iModelID,NNodes,IDs,iStat) BIND(C,NAME='IW_Model_GetNodeIDs')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNodeIDs
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NNodes
    INTEGER(C_INT),INTENT(OUT) :: IDs(NNodes)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetNodeIDs(IDs)
    
  END SUBROUTINE IW_Model_GetNodeIDs
  
    
  ! -------------------------------------------------------------
  ! --- GET NODE COORDINATES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNodeXY(iModelID,NNodes,X,Y,iStat) BIND(C,NAME='IW_Model_GetNodeXY')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNodeXY
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NNodes
    REAL(C_DOUBLE),INTENT(OUT) :: X(NNodes),Y(NNodes)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetNodeXY(X,Y)
    
  END SUBROUTINE IW_Model_GetNodeXY
  
    
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNNodes(iModelID,NNodes,iStat) BIND(C,NAME='IW_Model_GetNNodes')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNNodes
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: NNodes,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat  = 0
    NNodes = pMdl%GetNNodes()
    
  END SUBROUTINE IW_Model_GetNNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET ELEMENT IDs
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetElementIDs(iModelID,NElem,IDs,iStat) BIND(C,NAME='IW_Model_GetElementIDs')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetElementIDs
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NElem
    INTEGER(C_INT),INTENT(OUT) :: IDs(NElem),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetElementIDs(IDs)
    
  END SUBROUTINE IW_Model_GetElementIDs
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF ELEMENTS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNElements(iModelID,NElem,iStat) BIND(C,NAME='IW_Model_GetNElements')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNElements
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: NElem,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    NElem = pMdl%GetNElements()
    
  END SUBROUTINE IW_Model_GetNElements
  
  ! -------------------------------------------------------------
  ! --- GET ELEMENT AREAS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetElementAreas(iModelID,NElem,Areas,iStat) BIND(C,NAME='IW_Model_GetElementAreas')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetElementAreas
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN) :: NElem
    REAL(C_DOUBLE),INTENT(OUT) :: Areas(NElem)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetElementAreas(Areas)
    
  END SUBROUTINE IW_Model_GetElementAreas
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF LAYERS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNLayers(iModelID,NLayers,iStat) BIND(C,NAME='IW_Model_GetNLayers')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNLayers
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: NLayers,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat   = 0
    NLayers = pMdl%GetNLayers()
    
  END SUBROUTINE IW_Model_GetNLayers


  ! -------------------------------------------------------------
  ! --- GET NUMBER OF SUBREGIONS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNSubregions(iModelID,NSubregions,iStat) BIND(C,NAME='IW_Model_GetNSubregions')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNSubregions
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: NSubregions,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat       = 0
    NSubregions = pMdl%GetNSubregions()
    
  END SUBROUTINE IW_Model_GetNSubregions
  
  
  ! -------------------------------------------------------------
  ! --- GET SUBREGION IDs
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetSubregionIDs(iModelID,NSubregion,IDs,iStat) BIND(C,NAME='IW_Model_GetSubregionIDs')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetSubregionIDs
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NSubregion
    INTEGER(C_INT),INTENT(OUT) :: IDs(NSubregion),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetSubregionIDs(IDs)
    
  END SUBROUTINE IW_Model_GetSubregionIDs
  
  
  ! -------------------------------------------------------------
  ! --- GET NAME OF A SUBREGION
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetSubregionName(iModelID,iRegion,iLen,cName,iStat) BIND(C,NAME='IW_Model_GetSubregionName')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetSubregionName
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)          :: iRegion,iLen
    CHARACTER(KIND=C_CHAR),INTENT(OUT) :: cName(iLen)
    INTEGER(C_INT),INTENT(OUT)         :: iStat    
    
    !Local variables
    CHARACTER :: cName_F*(iLen)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    
    CALL pMdl%GetSubregionName(iRegion,cName_F)
    
    CALL String_Copy_F_C(cName_F,cName)
    
  END SUBROUTINE IW_Model_GetSubregionName
  
  
  ! -------------------------------------------------------------
  ! --- GET ELEMENT SUBREGIONS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetElemSubregions(iModelID,NElem,ElemSubregions,iStat) BIND(C,NAME='IW_Model_GetElemSubregions')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetElemSubregions
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NElem
    INTEGER(C_INT),INTENT(OUT) :: ElemSubregions(NElem),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0    
    CALL pMdl%GetElemSubregions(ElemSubregions)
    
  END SUBROUTINE IW_Model_GetElemSubregions
  
  
  ! -------------------------------------------------------------
  ! --- GET STRATIGRAPHY AT X-Y COORDINATE
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStratigraphy_AtXYCoordinate(iModelID,iNLayers,rX,rY,rGSElev,rTopElevs,rBottomElevs,iStat) BIND(C,NAME='IW_Model_GetStratigraphy_AtXYCoordinate')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStratigraphy_AtXYCoordinate
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNLayers
    REAL(C_DOUBLE),INTENT(IN)  :: rX,rY
    REAL(C_DOUBLE),INTENT(OUT) :: rGSElev,rTopElevs(iNLayers),rBottomElevs(iNLayers)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetStratigraphy_AtXYCoordinate(rX,rY,rGSElev,rTopElevs,rBottomElevs,iStat)
    
  END SUBROUTINE IW_Model_GetStratigraphy_AtXYCoordinate
  
  
  ! -------------------------------------------------------------
  ! --- GET GROUND SURFACE ELEVATION 
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetGSElev(iModelID,NNodes,GSElev,iStat) BIND(C,NAME='IW_Model_GetGSElev')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetGSElev
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NNodes
    REAL(C_DOUBLE),INTENT(OUT) :: GSElev(NNodes)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0    
    CALL pMdl%GetGSElev(GSElev)
    
  END SUBROUTINE IW_Model_GetGSElev
  

  ! -------------------------------------------------------------
  ! --- GET ELEVATIONS OF AQUIFER TOPS 
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetAquiferTopElev(iModelID,NNodes,NLayers,TopElev,iStat) BIND(C,NAME='IW_Model_GetAquiferTopElev')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetAquiferTopElev
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NNodes,NLayers
    REAL(C_DOUBLE),INTENT(OUT) :: TopElev(NNodes,NLayers)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0    
    CALL pMdl%GetAquiferTopElev(TopElev)
    
  END SUBROUTINE IW_Model_GetAquiferTopElev


  ! -------------------------------------------------------------
  ! --- GET ELEVATIONS OF AQUIFER BOTTOMS 
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetAquiferBottomElev(iModelID,NNodes,NLayers,BottomElev,iStat) BIND(C,NAME='IW_Model_GetAquiferBottomElev')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetAquiferBottomElev
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NNodes,NLayers
    REAL(C_DOUBLE),INTENT(OUT) :: BottomElev(NNodes,NLayers)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetAquiferBottomElev(BottomElev)
    
  END SUBROUTINE IW_Model_GetAquiferBottomElev

  
  ! -------------------------------------------------------------
  ! --- GET AQUIFER HORIZONTAL K 
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetAquiferHorizontalK(iModelID,NNodes,NLayers,Kh,iStat) BIND(C,NAME='IW_Model_GetAquiferHorizontalK')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetAquiferHorizontalK
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NNodes,NLayers
    REAL(C_DOUBLE),INTENT(OUT) :: Kh(NNodes,NLayers)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetAquiferHorizontalK(Kh,iStat)
    
  END SUBROUTINE IW_Model_GetAquiferHorizontalK

  
  ! -------------------------------------------------------------
  ! --- GET AQUITARD VERTICAL K 
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetAquitardVerticalK(iModelID,NNodes,NLayers,Kv,iStat) BIND(C,NAME='IW_Model_GetAquitardVerticalK')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetAquitardVerticalK
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NNodes,NLayers
    REAL(C_DOUBLE),INTENT(OUT) :: Kv(NNodes,NLayers)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetAquitardVerticalK(Kv,iStat)
    
  END SUBROUTINE IW_Model_GetAquitardVerticalK

  
  ! -------------------------------------------------------------
  ! --- GET AQUIFER VERTICAL K 
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetAquiferVerticalK(iModelID,NNodes,NLayers,Kv,iStat) BIND(C,NAME='IW_Model_GetAquiferVerticalK')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetAquiferVerticalK
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NNodes,NLayers
    REAL(C_DOUBLE),INTENT(OUT) :: Kv(NNodes,NLayers)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetAquiferVerticalK(Kv,iStat)
    
  END SUBROUTINE IW_Model_GetAquiferVerticalK

  
  ! -------------------------------------------------------------
  ! --- GET AQUIFER SPECIFIC YIELD 
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetAquiferSy(iModelID,NNodes,NLayers,Sy,iStat) BIND(C,NAME='IW_Model_GetAquiferSy')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetAquiferSy
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NNodes,NLayers
    REAL(C_DOUBLE),INTENT(OUT) :: Sy(NNodes,NLayers)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetAquiferSy(Sy,iStat)
    
  END SUBROUTINE IW_Model_GetAquiferSy

  
  ! -------------------------------------------------------------
  ! --- GET AQUIFER STORAGE COEFFICIENT (AFTER SPECIFIC STOARGE IS MULTIPLIED BY AQUIFER THICKNESS)
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetAquiferSs(iModelID,NNodes,NLayers,Ss,iStat) BIND(C,NAME='IW_Model_GetAquiferSs')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetAquiferSs
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NNodes,NLayers
    REAL(C_DOUBLE),INTENT(OUT) :: Ss(NNodes,NLayers)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetAquiferSs(Ss,iStat)
    
  END SUBROUTINE IW_Model_GetAquiferSs

  
  ! -------------------------------------------------------------
  ! --- GET ALL AQUIFER PARAMETERS IN ONE SHOT
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetAquiferParameters(iModelID,NNodes,NLayers,Kh,AquiferKv,AquitardKv,Sy,Ss,iStat) BIND(C,NAME='IW_Model_GetAquiferParameters')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetAquiferParameters
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NNodes,NLayers
    REAL(C_DOUBLE),INTENT(OUT) :: Kh(NNodes,NLayers),AquiferKv(NNodes,NLayers),AquitardKv(NNodes,NLayers),Sy(NNodes,NLayers),Ss(NNodes,NLayers)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetAquiferParameters(Kh,AquiferKv,AquitardKv,Sy,Ss,iStat)
    
  END SUBROUTINE IW_Model_GetAquiferParameters

  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF GW PARAMETRIC GRIDS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetGWNParametricGrids(iModelID,iNParamGrids,iStat) BIND(C,NAME='IW_Model_GetGWNParametricGrids')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetGWNParametricGrids
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: iNParamGrids,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Get data
    CALL pMdl%GetGWNParametricGrids(iNParamGrids,iStat)
    
  END SUBROUTINE IW_Model_GetGWNParametricGrids

  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF PARAMETRIC NODES IN A GW PARAMETRIC GRID
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetGWNParametricNodes(iModelID,iParamGridID,iNParamNodes,iStat) BIND(C,NAME='IW_Model_GetGWNParametricNodes')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetGWNParametricNodes
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iParamGridID
    INTEGER(C_INT),INTENT(OUT) :: iNParamNodes,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Get data
    CALL pMdl%GetGWNParametricNodes(iParamGridID,iNParamNodes,iStat)
    
  END SUBROUTINE IW_Model_GetGWNParametricNodes

  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF PARAMETRIC ELEMENTS IN A GW PARAMETRIC GRID
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetGWNParametricElements(iModelID,iParamGridID,iNParamElements,iStat) BIND(C,NAME='IW_Model_GetGWNParametricElements')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetGWNParametricElements
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iParamGridID
    INTEGER(C_INT),INTENT(OUT) :: iNParamElements,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Get data
    CALL pMdl%GetGWNParametricElements(iParamGridID,iNParamElements,iStat)
    
  END SUBROUTINE IW_Model_GetGWNParametricElements

  
  ! -------------------------------------------------------------
  ! --- GET PARAMETRIC NODE COORDINATES FOR A GW PARAMETRIC GRID
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetGWParametricNodeXY(iModelID,iParamGridID,iNParamNodes,rX,rY,iStat) BIND(C,NAME='IW_Model_GetGWParametricNodeXY')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetGWParametricNodeXY
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iParamGridID,iNParamNodes
    REAL(C_DOUBLE),INTENT(OUT) :: rX(iNParamNodes),rY(iNParamNodes)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Get data
    CALL pMdl%GetGWParametricNodeXY(iParamGridID,rX,rY,iStat)
    
  END SUBROUTINE IW_Model_GetGWParametricNodeXY

  
  ! -------------------------------------------------------------
  ! --- GET VERTICES OF A PARAMETRIC ELEMENT FOR A GW PARAMETRIC GRID
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetGWParametricElementConfigData(iModelID,iParamGridID,iParamElemID,iVertices,iStat) BIND(C,NAME='IW_Model_GetGWParametricElementConfigData')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetGWParametricElementConfigData
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iParamGridID,iParamElemID
    INTEGER(C_INT),INTENT(OUT) :: iVertices(4),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Get data
    CALL pMdl%GetGWParametricElementConfigData(iParamGridID,iParamElemID,iVertices,iStat)
    
  END SUBROUTINE IW_Model_GetGWParametricElementConfigData

  
  ! -------------------------------------------------------------
  ! --- GET PARAMETRIC AQUIFER PARAMETERS FOR A GW PARAMETRIC GRID
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetGWParametricAquiferParameters(iModelID,iParamGridID,iNParamNodes,iNLayers,rKh,rAquiferKv,rAquitardKv,rSy,rSs,iStat) BIND(C,NAME='IW_Model_GetGWParametricAquiferParameters')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetGWParametricAquiferParameters
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iParamGridID,iNParamNodes,iNLayers
    REAL(C_DOUBLE),INTENT(OUT) :: rKh(iNParamNodes,iNLayers),rAquiferKv(iNParamNodes,iNLayers),rAquitardKv(iNParamNodes,iNLayers),rSy(iNParamNodes,iNLayers),rSs(iNParamNodes,iNLayers)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Get data
    CALL pMdl%GetGWParametricAquiferParameters(iParamGridID,rKh,rAquiferKv,rAquitardKv,rSy,rSs,iStat)
    
  END SUBROUTINE IW_Model_GetGWParametricAquiferParameters

  
  ! -------------------------------------------------------------
  ! --- GET ELEMENT NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetElementConfigData(iModelID,iElem,iDim,Nodes,iStat) BIND(C,NAME='IW_Model_GetElementConfigData')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetElementConfigData
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iElem,iDim
    INTEGER(C_INT),INTENT(OUT) :: Nodes(iDim),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0    
    CALL pMdl%GetElementConfigData(iElem,Nodes)
    
  END SUBROUTINE IW_Model_GetElementConfigData
  
  
  ! -------------------------------------------------------------
  ! --- GET REACH INDICES FOR SOME STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetReaches_ForStrmNodes(iModelID,iNNodes,iStrmNodes,iReachs,iStat) BIND(C,NAME='IW_Model_GetReaches_ForStrmNodes')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetReaches_ForStrmNodes
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)   :: iNNodes,iStrmNodes(iNNodes)
    INTEGER(C_INT),INTENT(OUT)  :: iReachs(iNNodes),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetReaches_ForStrmNodes(iStrmNodes,iReachs,iStat)
    
  END SUBROUTINE IW_Model_GetReaches_ForStrmNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM NODE IDS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmNodeIDs(iModelID,NStrmNodes,IDs,iStat) BIND(C,NAME='IW_Model_GetStrmNodeIDs')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmNodeIDs
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NStrmNodes
    INTEGER(C_INT),INTENT(OUT) :: IDs(NStrmNodes),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetStrmNodeIDs(IDs)
    
  END SUBROUTINE IW_Model_GetStrmNodeIDs


  ! -------------------------------------------------------------
  ! --- GET NUMBER OF STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNStrmNodes(iModelID,NStrmNodes,iStat) BIND(C,NAME='IW_Model_GetNStrmNodes')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNStrmNodes
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: NStrmNodes,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat      = 0
    NStrmNodes = pMdl%GetNStrmNodes()
    
  END SUBROUTINE IW_Model_GetNStrmNodes


  ! -------------------------------------------------------------
  ! --- GET STREAM REACH IDS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetReachIDs(iModelID,iNReaches,IDs,iStat) BIND(C,NAME='IW_Model_GetReachIDs')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetReachIDs
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNReaches
    INTEGER(C_INT),INTENT(OUT) :: IDs(iNReaches),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetStrmReachIDs(IDs)
    
  END SUBROUTINE IW_Model_GetReachIDs


  ! -------------------------------------------------------------
  ! --- GET NUMBER OF STREAM NODES DRAINING INTO A NODE
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmNUpstrmNodes(iModelID,iStrmNode,iNNodes,iStat) BIND(C,NAME='IW_Model_GetStrmNUpstrmNodes')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmNUpstrmNodes
    INTEGER(C_INT),INTENT(IN)         :: iModelID
     INTEGER(C_INT),INTENT(IN) :: iStrmNode
     INTEGER(C_INT),INTENT(OUT) :: iNNodes, iStat
     
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
     iStat   = 0
     iNNodes = pMdl%GetStrmNUpstrmNodes(iStrmNode)
     
  END SUBROUTINE IW_Model_GetStrmNUpstrmNodes
     
     
  ! -------------------------------------------------------------
  ! --- GET STREAM NODE INDICES FLOWING INTO ANOTHER NODE 
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmUpstrmNodes(iModelID,iStrmNode,iNNodes,iUpstrmNodes,iStat) BIND(C,NAME='IW_Model_GetStrmUpstrmNodes')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmUpstrmNodes
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iStrmNode,iNNodes
    INTEGER(C_INT),INTENT(OUT) :: iUpstrmNodes(iNNodes),iStat
    
    !Local variables
    INTEGER,ALLOCATABLE :: iNodes_Local(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetStrmUpstrmNodes(iStrmNode,iNodes_Local)
    iUpstrmNodes = iNodes_Local
    
  END SUBROUTINE IW_Model_GetStrmUpstrmNodes
  
  
  ! -------------------------------------------------------------
  ! --- CHECK IF STREAM NODE ID 1 IS UPSTREAM OF STREAM NODE ID 2, CONSIDERING THE ENTIRE NETWORK
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_IsStrmUpstreamNode(iModelID,iStrmNode1,iStrmNode2,iUpstrm,iStat) BIND (C,NAME='IW_Model_IsStrmUpstreamNode')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_IsStrmUpstreamNode
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)   :: iStrmNode1,iStrmNode2
    INTEGER(C_INT),INTENT(OUT)  :: iUpstrm,iStat
    
    !Local variables
    LOGICAL :: lUpstrm
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    !Make sure we have an active model
    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF

    CALL pMdl%IsStrmUpstreamNode(iStrmNode1,iStrmNode2,lUpstrm,iStat)
    IF (lUpstrm) THEN
        iUpstrm = 1
    ELSE
        iUpstrm = 0
    END IF

  END SUBROUTINE IW_Model_IsStrmUpstreamNode
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF STREAM REACHES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNReaches(iModelID,NReach,iStat) BIND(C,NAME='IW_Model_GetNReaches')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNReaches
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: NReach,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat  = 0
    NReach = pMdl%GetNReaches()
    
  END SUBROUTINE IW_Model_GetNReaches


  ! -------------------------------------------------------------
  ! --- GET NUMBER OF REACHES THAT ARE IMMEDIATELY UPSTREAM OF A GIVEN REACH
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetReachNUpstrmReaches(iModelID,iReach,iNReaches,iStat) BIND(C,NAME='IW_Model_GetReachNUpstrmReaches')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetReachNUpstrmReaches
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iReach
    INTEGER(C_INT),INTENT(OUT) :: iNReaches,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat     = 0
    iNReaches = pMdl%GetReachNUpstrmReaches(iReach)
    
  END SUBROUTINE IW_Model_GetReachNUpstrmReaches
  
  
  ! -------------------------------------------------------------
  ! --- GET REACHES IMMEDIATELY UPSTREAM OF A GIVEN REACH
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetReachUpstrmReaches(iModelID,iReach,iNReaches,iUpstrmReaches,iStat) BIND(C,NAME='IW_Model_GetReachUpstrmReaches')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetReachUpstrmReaches
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iReach,iNReaches
    INTEGER(C_INT),INTENT(OUT) :: iUpstrmReaches(iNReaches),iStat
    
    !Local variables
    INTEGER,ALLOCATABLE :: iUpstrmReaches_Local(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetReachUpstrmReaches(iReach,iUpstrmReaches_Local)
    iUpstrmReaches = iUpstrmReaches_Local

  END SUBROUTINE IW_Model_GetReachUpstrmReaches
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF DATA POINTS IN STREAM RATING TABLE FOR A STREAM NODE
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNStrmRatingTablePoints(iModelID,iStrmNode,N,iStat) BIND(C,NAME='IW_Model_GetNStrmRatingTablePoints')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNStrmRatingTablePoints
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iStrmNode
    INTEGER(C_INT),INTENT(OUT) :: N,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    N     = pMdl%GetNRatingTablePoints(iStrmNode)
    
  END SUBROUTINE IW_Model_GetNStrmRatingTablePoints


  ! -------------------------------------------------------------
  ! --- GET ALL REACH UPSTREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetReachUpstrmNodes(iModelID,NReaches,iNodes,iStat) BIND(C,NAME='IW_Model_GetReachUpstrmNodes')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetReachUpstrmNodes
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NReaches
    INTEGER(C_INT),INTENT(OUT) :: iNodes(NReaches),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetReachUpstrmNodes(iNodes)
        
  END SUBROUTINE IW_Model_GetReachUpstrmNodes


  ! -------------------------------------------------------------
  ! --- GET ALL REACH DOWNSTREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetReachDownstrmNodes(iModelID,NReaches,iNodes,iStat) BIND(C,NAME='IW_Model_GetReachDownstrmNodes')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetReachDownstrmNodes
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NReaches
    INTEGER(C_INT),INTENT(OUT) :: iNodes(NReaches),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetReachDownstrmNodes(iNodes)
    
  END SUBROUTINE IW_Model_GetReachDownstrmNodes


  ! -------------------------------------------------------------
  ! --- GET ALL REACH OUTFLOW DESTINATIONS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetReachOutflowDest(iModelID,NReaches,iDest,iStat) BIND(C,NAME='IW_Model_GetReachOutflowDest')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetReachOutflowDest
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NReaches
    INTEGER(C_INT),INTENT(OUT) :: iDest(NReaches),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetReachOutflowDest(iDest)
        
  END SUBROUTINE IW_Model_GetReachOutflowDest


  ! -------------------------------------------------------------
  ! --- GET ALL REACH OUTFLOW DESTINATION TYPES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetReachOutflowDestTypes(iModelID,NReaches,iDestType,iStat) BIND(C,NAME='IW_Model_GetReachOutflowDestTypes')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetReachOutflowDestTypes
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NReaches
    INTEGER(C_INT),INTENT(OUT) :: iDestType(NReaches),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetReachOutflowDestTypes(iDestType)
        
  END SUBROUTINE IW_Model_GetReachOutflowDestTypes


  ! -------------------------------------------------------------
  ! --- GET NUMBER OF NODES FOR A REACH
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetReachNNodes(iModelID,iReach,iReachNNodes,iStat) BIND(C,NAME='IW_Model_GetReachNNodes')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetReachNNodes
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iReach
    INTEGER(C_INT),INTENT(OUT) :: iReachNNodes,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat        = 0
    iReachNNodes = pMdl%GetReachNNodes(iReach)
    
  END SUBROUTINE IW_Model_GetReachNNodes


  ! -------------------------------------------------------------
  ! --- GET GROUNDWATER NODES FOR EACH STREAM NODE AT A REACH
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetReachGWNodes(iModelID,iReach,NNodes,iGWNodes,iStat) BIND(C,NAME='IW_Model_GetReachGWNodes')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetReachGWNodes
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iReach,NNodes
    INTEGER(C_INT),INTENT(OUT) :: iGWNodes(NNodes),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetReachGWNodes(iReach,NNodes,iGWNodes)
    
  END SUBROUTINE IW_Model_GetReachGWNodes


  ! -------------------------------------------------------------
  ! --- GET STREAM NODES FOR A GIVEN REACH 
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetReachStrmNodes(iModelID,iReach,iNNodes,iStrmNodes,iStat) BIND(C,NAME='IW_Model_GetReachStrmNodes')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetReachStrmNodes
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iReach,iNNodes
    INTEGER(C_INT),INTENT(OUT) :: iStrmNodes(iNNodes),iStat
    
    !Local variables
    INTEGER,ALLOCATABLE :: iStrmNodes_Local(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetReachStrmNodes(iReach,iStrmNodes_Local,iStat) 
    IF (iStat .EQ. 0) iStrmNodes = iStrmNodes_Local
    
  END SUBROUTINE IW_Model_GetReachStrmNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM BOTTOM ELEVATIONS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmBottomElevs(iModelID,NNodes,rElevs,iStat) BIND(C,NAME='IW_Model_GetStrmBottomElevs')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmBottomElevs
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NNodes
    REAL(C_DOUBLE),INTENT(OUT) :: rElevs(NNodes)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetStrmBottomElevs(rElevs,iStat)
    
  END SUBROUTINE IW_Model_GetStrmBottomElevs
  

  ! -------------------------------------------------------------
  ! --- GET STREAM RATING TABLE
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmRatingTable(iModelID,iStrmNode,NPoints,Stage,Flow,iStat) BIND(C,NAME='IW_Model_GetStrmRatingTable')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmRatingTable
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iStrmNode,NPoints
    REAL(C_DOUBLE),INTENT(OUT) :: Stage(NPoints),Flow(NPoints)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetStrmRatingTable(iStrmNode,NPoints,Stage,Flow)
    
  END SUBROUTINE IW_Model_GetStrmRatingTable

  
  ! -------------------------------------------------------------
  ! --- GET NET INFLOW (EXCLUDING DIVERSIONS AND BOUNDARY INFLOWS) AT ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmNetInflows_ExcDivsInflows(iModelID,iNNodes,rConvFactor,rFlows,iStat) BIND(C,NAME='IW_Model_GetStrmNetInflows_ExcDivsInflows')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmNetInflows_ExcDivsInflows
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNNodes
    REAL(C_DOUBLE),INTENT(IN)  :: rConvFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rFlows(iNNodes)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Local variables
    REAL(8) :: rFlowsTemp(iNNodes)
        
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Tributary inflows
    CALL pMdl%GetStrmTributaryInflows(rFlows,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    
    !Rainfall runoff
    CALL pMdl%GetStrmRainfallRunoff(rFlowsTemp,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    rFlows = rFlows + rFlowsTemp
    
    !Return flow
    CALL pMdl%GetStrmReturnFlows(rFlowsTemp,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    rFlows = rFlows + rFlowsTemp
    
    !Tile drains
    CALL pMdl%GetStrmTileDrains(rFlowsTemp,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    rFlows = rFlows + rFlowsTemp
    
    !Riparian ET
    CALL pMdl%GetStrmRiparianETs(rFlowsTemp,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    rFlows = rFlows - rFlowsTemp
    
    !Gain from GW
    CALL pMdl%GetStrmGainFromGW(rFlowsTemp,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    rFlows = rFlows + rFlowsTemp
    
    !Gain from lakes
    CALL pMdl%GetStrmGainFromLakes(rFlowsTemp,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    rFlows = rFlows + rFlowsTemp
    
    !Net bypass Inflows
    CALL pMdl%GetStrmNetBypassInflows(rFlowsTemp,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    rFlows = rFlows + rFlowsTemp
        
    !Unit conversion
    rFlows = rFlows * rConvFactor
    
  END SUBROUTINE IW_Model_GetStrmNetInflows_ExcDivsInflows
  
  
  ! -------------------------------------------------------------
  ! --- GET NET INFLOW (EXCLUDING DIVERSIONS, BOUNDARY INFLOWS AND GW INTERACTION) AT ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmNetInflows_ExcDivsInflowsGW(iModelID,iNNodes,rConvFactor,rFlows,iStat) BIND(C,NAME='IW_Model_GetStrmNetInflows_ExcDivsInflowsGW')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmNetInflows_ExcDivsInflowsGW
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNNodes
    REAL(C_DOUBLE),INTENT(IN)  :: rConvFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rFlows(iNNodes)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Local variables
    REAL(8) :: rFlowsTemp(iNNodes)
        
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Tributary inflows
    CALL pMdl%GetStrmTributaryInflows(rFlows,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    
    !Rainfall runoff
    CALL pMdl%GetStrmRainfallRunoff(rFlowsTemp,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    rFlows = rFlows + rFlowsTemp
    
    !Return flow
    CALL pMdl%GetStrmReturnFlows(rFlowsTemp,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    rFlows = rFlows + rFlowsTemp
    
    !Tile drains
    CALL pMdl%GetStrmTileDrains(rFlowsTemp,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    rFlows = rFlows + rFlowsTemp
    
    !Riparian ET
    CALL pMdl%GetStrmRiparianETs(rFlowsTemp,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    rFlows = rFlows - rFlowsTemp
    
    !Gain from lakes
    CALL pMdl%GetStrmGainFromLakes(rFlowsTemp,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    rFlows = rFlows + rFlowsTemp
    
    !Net bypass Inflows
    CALL pMdl%GetStrmNetBypassInflows(rFlowsTemp,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    rFlows = rFlows + rFlowsTemp
        
    !Unit conversion
    rFlows = rFlows * rConvFactor
    
  END SUBROUTINE IW_Model_GetStrmNetInflows_ExcDivsInflowsGW
  
  
  ! -------------------------------------------------------------
  ! --- GET TRIBUTARY INFLOWS AT ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmTributaryInflows(iModelID,iNNodes,rConvFactor,rFlows,iStat) BIND(C,NAME='IW_Model_GetStrmTributaryInflows')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmTributaryInflows
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNNodes
    REAL(C_DOUBLE),INTENT(IN)  :: rConvFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rFlows(iNNodes)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetStrmTributaryInflows(rFlows,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    
    !Unit conversion
    rFlows = rFlows * rConvFactor
    
  END SUBROUTINE IW_Model_GetStrmTributaryInflows
  
  
  ! -------------------------------------------------------------
  ! --- GET RAINFALL RUNOFF AT ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmRainfallRunoff(iModelID,iNNodes,rConvFactor,rFlows,iStat) BIND(C,NAME='IW_Model_GetStrmRainfallRunoff')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmRainfallRunoff
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNNodes
    REAL(C_DOUBLE),INTENT(IN)  :: rConvFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rFlows(iNNodes)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetStrmRainfallRunoff(rFlows,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    
    !Unit conversion
    rFlows = rFlows * rConvFactor
    
  END SUBROUTINE IW_Model_GetStrmRainfallRunoff
  
  
  ! -------------------------------------------------------------
  ! --- GET RETURN FLOW AT ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmReturnFlows(iModelID,iNNodes,rConvFactor,rFlows,iStat) BIND(C,NAME='IW_Model_GetStrmReturnFlows')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmReturnFlows
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNNodes
    REAL(C_DOUBLE),INTENT(IN)  :: rConvFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rFlows(iNNodes)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetStrmReturnFlows(rFlows,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    
    !Unit conversion
    rFlows = rFlows * rConvFactor
    
  END SUBROUTINE IW_Model_GetStrmReturnFlows
  
  
  ! -------------------------------------------------------------
  ! --- GET POND DRAINS INTO ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmPondDrains(iModelID,iNNodes,rConvFactor,rFlows,iStat) BIND(C,NAME='IW_Model_GetStrmPondDrains')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmPondDrains
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNNodes
    REAL(C_DOUBLE),INTENT(IN)  :: rConvFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rFlows(iNNodes)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetStrmPondDrains(rFlows,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    
    !Unit conversion
    rFlows = rFlows * rConvFactor
    
  END SUBROUTINE IW_Model_GetStrmPondDrains
  
  
  ! -------------------------------------------------------------
  ! --- GET TILE DRAINS INTO ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmTileDrains(iModelID,iNNodes,rConvFactor,rFlows,iStat) BIND(C,NAME='IW_Model_GetStrmTileDrains')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmTileDrains
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNNodes
    REAL(C_DOUBLE),INTENT(IN)  :: rConvFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rFlows(iNNodes)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetStrmTileDrains(rFlows,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    
    !Unit conversion
    rFlows = rFlows * rConvFactor
    
  END SUBROUTINE IW_Model_GetStrmTileDrains
  
  
  ! -------------------------------------------------------------
  ! --- GET RIPARIAN ET FROM ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmRiparianETs(iModelID,iNNodes,rConvFactor,rFlows,iStat) BIND(C,NAME='IW_Model_GetStrmRiparianETs')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmRiparianETs
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNNodes
    REAL(C_DOUBLE),INTENT(IN)  :: rConvFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rFlows(iNNodes)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetStrmRiparianETs(rFlows,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    
    !Unit conversion
    rFlows = rFlows * rConvFactor
    
  END SUBROUTINE IW_Model_GetStrmRiparianETs
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM SURFACE EVAPORATION AT ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmEvap(iModelID,iNNodes,rConvFactor,rEvap,iStat) BIND(C,NAME='IW_Model_GetStrmEvap')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmEvap
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNNodes
    REAL(C_DOUBLE),INTENT(IN)  :: rConvFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rEvap(iNNodes)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetStrmEvap(rEvap,iStat)
    IF (iStat .EQ. -1) THEN
        rEvap = 0.0
        RETURN
    END IF
    
    !Unit conversion
    rEvap = rEvap * rConvFactor
    
  END SUBROUTINE IW_Model_GetStrmEvap
  
  
  ! -------------------------------------------------------------
  ! --- GET GAIN FROM GROUNDWATER AT ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmGainFromGW(iModelID,iNNodes,rConvFactor,rFlows,iStat) BIND(C,NAME='IW_Model_GetStrmGainFromGW')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmGainFromGW
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNNodes
    REAL(C_DOUBLE),INTENT(IN)  :: rConvFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rFlows(iNNodes)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetStrmGainFromGW(rFlows,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    
    !Unit conversion
    rFlows = rFlows * rConvFactor
    
  END SUBROUTINE IW_Model_GetStrmGainFromGW
  
  
  ! -------------------------------------------------------------
  ! --- GET INFLOWS FROM LAKES AT ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmGainFromLakes(iModelID,iNNodes,rConvFactor,rFlows,iStat) BIND(C,NAME='IW_Model_GetStrmGainFromLakes')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmGainFromLakes
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNNodes
    REAL(C_DOUBLE),INTENT(IN)  :: rConvFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rFlows(iNNodes)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetStrmGainFromLakes(rFlows,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    
    !Unit conversion
    rFlows = rFlows * rConvFactor

  END SUBROUTINE IW_Model_GetStrmGainFromLakes
  
  
  ! -------------------------------------------------------------
  ! --- GET WATER SUPPLY ADJUSTMENT (WSA) AT ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmWSAs(iModelID,iNNodes,rConvFactor,rWSAs,iStat) BIND(C,NAME='IW_Model_GetStrmWSAs')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmWSAs
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNNodes
    REAL(C_DOUBLE),INTENT(IN)  :: rConvFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rWSAs(iNNodes)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetStrmWSAs(rWSAs,iStat)
    IF (iStat .EQ. -1) THEN
        rWSAs = 0.0
        RETURN
    END IF
    
    !Unit conversion
    rWSAs = rWSAs * rConvFactor
    
  END SUBROUTINE IW_Model_GetStrmWSAs
  
  
  ! -------------------------------------------------------------
  ! --- GET NET BYPASS INFLOWS AT ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmNetBypassInflows(iModelID,iNNodes,rConvFactor,rFlows,iStat) BIND(C,NAME='IW_Model_GetStrmNetBypassInflows')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmNetBypassInflows
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNNodes
    REAL(C_DOUBLE),INTENT(IN)  :: rConvFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rFlows(iNNodes)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetStrmNetBypassInflows(rFlows,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    
    !Unit conversion
    rFlows = rFlows * rConvFactor

  END SUBROUTINE IW_Model_GetStrmNetBypassInflows
  
  
  ! -------------------------------------------------------------
  ! --- GET BYPASS INFLOWS (DIFFERENT THAN NET INFLOWS) AT ALL STREAM NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmBypassInflows(iModelID,iNNodes,rConvFactor,rFlows,iStat) BIND(C,NAME='IW_Model_GetStrmBypassInflows')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmBypassInflows
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNNodes
    REAL(C_DOUBLE),INTENT(IN)  :: rConvFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rFlows(iNNodes)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetStrmBypassInflows(rFlows,iStat)
    IF (iStat .EQ. -1) THEN
        rFlows = 0.0
        RETURN
    END IF
    
    !Unit conversion
    rFlows = rFlows * rConvFactor

  END SUBROUTINE IW_Model_GetStrmBypassInflows
  
  
  ! -------------------------------------------------------------
  ! --- GET REQUIRED DIVERSIONS AT SOME DIVERSIONS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmRequiredDiversions_AtSomeDiversions(iModelID,iNDivs,iDivs,rConvFactor,rDivs,iStat) BIND(C,NAME='IW_Model_GetStrmRequiredDiversions_AtSomeDiversions')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmRequiredDiversions_AtSomeDiversions
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNDivs,iDivs(iNDivs)
    REAL(C_DOUBLE),INTENT(IN)  :: rConvFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rDivs(iNDivs)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetStrmRequiredDiversions_AtSomeDiversions(iDivs,rDivs,iStat)
    IF (iStat .EQ. -1) THEN
        rDivs = 0.0
        RETURN
    END IF
    
    !Convert diversions
    rDivs = rDivs * rConvFactor

  END SUBROUTINE IW_Model_GetStrmRequiredDiversions_AtSomeDiversions
  
  
  ! -------------------------------------------------------------
  ! --- GET ACTUAL DIVERSIONS AT SOME DIVERSIONS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmActualDiversions_AtSomeDiversions(iModelID,iNDivs,iDivs,rConvFactor,rDivs,iStat) BIND(C,NAME='IW_Model_GetStrmActualDiversions_AtSomeDiversions')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmActualDiversions_AtSomeDiversions
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNDivs,iDivs(iNDivs)
    REAL(C_DOUBLE),INTENT(IN)  :: rConvFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rDivs(iNDivs)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetStrmActualDiversions_AtSomeDiversions(iDivs,rDivs,iStat)
    IF (iStat .EQ. -1) THEN
        rDivs = 0.0
        RETURN
    END IF
    
    !Convert diversions
    rDivs = rDivs * rConvFactor

  END SUBROUTINE IW_Model_GetStrmActualDiversions_AtSomeDiversions
  
  
  ! -------------------------------------------------------------
  ! --- GET STREAM NODE INDICES FOR A GIVEN SET OF DIVERSION INDICES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmDiversionsExportNodes(iModelID,iNDivs,iDivList,iStrmNodeList,iStat) BIND(C,NAME='IW_Model_GetStrmDiversionsExportNodes')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmDiversionsExportNodes
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNDivs,iDivList(iNDivs)
    INTEGER(C_INT),INTENT(OUT) :: iStrmNodeList(iNDivs),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetStrmDiversionsExportNodes(iDivList,iStrmNodeList)
    
  END SUBROUTINE IW_Model_GetStrmDiversionsExportNodes


  ! -------------------------------------------------------------
  ! --- GET NUMBER OF ELEMENTS SERVED BY A DIVERSION
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmDiversionNElems(iModelID,iDiv,iNElems,iStat) BIND(C,NAME='IW_Model_GetStrmDiversionNElems')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmDiversionNElems
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iDiv
    INTEGER(C_INT),INTENT(OUT) :: iNElems,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat   = 0
    iNElems = pMdl%GetStrmDiversionNElems(iDiv)
    
  END SUBROUTINE IW_Model_GetStrmDiversionNElems


  ! -------------------------------------------------------------
  ! --- GET INDICES OF ELEMENTS SERVED BY A DIVERSION
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmDiversionElems(iModelID,iDiv,iNElems,iElems,iStat) BIND(C,NAME='IW_Model_GetStrmDiversionElems')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmDiversionElems
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iDiv,iNElems
    INTEGER(C_INT),INTENT(OUT) :: iElems(iNElems),iStat
    
    !Local variables
    INTEGER,ALLOCATABLE :: iELems_Local(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetStrmDiversionElems(iDiv,iElems_Local)
    iElems = iElems_Local
    
  END SUBROUTINE IW_Model_GetStrmDiversionElems


  ! -------------------------------------------------------------
  ! --- GET NUMBER OF DIVERSIONS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNDiversions(iModelID,iNDiversions,iStat) BIND(C,NAME='IW_Model_GetNDiversions')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNDiversions
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: iNDiversions,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iNDiversions = pMdl%GetNDiversions()
    iStat        = 0
        
  END SUBROUTINE IW_Model_GetNDiversions

  
  ! -------------------------------------------------------------
  ! --- GET DIVERSION IDS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetDiversionIDs(iModelID,iNDiversions,iDiversionIDs,iStat) BIND(C,NAME='IW_Model_GetDiversionIDs')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetDiversionIDs
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNDiversions
    INTEGER(C_INT),INTENT(OUT) :: iDiversionIDs(iNDiversions),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetDiversionIDs(iDiversionIDs)
        
  END SUBROUTINE IW_Model_GetDiversionIDs

  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF ELEMENTS IN THE RECHARGE ZONE FOR A DIVERSION GIVEN BY INDEX
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmDiversionNRechargeZoneElems(iModelID,iDiv,iNElems,iStat) BIND(C,NAME='IW_Model_GetStrmDiversionNRechargeZoneElems')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmDiversionNRechargeZoneElems
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iDiv
    INTEGER(C_INT),INTENT(OUT) :: iNElems,iStat
    
    !Local variables
    INTEGER,ALLOCATABLE :: iElems_Local(:)
    REAL(8),ALLOCATABLE :: rFracs_Local(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetStrmDiversionRechargeZone(iDiv,iElems_Local,rFracs_Local,iStat)
    iNElems = SIZE(iElems_Local)
    
  END SUBROUTINE IW_Model_GetStrmDiversionNRechargeZoneElems


  ! -------------------------------------------------------------
  ! --- GET RECHARGE ZONE ELEMENTS FOR A DIVERSION GIVEN BY INDEX
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetStrmDiversionRechargeZoneElems(iModelID,iDiv,iNElems,iElems,rFracs,iStat) BIND(C,NAME='IW_Model_GetStrmDiversionRechargeZoneElems')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetStrmDiversionRechargeZoneElems
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iDiv,iNElems
    REAL(C_DOUBLE),INTENT(OUT) :: rFracs(iNElems)
    INTEGER(C_INT),INTENT(OUT) :: iElems(iNElems),iStat
    
    !Local variables
    INTEGER,ALLOCATABLE :: iElems_Local(:)
    REAL(8),ALLOCATABLE :: rFracs_Local(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetStrmDiversionRechargeZone(iDiv,iElems_Local,rFracs_Local,iStat)
    iElems = iElems_Local
    rFracs = rFracs_Local
    
  END SUBROUTINE IW_Model_GetStrmDiversionRechargeZoneElems


  ! -------------------------------------------------------------
  ! --- GET NUMBER OF BYPASSES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNBypasses(iModelID,iNBypasses,iStat) BIND(C,NAME='IW_Model_GetNBypasses')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNBypasses
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: iNBypasses,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetNBypasses(iNBypasses,iStat)
        
  END SUBROUTINE IW_Model_GetNBypasses

  
  ! -------------------------------------------------------------
  ! --- GET BYPASS IDS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetBypassIDs(iModelID,iNBypasses,iBypassIDs,iStat) BIND(C,NAME='IW_Model_GetBypassIDs')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetBypassIDs
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNBypasses
    INTEGER(C_INT),INTENT(OUT) :: iBypassIDs(iNBypasses),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetBypassIDs(iBypassIDs)
        
  END SUBROUTINE IW_Model_GetBypassIDs

  
  ! -------------------------------------------------------------
  ! --- GET STREAM NODE INDICES FOR A GIVEN SET OF BYPASS INDICES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetBypassExportNodes(iModelID,iNBypass,iBypassList,iStrmNodeList,iStat) BIND(C,NAME='IW_Model_GetBypassExportNodes')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetBypassExportNodes
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNBypass,iBypassList(iNBypass)
    INTEGER(C_INT),INTENT(OUT) :: iStrmNodeList(iNBypass),iStat
    
    !Local variables
    INTEGER :: indx,iDummy
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    DO indx=1,iNBypass
        CALL pMdl%GetBypassDiversionOriginDestData(.TRUE.,iBypassList(indx),iStrmNodeList(indx),iDummy,iDummy)
    END DO
    
  END SUBROUTINE IW_Model_GetBypassExportNodes


  ! -------------------------------------------------------------
  ! --- GET EXPORT STREAM NODE INDICES, DESTINATION TYPES AND INDICIES FOR A GIVEN SET OF BYPASS INDICES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetBypassExportDestinationData(iModelID,iNBypass,iBypassList,iExpStrmNodeList,iDestTypeList,iDestList,iStat) BIND(C,NAME='IW_Model_GetBypassExportDestinationData')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetBypassExportDestinationData
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNBypass,iBypassList(iNBypass)
    INTEGER(C_INT),INTENT(OUT) :: iExpStrmNodeList(iNBypass),iDestTypeList(iNBypass),iDestList(iNBypass),iStat
    
    !Local variables
    INTEGER :: indx
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    DO indx=1,iNBypass
        CALL pMdl%GetBypassDiversionOriginDestData(.TRUE.,iBypassList(indx),iExpStrmNodeList(indx),iDestTypeList(indx),iDestList(indx))
    END DO
    
  END SUBROUTINE IW_Model_GetBypassExportDestinationData


  ! -------------------------------------------------------------
  ! --- GET BYPASS OUTFLOWS AT ALL BYPASSES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetBypassOutflows(iModelID,iNBypass,rConvFactor,rOutflows,iStat) BIND(C,NAME='IW_Model_GetBypassOutflows')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetBypassOutflows
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNBypass
    REAL(C_DOUBLE),INTENT(IN)  :: rConvFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rOutflows(iNBypass)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetBypassOutflows(rOutflows)
    rOutflows = rConvFactor * rOutflows
    
  END SUBROUTINE IW_Model_GetBypassOutflows

  
  ! -------------------------------------------------------------
  ! --- GET RECOVERABLE LOSS FACTOR FOR A GIVEN BYPASS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetBypassRecoverableLossFactor(iModelID,iBypass,rFactor,iStat) BIND(C,NAME='IW_Model_GetBypassRecoverableLossFactor')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetBypassRecoverableLossFactor
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iBypass
    REAL(C_DOUBLE),INTENT(OUT) :: rFactor
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat   = 0
    rFactor = pMdl%GetBypassRecoverableLossFactor(iBypass)
    
  END SUBROUTINE IW_Model_GetBypassRecoverableLossFactor

  
  ! -------------------------------------------------------------
  ! --- GET NON-RECOVERABLE LOSS FACTOR FOR A GIVEN BYPASS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetBypassNonRecoverableLossFactor(iModelID,iBypass,rFactor,iStat) BIND(C,NAME='IW_Model_GetBypassNonRecoverableLossFactor')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetBypassNonRecoverableLossFactor
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iBypass
    REAL(C_DOUBLE),INTENT(OUT) :: rFactor
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat   = 0
    rFactor = pMdl%GetBypassNonRecoverableLossFactor(iBypass)
    
  END SUBROUTINE IW_Model_GetBypassNonRecoverableLossFactor

  
  ! -------------------------------------------------------------
  ! --- GET FLAG TO CHECK IF A SUPPLY IS SERVING AG, URBAN OR BOTH
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetSupplyPurpose(iModelID,iSupplyType,iNSupplies,iSupplies,iAgOrUrban,iStat) BIND(C,NAME='IW_Model_GetSupplyPurpose')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetSupplyPurpose
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iSupplyType,iNSupplies,iSupplies(iNSupplies)
    INTEGER(C_INT),INTENT(OUT) :: iAgOrUrban(iNSupplies),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetSupplyPurpose(iSupplyType,iSupplies,iAgOrUrban,iStat)
    
  END SUBROUTINE IW_Model_GetSupplyPurpose
  
    
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF LAKES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNLakes(iModelID,NLakes,iStat) BIND(C,NAME='IW_Model_GetNLakes')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNLakes
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: NLakes,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat  = 0
    NLakes = pMdl%GetNLakes()
    
  END SUBROUTINE IW_Model_GetNLakes
  
  
  ! -------------------------------------------------------------
  ! --- GET LAKE IDS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetLakeIDs(iModelID,NLakes,IDs,iStat) BIND(C,NAME='IW_Model_GetLakeIDs')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetLakeIDs
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NLakes
    INTEGER(C_INT),INTENT(OUT) :: IDs(NLakes),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat  = 0
    CALL pMdl%GetLakeIDs(IDs)
    
  END SUBROUTINE IW_Model_GetLakeIDs
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF ELEMENTS IN A LAKE
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNElementsInLake(iModelID,iLake,NElements,iStat) BIND(C,NAME='IW_Model_GetNElementsInLake')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNElementsInLake
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iLake
    INTEGER(C_INT),INTENT(OUT) :: NElements,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat     = 0
    NElements = pMdl%GetNElementsInLake(iLake)
    
  END SUBROUTINE IW_Model_GetNElementsInLake
  
  
  ! -------------------------------------------------------------
  ! --- GET ELEMENTS IN A LAKE
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetElementsInLake(iModelID,iLake,NElems,Elems,iStat) BIND(C,NAME='IW_Model_GetElementsInLake')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetElementsInLake
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iLake,NElems
    INTEGER(C_INT),INTENT(OUT) :: Elems(NElems),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetElementsInLake(iLake,NElems,Elems)
    
  END SUBROUTINE IW_Model_GetElementsInLake

  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF TILE DRAIN NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNTileDrainNodes(iModelID,NTDNodes,iStat) BIND(C,NAME='IW_Model_GetNTileDrainNodes')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNTileDrainNodes
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: NTDNodes,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat    = 0
    NTDNodes = pMdl%GetNTileDrainNodes()
    
  END SUBROUTINE IW_Model_GetNTileDrainNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET TILE DRAIN IDS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetTileDrainIDs(iModelID,NTDNodes,IDs,iStat) BIND(C,NAME='IW_Model_GetTileDrainIDs')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetTileDrainIDs
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NTDNodes
    INTEGER(C_INT),INTENT(OUT) :: IDs(NTDNodes),iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetTileDrainIDs(IDs,iStat)
    
  END SUBROUTINE IW_Model_GetTileDrainIDs
  
  
  ! -------------------------------------------------------------
  ! --- GET GROUNDWATER NODES CORRESPONDING TO TILE DRAIN NODES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetTileDrainNodes(iModelID,iDim,TDNodes,iStat) BIND(C,NAME='IW_Model_GetTileDrainNodes')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetTileDrainNodes
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iDim
    INTEGER(C_INT),INTENT(OUT) :: TDNodes(iDim),iStat
    
    !Local variables
    INTEGER             :: ErrorCode
    INTEGER,ALLOCATABLE :: iLocalTDNodes(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetTileDrainNodes(iLocalTDNodes,iStat)
    TDNodes = iLocalTDNodes
    
    DEALLOCATE (iLocalTDNodes , STAT=ErrorCode)
    
  END SUBROUTINE IW_Model_GetTileDrainNodes
  
  
  ! -------------------------------------------------------------
  ! --- GET LAND USE AREAS OF A SPECIFIC LAND USE FOR ALL ELEMENTS FOR A GIVEN PERIOD 
  ! --- Note: This method is intended to be called outside of a Simulation run
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetLandUseAreasForTimePeriod(iModelID,iLenDate,cBeginDate,cEndDate,iLUType,iLU,iNElements,iNTimes,rFactArea,rLUAreas,iStat) BIND(C,NAME='IW_Model_GetLandUseAreasForTimePeriod')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetLandUseAreasForTimePeriod
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)         :: iLenDate,iLUType,iLU,iNElements,iNTimes
    CHARACTER(KIND=C_CHAR),INTENT(IN) :: cBeginDate(iLenDate),cEndDate(iLenDate)
    REAL(C_DOUBLE),INTENT(IN)         :: rFactArea
    REAL(C_DOUBLE),INTENT(OUT)        :: rLUAreas(iNElements,iNTimes)  !For each (element,time)
    INTEGER(C_INT),INTENT(OUT)        :: iStat
    
    !Local variables
    CHARACTER(LEN=iLenDate) :: cBeginDate_F,cEndDate_F
    REAL(8),ALLOCATABLE     :: rLUAreasWork(:,:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Convert C strings to Fortran strings
    CALL String_Copy_C_F(cBeginDate,cBeginDate_F)
    CALL String_Copy_C_F(cEndDate,cEndDate_F)

    CALL pMdl%GetLandUseAreasForTimePeriod(cBeginDate_F,cEndDate_F,iLUType,iLU,rFactArea,rLUAreasWork,iStat)
    rLUAreas = rLUAreasWork
    
  END SUBROUTINE IW_Model_GetLandUseAreasForTimePeriod
  
  
  ! -------------------------------------------------------------
  ! --- GET AG PUMPING-WEIGHTED-AVERAGE DEPTH-TO-GW AT EACH SUBREGION
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetSubregionAgPumpingAverageDepthToGW(iModelID,NSubregions,AveDepthToGW,iStat) BIND(C,NAME='IW_Model_GetSubregionAgPumpingAverageDepthToGW')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetSubregionAgPumpingAverageDepthToGW
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: NSubregions
    REAL(C_DOUBLE),INTENT(OUT) :: AveDepthToGW(NSubregions)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetSubregionAgPumpingAverageDepthToGW(AveDepthToGW,iStat)
    
  END SUBROUTINE IW_Model_GetSubregionAgPumpingAverageDepthToGW
  
  
  ! -------------------------------------------------------------
  ! --- GET AG PUMPING-WEIGHTED-AVERAGE DEPTH-TO-GW AT ZONES DEFINED BY ELEMENT GROUPS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetZoneAgPumpingAverageDepthToGW(iModelID,iNElems,iElems,iElemZones,iNZones,rAveDepthToGW,iStat) BIND(C,NAME='IW_Model_GetZoneAgPumpingAverageDepthToGW')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetZoneAgPumpingAverageDepthToGW
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNElems,iNZones,iElems(iNElems),iElemZones(iNElems)
    REAL(C_DOUBLE),INTENT(OUT) :: rAveDepthToGW(iNZones)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetZoneAgPumpingAverageDepthToGW(iElems,iElemZones,rAveDepthToGW,iStat)
    
  END SUBROUTINE IW_Model_GetZoneAgPumpingAverageDepthToGW
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF SIMULATED AG CROPS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNAgCrops(iModelID,NAgCrops,iStat) BIND(C,NAME='IW_Model_GetNAgCrops')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNAgCrops
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: NAgCrops,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetNAgCrops(NAgCrops,iStat)
    
  END SUBROUTINE IW_Model_GetNAgCrops
  
  
  ! -------------------------------------------------------------
  ! --- GET AG SUPPLY REQUIREMENT AT SELECTED LOCATIONS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetSupplyRequirement_Ag(iModelID,iLocationTypeID,iNLocations,iLocationList,rFactor,rSupplyReq,iStat) BIND(C,NAME='IW_Model_GetSupplyRequirement_Ag')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetSupplyRequirement_Ag
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iLocationTypeID,iNLocations,iLocationList(iNLocations)
    REAL(C_DOUBLE),INTENT(IN)  :: rFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rSupplyReq(iNLocations)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetSupplyRequirement(iLocationTypeID,iLocationList,f_iLandUse_Ag,rFactor,rSupplyReq,iStat)
    
  END SUBROUTINE IW_Model_GetSupplyRequirement_Ag
  
  
  ! -------------------------------------------------------------
  ! --- GET URBAN SUPPLY REQUIREMENT AT SELECTED LOCATIONS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetSupplyRequirement_Urb(iModelID,iLocationTypeID,iNLocations,iLocationList,rFactor,rSupplyReq,iStat) BIND(C,NAME='IW_Model_GetSupplyRequirement_Urb')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetSupplyRequirement_Urb
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iLocationTypeID,iNLocations,iLocationList(iNLocations)
    REAL(C_DOUBLE),INTENT(IN)  :: rFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rSupplyReq(iNLocations)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetSupplyRequirement(iLocationTypeID,iLocationList,f_iLandUse_Urb,rFactor,rSupplyReq,iStat)
    
  END SUBROUTINE IW_Model_GetSupplyRequirement_Urb
 
  
  ! -------------------------------------------------------------
  ! --- GET AG SUPPLY SHORTAGE AT THE ORIGIN OF SELECTED SUPPLIES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetSupplyShortAtOrigin_Ag(iModelID,iSupplyTypeID,iNSupplies,iSupplyList,rFactor,rSupplyShort,iStat) BIND(C,NAME='IW_Model_GetSupplyShortAtOrigin_Ag')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetSupplyShortAtOrigin_Ag
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iSupplyTypeID,iNSupplies,iSupplyList(iNSupplies)
    REAL(C_DOUBLE),INTENT(IN)  :: rFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rSupplyShort(iNSupplies)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetSupplyShortAtOrigin_ForSomeSupplies(iSupplyTypeID,iSupplyList,f_iLandUse_Ag,rFactor,rSupplyShort,iStat)
    
  END SUBROUTINE IW_Model_GetSupplyShortAtOrigin_Ag
  
  
  ! -------------------------------------------------------------
  ! --- GET URBAN SUPPLY SHORATGE AT THEORIGIN OF SELECTED SUPPLIES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetSupplyShortAtOrigin_Urb(iModelID,iSupplyTypeID,iNSupplies,iSupplyList,rFactor,rSupplyShort,iStat) BIND(C,NAME='IW_Model_GetSupplyShortAtOrigin_Urb')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetSupplyShortAtOrigin_Urb
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iSupplyTypeID,iNSupplies,iSupplyList(iNSupplies)
    REAL(C_DOUBLE),INTENT(IN)  :: rFactor
    REAL(C_DOUBLE),INTENT(OUT) :: rSupplyShort(iNSupplies)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%GetSupplyShortAtOrigin_ForSomeSupplies(iSupplyTypeID,iSupplyList,f_iLandUse_Urb,rFactor,rSupplyShort,iStat)
    
  END SUBROUTINE IW_Model_GetSupplyShortAtOrigin_Urb
  
  
  ! -------------------------------------------------------------
  ! --- GET NUMBER OF LOCATIONS GIVEN LOCATION TYPE
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetNLocations(iModelID,iLocationType,iNLocations,iStat) BIND(C,NAME='IW_Model_GetNLocations')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetNLocations
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iLocationType
    INTEGER(C_INT),INTENT(OUT) :: iNLocations,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat       = 0
    iNLocations = pMdl%GetNLocations(iLocationType)
    
  END SUBROUTINE IW_Model_GetNLocations
  
  
  ! -------------------------------------------------------------
  ! --- GET LOCATION IDS GIVEN LOCATION TYPE
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_GetLocationIDs(iModelID,iLocationType,iNLocations,iLocationIDs,iStat) BIND(C,NAME='IW_Model_GetLocationIDs')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_GetLocationIDs
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iLocationType,iNLocations
    INTEGER(C_INT),INTENT(OUT) :: iLOcationIDs(iNLocations),iStat
    
    !Local variables
    INTEGER             :: ErrorCode
    INTEGER,ALLOCATABLE :: iIDs(:)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%GetLocationIDs(iLocationType,iIDs)
    
    !Make sure the IDs fit in the return argument (writing past it corrupts the caller's memory)
    IF (SIZE(iIDs) .NE. iNLocations) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Number of locations does not match the model!',f_iFatal,cModName)
        iStat = -1
        RETURN
    END IF
    iLocationIDs = iIDs
    
    DEALLOCATE (iIDs , STAT=ErrorCode)
    
  END SUBROUTINE IW_Model_GetLocationIDs
  
  ! -------------------------------------------------------------
  ! --- FINITE ELEMENT INTERPOLATION
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_FEInterpolate(iModelID,XP,YP,iElemIndex,NVertex,Nodes,Coeff,iStat) BIND(C,NAME='IW_Model_FEInterpolate')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_FEInterpolate
    INTEGER(C_INT),INTENT(IN)  :: iModelID
    REAL(C_DOUBLE),INTENT(IN)  :: XP,YP
    INTEGER(C_INT),INTENT(OUT) :: iElemIndex,NVertex,Nodes(4),iStat
    REAL(C_DOUBLE),INTENT(OUT) :: Coeff(4)

    !Local variables
    INTEGER                 :: iElem
    INTEGER,ALLOCATABLE     :: iNodesLocal(:)
    REAL(8),ALLOCATABLE     :: rCoeffLocal(:)
    TYPE(ModelType),POINTER :: pMdl

    !Initialize outputs
    iElemIndex = 0
    NVertex    = 0
    Nodes      = 0
    Coeff      = 0.0

    !Make sure we have an active model
    pMdl => GetModelByID(iModelID)
    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF

    iStat = 0

    !Find the element the point belongs to and the interpolation coefficients
    CALL pMdl%FEInterpolate(XP,YP,iElem,iNodesLocal,rCoeffLocal)
    iElemIndex = iElem

    !Return if point was not located within the grid
    IF (iElem .EQ. 0) RETURN

    !Copy nodes and interpolation coefficients
    NVertex          = SIZE(iNodesLocal)
    Nodes(1:NVertex) = iNodesLocal
    Coeff(1:NVertex) = rCoeffLocal

  END SUBROUTINE IW_Model_FEInterpolate
  
  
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
  ! --- SET MAXIMUM NUMBER OF SUPPLY ADJUSTMENT ITERATIONS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_SetSupplyAdjustmentMaxIters(iModelID,iMaxIters,iStat) BIND(C,NAME='IW_Model_SetSupplyAdjustmentMaxIters')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_SetSupplyAdjustmentMaxIters
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iMaxIters
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%SetSupplyAdjustmentMaxIters(iMaxIters,iStat)
  
  END SUBROUTINE IW_Model_SetSupplyAdjustmentMaxIters
  
  
  ! -------------------------------------------------------------
  ! --- SET SUPPLY ADJUSTMENT TOLERANCE
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_SetSupplyAdjustmentTolerance(iModelID,rToler,iStat) BIND(C,NAME='IW_Model_SetSupplyAdjustmentTolerance')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_SetSupplyAdjustmentTolerance
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    REAL(C_DOUBLE),INTENT(IN)  :: rToler
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%SetSupplyAdjustmentTolerance(rToler,iStat)
  
  END SUBROUTINE IW_Model_SetSupplyAdjustmentTolerance
  
  
  
  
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
  ! --- DELETE MODEL INQUIRY DATA FILE
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_DeleteInquiryDataFile(iLenSimFileName,cSimFileName,iStat) BIND(C,NAME='IW_Model_DeleteInquiryDataFile')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_DeleteInquiryDataFile
    INTEGER(C_INT),INTENT(IN)         :: iLenSimFileName
    CHARACTER(KIND=C_CHAR),INTENT(IN) :: cSimFileName(iLenSimFileName)
    INTEGER(C_INT),INTENT(OUT)        :: iStat

    !Local variables
    CHARACTER(LEN=iLenSimFileName) :: cSimFileName_F
    CHARACTER(:),ALLOCATABLE       :: cSimWorkingDirectory

    !This is a static utility — no live model instance required.
    !The module-level DeleteModelInquiryDataFile is imported from
    !Package_Model and used directly so callers can clean up stale
    !inquiry-data files before instantiating any model.
    iStat = 0

    !C strings to Fortran strings
    CALL String_Copy_C_F(cSimFileName,cSimFileName_F)

    !Working directory
    CALL GetFileDirectory(cSimFileName_F,cSIMWorkingDirectory)

    !Delete file location in the working directory
    CALL DeleteModelInquiryDataFile(cSIMWorkingDirectory)

  END SUBROUTINE IW_Model_DeleteInquiryDataFile

  
  ! -------------------------------------------------------------
  ! --- SIMULATE MODEL FOR THE ENTIRE PERIOD
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_SimulateAll(iModelID,iStat) BIND(C,NAME='IW_Model_SimulateAll')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_SimulateAll
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: iStat
  
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%Simulate(0,iStat)
                                             
  END SUBROUTINE IW_Model_SimulateAll
  
    
  ! -------------------------------------------------------------
  ! --- SIMULATE FLOW MODEL FOR A SINGLE TIME STEP
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_SimulateForOneTimeStep(iModelID,iStat) BIND(C,NAME='IW_Model_SimulateForOneTimeStep')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_SimulateForOneTimeStep
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: iStat

    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%Simulate(iStat)
                                             
  END SUBROUTINE IW_Model_SimulateForOneTimeStep
  
    
  ! -------------------------------------------------------------
  ! --- SIMULATE TRANSPORT MODEL FOR A SINGLE TIME STEP
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_SimulateTransportForOneTimeStep(iModelID,iStat) BIND(C,NAME='IW_Model_SimulateTransportForOneTimeStep')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_SimulateTransportForOneTimeStep
    INTEGER(C_INT),INTENT(IN)  :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: iStat

    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF

    CALL pMdl%SimulateTransportOneTimeStep(iStat)

  END SUBROUTINE IW_Model_SimulateTransportForOneTimeStep
  
    
  ! -------------------------------------------------------------
  ! --- SIMULATE MODEL FOR AN INTERVAL
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_SimulateForAnInterval(iModelID,iLen,cInterval,iStat) BIND(C,NAME='IW_Model_SimulateForAnInterval')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_SimulateForAnInterval
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)         :: iLen
    CHARACTER(KIND=C_CHAR),INTENT(IN) :: cInterval(iLen)
    INTEGER(C_INT),INTENT(OUT)        :: iStat
  
    !Local variables
    CHARACTER :: cInterval_F*(iLen)
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL String_Copy_C_F(cInterval,cInterval_F)

    CALL pMdl%Simulate(cInterval_F,iStat)
                                             
  END SUBROUTINE IW_Model_SimulateForAnInterval
  
    
  ! -------------------------------------------------------------
  ! --- ADVANCE SIMULATION TIME STEP
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_AdvanceTime(iModelID,iStat) BIND(C,NAME='IW_Model_AdvanceTime')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_AdvanceTime
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: iStat
  
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%AdvanceTime()
                                             
  END SUBROUTINE IW_Model_AdvanceTime
  

  ! -------------------------------------------------------------
  ! --- READ TIME SERIES DATA
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_ReadTSData(iModelID,iStat) BIND(C,NAME='IW_Model_ReadTSData')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_ReadTSData
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%ReadTSData(iStat)
                                             
  END SUBROUTINE IW_Model_ReadTSData


  ! -------------------------------------------------------------
  ! --- READ TIME SERIES DATA BUT OVERWRITE SOME BY USER DEFINED VALUES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_ReadTSData_Overwrite(iModelID,iNLandUse,iNSubregions,rRegionLUAreas,iNDiversions,iDiversions,rDiversions,iNStrmInflows,iStrmInflows,rStrmInflows,iNBypasses,iBypasses,rBypasses,iStat) BIND(C,NAME='IW_Model_ReadTSData_Overwrite')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_ReadTSData_Overwrite
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iNLandUse,iNSubregions,iNDiversions,iNStrmInflows,iNBypasses
    INTEGER(C_INT),INTENT(IN)  :: iDiversions(iNDiversions),iStrmInflows(iNStrmInflows),iBypasses(iNBypasses)
    REAL(C_DOUBLE),INTENT(IN)  :: rRegionLUAreas(iNSubregions,iNLandUse),rDiversions(iNDiversions),rStrmInflows(iNStrmInflows),rBypasses(iNBypasses)
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%ReadTSData(iStat,rRegionLUAreas,iDiversions,rDiversions,iStrmInflows,rStrmInflows,iBypasses,rBypasses)
                                             
  END SUBROUTINE IW_Model_ReadTSData_Overwrite


  ! -------------------------------------------------------------
  ! --- PRINT SIMULATION RESULTS
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_PrintResults(iModelID,iStat) BIND(C,NAME='IW_Model_PrintResults')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_PrintResults
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%PrintResults(iStat)
                                             
  END SUBROUTINE IW_Model_PrintResults
  
  
  ! -------------------------------------------------------------
  ! --- ADVANCE STATE OF THE MODEL IN TIME
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_AdvanceState(iModelID,iStat) BIND(C,NAME='IW_Model_AdvanceState')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_AdvanceState
    INTEGER(C_INT),INTENT(IN)  :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: iStat

    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    CALL pMdl%AdvanceState()
                                             
  END SUBROUTINE IW_Model_AdvanceState
  
  
  ! -------------------------------------------------------------
  ! --- IS IT END OF SIMULATION?
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_IsEndOfSimulation(iModelID,iEndOfSimulation,iStat) BIND(C,NAME='IW_Model_IsEndOfSimulation')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_IsEndOfSimulation
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: iEndOfSimulation,iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    IF (pMdl%IsEndOfSimulation()) THEN
        iEndOfSImulation = 1
    ELSE
        iEndOfSimulation = 0
    END IF
    
  END SUBROUTINE IW_Model_IsEndOfSimulation
  
  
  ! -------------------------------------------------------------
  ! --- IS MODEL INSTANTIATED?
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_IsModelInstantiated(iModelIndex,iInstantiated,iStat) BIND(C,NAME='IW_Model_IsModelInstantiated')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_IsModelInstantiated
    INTEGER(C_INT),INTENT(IN)  :: iModelIndex
    INTEGER(C_INT),INTENT(OUT) :: iInstantiated,iStat
    
    iStat = 0

    IF (iModelIndex .GE. 1 .AND. iModelIndex .LE. MAX_MODEL_SLOTS) THEN
        IF (ASSOCIATED(ModelSlots(iModelIndex)%ptr)) THEN
            iInstantiated = 1
        ELSE
            iInstantiated = 0
        END IF
    ELSE
        iInstantiated = 0
    END IF

  END SUBROUTINE IW_Model_IsModelInstantiated
  
  
  ! -------------------------------------------------------------
  ! --- TURN SUPPLY ADJUSTMENTS ON/OFF
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_TurnSupplyAdjustOnOff(iModelID,iDivAdjustOn,iPumpAdjustOn,iStat) BIND(C,NAME='IW_Model_TurnSupplyAdjustOnOff')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_TurnSupplyAdjustOnOff
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)  :: iDivAdjustOn,iPumpAdjustOn
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Local variables
    LOGICAL :: lDivAdjustOn,lPumpAdjustOn
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    iStat = 0
    IF (iDivAdjustOn .EQ. 0) THEN
        lDivAdjustOn = .FALSE.
    ELSE
        lDivAdjustOn = .TRUE.
    END IF
    
    IF (iPumpAdjustOn .EQ. 0) THEN
        lPumpAdjustOn = .FALSE.
    ELSE
        lPumpAdjustOn = .TRUE.
    END IF
    
    CALL pMdl%TurnSupplyAdjustOnOff(lDivAdjustOn,lPumpAdjustOn,iStat)
    
  END SUBROUTINE IW_Model_TurnSupplyAdjustOnOff
  
  
  ! -------------------------------------------------------------
  ! --- RESTORE PUMPING TO READ VALUES
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_RestorePumpingToReadValues(iModelID,iStat) BIND(C,NAME='IW_Model_RestorePumpingToReadValues')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_RestorePumpingToReadValues
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(OUT) :: iStat
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    CALL pMdl%RestorePumpingToReadValues(iStat)
    
  END SUBROUTINE IW_Model_RestorePumpingToReadValues
  
  
  ! -------------------------------------------------------------
  ! --- COMPUTE FUTURE WATER DEMANDS UNTIL A SPECIFIED TIME
  ! --- NOTE: This must be called after IW_ReadTSData or 
  ! ---       IW_ReadTSData_Overwrite procedures
  ! ---       for consistent operation because the TS files  
  ! ---       are rewound back to where they were after  
  ! ---       ReadTSData method was called. 
  ! -------------------------------------------------------------
  SUBROUTINE IW_Model_ComputeFutureWaterDemands(iModelID,iLenDate,cEndComputeDate,iStat) BIND(C,NAME='IW_Model_ComputeFutureWaterDemands')
    !DEC$ ATTRIBUTES STDCALL, DLLEXPORT :: IW_Model_ComputeFutureWaterDemands
    INTEGER(C_INT),INTENT(IN)         :: iModelID
    INTEGER(C_INT),INTENT(IN)         :: iLenDate
    CHARACTER(KIND=C_CHAR),INTENT(IN) :: cEndComputeDate(iLenDate)
    INTEGER(C_INT),INTENT(OUT)        :: iStat
    
    !Local variables
    CHARACTER(LEN=iLenDate) :: cEndComputeDate_F
    
    !Make sure we have an active model
    TYPE(ModelType),POINTER :: pMdl
    pMdl => GetModelByID(iModelID)

    IF (.NOT. ASSOCIATED(pMdl)) THEN
        CALL DefaultLogger%SetLastMessage_ThreadSafe('Model ID does not reference an active model!',f_iWarn,cModName)
        iStat = -1
        RETURN
    END IF
    
    !Convert C string to F string
    CALL String_Copy_C_F(cEndComputeDate,cEndComputeDate_F)
    
    !Compute
    CALL pMdl%ComputeFutureWaterDemands(cEndComputeDate_F,iStat)
    
  END SUBROUTINE IW_Model_ComputeFutureWaterDemands


  ! -------------------------------------------------------------
  ! --- PACK A CHARACTER ARRAY INTO A SINGLE CHARACTER VARIABLES
  ! -------------------------------------------------------------
  SUBROUTINE StringArray_To_StringScalar(cArray,cScalar,iLocArray)
    CHARACTER(LEN=*),INTENT(IN)  :: cArray(:)
    CHARACTER(LEN=*),INTENT(OUT) :: cScalar
    INTEGER,INTENT(OUT)          :: iLocArray(:)

    !Local variables
    INTEGER :: indx,iPos,iLen

    !Single-pass O(n) direct substring assignment (replaces O(n^2) concatenation);
    !never past the caller's arrays (callers check that the strings fit first)
    cScalar = ''
    iPos = 1
    DO indx=1,MIN(SIZE(cArray),SIZE(iLocArray))
        iLocArray(indx) = iPos
        iLen = MIN(LEN_TRIM(cArray(indx)) , LEN(cScalar)-iPos+1)
        IF (iLen .GT. 0) THEN
            cScalar(iPos:iPos+iLen-1) = cArray(indx)(1:iLen)
            iPos = iPos + iLen
        END IF
    END DO

  END SUBROUTINE StringArray_To_StringScalar
  
END MODULE