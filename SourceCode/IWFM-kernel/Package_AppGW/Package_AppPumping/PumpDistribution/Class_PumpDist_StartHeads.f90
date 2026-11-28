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
!
! Split pumping with the heads at the start of the time step, also after a
! supply adjustment, so a run with supply adjustment and a run with its
! adjusted pumping as fixed data split pumping the same way.
!***********************************************************************
MODULE Class_PumpDist_StartHeads
  USE Class_BasePumpDist      , ONLY: BasePumpDistType       , &
                                      f_iPumpDist_StepStart
  IMPLICIT NONE

  PRIVATE
  PUBLIC :: PumpDist_StartHeads_Type

  TYPE,EXTENDS(BasePumpDistType) :: PumpDist_StartHeads_Type
      REAL(8),ALLOCATABLE :: rStartHeads(:,:)            !Heads of the split at the start of the time step
  CONTAINS
      PROCEDURE,PASS :: SelectHeads
  END TYPE PumpDist_StartHeads_Type


CONTAINS


  ! -------------------------------------------------------------
  ! --- HEADS TO SPLIT PUMPING WITH AT AN EVENT
  ! -------------------------------------------------------------
  SUBROUTINE SelectHeads(PumpDist,iEvent,rHeadGW,rHeads,iFlag)
    CLASS(PumpDist_StartHeads_Type) :: PumpDist
    INTEGER,INTENT(IN)              :: iEvent
    REAL(8),INTENT(IN)              :: rHeadGW(:,:)
    REAL(8),INTENT(OUT)             :: rHeads(:,:)
    INTEGER,INTENT(OUT)             :: iFlag

    iFlag = 0
    IF (iEvent.EQ.f_iPumpDist_StepStart  .OR.  .NOT.ALLOCATED(PumpDist%rStartHeads)) THEN
        !Allocate explicitly: the code is compiled without reallocation on assignment
        IF (.NOT. ALLOCATED(PumpDist%rStartHeads)) ALLOCATE (PumpDist%rStartHeads(SIZE(rHeadGW,DIM=1),SIZE(rHeadGW,DIM=2)))
        PumpDist%rStartHeads = rHeadGW
        rHeads               = rHeadGW
    ELSE
        rHeads = PumpDist%rStartHeads
    END IF

  END SUBROUTINE SelectHeads

END MODULE Class_PumpDist_StartHeads
