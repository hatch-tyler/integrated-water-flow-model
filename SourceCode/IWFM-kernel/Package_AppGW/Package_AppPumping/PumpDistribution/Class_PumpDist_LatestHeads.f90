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
! Split pumping with the heads of the latest solution (as IWFM always has):
! the start-of-step heads at the start of a time step, and after a supply
! adjustment the heads of the solution before it.
!***********************************************************************
MODULE Class_PumpDist_LatestHeads
  USE Class_BasePumpDist      , ONLY: BasePumpDistType       , &
                                      f_iPumpDist_StepStart
  IMPLICIT NONE

  PRIVATE
  PUBLIC :: PumpDist_LatestHeads_Type

  TYPE,EXTENDS(BasePumpDistType) :: PumpDist_LatestHeads_Type
  CONTAINS
      PROCEDURE,PASS :: SelectHeads
  END TYPE PumpDist_LatestHeads_Type


CONTAINS


  ! -------------------------------------------------------------
  ! --- HEADS TO SPLIT PUMPING WITH AT AN EVENT
  ! -------------------------------------------------------------
  SUBROUTINE SelectHeads(PumpDist,iEvent,rHeadGW,rHeads,iFlag)
    CLASS(PumpDist_LatestHeads_Type) :: PumpDist
    INTEGER,INTENT(IN)               :: iEvent
    REAL(8),INTENT(IN)               :: rHeadGW(:,:)
    REAL(8),INTENT(OUT)              :: rHeads(:,:)
    INTEGER,INTENT(OUT)              :: iFlag

    rHeads = rHeadGW
    IF (iEvent .EQ. f_iPumpDist_StepStart) THEN
        iFlag = 0
    ELSE
        iFlag = 1
    END IF

  END SUBROUTINE SelectHeads

END MODULE Class_PumpDist_LatestHeads
