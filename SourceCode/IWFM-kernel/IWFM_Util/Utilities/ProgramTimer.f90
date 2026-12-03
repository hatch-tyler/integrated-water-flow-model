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
! This module uses DATE_AND_TIME function instead of CPU_TIME to compute the
! elapsed run time.  This is because CPU_TIME does not produce correct results
! when the executable is run in parallel.  DATE_AND_TIME seems to be more robust
! in sequential and parallel executions.
!
! Can Dogrul ; 1/22/08
!
! Refactored to type-based design (no module-level SAVE state).
! Backward-compatible wrapper procedures delegate to DefaultTimer.
!
!***********************************************************************
MODULE ProgramTimer
  IMPLICIT NONE

  PRIVATE

  ! -------------------------------------------------------------
  ! --- PROGRAM TIMER TYPE
  ! -------------------------------------------------------------
  TYPE :: ProgramTimerType
      LOGICAL                  :: lStopped         = .FALSE.
      LOGICAL                  :: lStarted         = .FALSE.
      INTEGER                  :: StartTimeValues(8) = 0
      INTEGER                  :: EndTimeValues(8)   = 0
  CONTAINS
      PROCEDURE,PASS :: Start          => Timer_Start
      PROCEDURE,PASS :: Stop           => Timer_Stop
      PROCEDURE,PASS :: GetRunTime     => Timer_GetRunTime
  END TYPE ProgramTimerType


  ! -------------------------------------------------------------
  ! --- DEFAULT INSTANCE (backward compatibility)
  ! This singleton exists because standalone executables
  ! (Simulation, Budget, etc.) call module-level wrapper
  ! subroutines (StartTimer, StopTimer, PrintRunTime) that
  ! delegate to DefaultTimer. Program-wide timing is inherently
  ! single-instance so this is safe for current use. Future:
  ! eliminate by making each executable own its timer instance.
  ! -------------------------------------------------------------
  TYPE(ProgramTimerType),SAVE,TARGET :: DefaultTimer


  ! -------------------------------------------------------------
  ! --- PUBLIC ENTITIES
  ! -------------------------------------------------------------
  ! New type-based API
  PUBLIC :: ProgramTimerType
  PUBLIC :: DefaultTimer

  ! Backward-compatible wrapper procedures (used internally by MessageLogger)
  PUBLIC :: StartTimer    , &
            StopTimer     , &
            GetRunTime    , &
            TimerStopped


CONTAINS


! *************************************************************
! *************************************************************
! **** PRIVATE HELPER: CONVERT DATE_AND_TIME VALUES TO SECONDS
! *************************************************************
! *************************************************************
  FUNCTION DateTimeToSeconds(iValues) RESULT(rSeconds)
    INTEGER,INTENT(IN) :: iValues(8)
    REAL(8)            :: rSeconds

    !Local variables
    INTEGER :: iJulian,iYear,iMonth,iDay
    REAL(8) :: rHour,rMin,rSec,rmSec

    rHour   = REAL(iValues(5),8)
    rMin    = REAL(iValues(6),8)
    rSec    = REAL(iValues(7),8)
    rmSec   = REAL(iValues(8),8)
    iDay    = iValues(3)
    iMonth  = iValues(2)
    iYear   = iValues(1)
    iJulian = iDay - 32075 + 1461*(iYear+4800+(iMonth-14)/12)/4  &
              + 367*(iMonth-2-(iMonth-14)/12*12)/12               &
              - 3*((iYear+4900+(iMonth-14)/12)/100)/4
    rSeconds = REAL(iJulian,8)*86400.0d0 + rHour*3600.0d0 + rMin*60.0d0 + rSec + rmSec/1000.0d0

  END FUNCTION DateTimeToSeconds


! *************************************************************
! *************************************************************
! **** TYPE-BOUND PROCEDURES
! *************************************************************
! *************************************************************

  ! -------------------------------------------------------------
  ! --- START TIMER
  ! -------------------------------------------------------------
  SUBROUTINE Timer_Start(this)
    CLASS(ProgramTimerType),INTENT(INOUT) :: this

    CALL DATE_AND_TIME(VALUES = this%StartTimeValues)
    this%lStopped = .FALSE.
    this%lStarted = .TRUE.

  END SUBROUTINE Timer_Start


  ! -------------------------------------------------------------
  ! --- STOP TIMER
  ! -------------------------------------------------------------
  SUBROUTINE Timer_Stop(this)
    CLASS(ProgramTimerType),INTENT(INOUT) :: this

    CALL DATE_AND_TIME(VALUES = this%EndTimeValues)
    this%lStopped = .TRUE.

  END SUBROUTINE Timer_Stop


  ! -------------------------------------------------------------
  ! --- GET RUN TIME
  ! -------------------------------------------------------------
  SUBROUTINE Timer_GetRunTime(this,Hour,Minute,Second)
    CLASS(ProgramTimerType),INTENT(IN) :: this
    INTEGER,INTENT(OUT)                :: Hour,Minute
    REAL(8),INTENT(OUT)                :: Second

    !Local variables
    REAL(8) :: RunTime

    !Initialize
    Hour   = 0
    Minute = 0
    Second = 0.0d0

    !If timer hasn't been started at all run time cannot be computed; return
    IF (.NOT. this%lStarted) RETURN

    RunTime = DateTimeToSeconds(this%EndTimeValues) - DateTimeToSeconds(this%StartTimeValues)
    Hour    = INT(RunTime/3600.0d0)
    Minute  = INT((RunTime - Hour*3600.0d0)/60.0d0)
    Second  = RunTime - Hour*3600.0d0 - Minute*60.0d0

  END SUBROUTINE Timer_GetRunTime


! *************************************************************
! *************************************************************
! **** BACKWARD-COMPATIBLE WRAPPER PROCEDURES
! *************************************************************
! *************************************************************

  ! -------------------------------------------------------------
  ! --- START TIMER (wrapper)
  ! -------------------------------------------------------------
  SUBROUTINE StartTimer()

    CALL DefaultTimer%Start()

  END SUBROUTINE StartTimer


  ! -------------------------------------------------------------
  ! --- STOP TIMER (wrapper)
  ! -------------------------------------------------------------
  SUBROUTINE StopTimer()

    CALL DefaultTimer%Stop()

  END SUBROUTINE StopTimer


  ! -------------------------------------------------------------
  ! --- GET RUN TIME (wrapper)
  ! -------------------------------------------------------------
  SUBROUTINE GetRunTime(Hour,Minute,Second)
    INTEGER,INTENT(OUT) :: Hour,Minute
    REAL(8),INTENT(OUT) :: Second

    CALL DefaultTimer%GetRunTime(Hour,Minute,Second)

  END SUBROUTINE GetRunTime


  ! -------------------------------------------------------------
  ! --- TIMER STOPPED FLAG (wrapper function replacing SAVE variable)
  ! -------------------------------------------------------------
  FUNCTION TimerStopped() RESULT(lStopped)
    LOGICAL :: lStopped

    lStopped = DefaultTimer%lStopped

  END FUNCTION TimerStopped


END MODULE ProgramTimer
