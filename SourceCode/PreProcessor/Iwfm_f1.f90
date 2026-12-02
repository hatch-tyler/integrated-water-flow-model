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
PROGRAM IWFM_F1
  !$ USE OMP_LIB
  USE ProgramTimer      , ONLY: DefaultTimer     , &
                                ProgramTimerType
  USE MessageLogger     , ONLY: DefaultLogger    , &
                                SetLogFileName   , &
                                KillLogFile      , &
                                LogLastMessage
  USE Package_Misc      , ONLY: Print_Screen     , &
                                Get_Main_File
  USE Package_Model     , ONLY: ModelType
  USE IWFM_Version      , ONLY: IWFMVersion
  USE GeneralUtilities  , ONLY: NThreadsSetByUser
  IMPLICIT NONE

  !Local variables
  TYPE(ModelType),TARGET :: Model
  INTEGER         :: iStat
  LOGICAL         :: lFailed
  CHARACTER       :: cPPFileName*500


  !Set environment for parallel processing
  !$ CALL KMP_SET_BLOCKTIME(0)                                !Let threads sleep right away
  !$ IF (.NOT. NThreadsSetByUser()) CALL OMP_SET_NUM_THREADS(MIN(OMP_GET_NUM_PROCS() , 16))  !Unless OMP_NUM_THREADS is set: minimum of 16 and the number of processors
  !$ CALL OMP_SET_MAX_ACTIVE_LEVELS(2)                        !Maximum 2 levels of nested paralellization
  !$ CALL KMP_SET_STACKSIZE_S(16777216)                       !Set thread stack size to 16MB


  !Start timer
  CALL DefaultTimer%Start()

  !Set message log file
  lFailed = .FALSE.
  CALL SetLogFileName('PreprocessorMessages.out',iStat)
  IF (iStat .EQ. -1) THEN
      lFailed = .TRUE.
      CALL LogLastMessage()

  ELSE
      !Display opening screen and obtain inpout file name(s)
      CALL Print_screen('Program: Pre-Processor',IWFMVersion)
      CALL Get_Main_File(' Enter the Name of the Main Input File >  ',cPPFileName)
      IF (TRIM(cPPFileName) .EQ. '-about') THEN
          CALL Model%PrintVersionNumbers()
          STOP
      END IF

      !Instantiate the static component of the model
      CALL Model%New(cPPFileName,lRoutedStreams=.TRUE.,lPrintBinFile=.TRUE.,iStat=iStat)
      IF (iStat .EQ. -1) THEN
          lFailed = .TRUE.
          CALL LogLastMessage()
      END IF
  END IF

  !Print run-time
  CALL DefaultTimer%Stop()
  CALL DefaultLogger%PrintRunTime()

  !Close message log file
  CALL KillLogFile()

  !Exit status 1 after an error, so that scripts can detect the failure (as Simulation does)
  IF (lFailed) CALL EXIT(1)

END
