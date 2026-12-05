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
MODULE TimeSeriesUtilities
  USE MessageLogger    , ONLY: DefaultLogger     , &
                               MessageArray      , &
                               f_iFatal
  USE GeneralUtilities
  IMPLICIT NONE

  INTEGER,PARAMETER                   :: ModNameLen = 21
  CHARACTER(LEN=ModNameLen),PARAMETER :: ModName    = 'TimeSeriesUtilities::'

  INTEGER,PARAMETER :: f_iTimeStampLength=16

  ! --- MODULE-LEVEL CONFIGURATION (SAVE, THREADPRIVATE)
  ! Set during model initialization via SetCacheLimit() / SetSimulation
  ! TimeStep(), then read during simulation. Marked THREADPRIVATE so each
  ! thread driving its own concurrent model instance through the DLL owns
  ! its own config — previously, a second IW_Model_New on another thread
  ! would overwrite the first model's timestep. Under non-OpenMP builds
  ! the directive is a comment, so serial behavior is unchanged.
  INTEGER,SAVE      :: CacheLimit=500
  INTEGER,SAVE      :: SimulationTimeStep_InMinutes = 0
  !$OMP THREADPRIVATE(CacheLimit, SimulationTimeStep_InMinutes)

  PRIVATE
  PUBLIC::TimeStepType                                      , &
          f_iTimeStampLength                                , &
          IsTimeStampValid                                  , &
          IsTimeIntervalValid                               , &
          IsLeapYear                                        , &
          StripTimeStamp                                    , &
          JulianToTimeStamp                                 , &
          JulianDateAndMinutesToTimeStamp                   , &
          TimeStampToJulianDateAndMinutes                   , &
          TimeStampToJulian                                 , &
          DayMonthYearToJulianDate                          , &
          JulianDateToDayMonthYear                          , &
          ExtractDay                                        , &
          ExtractMonth                                      , &
          ExtractYear                                       , &
          AdjustTimeStampWithYear4000                       , &
          TimeStampToYear4000                               , &
          IncrementTimeStamp                                , &
          IncrementJulianDateAndMinutesAfterMidnight        , &
          DSSStyleDate                                      , &
          DSSStyleHoursAfterMidnight                        , &
          NPeriods                                          , &
          OPERATOR(.TSLT.)                                  , &
          OPERATOR(.TSGT.)                                  , &
          OPERATOR(.TSGE.)                                  , &
          OPERATOR(.TULE.)                                  , &
          CTimeStep_To_RTimeStep                            , &
          IntervalInMinutes_To_IntervalText                 , &
          TimeIntervalConversion                            , &
          SetSimulationTimeStep                             , &
          SetCacheLimit                                     , &
          SetTSDCacheSize                                   , &
          GetCacheLimit                                     , &
          AdjustRateTypeData                                , &
          LeapYearCorrection                                , &
          f_iRecognizedIntervals_InMinutes                  , &
          f_cRecognizedIntervals                            , &
          GetJulianDatesBetweenTimeStampsWithTimeIncrement


  ! -------------------------------------------------------------
  ! --- TIME STEP DATA TYPE
  ! -------------------------------------------------------------
  TYPE TimeStepType
    LOGICAL                           :: TrackTime          = .FALSE.
    REAL(8)                           :: CurrentTime        = 0.0
    REAL(8)                           :: EndTime            = 0.0
    INTEGER                           :: CurrentTimeStep    = 0
    CHARACTER(LEN=f_iTimeStampLength) :: CurrentDateAndTime = ''
    CHARACTER(LEN=f_iTimeStampLength) :: EndDateAndTime     = ''
    REAL(8)                           :: DeltaT             = 0.0
    INTEGER                           :: DeltaT_InMinutes   = 0
    CHARACTER(LEN=6)                  :: Unit               = ''
  END TYPE TimeStepType


  ! -------------------------------------------------------------
  ! --- PARAMETERS
  ! -------------------------------------------------------------
  INTEGER,PARAMETER :: f_iRecognizedIntervals_InMinutes(20) = [1,2,3,4,5,10,15,20,30,60,120,180,240,360,480,720,1440,10080,43200,525600]
  CHARACTER(LEN=6),PARAMETER :: f_cRecognizedIntervals(20) = ['1MIN  ' , &
                                                              '2MIN  ' , &
                                                              '3MIN  ' , &
                                                              '4MIN  ' , &
                                                              '5MIN  ' , &
                                                              '10MIN ' , &
                                                              '15MIN ' , &
                                                              '20MIN ' , &
                                                              '30MIN ' , &
                                                              '1HOUR ' , &
                                                              '2HOUR ' , &
                                                              '3HOUR ' , &
                                                              '4HOUR ' , &
                                                              '6HOUR ' , &
                                                              '8HOUR ' , &
                                                              '12HOUR' , &
                                                              '1DAY  ' , &
                                                              '1WEEK ' , &
                                                              '1MON  ' , &
                                                              '1YEAR ' ]


  ! -------------------------------------------------------------
  ! --- OVERLOADED METHODS
  ! -------------------------------------------------------------

  !Overload methods for incrementing a time stamp
  INTERFACE IncrementTimeStamp
    MODULE PROCEDURE IncrementTimeStamp_IntervalInMinutes
    MODULE PROCEDURE IncrementTimeStamp_IntervalInText
  END INTERFACE

  !Overload methods for computing number of periods between two times or time stamps
  INTERFACE NPeriods
    MODULE PROCEDURE NPeriodsBetweenTimeStamps_IntervalInMinutes
    MODULE PROCEDURE NPeriodsBetweenTimeStamps_IntervalInText
    MODULE PROCEDURE NPeriodsBetweenTimes
  END INTERFACE

  !Define .LE. operator for time unit comparison
  INTERFACE OPERATOR(.TULE.)
    MODULE PROCEDURE TimeUnit_CheckForLessThanOrEqualTo
  END INTERFACE

  !Define .LT. operator for time stamp comparison
  INTERFACE OPERATOR(.TSLT.)
    MODULE PROCEDURE CheckForLessThan
  END INTERFACE

  !Define .GT. operator for time stamp comparison
  INTERFACE OPERATOR(.TSGT.)
    MODULE PROCEDURE CheckForGreaterThan
  END INTERFACE

  !Define .GE. operator for time stamp comparison
  INTERFACE OPERATOR(.TSGE.)
    MODULE PROCEDURE CheckForGreaterThanOrEqualTo
  END INTERFACE

  !Conversion to DSS-style date
  INTERFACE DSSStyleDate
    MODULE PROCEDURE DSSStyleDate_FromTimeStamp
    MODULE PROCEDURE DSSStyleDate_FromDayMonthYear
  END INTERFACE


    CONTAINS


!////////////////////////////////////////////////////////////////////////////////
!////////////////////////////////////////////////////////////////////////////////
!////////////////////////////////////////////////////////////////////////////////
!                     METHODS FOR TIME STAMP MANIPULATIONS
!////////////////////////////////////////////////////////////////////////////////
!////////////////////////////////////////////////////////////////////////////////
!////////////////////////////////////////////////////////////////////////////////

  ! -------------------------------------------------------------
  ! --- FUNCTION TO RETRIEVE INTERVAL IN TEXT CORRESPONDING TO INTERVAL IN MINUTES
  ! -------------------------------------------------------------
  FUNCTION IntervalInMinutes_To_IntervalText(iInterval,iLen) RESULT(cInterval)
    INTEGER,INTENT(IN)  :: iInterval,iLen
    CHARACTER(LEN=iLen) :: cInterval

    !Local variables
    INTEGER :: iLoc
    
    !Initialize
    cInterval = ''
    
    iLoc = LocateInList(iInterval , f_iRecognizedIntervals_InMinutes)
    IF (iLoc .LT. 1) RETURN
    cInterval = f_cRecognizedIntervals(iLoc)

  END FUNCTION IntervalInMinutes_To_IntervalText
  
  
  ! -------------------------------------------------------------
  ! --- FUNCTION TO RETRIEVE INDEX OF TIME INTERVAL IN RECOGNIZED INTERVALS
  ! -------------------------------------------------------------
  FUNCTION GetTimeIntervalIndex(cInterval) RESULT(iIndex)
    CHARACTER(LEN=*),INTENT(IN) :: cInterval
    INTEGER                     :: iIndex

    !Do we have the cInterval in the recgnized interals list?
    DO iIndex=1,SIZE(f_cRecognizedIntervals)
        IF (TRIM(UpperCase(ADJUSTL(cInterval))) .EQ. TRIM(f_cRecognizedIntervals(iIndex))) EXIT
    END DO

    IF (iIndex .GT. SIZE(f_cRecognizedIntervals)) iIndex = 0

  END FUNCTION GetTimeIntervalIndex
  
  
  ! -------------------------------------------------------------
  ! --- FUNCTION TO CHECK IF A TIME INTERVAL IS RECOGNIZED
  ! -------------------------------------------------------------
  FUNCTION IsTimeIntervalValid(cInterval) RESULT(lValid)
    CHARACTER(LEN=*),INTENT(IN) :: cInterval
    LOGICAL                     :: lValid

    !Local variables
    INTEGER :: indx
    
    indx = GetTimeIntervalIndex(cInterval)
    IF (indx .EQ. 0) THEN
        lValid = .FALSE.
    ELSE
        lValid = .TRUE.
    END IF
    

  END FUNCTION IsTimeIntervalValid


  ! -------------------------------------------------------------
  ! --- FUNCTION TO CHECK IF A YEAR IS LEAP YEAR
  ! -------------------------------------------------------------
  FUNCTION IsLeapYear(iYear) RESULT(lLeapYear)
    INTEGER,INTENT(IN) :: iYear
    LOGICAL            :: lLeapYear

    IF (MODULO(iYear,400) .EQ. 0) THEN
      lLeapYear = .TRUE.
    ELSE IF (MODULO(iYear,100) .EQ. 0) THEN
      lLeapYear = .FALSE.
    ELSE IF (MODULO(iYear,4) .EQ. 0) THEN
      lLeapYear = .TRUE.
    ELSE
      lLeapYear = .FALSE.
    END IF

  END FUNCTION IsLeapYear


  ! -------------------------------------------------------------
  ! --- FUNCTION TO CONVERT  JULIAN DAY TO DAY, MONTH, YEAR
  ! -------------------------------------------------------------
  SUBROUTINE JulianDateToDayMonthYear(iJulian,iDay,iMonth,iYear,iStat)
    INTEGER,INTENT(IN)           :: iJulian
    INTEGER,INTENT(OUT)          :: iDay,iMonth,iYear
    INTEGER,OPTIONAL,INTENT(OUT) :: iStat

    !Local variables
    INTEGER :: L,N

    L      = iJulian+68569
    N      = 4*L/146097
    L      = L-(146097*N+3)/4
    iYear  = 4000*(L+1)/1461001
    L      = L-1461*iYear/4+31
    iMonth = 80*L/2447
    iDay   = L-2447*iMonth/80
    L      = iMonth/11
    iMonth = iMonth+2-12*L
    iYear  = 100*(N-49)+iYear+L

    IF (PRESENT(iStat)) iStat = 0


  END SUBROUTINE JulianDateToDayMonthYear


  ! -------------------------------------------------------------
  ! --- FUNCTION TO CONVERT DAY, MONTH, YEAR TO JULIAN DAY STARTING FROM 1 Jan 0001
  ! -------------------------------------------------------------
  SUBROUTINE DayMonthYearToJulianDate(iDay,iMonth,iYear,iJulian,iStat)
    INTEGER,INTENT(IN)           :: iDay,iMonth,iYear
    INTEGER,INTENT(OUT)          :: iJulian
    INTEGER,OPTIONAL,INTENT(OUT) :: iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+24) :: ThisProcedure = ModName // 'DayMonthYearToJulianDate'
    INTEGER                      :: ErrorCode

    !Initialize
    IF (PRESENT(iStat)) iStat = 0

    !Make sure iYear is not less than 1
    IF (iYear .LT. 1) THEN
      IF (PRESENT(iStat)) THEN
        iStat = 1
        RETURN
      ELSE
        CALL DefaultLogger%LogMessage('Cannot convert dates with calendar year less than 1 to Julian day!',f_iFatal,ThisProcedure)
      END IF
    END IF

    !Make sure iMonth is between 1 and 12
    IF (iMonth.LT.1  .OR.  iMonth.GT.12) THEN
      IF (PRESENT(iStat)) THEN
        iStat = 1
        RETURN
      ELSE
        CALL DefaultLogger%LogMessage('Incorrect number for month ('//TRIM(IntToText(iMonth))//')!',f_iFatal,ThisProcedure)
      END IF
    END IF

    !Make sure day is correct
    ErrorCode = 0
    SELECT CASE (iMonth)
      CASE (1,3,5,7,8,10,12)
        IF (iDay.LT.1 .OR. iDay.GT.31) ErrorCode = 1

      CASE (4,6,9,11)
        IF (iDay.LT.1 .OR. iDay.GT.30) ErrorCode = 1

      CASE (2)
        IF (IsLeapYear(iYear)) THEN
          IF (iDay.LT.1 .OR. iDay.GT.29) ErrorCode = 1
        ELSE
          IF (iDay.LT.1 .OR. iDay.GT.28) ErrorCode = 1
        END IF

    END SELECT
    IF (ErrorCode .NE. 0) THEN
      IF (PRESENT(iStat)) THEN
        iStat = 1
        RETURN
      ELSE
        CALL DefaultLogger%LogMessage('Day ('//TRIM(IntToText(iDay))//') of the month is incorrect given the month ('//TRIM(IntToText(iMonth))//')!',f_iFatal,ThisProcedure)
      END IF
    END IF

    !Convert
    iJulian = iDay-32075+1461*(iYear+4800+(iMonth-14)/12)/4+367*(iMonth-2-(iMonth-14)/12*12)/12-3*((iYear+4900+(iMonth-14)/12)/100)/4

  END SUBROUTINE DayMonthYearToJulianDate


  ! -------------------------------------------------------------
  ! --- FUNCTION TO CORRECT A TIME STAMP FOR LEAP YEAR
  ! -------------------------------------------------------------
  FUNCTION LeapYearCorrection(TimeStampIn) RESULT(TimeStampOut)
    CHARACTER(LEN=f_iTimeStampLength),INTENT(IN) :: TimeStampIn
    CHARACTER(LEN=f_iTimeStampLength)            :: TimeStampOut

    !Local variables
    CHARACTER(LEN=ModNameLen+18) :: ThisProcedure = ModName // 'LeapYearCorrection'
    INTEGER                      :: iYear

    !Initialize
    TimeStampOut = TimeStampIn

    !Check if time stamp refers to February 29
    IF (ExtractMonth(TimeStampIn) .NE. 2) RETURN
    IF (ExtractDay(TimeStampIn) .NE. 29) RETURN

    !Get the year
    iYear = ExtractYear(TimeStampIn)

    !Make sure that year of time stamp is not the Year 4000 flag
    IF (iYear .EQ. 4000) THEN
      MessageArray(1)='Time stamp '//TimeStampIn//' cannot be corrected for '
      MessageArray(2)='leap year because it includes Year 4000 flag!'
      CALL DefaultLogger%LogMessage(MessageArray(1:2),f_iFatal,ThisProcedure)
    END IF

    !Correct February 29 if it is a leap year
    IF (.NOT. IsLeapYear(iYear)) TimeStampOut(4:5) = '28'

  END FUNCTION LeapYearCorrection


  ! -------------------------------------------------------------
  ! --- FUNCTION TO CHECK IF THE TIME-STAMP OF A DATA IS VALID
  ! -------------------------------------------------------------
  FUNCTION IsTimeStampValid(ALine) RESULT (TimeStampValidity)
    CHARACTER(LEN=*),INTENT(IN) :: ALine
    LOGICAL                     :: TimeStampValidity

    !Local variables
    CHARACTER(LEN=f_iTimeStampLength) :: TimeStamp
    INTEGER                           :: iJulianDate,iStat

    !Initialize
    TimeStamp         = StripTimeStamp(ALine)
    TimeStampValidity = .FALSE.      !Default value

    !Check if possible time stamp includes two of "/"
    IF (CountOccurance('/',TimeStamp).NE.2) RETURN

    !Check if possible time stamp includes one of "_"
    IF (CountOccurance('_',TimeStamp).NE.1) RETURN

    !Check if possible time stamp includes one of ":"
    IF (CountOccurance(':',TimeStamp).LT.1) RETURN

    !Check time stamp has the right number of characaters
    IF (LEN_TRIM(ADJUSTL(TimeStamp)) .NE. f_iTimeStampLength) RETURN

    !Check that everything else is a digit (a letter used to be skipped when converting to numbers)
    IF (VERIFY(TRIM(ADJUSTL(TimeStamp)),'0123456789/_:') .NE. 0) RETURN

    !Check that the date is on the calendar (month 1-12, a day the month has; 02/30 would stop the program when converted)
    CALL DayMonthYearToJulianDate(ExtractDay(TimeStamp),ExtractMonth(TimeStamp),ExtractYear(TimeStamp),iJulianDate,iStat)
    IF (iStat .NE. 0) RETURN

    !If made it all the way here, the time stamp is valid
    TimeStampValidity = .TRUE.

  END FUNCTION IsTimeStampValid


  ! -------------------------------------------------------------
  ! --- FUNCTION TO STRIP TIME STAMP FROM A STRING
  ! -------------------------------------------------------------
  FUNCTION StripTimeStamp(ALine,Location) RESULT(TimeStamp)
    CHARACTER(LEN=*),INTENT(IN)       :: ALine
    INTEGER,OPTIONAL                  :: Location
    CHARACTER(LEN=f_iTimeStampLength) :: TimeStamp

    !Local variables
    INTEGER :: LocationOfFirstSlash,TimeStampBegin,TimeStampEnd

    TimeStamp = '' !Default
    IF (PRESENT(Location)) Location = 0 !Default

    !Check if the line includes "/"
    LocationOfFirstSlash=FirstLocation('/',ALine)
    IF (LocationOfFirstSlash.EQ.0) RETURN  !No slashes found; therefore the data is not time stamped

    !Isolate the possible time stamp from the line
    TimeStampBegin = LocationOfFirstSlash-2                   ;  TimeStampBegin = MAX(TimeStampBegin , 1)
    TimeStampEnd   = TimeStampBegin + f_iTimeStampLength - 1  ;  TimeStampEnd   = MAX(TimeStampEnd , TimeStampBegin)
    TimeStamp      = ALine(TimeStampBegin:TimeStampEnd)

    IF (PRESENT(Location)) Location=TimeStampBegin

  END FUNCTION StripTimeStamp


  ! -------------------------------------------------------------
  ! --- FUNCTION TO EXTRACT MONTH FROM TIME STAMP
  ! -------------------------------------------------------------
  FUNCTION ExtractMonth(TimeStamp) RESULT(Month)
    CHARACTER(LEN=f_iTimeStampLength) :: TimeStamp
    INTEGER                           :: Month

    Month = TextToInt(TimeStamp(1:2))

  END FUNCTION ExtractMonth


  ! -------------------------------------------------------------
  ! --- FUNCTION TO EXTRACT DAY FROM TIME STAMP
  ! -------------------------------------------------------------
  FUNCTION ExtractDay(TimeStamp) RESULT(Day)
    CHARACTER(LEN=f_iTimeStampLength) :: TimeStamp
    INTEGER                           :: Day

    Day = TextToInt(TimeStamp(4:5))

  END FUNCTION ExtractDay


  ! -------------------------------------------------------------
  ! --- FUNCTION TO EXTRACT YEAR FROM TIME STAMP
  ! -------------------------------------------------------------
  FUNCTION ExtractYear(TimeStamp) RESULT(Year)
    CHARACTER(LEN=f_iTimeStampLength) :: TimeStamp
    INTEGER                           :: Year

    Year = TextToInt(TimeStamp(7:10))

  END FUNCTION ExtractYear


  ! -------------------------------------------------------------
  ! --- FUNCTION TO EXTRACT HOUR FROM TIME STAMP
  ! -------------------------------------------------------------
  FUNCTION ExtractHour(TimeStamp) RESULT(Hour)
    CHARACTER(LEN=f_iTimeStampLength) :: TimeStamp
    INTEGER                           :: Hour

    Hour = TextToInt(TimeStamp(12:13))

  END FUNCTION ExtractHour


  ! -------------------------------------------------------------
  ! --- FUNCTION TO EXTRACT MINUTE FROM TIME STAMP
  ! -------------------------------------------------------------
  FUNCTION ExtractMinute(TimeStamp) RESULT(Minute)
    CHARACTER(LEN=f_iTimeStampLength) :: TimeStamp
    INTEGER                           :: Minute

    Minute = TextToInt(TimeStamp(15:16))

  END FUNCTION ExtractMinute


  ! -------------------------------------------------------------
  ! --- SUBROUTINE TO EXTRACT JULIAN DATE AND MINUTES PAST THE MIDNIGHT FROM TIME STAMP
  ! -------------------------------------------------------------
  SUBROUTINE TimeStampToJulianDateAndMinutes(TimeStamp,JulianDate,MinutesAfterMidnight,STAT)
    CHARACTER(LEN=f_iTimeStampLength),INTENT(IN) :: TimeStamp
    INTEGER,INTENT(OUT)                          :: JulianDate,MinutesAfterMidnight
    INTEGER,OPTIONAL                             :: STAT

    !Local variables
    CHARACTER(LEN=ModNameLen+31) :: ThisProcedure = ModName // 'TimeStampToJulianDateAndMinutes'
    INTEGER                      :: ErrorCode

    !Convert date to Julian date
    CALL DayMonthYearToJulianDate(ExtractDay(TimeStamp),ExtractMonth(TimeStamp),ExtractYear(TimeStamp),JulianDate,ErrorCode)

    !Handle error code
    IF (PRESENT(STAT)) THEN
      STAT=ErrorCode
    ELSE
      IF (ErrorCode.NE.0) CALL DefaultLogger%LogMessage('Error in converting simulation date to Julian date',f_iFatal,ThisProcedure)
    END IF

    !Compute minutes past midnight in the day specified in the time stamp
    MinutesAfterMidnight=ExtractHour(TimeStamp)*60+ExtractMinute(TimeStamp)

  END SUBROUTINE TimeStampToJulianDateAndMinutes


  ! -------------------------------------------------------------
  ! --- FUNCTION TO CONVERT DAY,MONTH, YEAR TO DSS STYLE DATE
  ! -------------------------------------------------------------
  FUNCTION DSSStyleDate_FromDayMonthYear(iDay,iMon,iYear) RESULT(Date)
    INTEGER,INTENT(IN) :: iDay,iMon,iYear
    CHARACTER(LEN=11)  :: Date

    !Local variables
    CHARACTER(LEN=3),DIMENSION(12),PARAMETER::Months=(/'Jan','Feb','Mar','Apr','May','Jun','Jul','Aug','Sep','Oct','Nov','Dec'/)

    Date = ''
    IF (iDay .LT. 10) THEN
      Date = '0'//TRIM(IntToText(iDay))//TRIM(Months(iMon))//TRIM(IntToText(iYear))
    ELSE
      Date = TRIM(IntToText(iDay))//TRIM(Months(iMon))//TRIM(IntToText(iYear))
    END IF

  END FUNCTION DSSStyleDate_FromDayMonthYear


  ! -------------------------------------------------------------
  ! --- FUNCTION TO EXTRACT DSS STYLE DATE FROM TIME STAMP
  ! -------------------------------------------------------------
  FUNCTION DSSStyleDate_FromTimeStamp(TimeStamp) RESULT(Date)
    CHARACTER(LEN=f_iTimeStampLength),INTENT(IN) :: TimeStamp
    CHARACTER(LEN=11)                            :: Date

    !Local variables
    CHARACTER(LEN=3),DIMENSION(12),PARAMETER :: f_cMonths=['Jan','Feb','Mar','Apr','May','Jun','Jul','Aug','Sep','Oct','Nov','Dec']
    INTEGER                                  :: iDay,iMonth,iYear

    iDay   = ExtractDay(TimeStamp)
    iMonth = ExtractMonth(TimeStamp)
    iYear  = ExtractYear(TimeStamp)
    Date   = TRIM(IntToText(iDay))//' '//TRIM(f_cMonths(iMonth))//' '//TRIM(IntToText(iYear))

  END FUNCTION DSSStyleDate_FromTimeStamp


  ! -------------------------------------------------------------
  ! --- FUNCTION TO EXTRACT DSS STYLE HOURS AFTER MIDNIGHT FROM TIME STAMP
  ! -------------------------------------------------------------
  FUNCTION DSSStyleHoursAfterMidnight(TimeStamp) RESULT(HoursAfterMidnight)
    CHARACTER(LEN=f_iTimeStampLength),INTENT(IN) :: TimeStamp
    CHARACTER(LEN=4)                             :: HoursAfterMidnight

    !Generate HoursAfterMidnight
    HoursAfterMidnight=TimeStamp(12:13)//TimeStamp(15:16)

  END FUNCTION DSSStyleHoursAfterMidnight


  ! -------------------------------------------------------------
  ! --- FUNCTION TO CONVERT JULIAN DATE AND MINUTES AFTER MIDNIGHT TO TIME STAMP
  ! -------------------------------------------------------------
  FUNCTION JulianDateAndMinutesToTimeStamp(JulianDate,MinutesAfterMidnight) RESULT(TimeStamp)
    INTEGER,INTENT(IN)                :: JulianDate,MinutesAfterMidnight
    CHARACTER(LEN=f_iTimeStampLength) :: TimeStamp

    !Local variables
    INTEGER :: Day,Month,Year,Minute,Hour,TempJulianDate

    !Initialize
    TimeStamp='00/00/0000_00:00'

    !Find number of hours
    Hour=MinutesAfterMidnight/60
    IF (Hour.GT.0) THEN
      IF (Hour.LT.10) THEN
        TimeStamp(13:13)=TRIM(IntToText(Hour))
      ELSE
        TimeStamp(12:13)=TRIM(IntTotext(Hour))
      END IF
    END IF

    !Find number of minutes
    Minute=MinutesAfterMidnight-Hour*60
    IF (Minute.GT.0) THEN
      IF (Minute.LT.10) THEN
        TimeStamp(16:16)=TRIM(IntToText(Minute))
      ELSE
        TimeStamp(15:16)=TRIM(IntTotext(Minute))
      END IF
    END IF

    !Check for midnight
    TempJulianDate=JulianDate
    IF (Hour.EQ.0 .AND. Minute.EQ.0) THEN
      TimeStamp(12:13)='24'
      TempJulianDate=JulianDate-1
    END IF

    !Convert Julian day to day, month, year
    CALL JulianDateToDayMonthYear(TempJulianDate,Day,Month,Year)
    IF (Month.LT.10) THEN
      TimeStamp(2:2)=TRIM(IntToText(Month))
    ELSE
      TimeStamp(1:2)=TRIM(IntTotext(Month))
    END IF
    IF (Day.LT.10) THEN
      TimeStamp(5:5)=TRIM(IntToText(Day))
    ELSE
      TimeStamp(4:5)=TRIM(IntTotext(Day))
    END IF
    TimeStamp(7:10)=Trim(IntToText(Year))

  END FUNCTION JulianDateAndMinutesToTimeStamp


  ! -------------------------------------------------------------
  ! --- FUNCTION TO CONVERT TIME STAMP TO FRACTIONAL JULIAN TIME
  ! -------------------------------------------------------------
  FUNCTION TimeStampToJulian(TimeStamp,STAT) RESULT(Julian)
    CHARACTER(LEN=f_iTimeStampLength),INTENT(IN) :: TimeStamp
    INTEGER,OPTIONAL                             :: STAT
    REAL(8)                                      :: Julian

    !Local variables
    INTEGER::JulianDate,Minutes,LocalStat

    !Convert time stamp to Julian date and minutes after midnight
    CALL TimeStampToJulianDateAndMinutes(TimeStamp,JulianDate,Minutes,STAT=LocalStat)

    !Compute fractiona Julian time
    Julian=REAL(JulianDate,8)+REAL(Minutes,8)/1440d0

    !Take care of returned error code
    IF (PRESENT(STAT))  STAT=LocalStat

  END FUNCTION TimeStampToJulian


  ! -------------------------------------------------------------
  ! --- FUNCTION TO CONVERT FRACTIONAL JULIAN TIME TO TIME STAMP
  ! -------------------------------------------------------------
  FUNCTION JulianToTimeStamp(Julian) RESULT(TimeStamp)
    REAL(8),INTENT(IN)                :: Julian
    CHARACTER(LEN=f_iTimeStampLength) :: TimeStamp

    !Local variables
    INTEGER::JulianDate,MinutesAfterMidnight

    !Get the integer date part of the fractional Julian date
    JulianDate = INT(Julian)

    !Get the minutes after midnight
    MinutesAfterMidnight = INT(1440d0 * (Julian - REAL(JulianDate,8)))

    TimeStamp = JulianDateAndMinutesToTimeStamp(JulianDate,MinutesAfterMidnight)

  END FUNCTION JulianToTimeStamp


  ! -------------------------------------------------------------
  ! --- GETE A LIST OF JULIAN DATES BETWEEN TWO TIME STAMPS USING A TIME INCREMENT
  ! -------------------------------------------------------------
  SUBROUTINE GetJulianDatesBetweenTimeStampsWithTimeIncrement(Interval_InMinutes,cBeginDateAndTime,cEndDateAndTime,rJulianDates)
    INTEGER,INTENT(IN)          :: Interval_InMinutes
    CHARACTER(LEN=*),INTENT(IN) :: cBeginDateAndTime,cEndDateAndTime
    REAL(8),INTENT(OUT)         :: rJulianDates(:)

    !Local variables
    INTEGER                           :: indx,ErrorCode
    CHARACTER(LEN=f_iTimeStampLength) :: cTimeStamp

    cTimeStamp = cBeginDateAndTime
    DO indx=1,SIZE(rJulianDates)
        rJulianDates(indx) = TimeStampToJulian(cTimeStamp,ErrorCode)
        cTimeStamp         = IncrementTimeStamp_IntervalInMinutes(cTimeStamp,Interval_InMinutes,1)
        IF (cTimeStamp .TSGT. cEndDateAndTime) THEN
            rJulianDates(indx+1:) = 0.0
            EXIT
        END IF
    END DO

  END SUBROUTINE GetJulianDatesBetweenTimeStampsWithTimeIncrement


  ! -------------------------------------------------------------
  ! --- SUBROUTINE TO ADJUST THE YEAR 4000 FLAG WITH THE YEAR OF ANOTHER TIME STAMP
  ! -------------------------------------------------------------
  SUBROUTINE AdjustTimeStampWithYear4000(cAdjustedTimeStamp,cTimeStamp,lYear4000Flag)
    CHARACTER(LEN=f_iTimeStampLength)            :: cAdjustedTimeStamp
    CHARACTER(LEN=f_iTimeStampLength),INTENT(IN) :: cTimeStamp
    LOGICAL,INTENT(OUT)                          :: lYear4000Flag

    !Local variables
    INTEGER :: iYear
    
    !Initialize
    lYear4000Flag = .FALSE.

    !If year in AdjustedTimeStamp is 4000, replace it with the year in TimeStamp
    IF (ExtractYear(cAdjustedTimeStamp) .EQ. 4000) THEN
        lYear4000Flag = .TRUE.
        
      !Extract year from TimeStamp
        iYear = ExtractYear(cTimeStamp)
        
      !Replace Year4000 flag in AdjustedTimeStamp by year from TimeStamp
        cAdjustedTimeStamp(7:10) = TRIM(IntToText(iYear))
        
        !Correct Feb. 29 for non-leap year if needed
        cAdjustedTimeStamp = LeapYearCorrection(cAdjustedTimeStamp)
    END IF

  END SUBROUTINE AdjustTimeStampWithYear4000


  ! -------------------------------------------------------------
  ! --- SUBROUTINE TO CONVERT TIME STAMP TO TIME STAMP WITH YEAR 4000 FLAG
  ! -------------------------------------------------------------
  FUNCTION TimeStampToYear4000(TimeStamp) RESULT(ConvertedTimeStamp)
    CHARACTER(LEN=f_iTimeStampLength),INTENT(IN) :: TimeStamp
    CHARACTER(LEN=f_iTimeStampLength)            :: ConvertedTimeStamp

    ConvertedTimeStamp=TimeStamp
    ConvertedTimeStamp(7:10)=TRIM(IntToText(4000))

  END FUNCTION TimeStampToYear4000


  ! -------------------------------------------------------------
  ! --- FUNCTION TO INCREMENT A TIME STAMP BY A CERTAIN INTERVAL DEFINED AS TEXT
  ! -------------------------------------------------------------
  FUNCTION IncrementTimeStamp_IntervalInText(TimeStamp,cInterval,NumberOfIntervals) RESULT(IncrementedTimeStamp)
    CHARACTER(LEN=*),INTENT(IN)       :: TimeStamp
    CHARACTER(LEN=*),INTENT(IN)       :: cInterval
    INTEGER,INTENT(IN),OPTIONAL       :: NumberOfIntervals
    CHARACTER(LEN=f_iTimeStampLength) :: IncrementedTimeStamp

    !Local variables
    INTEGER :: Interval_InMinutes,iStat
    REAL(8) :: rDeltaT

    CALL CTimeStep_To_RTimeStep(cInterval,rDeltaT,Interval_InMinutes,iStat) 
    IF (iStat .NE. 0) THEN
        IncrementedTimeStamp =''
        RETURN
    END IF
    IncrementedTimeStamp = IncrementTimeStamp_IntervalInMinutes(TimeStamp,Interval_InMinutes,NumberOfIntervals)

  END FUNCTION IncrementTimeStamp_IntervalInText


  ! -------------------------------------------------------------
  ! --- FUNCTION TO INCREMENT A TIME STAMP BY A CERTAIN NUMBER OF MINUTES
  ! -------------------------------------------------------------
  FUNCTION IncrementTimeStamp_IntervalInMinutes(TimeStamp,Interval_InMinutes,NumberOfIntervals) RESULT(IncrementedTimeStamp)
    CHARACTER(LEN=*),INTENT(IN)       :: TimeStamp
    INTEGER,INTENT(IN)                :: Interval_InMinutes
    INTEGER,INTENT(IN),OPTIONAL       :: NumberOfIntervals
    CHARACTER(LEN=f_iTimeStampLength) :: IncrementedTimeStamp

    !Local variables
    INTEGER :: Sign,LocalMinutes,JulianDate,MinutesAfterMidnight,EndJulianDate,EndMinutesAfterMidnight,LocalNumberOfIntervals

    !Initialize
    LocalNumberOfIntervals=1  ;  IF (PRESENT(NumberOfIntervals)) LocalNumberOfIntervals=NumberOfIntervals

    !Convert TimeStamp to integer JulianDate and MinutesAfterMidnight
    CALL TimeStampToJulianDateAndMinutes(TimeStamp,JulianDate,MinutesAfterMidnight)

    !Increment Julian date and minutes past the midnight
    Sign=1
    LocalMinutes=Interval_InMinutes
    IF (Interval_InMinutes.LT.0) THEN
      Sign=-1
      LocalMinutes=ABS(Interval_InMinutes)
    END IF
    CALL IncrementJulianDateAndMinutesAfterMidnight(LocalMinutes,Sign*LocalNumberOfIntervals,JulianDate,MinutesAfterMidnight,EndJulianDate,EndMinutesAfterMidnight)
    JulianDate           = EndJulianDate
    MinutesAfterMidnight = EndMinutesAfterMidnight

    !Convert integer JulianDate and MinutesAfterMidnight to TimeStamp
    IncrementedTimeStamp=JulianDateAndMinutesToTimeStamp(JulianDate,MinutesAfterMidnight)

  END FUNCTION IncrementTimeStamp_IntervalInMinutes


  ! -------------------------------------------------------------
  ! --- SUBROUTINE TO INCREMENT A JULIAN DATE AND MINUTES-AFTER-MIDNIGHT BY A CERTAIN NUMBER OF MINUTES
  ! -------------------------------------------------------------
  SUBROUTINE IncrementJulianDateAndMinutesAfterMidnight(Interval_InMinutes,NumberOfIntervals,iBeginJulianDate,iBeginMinutesAfterMidnight,iEndJulianDate,iEndMinutesAfterMidnight)
    INTEGER,INTENT(IN)  :: Interval_InMinutes,NumberOfIntervals,iBeginJulianDate,iBeginMinutesAfterMidnight
    INTEGER,INTENT(OUT) :: iEndJulianDate,iEndMinutesAfterMidnight

    !Local variables
    INTEGER           :: NDays,NMinutes,AllMinutes,iDay,iMonth,iYear,NYears,NMonths
    LOGICAL           :: lLastDay
    INTEGER,PARAMETER :: DaysInMonth(12) = (/31,29,31,30,31,30,31,31,30,31,30,31/)

    !Initialize
    iEndJulianDate           = iBeginJulianDate
    iEndMinutesAfterMidnight = iBeginMinutesAfterMidnight

    !Increment
    SELECT CASE (Interval_InMinutes)
      !Interval is less than or equal to a week
      CASE (:10080)
        !Amount of minutes to increment
        AllMinutes = Interval_InMinutes * NumberOfIntervals

        !Number of days
        NDays = AllMinutes / 1440

        !Number of minutes
        NMinutes = AllMinutes - (NDays * 1440)

        !Incremented values
        iEndJulianDate           = iBeginJulianDate + NDays
        iEndMinutesAfterMidnight = iBeginMinutesAfterMidnight + NMinutes

        !Make sure MinutesAfterMidnight is okay
        IF (iEndMinutesAfterMidnight .GT. 1440) THEN
          iEndJulianDate           = iEndJulianDate + 1
          iEndMinutesAfterMidnight = iEndMinutesAfterMidnight - 1440
        ELSEIF (iEndMinutesAfterMidnight .LT. 1) THEN
          iEndJulianDate           = iEndJulianDate - 1
          iEndMinutesAfterMidnight = 1440 + iEndMinutesAfterMidnight
        END IF

      !Interval is month or year
      CASE (40320:)
        !Find day, month, year of beginning Julian date
        CALL JulianDateToDayMonthYear(iBeginJulianDate,iDay,iMonth,iYear)

        !Are we at the last day of month?
        lLastDay = .FALSE.
        SELECT CASE (iMonth)
          CASE (1,3,5,7,8,10,12)
            IF (iDay .EQ. 31) lLastDay = .TRUE.
          CASE (4,6,9,11)
            IF (iDay .EQ. 30) lLastDay = .TRUE.
          CASE (2)
            IF (IsLeapYear(iYear)) THEN
              IF (iDay .EQ. 29) lLastDay = .TRUE.
            ELSE
              IF (iDay .EQ. 28) lLastDay = .TRUE.
            END IF
        END SELECT

        !Find number of years and months to increment
        IF (Interval_InMinutes.GE.40320  .AND.  Interval_InMinutes.LE.44640) THEN
          NYears  = NumberOfIntervals / 12
          NMonths = NumberOfIntervals - NYears*12
        ELSE
          NYears  = NumberOfIntervals
          NMonths = 0
        END IF

        !Now, increment
        iYear  = iYear + NYears
        iMonth = iMonth + NMonths

        !Make sure month is okay
        IF (iMonth .GT. 12) THEN
          iYear  = iYear + 1
          iMonth = iMonth - 12
        ELSEIF (iMonth .LT. 1) THEN
          iYear  = iYear - 1
          iMonth = 12 + iMonth
        END IF

        !Set the day properly
        IF (lLastDay) THEN
          IF (iBeginMinutesAfterMidnight .EQ. 1440) THEN
            IF (iMonth .EQ. 2) THEN
              IF (IsLeapYear(iYear)) THEN
                iDay = 29
              ELSE
                iDay = 28
              END IF
            ELSE
              iDay = DaysInMonth(iMonth)
            END IF
          END IF
        END IF

        !If incremented month is 2, make sure that day is not greater than 28 or 29
        IF (iMonth .EQ. 2) THEN
          IF (iDay .GT. 28) THEN
            IF (IsLeapYear(iYear)) THEN
              iDay = 29
            ELSE
              iDay = 28
            END IF
          END IF
        END IF

        !Now compute ending Julian Date
        CALL DayMonthYearToJulianDate(iDay,iMonth,iYear,iEndJulianDate)
        iEndMinutesAfterMidnight = iBeginMinutesAfterMidnight

    END SELECT

  END SUBROUTINE IncrementJulianDateAndMinutesAfterMidnight




!////////////////////////////////////////////////////////////////////////////////
!////////////////////////////////////////////////////////////////////////////////
!////////////////////////////////////////////////////////////////////////////////
!                     METHODS FOR TIME SERIES DATA
!////////////////////////////////////////////////////////////////////////////////
!////////////////////////////////////////////////////////////////////////////////
!////////////////////////////////////////////////////////////////////////////////

  ! -------------------------------------------------------------
  ! --- SET SIMULATION TIME STEP LENGTH
  ! -------------------------------------------------------------
  SUBROUTINE SetSimulationTimeStep(DELTAT_InMinutes)
    INTEGER,INTENT(IN)::DELTAT_InMinutes

    SimulationTimeStep_InMinutes=DELTAT_InMinutes

  END SUBROUTINE SetSimulationTimeStep


  ! -------------------------------------------------------------
  ! --- SET THE CACHE SIZE FOR THE TIME SERIES DATA OUTPUT
  ! -------------------------------------------------------------
  SUBROUTINE SetCacheLimit(Cache)
    INTEGER,INTENT(IN)::Cache

    CacheLimit=Cache

  END SUBROUTINE SetCacheLimit


  ! -------------------------------------------------------------
  ! --- GET THE CACHE SIZE FOR THE TIME SERIES DATA OUTPUT
  ! -------------------------------------------------------------
  FUNCTION GetCacheLimit() RESULT(iCache)
    INTEGER :: iCache

    iCache = CacheLimit

  END FUNCTION GetCacheLimit


  ! -------------------------------------------------------------
  ! --- SET THE NumberOfDataBatch, NumberOfDataRows AND NumberOfDataColumns FOR STORAGE OF TIME SERIES DATA BEFORE PRINT-OUT
  ! -------------------------------------------------------------
  SUBROUTINE SetTSDCacheSize(FileName            , &
                             ValuesForOutput     , &
                             NumberOfDataBatch   , &
                             NumberOfDataRows    , &
                             NumberOfDataColumns , &
                             NColumnsOfData      , &
                             NRowsOfData         , &
                             TimeArray           )
    CHARACTER(LEN=*),INTENT(IN)           :: FileName
    REAL(8),ALLOCATABLE                   :: ValuesForOutput(:,:,:)
    INTEGER,INTENT(OUT)                   :: NumberOfDataBatch,NumberOfDataRows,NumberOfDataColumns
    INTEGER,INTENT(IN)                    :: NColumnsOfData
    INTEGER,OPTIONAL,INTENT(IN)           :: NRowsOfData
    CHARACTER(LEN=*),OPTIONAL,ALLOCATABLE :: TimeArray(:)

    !Local variables
    CHARACTER(LEN=ModNAmeLen+15) :: ThisProcedure = ModName // 'SetTSDCacheSize'
    INTEGER                      :: nbatch,nrow,ncolumn,ErrorCode

    !Set nrow
    nrow=1  !Default
    IF (PRESENT(NRowsOfData)) nrow=NRowsOfData

    !Identify the size of storage array
    ncolumn=NColumnsOfData
    IF (nrow*ncolumn.GT.CacheLimit) THEN
      nbatch=1
    ELSE
      nbatch=CacheLimit/(nrow*ncolumn)
    END IF

    !Check if the storage arrays are already defined
    IF (ALLOCATED(ValuesForOutput)) THEN
      DEALLOCATE(ValuesForOutput)
      IF (PRESENT(TimeArray)) DEALLOCATE (TimeArray)
    END IF

    !Allocate memory for the data storage array
    ALLOCATE (ValuesForOutput(nrow,ncolumn,nbatch),STAT=ErrorCode)
    IF (ErrorCode.NE.0) CALL DefaultLogger%LogMessage('Error in allocating data storage array for file '//TRIM(FileName),f_iFatal,ThisProcedure)

    !Allocate memory for the time storage array
    IF (PRESENT(TimeArray)) THEN
      ALLOCATE (TimeArray(nbatch),STAT=ErrorCode)
      IF (ErrorCode.NE.0) CALL DefaultLogger%LogMessage('Error in allocating time storage array for file '//TRIM(FileName),f_iFatal,ThisProcedure)
    END IF

    !Set the data fields
    NumberOfDataBatch=nbatch
    NumberOfDataRows=nrow
    NumberOfDataColumns=ncolumn

  END SUBROUTINE SetTSDCacheSize


  ! -------------------------------------------------------------
  ! --- MODIFY THE TIME SERIES RATE TYPE INPUT DATA SO THAT ITS TIME UNIT IS CONSISTENT WITH SIMULATION TIME STEP
  ! --- Note1: Except from land use areas, all other timeseries input data is 1D; i.e. r(1,n)
  ! ---        Land use areas are not rate type data, so rate type will never be applied to a 2D timeseries input data
  ! --- Note2: Either ConversionFactor or DataInterval and LastDataDate are supposed to be provided, but not both
  ! ---        In modern IWFM models, ConversionFactor is never provided
  ! -------------------------------------------------------------
  SUBROUTINE AdjustRateTypeData(r,RateTypeDataArray,rConversionFactor,iDataInterval,cLastDataDate)
    REAL(8),INTENT(INOUT)                                 :: r(:,:)
    LOGICAL,INTENT(IN)                                    :: RateTypeDataArray(:)
    REAL(8),OPTIONAL,INTENT(IN)                           :: rConversionFactor     !In this case the conversion factor is supplied directly
    INTEGER,OPTIONAL,INTENT(IN)                           :: iDataInterval         !In this case the time step length in minutes and
    CHARACTER(LEN=f_iTimeStampLength),OPTIONAL,INTENT(IN) :: cLastDataDate         ! the date of last data read are supplied as character

    !Local variables
    INTEGER                           :: nrow,ncol
    REAL(8)                           :: r1d(SIZE(r,DIM=1)*SIZE(r,DIM=2))
    REAL(8)                           :: rFactor
    CHARACTER(LEN=f_iTimeStampLength) :: cTimeStampBegin

    !Initialize
    nrow = SIZE(r,DIM=1)
    ncol = SIZE(r,DIM=2)

    !Calculate conversion factor if necessary
    IF (PRESENT(rConversionFactor)) THEN        !Conversion factor is supplied directly
        rFactor = 1D0 / rConversionFactor
    ELSEIF (PRESENT(iDataInterval) .AND. PRESENT(cLastDataDate)) THEN !Time step length and the date of last data read are supplied
        IF (iDataInterval .EQ. 0) THEN
            rFactor = 1D0
      ELSE
        !Decrement the time stamp of the data last read by the interval minutes
            cTimeStampBegin = IncrementTimeStamp_IntervalInMinutes(cLastDataDate,-iDataInterval)
        !Compute Factor
            rFactor = 1D0 / REAL(NPeriods(SimulationTimeStep_InMinutes,cTimeStampBegin,cLastDataDate),8)
      END IF
    END IF

    !Convert
    SELECT CASE (SIZE(RateTypeDataArray))
      CASE (1)
            IF (RateTypeDataArray(1)) r = r  * rFactor

      CASE DEFAULT
            r1d = PACK(TRANSPOSE(r),MASK=.TRUE.)
            WHERE (RateTypeDataArray) r1d = r1d * rFactor
            r = RESHAPE(r1d,[nrow,ncol],ORDER=[2,1])
    END SELECT

  END SUBROUTINE AdjustRateTypeData


   

!////////////////////////////////////////////////////////////////////////////////
!////////////////////////////////////////////////////////////////////////////////
!////////////////////////////////////////////////////////////////////////////////
!                  MISCELLENEOUS METHODS FOR TIME RELATED DATA
!////////////////////////////////////////////////////////////////////////////////
!////////////////////////////////////////////////////////////////////////////////
!////////////////////////////////////////////////////////////////////////////////

  ! -------------------------------------------------------------
  ! --- FUNCTION TO TEST LESS THAN (.LE.) COMPARISON B/W TWO TIME UNITS
  ! -------------------------------------------------------------
  FUNCTION TimeUnit_CheckForLessThanOrEqualTo(TimeUnit1,TimeUnit2) RESULT(lResult)
    CHARACTER(LEN=*),INTENT(IN) :: TimeUnit1,TimeUnit2
    LOGICAL                     :: lResult

    !Local variables
    INTEGER :: TimeUnit1_InMinutes,TimeUnit2_InMinutes
    REAL(8) :: rDummy

    !Convert to minutes
    CALL CTimeStep_To_RTimeStep(TimeUnit1,rDummy,TimeUnit1_InMinutes)
    CALL CTimeStep_To_RTimeStep(TimeUnit2,rDummy,TimeUnit2_InMinutes)

    !Compare
    IF (TimeUnit1_InMinutes .LE. TimeUnit2_InMinutes) THEN
        lResult = .TRUE.
    ELSE
        lResult = .FALSE.
    END IF

  END FUNCTION TimeUnit_CheckForLessThanOrEqualTo


  ! -------------------------------------------------------------
  ! --- FUNCTION TO TEST LESS THAN (.LT.) COMPARISON B/W TWO TIME STAMPS
  ! -------------------------------------------------------------
  FUNCTION CheckForLessThan(TimeStamp1,TimeStamp2) RESULT(TestResult)
    CHARACTER(LEN=f_iTimeStampLength),INTENT(IN) :: TimeStamp1,TimeStamp2
    LOGICAL                                      :: TestResult

    !Local variables
    INTEGER::JulianDate1,MinutesAfterMidnight1,JulianDate2,MinutesAfterMidnight2

    !Initialize
    TestResult=.FALSE.

    !Convert time stamps to equivalent Julain dates and minutes
    CALL TimeStampToJulianDateAndMinutes(TimeStamp1,JulianDate1,MinutesAfterMidnight1)
    CALL TimeStampToJulianDateAndMinutes(TimeStamp2,JulianDate2,MinutesAfterMidnight2)

    !Compare
    IF (JulianDate1.LT.JulianDate2) THEN
      TestResult=.TRUE.
    ELSEIF (JulianDate1.EQ.JulianDate2) THEN
      IF (MinutesAfterMidnight1.LT.MinutesAfterMidnight2) TestResult=.TRUE.
    END IF

  END FUNCTION CheckForLessThan


  ! -------------------------------------------------------------
  ! --- FUNCTION TO TEST GREATER THAN (.GT.) COMPARISON B/W TWO TIME STAMPS
  ! -------------------------------------------------------------
  FUNCTION CheckForGreaterThan(TimeStamp1,TimeStamp2) RESULT(TestResult)
    CHARACTER(LEN=f_iTimeStampLength),INTENT(IN) :: TimeStamp1,TimeStamp2
    LOGICAL                                      :: TestResult

    !Local variables
    INTEGER::JulianDate1,MinutesAfterMidnight1,JulianDate2,MinutesAfterMidnight2

    !Initialize
    TestResult=.FALSE.

    !Convert time stamps to equivalent Julain dates and minutes
    CALL TimeStampToJulianDateAndMinutes(TimeStamp1,JulianDate1,MinutesAfterMidnight1)
    CALL TimeStampToJulianDateAndMinutes(TimeStamp2,JulianDate2,MinutesAfterMidnight2)

    !Compare
    IF (JulianDate1.GT.JulianDate2) THEN
      TestResult=.TRUE.
    ELSEIF (JulianDate1.EQ.JulianDate2) THEN
      IF (MinutesAfterMidnight1.GT.MinutesAfterMidnight2) TestResult=.TRUE.
    END IF

  END FUNCTION CheckForGreaterThan


  ! -------------------------------------------------------------
  ! --- FUNCTION TO TEST GREATER THAN OR EQUAL TO (.GE.) COMPARISON B/W TWO TIME STAMPS
  ! -------------------------------------------------------------
  FUNCTION CheckForGreaterThanOrEqualTo(TimeStamp1,TimeStamp2) RESULT(TestResult)
    CHARACTER(LEN=f_iTimeStampLength),INTENT(IN) :: TimeStamp1,TimeStamp2
    LOGICAL                                      :: TestResult

    !Local variables
    INTEGER :: JulianDate1,MinutesAfterMidnight1,JulianDate2,MinutesAfterMidnight2

    !Initialize
    TestResult = .FALSE.

    !Convert time stamps to equivalent Julain dates and minutes
    CALL TimeStampToJulianDateAndMinutes(TimeStamp1,JulianDate1,MinutesAfterMidnight1)
    CALL TimeStampToJulianDateAndMinutes(TimeStamp2,JulianDate2,MinutesAfterMidnight2)

    !Compare
    IF (JulianDate1 .GE. JulianDate2) THEN
        TestResult = .TRUE.
    END IF

  END FUNCTION CheckForGreaterThanOrEqualTo


  ! -------------------------------------------------------------
  ! --- FUNCTION TO COMPUTE THE NUMBER OF PERIODS BETWEEN TWO TIME STAMPS WHEN INTERVAL IS GIVEN IN TEXT
  ! -------------------------------------------------------------
  FUNCTION NPeriodsBetweenTimeStamps_IntervalInText(cInterval,cBeginTimeStamp,cEndTimeStamp) RESULT(iNPeriod)
    CHARACTER(LEN=*),INTENT(IN) :: cInterval,cBeginTimeStamp,cEndTimeStamp
    INTEGER                     :: iNPeriod

    !Local variables
    INTEGER :: iDeltaT_InMinutes,iStat
    REAL(8) :: rDeltaT
    
    !Convert time interval in text to minutes
    CALL CTimeStep_To_RTimeStep(cInterval,rDeltaT,iDeltaT_InMinutes,iStat)
    IF (iStat .NE. 0) THEN
        iNPeriod = -1
        RETURN
    END IF

    !Now compute number of interval between two time stamps
    iNPeriod = NPeriodsBetweenTimeStamps_IntervalInMinutes(iDeltaT_InMinutes,cBeginTimeStamp,cEndTimeStamp)

  END FUNCTION NPeriodsBetweenTimeStamps_IntervalInText


  ! -------------------------------------------------------------
  ! --- FUNCTION TO COMPUTE THE NUMBER OF PERIODS BETWEEN TWO TIME STAMPS
  ! --- Note: Adopted from HEC-DSS library (Can Dogrul - 4/7/2011)
  ! -------------------------------------------------------------
  FUNCTION NPeriodsBetweenTimeStamps_IntervalInMinutes(iDELTAT_InMinutes,cBeginTimeStamp,cEndTimeStamp) RESULT(iNPeriod)
    INTEGER,INTENT(IN)          :: iDELTAT_InMinutes
    CHARACTER(LEN=*),INTENT(IN) :: cBeginTimeStamp,cEndTimeStamp
    INTEGER                     :: iNPeriod

    !Local variables
    INTEGER                           :: iBeginJulianDate,iEndJulianDate,iBeginMinutesAfterMidnight,iEndMinutesAfterMidnight, &
                                         iBeginYear,iBeginMonth,iBeginDay,iEndYear,iEndMonth,iEndDay
    CHARACTER(LEN=f_iTimeStampLength) :: cTempTimeStamp

    !Find corresponding Julian dates and minutes after midnight
    CALL TimeStampToJulianDateAndMinutes(cBeginTimeStamp,iBeginJulianDate,iBeginMinutesAfterMidnight)
    CALL TimeStampToJulianDateAndMinutes(cEndTimeStamp,iEndJulianDate,iEndMinutesAfterMidnight)

    !If interval is greater than or equal to a month, find corresponding day, month and year
    IF (iDELTAT_InMinutes .GE. 40320) THEN
        !Find corresponding day, month, year
        CALL JulianDateToDayMonthYear(iBeginJulianDate,iBeginDay,iBeginMonth,iBeginYear)
        CALL JulianDateToDayMonthYear(iEndJulianDate,iEndDay,iEndMonth,iEndYear)
    END IF

    !Compute number of periods between two time stamps
    IF (iDELTAT_InMinutes.GE.40320  .AND.  iDELTAT_InMinutes.LE.44640) THEN
        !Monthly interval
        iNPeriod       = ((iEndYear-iBeginYear) * 12) + (iEndMonth-iBeginMonth) + ((iEndDay-iBeginDay) / 27)
        cTempTimeStamp = IncrementTimeStamp_IntervalInMinutes(cBeginTimeStamp,iDELTAT_InMinutes,iNPeriod)
        IF (cTempTimeStamp .TSGT. cEndTimeStamp) iNPeriod = iNPeriod - 1
    ELSE IF (iDELTAT_InMinutes .GE. 525600) THEN
        !Yearly interval
        iNPeriod       = (iEndYear-iBeginYear) + (((iEndMonth-iBeginMonth) + (iEndDay-iBeginDay) / 28) / 12)
        cTempTimeStamp = IncrementTimeStamp_IntervalInMinutes(cBeginTimeStamp,iDELTAT_InMinutes,iNPeriod)
        IF (cTempTimeStamp .TSGT. cEndTimeStamp) iNPeriod = iNPeriod - 1
    ELSE
        !Otherwise
        iNPeriod = (((iEndJulianDate-iBeginJulianDate)*1440) + (iEndMinutesAfterMidnight-iBeginMinutesAfterMidnight)) / iDELTAT_InMinutes
    END IF

  END FUNCTION NPeriodsBetweenTimeStamps_IntervalInMinutes


  ! -------------------------------------------------------------
  ! --- FUNCTION TO COMPUTE THE NUMBER OF PERIODS BETWEEN TWO TIMES
  ! -------------------------------------------------------------
  FUNCTION NPeriodsBetweenTimes(DELTAT,BeginTime,EndTime) RESULT(NPeriod)
    REAL(8),INTENT(IN)::DELTAT,BeginTime,EndTime
    INTEGER::NPeriod

    !Local variables
    REAL(8) :: rNPeriod

    !Compute number of periods between two times; a whole number but for round-off counts as that number (0.3/0.1 = 2.9999999999999996 is 3)
    rNPeriod = (EndTime-BeginTime) / DELTAT
    IF (ABS(rNPeriod-ANINT(rNPeriod)) .LT. 1D-6) THEN
        NPeriod = NINT(rNPeriod)
    ELSE
        NPeriod = INT(rNPeriod)
    END IF

  END FUNCTION NPeriodsBetweenTimes


!------------------------------------------------------------------------------------

! *************************************************************
! *************************************************************
! **** TIME STEP CONVERSION METHODS
! *************************************************************
! *************************************************************

  ! -------------------------------------------------------------
  ! --- CONVERT CHARACTER TIME STEP TO MINUTES AND REAL NUMBER TIME STEP
  ! -------------------------------------------------------------
  SUBROUTINE CTimeStep_To_RTimeStep(UNITT,DELTAT,DELTAT_InMinutes,iStat)
    CHARACTER(LEN=*),INTENT(IN)  :: UNITT
    REAL(8),INTENT(OUT)          :: DELTAT
    INTEGER,INTENT(OUT)          :: DELTAT_InMinutes
    INTEGER,OPTIONAL,INTENT(OUT) :: iStat

    !Local variables
    CHARACTER(LEN=ModNameLen+22) :: Thisprocedure = ModName // 'CTimeStep_To_RTimeStep'
    INTEGER                      :: TimeStepIndex

    !Initialize
    IF (PRESENT(iStat)) iStat = 0
    DELTAT_InMinutes = 0
    DeltaT           = 1.0 !DELTAT is always 1.0 since the unit includes the time step length, e.g. DELTAT = 1 12HOUR
    
    !Make sure that UNITT entry is a recognized time step
    TimeStepIndex = GetTimeIntervalIndex(UNITT)
    IF (TimeStepIndex .EQ. 0) THEN
      IF (PRESENT(iStat)) THEN
          CALL DefaultLogger%SetLastMessage(TRIM(UNITT)// ' is not a recognized time step',f_iFatal,ThisProcedure)
          iStat = -1
          RETURN
      ELSE
          CALL DefaultLogger%LogMessage(TRIM(UNITT)// ' is not a recognized time step',f_iFatal,ThisProcedure)
      END IF
    END IF

    !Convert time step to Julian date increment "in terms of minutes"
    DELTAT_InMinutes = f_iRecognizedIntervals_InMinutes(TimeStepIndex)

  END SUBROUTINE CTimeStep_To_RTimeStep


  ! -------------------------------------------------------------
  ! --- COMPUTE CONVERSION FACTOR BETWEEN TWO TIME INTERVALS
  ! -------------------------------------------------------------
  FUNCTION TimeIntervalConversion(ToInterval,FromInterval) RESULT(ConversionFactor)
    CHARACTER(LEN=*),INTENT(IN) :: ToInterval,FromInterval
    REAL(8)                     :: ConversionFactor

    !Local variables
    CHARACTER(LEN=ModNameLen+22) :: ThisProcedure = ModName // 'TimeIntervalConversion'
    REAL(8)                      :: DummyReal
    INTEGER                      :: FromInterval_InMinutes,ToInterval_InMinutes,ErrorCode

    !Convert FromInterval to minutes
    CALL CTimeStep_To_RTimeStep(UpperCase(FromInterval),DummyReal,FromInterval_InMinutes,ErrorCode)
    IF (ErrorCode.NE.0) CALL DefaultLogger%LogMessage(TRIM(UpperCase(FromInterval))//' is not a valid time interval!',f_iFatal,ThisProcedure)

    !Convert ToInterval to minutes
    CALL CTimeStep_To_RTimeStep(UpperCase(ToInterval),DummyReal,ToInterval_InMinutes,ErrorCode)
    IF (ErrorCode.NE.0) CALL DefaultLogger%LogMessage(TRIM(UpperCase(ToInterval))//' is not a valid time interval!',f_iFatal,ThisProcedure)

    ConversionFactor = REAL(ToInterval_InMinutes,8)/REAL(FromInterval_InMinutes,8)

 END FUNCTION TimeIntervalConversion


END MODULE
