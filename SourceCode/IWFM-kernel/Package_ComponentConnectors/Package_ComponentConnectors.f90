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
MODULE Package_ComponentConnectors
  USE StrmLakeConnector
  USE Class_StrmGWConnector
  USE LakeGWConnector
  USE SupplyDestinationConnector  , ONLY: SupplyType                              , &
                                          SupplyDestinationConnectorType          , &
                                          SupplyToDestinationType                 , &
                                          DestinationToSupplyType                 , &
                                          Supply_New                              , &
                                          Supply_GetDestination                   , &
                                          Supply_GetPurpose                       , &
                                          Supply_GetPurpose_Values                , &
                                          Supply_GetSupply                        , &
                                          Supply_GetSupply_Values                 , &
                                          Supply_SetIrigFracsRead                 , &
                                          Supply_SetSupplySpecs                   , &
                                          Supply_CheckSupplyDestinationConnection , &
                                          Supply_CheckConnection_Values           , &
                                          Supply_ResetIrigFracs                   
  IMPLICIT NONE
  
  
  PUBLIC
  
END MODULE