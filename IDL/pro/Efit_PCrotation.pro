;
; Copyright (c) 2013-2025, Marc De Graef Research Group/Carnegie Mellon University
; All rights reserved.
;
; Redistribution and use in source and binary forms, with or without modification, are 
; permitted provided that the following conditions are met:
;
;     - Redistributions of source code must retain the above copyright notice, this list 
;        of conditions and the following disclaimer.
;     - Redistributions in binary form must reproduce the above copyright notice, this 
;        list of conditions and the following disclaimer in the documentation and/or 
;        other materials provided with the distribution.
;     - Neither the names of Marc De Graef, Carnegie Mellon University nor the names 
;        of its contributors may be used to endorse or promote products derived from 
;        this software without specific prior written permission.
;
; THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" 
; AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE 
; IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE 
; ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE 
; LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL 
; DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR 
; SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER 
; CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, 
; OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE 
; USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
; ###################################################################
;--------------------------------------------------------------------------
; EMsoft:Efit_PCrotation.pro
;--------------------------------------------------------------------------
;
; PROGRAM: Efit_PCrotation.pro
;
;> @author Marc De Graef, Carnegie Mellon University
;
;> @brief A change of the pattern center causes an apparent rotation of the pattern;
;> this routine returns the orientation quaternion that removes that apparent rotation
;
;> @param eu Euler angles [degrees] before the pattern center change
;> @param dxpc, dypc change in the pattern center coordinates [pixels]
;> @param L scintillator distance [micron]
;> @param theta detector tilt angle [degrees]
;> @return 4-element orientation quaternion
;
;> @date 12/04/26 MDG 1.0 extracted from Efit_constrainedupdate.pro and Efit_updateEulers.pro
;--------------------------------------------------------------------------
function Efit_PCrotation, eu, dxpc, dypc, L, theta
;
;------------------------------------------------------------
; common blocks
common Efit_data_common, Efitdata

alpha = !pi*0.5+(theta-Efitdata.detMCsig)*!dtor
dx = dxpc * Efitdata.detdelta / L
dy = dypc * Efitdata.detdelta / L
quat = Core_eu2qu( eu )
if ((dx eq 0.0) and (dy eq 0.0)) then return, float(reform(quat,4))

rho = sqrt( dx^2+dy^2 )
n = [dx*cos(alpha),-dy,-dx*sin(alpha)]/rho
rho = sqrt(1.D0+dx^2+dy^2)
omega = acos(1.D0/rho)
qu = Core_ax2qu( [ n[0], n[1], n[2], omega ] )

return, float(reform(Core_quatmult(quat,qu),4))
end
