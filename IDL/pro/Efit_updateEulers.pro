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
; EMsoft:Efit_updateEulers.pro
;--------------------------------------------------------------------------
;
; PROGRAM: Efit_updateEulers.pro
;
;> @author Marc De Graef, Carnegie Mellon University
;
;> @brief update the Euler angles after a pattern center change 
;
;> @date 09/26/22 MDG 1.0 
;> @date 12/04/26 MDG 1.1 uses Efit_PCrotation; updates all three patterns in the three-pattern mode
;--------------------------------------------------------------------------
pro Efit_updateEulers,newx,newy
; A manual pattern center change from (detxpc, detypc) to (newx, newy) causes an apparent 
; pattern rotation; this routine updates the Euler angles to remove that rotation. In the 
; three-pattern mode the Euler angles of all three patterns are updated.

common Efit_widget_common, Efitwidget_s
common Efit_data_common, Efitdata

Efit_storeEulers
if (Efitdata.npat eq 3) then npat = 3 else npat = 1
for k=0,npat-1 do begin
  if (npat eq 3) then Lk = (Efit_PCshift(k, Efitdata.detxpc, Efitdata.detypc, Efitdata.detL))[2] else Lk = Efitdata.detL
  quats = Efit_PCrotation( Efitdata.eulers[0:2,k], newx-Efitdata.detxpc, newy-Efitdata.detypc, Lk, Efitdata.dettheta )
  Efitdata.eulers[0:2,k] = Core_qu2eu( quats )
endfor

Efit_showEulers

end
