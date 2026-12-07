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
; EMsoft:Efit_constrainedupdate3.pro
;--------------------------------------------------------------------------
;
; PROGRAM: Efit_constrainedupdate3.pro
;
;> @author Marc De Graef, Carnegie Mellon University
;
;> @brief objective function for the constrained simultaneous fit of three patterns
;
;> @details A change of the pattern center causes an apparent rotation of each pattern;
;> in the constrained mode this apparent rotation is removed for each of the three
;> patterns (Efit_PCrotation), so that the fit only updates the shared parameters
;> (L, omega, xpc, ypc, gamma, theta); the Euler angles follow from the starting Euler
;> angles and the pattern center change.  The parameter vector contains only the
;> refined shared parameters, in the order L, omega, xpc, ypc, gamma, theta.
;
;> @date 12/04/26 MDG 1.0 original, based on Efit_constrainedupdate.pro
;--------------------------------------------------------------------------
function Efit_constrainedupdate3, param
;
;------------------------------------------------------------
; common blocks
common Efit_widget_common, Efitwidget_s
common Efit_data_common, Efitdata
common FitParameters, nFit, fitName, defValue, fitValue, fitStep, fitOnOff, fitManualStep, fitManualUpDown, fitUserLabel, fitStepLabel, fitOnOffLabel, fitUpLabel, fitDownLabel, fitManualStepLabel, fitIterations
common EBSD_EMsoft, MCxtalname, MCmode, nsx, nsy, EkeV, Ehistmin, Ebinsize, depthmax, depthstep, MCsig, MComega, $
                    numEbins, numzbins, accum_e, accum_z, Masterenergyfile, npx, npy, nnE, numset, mLPNH, mLPSH, Masterxtalname, expEBSDpattern, EBSDpattern
common Efit_threepattern_common, expEBSDpatterns, EBSDpatterns
; starting pattern centers [xpc,ypc,L] of the three patterns and starting Euler angles
common constrainedparameters3, c3_pc0, c3_eu0

; unpack the parameter vector
shared = [0,1,2,3,4,8]
vals = fitValue
np = 0
foreach i, shared do begin
  if (fitOnOff[i] eq 1) then begin
    vals[i] = param[np]
    np += 1
  endif
endforeach

Efitdata.detgamma = vals[4]

cv = fltarr(3)
eu = fltarr(3,3)
for k=0,2 do begin
  pc = Efit_PCshift(k, vals[2], vals[3], vals[0], vals[8])
  quats = Efit_PCrotation( c3_eu0[0:2,k], pc[0]-c3_pc0[0,k], pc[1]-c3_pc0[1,k], pc[2], vals[8] )
  eu[0:2,k] = Core_qu2eu(quats)
  pat = Efit_simulate(pc[0], pc[1], pc[2], vals[1], vals[8], quats)
  EBSDpatterns[*,*,k] = pat
  cv[k] = Efit_similarity(Efit_preprocess(pat), reform(expEBSDpatterns[*,*,k]))
endfor
cval = mean(cv)
EBSDpattern = reform(EBSDpatterns[*,*,Efitdata.curpat])

; store the current values and update the display
fitIterations += 1L
fitValue[shared] = vals[shared]
Efitdata.eulers = eu
fitValue[5:7] = eu[0:2,Efitdata.curpat]
for i=0,nFit-1 do WIDGET_CONTROL, set_value=string(fitValue[i],format="(F9.2)"), Efitwidget_s.fitValue[i]
WIDGET_CONTROL, set_value=string(cval,cv,FORMAT="(F10.6,' (',F8.5,',',F8.5,',',F8.5,')')"), Efitwidget_s.progress

Efit_showpattern

return, -cval
end
