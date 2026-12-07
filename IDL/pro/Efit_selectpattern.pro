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
; EMsoft:Efit_selectpattern.pro
;--------------------------------------------------------------------------
;
; PROGRAM: Efit_selectpattern.pro
;
;> @author Marc De Graef, Carnegie Mellon University
;
;> @brief bookkeeping for the three-pattern mode.  The Euler angles shown in the
;> refinable parameter table (Efitdata.detphi1, detphi, detphi2) always belong to the
;> currently selected pattern Efitdata.curpat; Efitdata.eulers[0:2,k] holds the Euler
;> angles of pattern k.
;>
;>   Efit_storeEulers           copies detphi1/detphi/detphi2 into eulers[*,curpat]
;>   Efit_showEulers            copies eulers[*,curpat] into detphi1/... and the widgets
;>   Efit_selectpattern, k      makes pattern k the current pattern
;
;> @date 12/04/26 MDG 1.0 original
;--------------------------------------------------------------------------
pro Efit_storeEulers, dummy
common Efit_data_common, Efitdata

Efitdata.eulers[0:2,Efitdata.curpat] = [Efitdata.detphi1, Efitdata.detphi, Efitdata.detphi2]
end

;--------------------------------------------------------------------------
pro Efit_showEulers, dummy
common Efit_widget_common, Efitwidget_s
common Efit_data_common, Efitdata
common FitParameters, nFit, fitName, defValue, fitValue, fitStep, fitOnOff, fitManualStep, fitManualUpDown, fitUserLabel, fitStepLabel, fitOnOffLabel, fitUpLabel, fitDownLabel, fitManualStepLabel, fitIterations

eu = Efitdata.eulers[0:2,Efitdata.curpat]
Efitdata.detphi1 = eu[0]
Efitdata.detphi  = eu[1]
Efitdata.detphi2 = eu[2]
fitValue[5:7] = eu
for i=5,7 do WIDGET_CONTROL, SET_VALUE=string(fitValue[i],FORMAT='(F9.2)'), Efitwidget_s.fitValue[i]
end

;--------------------------------------------------------------------------
pro Efit_selectpattern, k
common Efit_widget_common, Efitwidget_s
common Efit_data_common, Efitdata
common EBSD_EMsoft, MCxtalname, MCmode, nsx, nsy, EkeV, Ehistmin, Ebinsize, depthmax, depthstep, MCsig, MComega, $
                    numEbins, numzbins, accum_e, accum_z, Masterenergyfile, npx, npy, nnE, numset, mLPNH, mLPSH, Masterxtalname, expEBSDpattern, EBSDpattern
common Efit_threepattern_common, expEBSDpatterns, EBSDpatterns

Efit_storeEulers
Efitdata.curpat = k
Efit_showEulers

if (Efitdata.patloaded[k] eq 1) then expEBSDpattern = reform(expEBSDpatterns[*,*,k])
if (n_elements(EBSDpatterns) gt 1) then EBSDpattern = reform(EBSDpatterns[*,*,k])

if (Efitwidget_s.patselect ne 0) then WIDGET_CONTROL, SET_VALUE=k, Efitwidget_s.patselect
Efit_updatePC,/display
Core_Print,'Euler angles and x*, y*, z* now refer to pattern '+string(k+1,format="(I1)")
end
