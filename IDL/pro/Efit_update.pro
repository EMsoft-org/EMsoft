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
; EMsoft:Efit_update.pro
;--------------------------------------------------------------------------
;
; PROGRAM: Efit_update.pro
;
;> @author Marc De Graef, Carnegie Mellon University
;
;> @brief called by Efit_amoeba; returns dot product or mutual information
;
;> @date 10/20/15 MDG 1.0 first version
;> @date 11/04/15 MDG 1.1 modified to accommodate changes in EMdymod.f90
;> @date 12/04/26 MDG 1.2 uses Efit_simulate, Efit_preprocess and Efit_similarity
;--------------------------------------------------------------------------
function Efit_update, param
;
;------------------------------------------------------------
; common blocks
common Efit_widget_common, Efitwidget_s
common Efit_data_common, Efitdata
common FitParameters, nFit, fitName, defValue, fitValue, fitStep, fitOnOff, fitManualStep, fitManualUpDown, fitUserLabel, fitStepLabel, fitOnOffLabel, fitUpLabel, fitDownLabel, fitManualStepLabel, fitIterations
common EBSD_EMsoft, MCxtalname, MCmode, nsx, nsy, EkeV, Ehistmin, Ebinsize, depthmax, depthstep, MCsig, MComega, $
                    numEbins, numzbins, accum_e, accum_z, Masterenergyfile, npx, npy, nnE, numset, mLPNH, mLPSH, Masterxtalname, expEBSDpattern, EBSDpattern

; unpack the parameter vector (refined parameters in the order of the parameter table);
; parameters that are not refined keep their current value
vals = fitValue
np = 0
for i=0,nFit-1 do begin
  if (fitOnOff[i] eq 1) then begin
    vals[i] = param[np]
    np += 1
  endif
endfor

; the gamma value is used by Efit_preprocess
Efitdata.detgamma = vals[4]
Efitdata.quaternion = Core_eu2qu( vals[5:7] )

; compute the pattern (fpar/ipar setup and call_external are in Efit_simulate)
EBSDpattern = Efit_simulate(vals[2], vals[3], vals[0], vals[1], vals[8], Efitdata.quaternion)
cval = Efit_similarity(Efit_preprocess(EBSDpattern), expEBSDpattern)

fitIterations += 1L
fitValue = vals
for i=0,nFit-1 do WIDGET_CONTROL, set_value=string(fitValue[i],format="(F9.2)"), Efitwidget_s.fitValue[i]
WIDGET_CONTROL, set_value=string(cval,FORMAT="(F12.6)"), Efitwidget_s.progress

Efit_showpattern

return, -cval
end
