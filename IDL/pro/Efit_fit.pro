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
; EMsoft:Efit_fit.pro
;--------------------------------------------------------------------------
;
; PROGRAM: Efit_fit.pro
;
;> @author Marc De Graef, Carnegie Mellon University
;
;> @brief actual fitting routine; sets up the run, then calls Efit_amoeba.
;
;> @date 10/20/15 MDG 1.0 first version
;> @date 12/04/26 MDG 1.1 best point re-evaluated after the fit; status keyword for Efit_amoeba
;> @date 12/06/26 MDG 1.2 cval and status output keywords (used by Efit_altfit)
;--------------------------------------------------------------------------
pro Efit_fit, dummy, cval=cval, status=status
;
;------------------------------------------------------------
; common blocks
common Efit_widget_common, Efitwidget_s
common Efit_data_common, Efitdata
common FitParameters, nFit, fitName, defValue, fitValue, fitStep, fitOnOff, fitManualStep, fitManualUpDown, fitUserLabel, fitStepLabel, fitOnOffLabel, fitUpLabel, fitDownLabel, fitManualStepLabel, fitIterations
common EBSD_EMsoft, MCxtalname, MCmode, nsx, nsy, EkeV, Ehistmin, Ebinsize, depthmax, depthstep, MCsig, MComega, $
                    numEbins, numzbins, accum_e, accum_z, Masterenergyfile, npx, npy, nnE, numset, mLPNH, mLPSH, Masterxtalname, expEBSDpattern, EBSDpattern
common Efitdisplaycommon, mask, maskready, expvector

t1 = systime(1)
fitIterations = 0L
maskready = 0

; starting values
fitValue[0] = Efitdata.detL
fitValue[1] = Efitdata.detomega
fitValue[2] = Efitdata.detxpc
fitValue[3] = Efitdata.detypc
fitValue[4] = Efitdata.detgamma
fitValue[5] = Efitdata.detphi1
fitValue[6] = Efitdata.detphi
fitValue[7] = Efitdata.detphi2
fitValue[8] = Efitdata.dettheta

; parameter vector and step sizes
pa = !NULL
scl = !NULL
for i=0,nFit-1 do begin
  if (fitOnOff[i] ne 0) then begin
    pa = [pa, fitValue[i]]
    scl = [scl, fitStep[i]]
  endif
endfor
if (n_elements(pa) eq 0) then begin
  Core_Print,'No refinable parameters selected; set at least one Refine? flag to Yes'
  status = -3
  return
endif

Efit_opencancelwidget

ftol=2.0e-6
fmin=Efit_amoeba(ftol,function_name='Efit_update', function_value=fv, ncalls=iter, nmax=500, p0=pa, scale=scl, status=status)

; evaluate at the best point so that the stored values and the display correspond to it
fbest = Efit_update(fmin)
cval = -fbest
Efit_fitreport, status, t1, iter, cval

; and copy the results back
Efitdata.detL = fitValue[0]
Efitdata.detomega = fitValue[1]
Efitdata.detxpc = fitValue[2]
Efitdata.detypc = fitValue[3]
Efitdata.detgamma = fitValue[4]
Efitdata.detphi1 = fitValue[5]
Efitdata.detphi = fitValue[6]
Efitdata.detphi2 = fitValue[7]
Efitdata.dettheta = fitValue[8]
Efit_storeEulers

Efit_updatePC,/display

WIDGET_CONTROL, Efitwidget_s.cancelwidget, /DESTROY

end
