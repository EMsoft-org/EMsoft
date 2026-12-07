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
; EMsoft:Efit_altfit.pro
;--------------------------------------------------------------------------
;
; PROGRAM: Efit_altfit.pro
;
;> @author Marc De Graef, Carnegie Mellon University
;
;> @brief alternating fit: orientation-only fit followed by a constrained (pattern 
;> center only) fit, repeated until the similarity stops improving
;
;> @details Automates what is otherwise done by hand with the 'Start Fit' and 'Start
;> Constrained Fit' buttons.  Each cycle consists of
;>   1. a regular fit in which only the Euler angles are refined (all three triplets in 
;>      three-pattern mode); the Euler Refine? flags are used, or all three angles if 
;>      none is set;
;>   2. a constrained fit in which only the detector parameters are refined, with the 
;>      apparent pattern rotation removed; the non-Euler Refine? flags are used, or 
;>      L, xpc and ypc if none is set.
;> The loop stops when one cycle improves the similarity by less than Efitdata.alttol, 
;> after Efitdata.altmaxcycles cycles, or when the user aborts a fit.  A final 
;> orientation-only fit is then carried out (not after an abort).  The Refine? flags 
;> are restored at the end.
;
;> @keyword maxcycles override Efitdata.altmaxcycles
;> @keyword tol override Efitdata.alttol
;> @keyword ncycles (output) number of cycles carried out
;> @keyword cval (output) final similarity value
;> @keyword status (output) 0 = done; -2 = aborted by the user; -3 = not started
;
;> @date 12/06/26 MDG 1.0 original
;> @date 12/06/26 MDG 1.1 status output keyword
;--------------------------------------------------------------------------
pro Efit_altfit, maxcycles=maxcycles, tol=tol, ncycles=ncycles, cval=cval, status=status
;
;------------------------------------------------------------
; common blocks
common Efit_widget_common, Efitwidget_s
common Efit_data_common, Efitdata
common FitParameters, nFit, fitName, defValue, fitValue, fitStep, fitOnOff, fitManualStep, fitManualUpDown, fitUserLabel, fitStepLabel, fitOnOffLabel, fitUpLabel, fitDownLabel, fitManualStepLabel, fitIterations

if (n_elements(maxcycles) eq 0) then maxcycles = Efitdata.altmaxcycles
if (n_elements(tol) eq 0) then tol = Efitdata.alttol
maxcycles = long(maxcycles) > 1L
ncycles = 0L
cval = 0.0
status = -3

three = (Efitdata.npat eq 3)
if three and (total(Efitdata.patloaded) lt 3) then begin
  Core_Print,'Alternating fit: please load all three experimental patterns first'
  return
endif

; Refine? flags for the two kinds of fit
saveOnOff = fitOnOff
shared = [0,1,2,3,4,8]
angOnOff = replicate(0L,nFit)
angOnOff[5:7] = fitOnOff[5:7] ne 0
if (total(angOnOff) eq 0) then angOnOff[5:7] = 1L
pcOnOff = replicate(0L,nFit)
pcOnOff[shared] = fitOnOff[shared] ne 0
if (total(pcOnOff) eq 0) then pcOnOff[[0,2,3]] = 1L

status = 0
t1 = systime(1)
Core_Print,'Starting alternating fit: at most '+string(maxcycles,format="(I0)")+ $
           ' cycles, stop when a cycle improves the similarity by less than '+string(tol,format="(E8.1)")
prev = -1.0D0
reason = 'maximum number of cycles reached'
aborted = 0
for c=1L,maxcycles do begin
; orientation only
  fitOnOff = angOnOff
  if three then Efit_fit3, cval=cv, status=st else Efit_fit, cval=cv, status=st
  if (st eq -2) or (st eq -3) then begin
    aborted = 1
    break
  endif
; pattern center only, apparent rotation removed
  fitOnOff = pcOnOff
  if three then Efit_fit3, /constrained, cval=cv, status=st else Efit_constrainedfit, 'NelderMead', cval=cv, status=st
  if (st eq -2) or (st eq -3) then begin
    aborted = 1
    break
  endif
  ncycles = c
  cval = cv
  gain = cv - prev
  if (c eq 1) then gstr = '' else gstr = '   gain '+string(gain,format="(E10.2)")
  Core_Print,'Alternating fit cycle '+string(c,format="(I3)")+': similarity '+string(cv,format="(F11.8)")+gstr+ $
             '   (xpc, ypc, L) = '+string(Efitdata.detxpc,Efitdata.detypc,Efitdata.detL,format="(2F9.3,F11.2)")
  if (c gt 1) and (gain lt tol) then begin
    reason = 'similarity no longer improving'
    break
  endif
  prev = cv
endfor

if (aborted eq 1) then begin
  status = -2
  Core_Print,'Alternating fit stopped by the user (or no refinable parameters) after '+string(ncycles,format="(I0)")+' complete cycles'
end else begin
; final orientation-only fit
  fitOnOff = angOnOff
  if three then Efit_fit3, cval=cv, status=st else Efit_fit, cval=cv, status=st
  if (st ne -2) and (st ne -3) then cval = cv
  Core_Print,'Alternating fit done after '+string(ncycles,format="(I0)")+' cycles ('+reason+')'
endelse
Core_Print,'Alternating fit: final similarity '+string(cval,format="(F11.8)")+ $
           ',  total time [s] '+string(systime(1)-t1,format="(F9.1)")

fitOnOff = saveOnOff
end
