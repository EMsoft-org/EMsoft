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
; EMsoft:Efit_fit3.pro
;--------------------------------------------------------------------------
;
; PROGRAM: Efit_fit3.pro
;
;> @author Marc De Graef, Carnegie Mellon University
;
;> @brief simultaneous fit of three experimental patterns (regular or constrained mode)
;
;> @details In the regular mode the shared parameters (L, omega, xpc, ypc, gamma, theta)
;> and the Euler angles of all three patterns are refined (those with Refine?=Yes; the
;> Refine? flags of the Euler angles apply to all three patterns).  In the constrained
;> mode only the shared parameters are refined and the Euler angles of each pattern
;> follow from the pattern center change (see Efit_constrainedupdate3).  The routine
;> also contains two helper routines used by all fit drivers.
;
;> @date 12/04/26 MDG 1.0 original, based on Efit_fit.pro and Efit_constrainedfit.pro
;> @date 12/06/26 MDG 1.1 cval and status output keywords (used by Efit_altfit)
;--------------------------------------------------------------------------
pro Efit_opencancelwidget, dummy
; standalone button widget with explicit WIDGET_EVENT handling instead of XMANAGER handling
common Efit_widget_common, Efitwidget_s

Device, Get_Screen_Size=sizes
xlocation = (sizes[0] / 2.0) - 75
ylocation = (sizes[1] / 2.0) + 25
Efitwidget_s.cancelwidget = Widget_Base(Column=1, Title='Cancel Fit', TLB_Frame_Attr=1, $
                                        Base_Align_Center=1, XOffSet=xlocation, YOffSet=ylocation)
label = Widget_Label(EfitWidget_s.cancelwidget, Value='Click button to end computation')
Efitwidget_s.cancelbutton = Widget_Button(Efitwidget_s.cancelwidget, Value='ABORT FIT')
Widget_Control, Efitwidget_s.cancelwidget, /Realize
end

;--------------------------------------------------------------------------
pro Efit_fitreport, status, t1, iter, cval
; print the outcome of an Efit_amoeba run
if (status eq -1) then Core_Print,'Efit_amoeba failed to converge after maximum number of steps; best values kept'
if (status eq -2) then Core_Print,'Efit_amoeba interrupted by user; best values so far kept'
Core_Print,'Total execution time [s] : '+string(systime(1)-t1,FORMAT="(F9.2)")
if (n_elements(iter) gt 0) then Core_Print,'Number of iterations : '+string(iter,FORMAT="(I6)")
Core_Print,'Final similarity value : '+string(cval,FORMAT="(F12.6)")
end

;--------------------------------------------------------------------------
pro Efit_fit3, constrained=constrained, cval=cval, status=status
;
;------------------------------------------------------------
; common blocks
common Efit_widget_common, Efitwidget_s
common Efit_data_common, Efitdata
common FitParameters, nFit, fitName, defValue, fitValue, fitStep, fitOnOff, fitManualStep, fitManualUpDown, fitUserLabel, fitStepLabel, fitOnOffLabel, fitUpLabel, fitDownLabel, fitManualStepLabel, fitIterations
common Efitdisplaycommon, mask, maskready, expvector
common constrainedparameters3, c3_pc0, c3_eu0

if (total(Efitdata.patloaded) lt 3) then begin
  Core_Print,'Three-pattern fit: please load all three experimental patterns first'
  status = -3
  return
endif

t1 = systime(1)
fitIterations = 0L
maskready = 0

; starting values
Efit_storeEulers
fitValue[0] = Efitdata.detL
fitValue[1] = Efitdata.detomega
fitValue[2] = Efitdata.detxpc
fitValue[3] = Efitdata.detypc
fitValue[4] = Efitdata.detgamma
fitValue[5:7] = Efitdata.eulers[0:2,Efitdata.curpat]
fitValue[8] = Efitdata.dettheta

; assemble the parameter vector and step sizes
shared = [0,1,2,3,4,8]
pa = !NULL
scl = !NULL
foreach i, shared do begin
  if (fitOnOff[i] ne 0) then begin
    pa = [pa, fitValue[i]]
    scl = [scl, fitStep[i]]
  endif
endforeach

if keyword_set(constrained) then begin
  if (total(fitOnOff[5:7]) gt 0) then Core_Print,'Constrained mode: Euler angles follow from the pattern center change; their Refine? flags are ignored'
  c3_pc0 = fltarr(3,3)
  for k=0,2 do c3_pc0[0:2,k] = Efit_PCshift(k, Efitdata.detxpc, Efitdata.detypc, Efitdata.detL, Efitdata.dettheta)
  c3_eu0 = Efitdata.eulers
  func = 'Efit_constrainedupdate3'
  ftol = 2.0e-7
end else begin
  for k=0,2 do begin
    for i=5,7 do begin
      if (fitOnOff[i] ne 0) then begin
        pa = [pa, Efitdata.eulers[i-5,k]]
        scl = [scl, fitStep[i]]
      endif
    endfor
  endfor
  func = 'Efit_update3'
  ftol = 2.0e-6
endelse

if (n_elements(pa) eq 0) then begin
  Core_Print,'No refinable parameters selected; set at least one Refine? flag to Yes'
  status = -3
  return
endif

Efit_opencancelwidget

fmin = Efit_amoeba(ftol, function_name=func, function_value=fv, ncalls=iter, nmax=500, p0=pa, scale=scl, status=status)

; evaluate the objective function at the best point so that all stored values,
; widgets and the display correspond to it
fbest = call_function(func, fmin)
cval = -fbest
Efit_fitreport, status, t1, iter, cval

; copy the results back
Efitdata.detL = fitValue[0]
Efitdata.detomega = fitValue[1]
Efitdata.detxpc = fitValue[2]
Efitdata.detypc = fitValue[3]
Efitdata.detgamma = fitValue[4]
Efitdata.dettheta = fitValue[8]
Efit_showEulers
Efit_updatePC,/display

for k=0,2 do begin
  pc = Efit_PCshift(k, Efitdata.detxpc, Efitdata.detypc, Efitdata.detL)
  Core_Print,'Pattern '+string(k+1,format="(I1)")+': (xpc, ypc, L) = '+string(pc,format="(2F9.3,F11.2)")+ $
             '   Euler angles = '+string(Efitdata.eulers[0:2,k],format="(3F9.3)")
endfor

if keyword_set(constrained) then Core_Print,'Done with constrained three-pattern fit' else Core_Print,'Done with three-pattern fit'

WIDGET_CONTROL, Efitwidget_s.cancelwidget, /DESTROY
end
