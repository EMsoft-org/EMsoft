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
; EMsoft:Efit_lmfit.pro
;--------------------------------------------------------------------------
;
; PROGRAM: Efit_lmfit.pro
;
;> @author Marc De Graef, Carnegie Mellon University
;
;> @brief joint Levenberg-Marquardt fit (MPFIT) of the detector parameters and the Euler
;> angles of all patterns (one or three)
;
;> @details For the dot product and band-only criteria the similarity of pattern k is 
;> s_k = sum(a_k * e_k), with a_k and e_k the normalized simulated and experimental 
;> vectors (Efit_simvectors).  Since |a_k - e_k|^2 = 2 (1 - s_k), maximizing the mean 
;> similarity is the same as minimizing the sum of squares of the concatenated residual 
;> vector [a_1-e_1, a_2-e_2, a_3-e_3], which is handed to MPFIT (C. Markwardt, mpfit.pro).
;> All parameters are refined together, so the strong correlations (pattern center 
;> shift vs. apparent rotation, ypc vs. L) are handled by the Gauss-Newton step itself; 
;> no alternation and no constrained mode are needed.
;>
;> Parameter vector: [L, omega, xpc, ypc, gamma, theta, phi1_1, Phi_1, phi2_1, ...]; the 
;> Refine? flags select the free parameters (Euler flags apply to all patterns); if none of 
;> the detector flags is set, L, xpc and ypc are refined, and if none of the Euler flags is 
;> set, all Euler angles are (same defaults as Efit_altfit).  The 
;> derivatives are two-sided finite differences with fixed steps that are larger than 
;> the numerical noise of the simulation (Efit_lmfit_steps).  The mutual information 
;> criterion is not a sum of squares and is not supported here.
;>
;> The formal 1-sigma uncertainties are MPFIT's PERROR scaled by sqrt(chi^2/dof); the 
;> pixel residuals are not independent, so these are indicative only.
;
;> @keyword maxiter maximum number of Levenberg-Marquardt iterations (default 100)
;> @keyword coarse number of coarse alternating Nelder-Mead cycles (Efit_altfit, dot product 
;> criterion) carried out before the LM fit (default 0 = none).  Far from the minimum the 
;> Kikuchi band edges move by more than their width, the linearized model behind each LM 
;> step is poor and LM only takes small steps (about 0.1 deg, 0.3 px per iteration); the 
;> simplex fit gets close much faster, after which LM converges in a few iterations.  
;> The band-only criterion has almost no signal far from the minimum, which is why the 
;> coarse stage always uses the dot product.
;> @keyword cval (output) final mean similarity
;> @keyword status (output) MPFIT status (> 0 converged; -2 aborted by the user, values of the
;> last completed iteration kept; -3 not started)
;> @keyword perror (output) formal uncertainties of the full parameter vector
;> @keyword history (output) one column per iteration: [iteration, chi^2, number of residual
;> evaluations, parameter vector]
;
;> @date 12/06/26 MDG 1.0 original
;> @date 12/06/26 MDG 1.1 default maxiter 100; optional coarse Nelder-Mead stage
;> @date 12/07/26 MDG 1.2 same default free parameters as Efit_altfit
;--------------------------------------------------------------------------
function Efit_lmfit_steps, dummy
; finite difference steps: L [micron], omega [deg], xpc, ypc [pixels], gamma, theta [deg], Euler [deg]
return, [2.0D0, 0.01D0, 0.05D0, 0.05D0, 0.005D0, 0.01D0, 0.01D0]
end

;--------------------------------------------------------------------------
; residual vector for MPFIT
function Efit_lmfit_resid, p
common Efit_widget_common, Efitwidget_s
common Efit_data_common, Efitdata
common EBSD_EMsoft, MCxtalname, MCmode, nsx, nsy, EkeV, Ehistmin, Ebinsize, depthmax, depthstep, MCsig, MComega, $
                    numEbins, numzbins, accum_e, accum_z, Masterenergyfile, npx, npy, nnE, numset, mLPNH, mLPSH, Masterxtalname, expEBSDpattern, EBSDpattern
common Efit_threepattern_common, expEBSDpatterns, EBSDpatterns
common Efit_lmfit_common, lm_npat, lm_ncalls, lm_cv, lm_hist
common mpfit_error, error_code
common cancelcommon, cancel

; check the ABORT FIT button (only while the fit is running, i.e. while the cancel widget exists)
if widget_info(Efitwidget_s.cancelwidget, /valid_id) then begin
  Efit_amoeba_checkcancel
  if (cancel eq 1) then error_code = -2
endif

Efitdata.detgamma = p[4]
res = !NULL
lm_cv = dblarr(lm_npat)
for k=0,lm_npat-1 do begin
  if (lm_npat eq 3) then pc = Efit_PCshift(k, p[2], p[3], p[0], p[5]) else pc = [p[2], p[3], p[0]]
  eu = p[6+3*k:8+3*k]
  pat = Efit_simulate(pc[0], pc[1], pc[2], p[1], p[5], Core_eu2qu(eu))
  if (lm_npat eq 3) then begin
    EBSDpatterns[*,*,k] = pat
    exppat = reform(expEBSDpatterns[*,*,k])
  end else begin
    EBSDpattern = pat
    exppat = expEBSDpattern
  endelse
  Efit_simvectors, Efit_preprocess(pat), exppat, a, e
  lm_cv[k] = total(a*e)
  res = [res, a - e]
endfor
if (lm_npat eq 3) then EBSDpattern = reform(EBSDpatterns[*,*,Efitdata.curpat])
lm_ncalls += 1L
return, res
end

;--------------------------------------------------------------------------
; copy a parameter vector into Efitdata and the GUI
pro Efit_lmfit_store, p
common Efit_widget_common, Efitwidget_s
common Efit_data_common, Efitdata
common FitParameters, nFit, fitName, defValue, fitValue, fitStep, fitOnOff, fitManualStep, fitManualUpDown, fitUserLabel, fitStepLabel, fitOnOffLabel, fitUpLabel, fitDownLabel, fitManualStepLabel, fitIterations
common Efit_lmfit_common, lm_npat, lm_ncalls, lm_cv, lm_hist

Efitdata.detL = p[0]
Efitdata.detomega = p[1]
Efitdata.detxpc = p[2]
Efitdata.detypc = p[3]
Efitdata.detgamma = p[4]
Efitdata.dettheta = p[5]
if (lm_npat eq 3) then begin
  Efitdata.eulers = reform(float(p[6:14]),3,3)
end else begin
  Efitdata.eulers[0:2,Efitdata.curpat] = float(p[6:8])
endelse
fitValue[[0,1,2,3,4,8]] = float(p[0:5])
Efit_showEulers
for i=0,nFit-1 do WIDGET_CONTROL, set_value=string(fitValue[i],format="(F9.2)"), Efitwidget_s.fitValue[i]
end

;--------------------------------------------------------------------------
; MPFIT iteration procedure: update the GUI once per iteration
pro Efit_lmfit_iter, fcn, p, iter, fnorm, FUNCTARGS=fcnargs, PARINFO=parinfo, QUIET=quiet, DOF=dof, _EXTRA=extra
common Efit_widget_common, Efitwidget_s
common Efit_lmfit_common, lm_npat, lm_ncalls, lm_cv, lm_hist

Efit_lmfit_store, p
cv = 1.D0 - fnorm/(2.D0*lm_npat)
lm_hist = [[lm_hist], [double(iter), fnorm, double(lm_ncalls), p]]
WIDGET_CONTROL, set_value=string(cv,format="(F12.8)")+'  (LM iteration '+string(iter,format="(I0)")+')', Efitwidget_s.progress
Core_Print,'LM iteration '+string(iter,format="(I3)")+': similarity '+string(cv,format="(F12.9)")+ $
           '   (xpc, ypc, L) = '+string(p[2],p[3],p[0],format="(2F10.4,F11.3)")
Efit_showpattern
end

;--------------------------------------------------------------------------
pro Efit_lmfit, maxiter=maxiter, coarse=coarse, cval=cval, status=status, perror=perror, history=history
;
;------------------------------------------------------------
; common blocks
common Efit_widget_common, Efitwidget_s
common Efit_data_common, Efitdata
common FitParameters, nFit, fitName, defValue, fitValue, fitStep, fitOnOff, fitManualStep, fitManualUpDown, fitUserLabel, fitStepLabel, fitOnOffLabel, fitUpLabel, fitDownLabel, fitManualStepLabel, fitIterations
common Efitdisplaycommon, mask, maskready, expvector
common Efit_lmfit_common, lm_npat, lm_ncalls, lm_cv, lm_hist
common cancelcommon, cancel

status = -3
cval = 0.0
if (n_elements(maxiter) eq 0) then maxiter = 100
if (n_elements(coarse) eq 0) then coarse = 0

if (Efitdata.convcrit eq 1) then begin
  Core_Print,'Joint LM fit: mutual information is not a least-squares criterion; select dot product or band only'
  return
endif
lm_npat = (Efitdata.npat eq 3) ? 3 : 1
if (lm_npat eq 3) and (total(Efitdata.patloaded) lt 3) then begin
  Core_Print,'Joint LM fit: please load all three experimental patterns first'
  return
endif

; optional coarse stage: alternating Nelder-Mead fit with the dot product
if (coarse gt 0) then begin
  savecrit = Efitdata.convcrit
  Efitdata.convcrit = 0
  Core_Print,'Joint LM fit: coarse stage, '+string(coarse,format="(I0)")+' alternating cycle(s) with the dot product'
  Efit_altfit, maxcycles=coarse, status=cst
  Efitdata.convcrit = savecrit
  if (cst eq -2) or (cst eq -3) then begin
    status = cst
    Core_Print,'Joint LM fit: coarse stage did not complete; LM fit not started'
    return
  endif
endif

; starting values
Efit_storeEulers
if (lm_npat eq 3) then eu = reform(double(Efitdata.eulers),9) else eu = double(Efitdata.eulers[0:2,Efitdata.curpat])
p0 = [double(Efitdata.detL), double(Efitdata.detomega), double(Efitdata.detxpc), double(Efitdata.detypc), $
      double(Efitdata.detgamma), double(Efitdata.dettheta), eu]
npar = n_elements(p0)

; free parameters from the Refine? flags; as in Efit_altfit, when no detector parameter is 
; flagged (e.g. fit mode 'orientation') L, xpc and ypc are refined, and when no Euler angle 
; is flagged (e.g. fit mode 'detector') all three are.  fitOnOff itself is not changed.
onoff = fitOnOff ne 0
if (total(onoff[[0,1,2,3,4,8]]) eq 0) then begin
  onoff[[0,2,3]] = 1
  Core_Print,'Joint LM fit: no detector parameters flagged; refining L, xpc and ypc'
endif
if (total(onoff[5:7]) eq 0) then begin
  onoff[5:7] = 1
  Core_Print,'Joint LM fit: no Euler angles flagged; refining all three'
endif
st = Efit_lmfit_steps()
parinfo = replicate({fixed:0, limited:[0,0], limits:[0.D0,0.D0], step:0.D0, mpside:2, parname:''}, npar)
shared = [0,1,2,3,4,8]
names = ['L','omega','xpc','ypc','gamma','theta']
for i=0,5 do begin
  parinfo[i].fixed = (onoff[shared[i]] eq 0)
  parinfo[i].step = st[i]
  parinfo[i].parname = names[i]
endfor
parinfo[0].limited = [1,0] & parinfo[0].limits[0] = 1000.D0      ; L > 1 mm
parinfo[4].limited = [1,1] & parinfo[4].limits = [0.05D0, 5.D0]  ; gamma
en = ['phi1','Phi','phi2']
for k=0,lm_npat-1 do for j=0,2 do begin
  i = 6+3*k+j
  parinfo[i].fixed = (onoff[5+j] eq 0)
  parinfo[i].step = st[6]
  parinfo[i].parname = en[j]+'_'+string(k+1,format="(I1)")
endfor
free = where(parinfo.fixed eq 0, nfree)

t1 = systime(1)
maskready = 0
Efit_makemask      ; before the first residual evaluation, so that all residual vectors have the same length
lm_ncalls = 0L
lm_hist = !NULL
fitIterations = 0L
Core_Print,'Starting joint Levenberg-Marquardt fit: '+string(nfree,format="(I0)")+' free parameters, '+ $
           string(lm_npat,format="(I0)")+' pattern(s), criterion '+(['dot product','mutual information','band only'])[Efitdata.convcrit]
Core_Print,'   refining '+strjoin(parinfo[free].parname,' ')
Efit_opencancelwidget
cancel = 0
p = mpfit('Efit_lmfit_resid', p0, parinfo=parinfo, maxiter=maxiter, xtol=1.D-6, ftol=1.D-9, $
          iterproc='Efit_lmfit_iter', status=info, errmsg=errmsg, perror=perror, bestnorm=chi2, $
          dof=dof, niter=niter, /quiet)
WIDGET_CONTROL, Efitwidget_s.cancelwidget, /DESTROY
history = lm_hist

if (info le 0) or (n_elements(p) ne npar) then begin
  if (cancel eq 1) then begin
    status = -2
    Core_Print,'Joint LM fit aborted by the user; values of the last completed iteration kept'
  end else begin
    status = info
    Core_Print,'Joint LM fit failed (MPFIT status '+string(info,format="(I0)")+'): '+errmsg+'; starting values restored'
    Efit_lmfit_store, p0
  endelse
  return
endif
status = info

; final evaluation at the best parameters, store and display
r = Efit_lmfit_resid(p)
Efit_lmfit_store, p
Efit_updatePC,/display
Efit_showpattern
cval = mean(lm_cv)

if (n_elements(perror) eq npar) and (dof gt 0) then perror = perror * sqrt(chi2/dof) else perror = dblarr(npar)
msg = ['','converged (chi^2)','converged (parameters)','converged (chi^2 and parameters)','converged (gradient)', $
       'maximum number of iterations reached','ftol too small','xtol too small','gtol too small']
Core_Print,'Joint LM fit: '+msg[(info > 0) < 8]+' after '+string(niter,format="(I0)")+' iterations, '+ $
           string(lm_ncalls,format="(I0)")+' residual evaluations, time [s] '+string(systime(1)-t1,format="(F8.1)")
Core_Print,'Final similarity '+string(cval,format="(F12.9)")+'   per pattern '+strjoin(string(lm_cv,format="(F11.8)"),' ')
for k=0,lm_npat-1 do begin
  if (lm_npat eq 3) then pc = Efit_PCshift(k, p[2], p[3], p[0], p[5]) else pc = [p[2],p[3],p[0]]
  Core_Print,'Pattern '+string(k+1,format="(I1)")+': (xpc, ypc, L) = '+string(pc,format="(2F10.4,F11.3)")+ $
             '   Euler = '+string(p[6+3*k:8+3*k],format="(3F10.4)")+ $
             '  +/- '+string(perror[6+3*k:8+3*k],format="(3F8.4)")
endfor
Core_Print,'Pattern center (formal 1-sigma): xpc '+string(p[2],perror[2],format="(F10.4,' +/-',F8.4)")+ $
           '  ypc '+string(p[3],perror[3],format="(F10.4,' +/-',F8.4)")+'  L '+string(p[0],perror[0],format="(F11.3,' +/-',F8.3)")
end
