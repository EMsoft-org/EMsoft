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
; EMsoft:Efitcalc.pro
;--------------------------------------------------------------------------
;
; PROGRAM: Efitcalc.pro
;
;> @author Marc De Graef, Carnegie Mellon University
;
;> @brief Electron backscatter diffraction calculation via call_external of EMdymod.f90 routine
;
;> @date 10/15/15 MDG 1.0 first attempt at a user-friendly interface
;> @date 10/17/15 MDG 1.1 integrated with EMdymod.f90 routine
;> @date 12/04/26 MDG 1.2 three-pattern mode; call_external moved to Efit_simulate
;--------------------------------------------------------------------------
pro Efitcalc,dummy
compile_opt idl2 

common Efit_widget_common, Efitwidget_s
common Efit_data_common, Efitdata
common EBSD_EMsoft, MCxtalname, MCmode, nsx, nsy, EkeV, Ehistmin, Ebinsize, depthmax, depthstep, MCsig, MComega, $
                    numEbins, numzbins, accum_e, accum_z, Masterenergyfile, npx, npy, nnE, numset, mLPNH, mLPSH, Masterxtalname, expEBSDpattern, EBSDpattern
common Efit_threepattern_common, expEBSDpatterns, EBSDpatterns

; first convert the Euler angle triplet (in degrees) to a quaternion
Efit_storeEulers
Efitdata.quaternion = Core_eu2qu( [Efitdata.detphi1, Efitdata.detphi, Efitdata.detphi2] )

if (Efitdata.npat eq 3) then begin
; three-pattern mode: compute all three patterns, each with its own pattern center and orientation
  for k=0,2 do begin
    pc = Efit_PCshift(k, Efitdata.detxpc, Efitdata.detypc, Efitdata.detL)
    EBSDpatterns[*,*,k] = Efit_simulate(pc[0], pc[1], pc[2], Efitdata.detomega, Efitdata.dettheta, $
                                        Core_eu2qu( Efitdata.eulers[0:2,k] ))
  endfor
  EBSDpattern = reform(EBSDpatterns[*,*,Efitdata.curpat])
end else begin
; single-pattern mode (the call_external setup is in Efit_simulate)
  EBSDpattern = Efit_simulate(Efitdata.detxpc, Efitdata.detypc, Efitdata.detL, Efitdata.detomega, $
                              Efitdata.dettheta, Efitdata.quaternion)
  if (n_elements(EBSDpatterns) gt 1) then EBSDpatterns[*,*,0] = EBSDpattern
endelse

Efit_showpattern

end
