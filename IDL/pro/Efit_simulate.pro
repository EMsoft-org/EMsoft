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
; EMsoft:Efit_simulate.pro
;--------------------------------------------------------------------------
;
; PROGRAM: Efit_simulate.pro
;
;> @author Marc De Graef, Carnegie Mellon University
;
;> @brief compute a single EBSD pattern by calling getEBSDPatternsWrapper in the EMsoft library
;
;> @param xpc, ypc pattern center [pixels]
;> @param L scintillator distance [micron]
;> @param omega sample omega angle [degrees]
;> @param theta detector tilt angle [degrees]
;> @param quats orientation quaternion (4 elements)
;> @return simulated pattern (detnumsx x detnumsy), already flipped vertically for display
;
;> @date 12/04/26 MDG 1.0 extracted from Efit_update.pro
;--------------------------------------------------------------------------
function Efit_simulate, xpc, ypc, L, omega, theta, quats
;
;------------------------------------------------------------
; common blocks
common Efit_data_common, Efitdata
common EBSD_EMsoft, MCxtalname, MCmode, nsx, nsy, EkeV, Ehistmin, Ebinsize, depthmax, depthstep, MCsig, MComega, $
                    numEbins, numzbins, accum_e, accum_z, Masterenergyfile, npx, npy, nnE, numset, mLPNH, mLPSH, Masterxtalname, expEBSDpattern, EBSDpattern
common getenv_common, librarylocation

; integer parameters (see Efit_update.pro for a description)
ipar = lon64arr(10)
ipar[0] = long64(2)
ipar[1] = long64(Efitdata.detnumsx)
ipar[2] = long64(Efitdata.detnumsy)
ipar[3] = long64(numEbins)
ipar[4] = long64(nsx)
ipar[5] = long64(npx)
ipar[6] = long64(numset)
ipar[7] = long64(1)
ipar[8] = long64(1)
ipar[9] = long64(numEbins)

; real parameters
fpar = fltarr(13)
fpar[0] = xpc
fpar[1] = ypc
fpar[2] = Efitdata.detdelta
fpar[3] = Efitdata.detMCsig
fpar[4] = omega
fpar[5] = theta
fpar[6] = L
fpar[7] = Efitdata.detbeamcurrent
fpar[8] = Efitdata.detdwelltime

q = float(reform(quats,4))
pattern = fltarr(Efitdata.detnumsx,Efitdata.detnumsy)

case !version.os of
  'darwin': libname = '/libEMsoftLib.dylib'
  'linux' : libname = '/libEMsoftLib.so'
  else    : libname = '/libEMsoftLib.dll'
endcase

res = call_external(librarylocation+libname, 'getEBSDPatternsWrapper', $
                    ipar, fpar, pattern, q, float(accum_e), mLPNH, mLPSH, /F_VALUE, /VERBOSE, /SHOW_ALL_OUTPUT)

return, reverse(reform(pattern,Efitdata.detnumsx,Efitdata.detnumsy), 2)
end
