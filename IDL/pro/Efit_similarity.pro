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
; EMsoft:Efit_similarity.pro
;--------------------------------------------------------------------------
;
; PROGRAM: Efit_similarity.pro
;
;> @author Marc De Graef, Carnegie Mellon University
;
;> @brief similarity (dot product, mutual information, or band-only dot product) between 
;> a preprocessed simulated pattern and an experimental pattern
;
;> @details Efitdata.convcrit = 0: dot product; 1: mutual information; 2: band-only dot 
;> product (Efit_bandsimilarity).  The plain dot product is dominated by the smooth 
;> background intensity, which varies mainly along the detector's vertical direction; 
;> any mismatch of that background (gamma, intensity model) then biases ypc and L along 
;> their strongly correlated direction.  The band-only criterion removes the smooth 
;> background from both patterns first.
;
;> @param Epat preprocessed simulated pattern (output of Efit_preprocess)
;> @param exppat experimental pattern
;> @return similarity value (larger is better)
;
;> @date 12/04/26 MDG 1.0 extracted from Efit_update.pro
;> @date 12/06/26 MDG 1.1 band-only criterion (convcrit = 2)
;--------------------------------------------------------------------------
function Efit_bgwidth, dummy
;
; width [pixels, odd] of the smoothing kernel used to estimate the smooth background
; for the band-only criterion; Efitdata.bgwidth = 0 selects about 1/12 of the larger 
; pattern dimension (41 pixels for a 480x480 pattern)
common Efit_data_common, Efitdata

w = long(Efitdata.bgwidth)
if (w le 0) then w = 2L*round(max([Efitdata.detnumsx,Efitdata.detnumsy])/24.0)+1L
w = w > 3L
w = w < (2L*(min([Efitdata.detnumsx,Efitdata.detnumsy])/4L)+1L)
if ((w mod 2) eq 0) then w += 1L
return, w
end

pro Efit_bandvectors, Epat, exppat, simvector, expvec
;
; band-only vectors: the smooth background (boxcar average of width Efit_bgwidth) is 
; subtracted from both patterns; a border of half that width is excluded (the boxcar 
; average is not reliable there), the circular mask and inverse Gaussian weighting are 
; applied when selected; both vectors are zero-mean and normalized to unit length.
common Efit_data_common, Efitdata
common Efitdisplaycommon, mask, maskready, expvector
common inverseGaussian, inverseGaussianMask

nx = Efitdata.detnumsx
ny = Efitdata.detnumsy
npixels = nx*ny
w = Efit_bgwidth()
b = w/2

wt = replicate(0.D0, nx, ny)
wt[b:nx-1-b, b:ny-1-b] = 1.D0
if (n_elements(mask) eq npixels) then wt *= reform(mask, nx, ny)
if (Efitdata.inverseGaussian ne 0) and (n_elements(inverseGaussianMask) eq npixels) then $
  wt *= reform(inverseGaussianMask, nx, ny)
good = where(wt gt 0.D0, ngood)
wt = wt[good]

a = double(reform(Epat, nx, ny))
a = (a - smooth(a, w, /edge_truncate))[good]
a -= total(a*wt)/total(wt)
a *= wt
simvector = a / sqrt(total(a*a))

e = double(reform(exppat, nx, ny))
e = (e - smooth(e, w, /edge_truncate))[good]
e -= total(e*wt)/total(wt)
e *= wt
expvec = e / sqrt(total(e*e))
end

function Efit_bandsimilarity, Epat, exppat
common Efitdisplaycommon, mask, maskready, expvector
Efit_bandvectors, Epat, exppat, simvector, expvec
expvector = expvec
return, total(simvector*expvec)
end

pro Efit_simvectors, Epat, exppat, simvector, expvec
;
; normalized simulated and experimental vectors for the selected criterion; for the dot 
; product and band-only criteria the similarity is total(simvector*expvec), and 
; |simvector-expvec|^2 = 2 (1 - similarity), which is what Efit_lmfit minimizes
common Efit_data_common, Efitdata
common Efitdisplaycommon, mask, maskready, expvector
common inverseGaussian, inverseGaussianMask

if (Efitdata.convcrit eq 2) then begin
  Efit_bandvectors, Epat, exppat, simvector, expvec
  expvector = expvec
  return
endif

npixels = Efitdata.detnumsx*Efitdata.detnumsy

; the vectors are computed in double precision: near the optimum the changes of the
; similarity are comparable to single precision round-off, which would stall the fit

if (Efitdata.preproc eq 1) then begin
  v = double(reform(roberts(Epat)*mask,npixels))
  vl = sqrt(total(v*v))
  simvector = v/vl

  v = double(reform(roberts(float(exppat))*mask,npixels))
  vl = sqrt(total(v*v))
  expvec = v/vl
end else begin
  v = reform(double(Epat),npixels)
  vl = sqrt(total(v*v))
  simvector = v/vl
  v = reform(double(exppat),npixels)
  vl = sqrt(total(v*v))
  expvec = v/vl
endelse

if (Efitdata.inverseGaussian ne 0) then begin
  simvector *= inverseGaussianMask
  vl = sqrt(total(simvector*simvector))
  simvector /= vl

  expvec *= inverseGaussianMask
  vl = sqrt(total(expvec*expvec))
  expvec /= vl
endif
expvector = expvec
end

function Efit_similarity, Epat, exppat
;
;------------------------------------------------------------
; common blocks
common Efit_data_common, Efitdata

Efit_simvectors, Epat, exppat, simvector, expvec
npixels = n_elements(simvector)

if (Efitdata.convcrit ne 1) then begin   ; dot product (plain or band-only)
  cval = total(simvector * expvec)
end else begin    ; mutual information approach
  V = bytarr(2,npixels)
  V[0,0:*] = bytscl(expvec[0:*])
  V[1,0:*] = bytscl(simvector[0:*])
  bs = 1
  h = Core_histnd(V,bs,/normalize)
  cval = Core_mind(h)
endelse

return, cval
end
