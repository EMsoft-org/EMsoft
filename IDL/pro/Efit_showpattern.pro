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
; EMsoft:Efit_showpattern.pro
;--------------------------------------------------------------------------
;
; PROGRAM: Efit_showpattern.pro
;
;> @author Marc De Graef, Carnegie Mellon University
;
;> @brief Display a pattern (experimental or simulated or ... )
;
;> @date 10/15/15 MDG 1.0 first attempt 
;> @date 12/04/26 MDG 1.1 three-panel display for the three-pattern mode
;--------------------------------------------------------------------------
pro Efit_tvpanel, img, k, rgb=rgb
; display a (byte) image in panel k of the display window, scaled by Efitdata.dispscale
common Efit_data_common, Efitdata

nxd = round(Efitdata.dispscale*Efitdata.detnumsx)
nyd = round(Efitdata.dispscale*Efitdata.detnumsy)
if keyword_set(rgb) then begin
  if (Efitdata.dispscale ne 1.0) then begin
    im = bytarr(3,nxd,nyd)
    for c=0,2 do im[c,*,*] = congrid(reform(img[c,*,*]),nxd,nyd)
  end else im = img
  tv, im, k*nxd, 0, true=1
end else begin
  if (Efitdata.dispscale ne 1.0) then im = congrid(img,nxd,nyd) else im = img
  tv, im, k*nxd, 0
endelse
end

;--------------------------------------------------------------------------
pro Efit_makemask, dummy
; (re)compute the circular mask when maskready = 0.  Kept separate from the display so that the 
; mask used in the fits is up to date even when the display window has been closed
common Efit_data_common, Efitdata
common Efitdisplaycommon, mask, maskready, expvector

if (Efitdata.detnumsx le 0) or (Efitdata.detnumsy le 0) then return
if (n_elements(maskready) eq 0) then maskready = 0
if (maskready eq 0) then begin
 if (Efitdata.showcircularmask eq 1) then begin
; circular mask centered on the detector center, which lies at pixel index 
; ((detnumsx-1)/2, (detnumsy-1)/2), i.e., between four pixels for even dimensions
  radius = 0.5*min([Efitdata.detnumsx,Efitdata.detnumsy])
  xx = findgen(Efitdata.detnumsx) - 0.5*(Efitdata.detnumsx-1)
  yy = findgen(Efitdata.detnumsy) - 0.5*(Efitdata.detnumsy-1)
  r2 = rebin(xx^2, Efitdata.detnumsx, Efitdata.detnumsy) + rebin(reform(yy^2,1,Efitdata.detnumsy), Efitdata.detnumsx, Efitdata.detnumsy)
  mask = float(r2 le radius^2)
 end else begin
  mask = 1.0
 endelse
 maskready = 1
endif
end

;--------------------------------------------------------------------------
pro Efit_showpattern,dummy

common Efit_widget_common, Efitwidget_s
common Efit_data_common, Efitdata
common EBSD_EMsoft, MCxtalname, MCmode, nsx, nsy, EkeV, Ehistmin, Ebinsize, depthmax, depthstep, MCsig, MComega, $
                    numEbins, numzbins, accum_e, accum_z, Masterenergyfile, npx, npy, nnE, numset, mLPNH, mLPSH, Masterxtalname, expEBSDpattern, EBSDpattern
common Efitdisplaycommon, mask, maskready, expvector
common inverseGaussian, inverseGaussianMask
common Efit_threepattern_common, expEBSDpatterns, EBSDpatterns

Efit_makemask

; nothing to do if the display window has been closed
if (XRegistered("Efit_display") eq 0) then return
wset,Efitdata.drawID

if (Efitdata.inverseGaussian eq 1) then begin
  gmask = reform(inverseGaussianMask,Efitdata.detnumsx,Efitdata.detnumsy)
end else begin
  gmask = 1.0
end

; single-pattern mode shows one panel, three-pattern mode shows three panels side by side
if (Efitdata.npat eq 3) then npanel = 3 else npanel = 1
top = !d.table_size-1
z1 = bytarr(Efitdata.detnumsx,Efitdata.detnumsy,npanel)
z2 = bytarr(Efitdata.detnumsx,Efitdata.detnumsy,npanel)

for k=0,npanel-1 do begin
  if (npanel eq 3) then begin
    if (Efitdata.patloaded[k] eq 1) then exppat = reform(expEBSDpatterns[*,*,k]) $
                                    else exppat = replicate(0.0,Efitdata.detnumsx,Efitdata.detnumsy)
    simpat = reform(EBSDpatterns[*,*,k])
  end else begin
    exppat = expEBSDpattern
    simpat = EBSDpattern
  endelse

  if (max(simpat) gt 0.0) then Epat = Efit_preprocess(simpat) $
                          else Epat = replicate(0.0,Efitdata.detnumsx,Efitdata.detnumsy)

  showminmax = (k eq Efitdata.curpat) or (npanel eq 1)
  case (Efitdata.displayoption) of 
        0 : z = exppat * mask * gmask           ; experimental pattern only
        1 : z = Epat * mask * gmask             ; simulated pattern only
        2 : z = abs(float(bytscl(exppat)) - float(bytscl(Epat))) * mask * gmask   ; difference pattern
        3 : z = (float(bytscl(exppat)) + float(bytscl(Epat))) * mask * gmask      ; overlap pattern 
        4 : begin                               ; overlap pattern RGB 
              c = bytarr(3,Efitdata.detnumsx,Efitdata.detnumsy)
              c[0,0:*,0:*] = bytscl(exppat*mask * gmask)
              c[1,0:*,0:*] = bytscl(Epat*mask * gmask)
              c[2,0:*,0:*] = bytscl(Epat*mask * gmask)
              Efit_tvpanel, bytscl(c,top=top), k, /rgb
            endcase
        5 : begin                               ; flicker patterns (displayed below)
              z1[*,*,k] = bytscl(exppat * mask * gmask)
              z2[*,*,k] = bytscl(Epat * mask * gmask)
            endcase
  else: MESSAGE, "Efit_showpattern: unknown display option"
  endcase

  if (Efitdata.displayoption le 3) then begin
    if (showminmax) then begin
      mi = min(z,max=ma)
      WIDGET_CONTROL, set_value=string(mi,format="(F9.2)"), Efitwidget_s.min
      WIDGET_CONTROL, set_value=string(ma,format="(F9.2)"), Efitwidget_s.max
    endif
    Efit_tvpanel, bytscl(z,top=top), k
    Efit_drawPC, k
  end else begin
    WIDGET_CONTROL, set_value='---', Efitwidget_s.min
    WIDGET_CONTROL, set_value='---', Efitwidget_s.max
    if (Efitdata.displayoption eq 4) then Efit_drawPC, k
  endelse
endfor

if (Efitdata.displayoption eq 5) then begin
  for i=0,4 do begin
    for k=0,npanel-1 do begin
      Efit_tvpanel, z1[*,*,k], k
      Efit_drawPC, k
    endfor
    wait,0.25
    for k=0,npanel-1 do begin
      Efit_tvpanel, z2[*,*,k], k
      Efit_drawPC, k
    endfor
    wait,0.25
  endfor
endif

end
