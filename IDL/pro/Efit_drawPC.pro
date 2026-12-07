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
; EMsoft:Efit_drawPC.pro
;--------------------------------------------------------------------------
;
; PROGRAM: Efit_drawPC.pro
;
;> @author Marc De Graef, Carnegie Mellon University
;
;> @brief Draw the pattern center as a cross on top of the displayed pattern
;
;> @date 1/21/21 MDG 1.0 first attempt 
;> @date 12/04/26 MDG 1.1 panel argument for the three-pattern mode
;--------------------------------------------------------------------------
pro Efit_drawPC, k
; k = display panel (pattern) number; 0 in single-pattern mode
common Efit_data_common, Efitdata

if (n_elements(k) eq 0) then k = 0
if (Efitdata.npat eq 3) then begin
  pc = Efit_PCshift(k, Efitdata.detxpc, Efitdata.detypc, Efitdata.detL)
end else pc = [Efitdata.detxpc, Efitdata.detypc, Efitdata.detL]

f = Efitdata.dispscale
nxd = round(f*Efitdata.detnumsx)
; the detector center lies at device coordinate detnumsx/2 (between the two central 
; pixels for an even number of pixels, pixel i covering [i,i+1)); use floating point
; to avoid integer division, which would shift the cross by half a pixel for odd sizes
px = (0.5*Efitdata.detnumsx + pc[0])*f
py = (0.5*Efitdata.detnumsy + pc[1])*f

if ((px-10 gt 0) and (px+10 lt nxd) and (py-10 gt 0) and (py+10 lt round(f*Efitdata.detnumsy))) then begin
    px += k*nxd
    plots, px + [-10,10], [py, py], /dev, color = 250
    plots, [px, px], py + [-10,10], /dev, color = 250
    empty
endif

end
