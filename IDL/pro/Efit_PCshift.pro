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
; EMsoft:Efit_PCshift.pro
;--------------------------------------------------------------------------
;
; PROGRAM: Efit_PCshift.pro
;
;> @author Marc De Graef, Carnegie Mellon University
;
;> @brief compute the pattern center (xpc, ypc, L) of experimental pattern k from the 
;> pattern center of the reference pattern (pattern 1, k=0)
;
;> @details The pattern center of pattern 1 is (xpc, ypc, L) in EMsoft units (xpc, ypc 
;> in detector pixels with respect to the detector center, L in micron).  Pattern k was 
;> recorded at ROI grid location (i_k, j_k), pattern 1 at (i_1, j_1); the upper left 
;> pattern of the ROI has coordinates (1,1).  With Dh = scanstepx * (i_k - i_1) and 
;> Dv = scanstepy * (j_k - j_1) (both in micron) and alpha = 90 - sigma + theta, the 
;> relation is (testdata/params.pro, 12/06/26)
;>
;>    xpc_k = xpc_1 + Dh / detdelta
;>    ypc_k = ypc_1 - Dv * cos(alpha) / detdelta
;>    L_k   = L_1   - Dv * sin(alpha)
;>
;> i.e., a vertical step in the ROI is projected onto the tilted detector.  Since only 
;> differences of pattern center coordinates appear, these relations do not depend on 
;> where the detector center is located (between four pixels for an even number of 
;> pixels).  The sample omega angle is assumed to be zero.  The relation is checked 
;> numerically in tests/test_PCshift.pro.
;
;> @param k pattern number (0, 1, or 2)
;> @param xpc, ypc, L pattern center of pattern 1 (k=0)
;> @param theta (optional) detector tilt angle [degrees]; default Efitdata.dettheta
;> @return 3-element float array [xpc_k, ypc_k, L_k]
;
;> @date 12/04/26 MDG 1.0 original, for the three-pattern fit mode
;> @date 12/06/26 MDG 1.1 vertical step projected onto the tilted detector (params.pro convention)
;--------------------------------------------------------------------------
function Efit_PCshift, k, xpc, ypc, L, theta
;
;------------------------------------------------------------
; common blocks
common Efit_data_common, Efitdata

if (k eq 0) then return, float([xpc, ypc, L])

Dh = float(Efitdata.pati[k] - Efitdata.pati[0]) * Efitdata.scanstepx
Dv = float(Efitdata.patj[k] - Efitdata.patj[0]) * Efitdata.scanstepy

if (n_elements(theta) eq 0) then theta = Efitdata.dettheta
alp = ( 90.0 - Efitdata.detMCsig + theta ) * !dtor

xpck = xpc + Dh / Efitdata.detdelta
ypck = ypc - Dv * cos(alp) / Efitdata.detdelta
Lk   = L   - Dv * sin(alp)

return, float([xpck, ypck, Lk])
end
