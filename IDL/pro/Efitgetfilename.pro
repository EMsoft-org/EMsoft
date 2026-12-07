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
; EMsoft:Efitgetfilename.pro
;--------------------------------------------------------------------------
;
; PROGRAM: Efitgetfilename.pro
;
;> @author Marc De Graef, Carnegie Mellon University
;
;> @brief Display an interface and ask user to select an input EBSD pattern file, or a Master Pattern file
;
;> @date 10/13/15 MDG 1.0 first attempt 
;> @date 12/04/26 MDG 1.1 PATTERNFILE=k loads experimental pattern k (1, 2, or 3)
;--------------------------------------------------------------------------
pro Efitgetfilename,validfile,PATTERNFILE=PATTERNFILE,MPFILE=MPFILE,EULERFILE=EULERFILE
 
;------------------------------------------------------------
; common blocks
common Efit_widget_common, Efitwidget_s
common Efit_data_common, Efitdata

common EBSD_EMsoft, MCxtalname, MCmode, nsx, nsy, EkeV, Ehistmin, Ebinsize, depthmax, depthstep, MCsig, MComega, $
                    numEbins, numzbins, accum_e, accum_z, Masterenergyfile, npx, npy, nnE, numset, mLPNH, mLPSH, Masterxtalname, expEBSDpattern, EBSDpattern
common inverseGaussian, inverseGaussianMask
common Efit_threepattern_common, expEBSDpatterns, EBSDpatterns


  validfile = 0

  s = ''
  cd,current = s
  Efitdata.homefolder = s
  if (Efitdata.Efitroot eq 'undefined') then begin
    Efitdata.Efitroot = Efitdata.homefolder
  end 

  rootpath = Efitdata.Efitroot

  if keyword_set(PATTERNFILE) then begin
; PATTERNFILE = pattern number (1, 2, or 3); /PATTERNFILE loads pattern 1
    kk = long(PATTERNFILE) - 1
    if (kk gt 0) and (Efitdata.patloaded[0] eq 0) then begin
      Core_Print,'Please load experimental pattern 1 first'
      goto, skip
    endif
    res=dialog_pickfile(title='Select experimental EBSD pattern file '+string(kk+1,format="(I1)"),path=rootpath,filter='*.jpg;*.jpeg;*.tiff;*.tif;*.bmp')
    if (res eq '') then begin
	  Core_Print,'No selection made'
	  goto, skip
    end
; find the last folder separator
	spos = strpos(res,'/',/reverse_search)
	dpos = strpos(res,'.',/reverse_search)
	pathname = strmid(res,0,spos)
	filename = strmid(res,spos+1)
	suffix = strmid(res,dpos+1)

; then load the image
        pattern = read_image(res)
        if (n_elements(pattern) le 1) then begin
          Core_Print,'Unable to read image file '+res
          goto, skip
        endif
; get the dimensions of the pattern; if this is an RGB-style file, extract one color plane only
        sz = size(pattern)
        if (sz[0] eq 3) then begin
          sz = size(pattern,/dimensions)
          if (sz[0] eq 3) then pattern = reform(pattern[0,*,*]) else pattern = reform(pattern[*,*,0])
        end 
; added 6/18/16
        if ((suffix eq 'tif') or (suffix eq 'tiff')) then pattern = reverse(pattern,2)
        sz = size(pattern,/dimensions)

; patterns 2 and 3 must have the same dimensions as pattern 1
        if (kk gt 0) then begin
          if ((sz[0] ne Efitdata.detnumsx) or (sz[1] ne Efitdata.detnumsy)) then begin
            Core_Print,'Pattern '+string(kk+1,format="(I1)")+' dimensions '+string(sz,format="(I5,' x',I5)")+ $
                       ' differ from those of pattern 1; pattern not loaded'
            goto, skip
          endif
        end else begin
; a new pattern 1 with different dimensions invalidates patterns 2 and 3
          if ((sz[0] ne Efitdata.detnumsx) or (sz[1] ne Efitdata.detnumsy) or (n_elements(expEBSDpatterns) le 1)) then begin
            if (total(Efitdata.patloaded[1:2]) gt 0) then Core_Print,'Pattern dimensions changed; patterns 2 and 3 need to be reloaded'
            Efitdata.patloaded = [0L,0L,0L]
            for i=1,2 do WIDGET_CONTROL, SET_VALUE='', Efitwidget_s.patfilename[i]
            expEBSDpatterns = fltarr(sz[0],sz[1],3)
            EBSDpatterns = fltarr(sz[0],sz[1],3)
          endif
          Efitdata.detnumsx = sz[0]
          Efitdata.detnumsy = sz[1]
          Efitdata.patternfilesize = (file_info(res)).size
          Efitdata.patternpathname = pathname
          Efitdata.patternfilename = filename
          Efitdata.EBSPsuffix = suffix
; added 8/3/16: inverseGaussian mask
	  inverseGaussianMask = fltarr(sz)
	  line = findgen(sz[0])-0.5*float(sz[0]-1)     ; centered on the detector center
	  xgrid = fltarr(sz)
	  for i=0,sz[1]-1 do xgrid[0:*,i] = line[0:*]
	  line = findgen(sz[1])-0.5*float(sz[1]-1)
	  ygrid = fltarr(sz)
	  for i=0,sz[0]-1 do ygrid[i,0:*] = line[0:*]
          grid = xgrid^2+ygrid^2
	  grid = grid / float(max(sz)/2)^2
	  inverseGaussianMask = 1.0-0.75*exp(-grid*1.5)
	  inverseGaussianMask = reform(inverseGaussianMask,sz[0]*sz[1])
; set the corresponding widgets to these values
          WIDGET_CONTROL, set_value=string(sz[0],format="(I5)"), Efitwidget_s.detnumsx
          WIDGET_CONTROL, set_value=string(sz[1],format="(I5)"), Efitwidget_s.detnumsy
          Core_Print,' Pattern dimensions set'
; and activate the master pattern button and the load buttons for patterns 2 and 3
          WIDGET_CONTROL, Efitwidget_s.mploadfile, sensitive = 1
          for i=1,2 do WIDGET_CONTROL, Efitwidget_s.patload[i], sensitive = 1
        endelse

	validfile = 1
        Efitdata.Efitroot = pathname
        Efitdata.patfilenames[kk] = filename
        Efitdata.patloaded[kk] = 1
        expEBSDpatterns[*,*,kk] = float(pattern)
        if (kk eq Efitdata.curpat) then expEBSDpattern = pattern

  	WIDGET_CONTROL, SET_VALUE=filename, Efitwidget_s.patfilename[kk]

  	Core_Print,' Experimental pattern '+string(kk+1,format="(I1)")+': '+res
  endif

  if keyword_set(MPFILE) then begin 
    res=dialog_pickfile(title='Select a valid Master Pattern data file',path=rootpath,filter='*.h5')
    if (res eq '') then begin
	  Core_Print,'No selection made'
	  goto, skip
    end
	validfile = 1
  	finfo = file_info(res)
	Efitdata.mpfilesize = finfo.size
; find the last folder separator
	spos = strpos(res,'/',/reverse_search)
	dpos = strpos(res,'.',/reverse_search)
	plen = strlen(res)
	Efitdata.pathname = strmid(res,0,spos)
	Efitdata.mpfilename = strmid(res,spos+1)
	Efitdata.suffix = strmid(res,dpos+1)

  	WIDGET_CONTROL, SET_VALUE=Efitdata.mpfilename, Efitwidget_s.mpfilename

  	Core_Print,' full path '+res
  	Core_Print,' path '+Efitdata.pathname
  	Core_Print,' data file '+Efitdata.mpfilename
  	Core_Print,' suffix '+Efitdata.suffix
  endif

  if keyword_set(EULERFILE) then begin 
    res=dialog_pickfile(title='Enter *.txt file name for Euler angles',path=rootpath,filter='*.txt',default_extension='txt',/write)
    if (res eq '') then begin
	  Core_Print,'No selection made'
	  goto, skip
    end
	validfile = 1
; find the last folder separator
	spos = strpos(res,'/',/reverse_search)
	dpos = strpos(res,'.',/reverse_search)
	plen = strlen(res)
	Efitdata.eulerpathname = strmid(res,0,spos)
	Efitdata.eulerfilename = strmid(res,spos+1)
	Efitdata.eulersuffix = strmid(res,dpos+1)

  	Core_Print,' full path '+res
  	Core_Print,' path '+Efitdata.eulerpathname
  	Core_Print,' data file '+Efitdata.eulerfilename
  	Core_Print,' suffix '+Efitdata.eulersuffix
  endif

skip:
end

