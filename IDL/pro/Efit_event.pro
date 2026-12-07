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
; EMsoft:Efit_event.pro
;--------------------------------------------------------------------------
;
; PROGRAM: Efit_event.pro
;
;> @author Marc De Graef, Carnegie Mellon University
;
;> @brief main event handler for Efit.pro program
;
;> @date 10/13/15 MDG 1.0 first attempt at a user-friendly interface
;> @date 12/04/26 MDG 1.1 three-pattern mode; fixed event names and name list output
;--------------------------------------------------------------------------
pro Efit_setij, k, which
; event handler for the ROI grid coordinate (i,j) widgets of pattern k
common Efit_widget_common, Efitwidget_s
common Efit_data_common, Efitdata

kstr = string(k+1,format="(I1)")
if (which eq 'i') then begin
  Efitdata.pati[k] = Core_WidgetEvent( Efitwidget_s.pati[k], 'Pattern '+kstr+' grid coordinate i set to ', '(I6)', /lng)
end else begin
  Efitdata.patj[k] = Core_WidgetEvent( Efitwidget_s.patj[k], 'Pattern '+kstr+' grid coordinate j set to ', '(I6)', /lng)
endelse
Efit_updatePC,/display
if (Efitdata.npat eq 3) and (Efitdata.patloaded[0] eq 1) then Efit_showpattern
end

;--------------------------------------------------------------------------
pro Efit_PCreport, dummy
; print the pattern centers of all patterns in the three-pattern mode
common Efit_data_common, Efitdata

if (Efitdata.npat ne 3) then return
Efit_storeEulers
Core_Print,'Name list file contains the pattern center of pattern 1; pattern centers in the three-pattern fit:'
for k=0,2 do begin
  pc = Efit_PCshift(k, Efitdata.detxpc, Efitdata.detypc, Efitdata.detL)
  Core_Print,'  pattern '+string(k+1,format="(I1)")+' (i,j)=('+strtrim(Efitdata.pati[k],2)+','+strtrim(Efitdata.patj[k],2)+ $
             '): xpc, ypc, L = '+string(pc,format="(2F9.3,F11.2)")+'  Euler = '+string(Efitdata.eulers[0:2,k],format="(3F9.3)")
endfor
end

;--------------------------------------------------------------------------
pro Efit_event,event

common Efit_widget_common, Efitwidget_s
common Efit_data_common, Efitdata
common CommonCore, status, logmode, logunit
common FitParameters, nFit, fitName, defValue, fitValue, fitStep, fitOnOff, fitManualStep, fitManualUpDown, fitUserLabel, fitStepLabel, fitOnOffLabel, fitUpLabel, fitDownLabel, fitManualStepLabel, fitIterations

common EBSD_EMsoft, MCxtalname, MCmode, nsx, nsy, EkeV, Ehistmin, Ebinsize, depthmax, depthstep, MCsig, MComega, $
                    numEbins, numzbins, accum_e, accum_z, Masterenergyfile, npx, npy, nnE, numset, mLPNH, mLPSH, Masterxtalname, expEBSDpattern, EBSDpattern

common Efitdisplaycommon, mask, maskready, expvector
common Efit_threepattern_common, expEBSDpatterns, EBSDpatterns


if (event.id eq Efitwidget_s.base) then begin
  Efitdata.xlocation = event.x
  Efitdata.ylocation = event.y-25
end else begin

  WIDGET_CONTROL, event.id, GET_UVALUE = eventval         ;find the user value
  
  CASE eventval OF
        'EXPFILE1': begin
; ask the user to select the data file for pattern 1
		Efitgetfilename,validfile,PATTERNFILE=1
                if (validfile eq 1) then begin
; start the controller widget (it if isn't already running)
                  if (XRegistered("Efit_control") EQ 0) then begin
                    Efit_control
                  endif
; (re)create the display widget, since the pattern dimensions may have changed
                  if (XRegistered("Efit_display") NE 0) then begin
		    WIDGET_CONTROL, Efitwidget_s.displaybase, /DESTROY
                  endif 
                  Efit_display
                  EBSDpattern = replicate(0.0,Efitdata.detnumsx,Efitdata.detnumsy)
                  if (Efitdata.curpat eq 0) then expEBSDpattern = reform(expEBSDpatterns[*,*,0])
                  maskready = 0
                  Efit_showpattern
                  if (XRegistered("Efit_navigator") NE 0) then begin
		    WIDGET_CONTROL, Efitwidget_s.navigatorbase, /DESTROY
                  endif 
		  Efit_updatePC,/display
		  Efit_navigator
                endif
        endcase

        'EXPFILE2': begin
		Efitgetfilename,validfile,PATTERNFILE=2
                if (validfile eq 1) then begin
                  if (Efitdata.npat eq 3) then Efit_showpattern else $
                    Core_Print,'Select three-pattern mode to use patterns 2 and 3'
                endif
        endcase

        'EXPFILE3': begin
		Efitgetfilename,validfile,PATTERNFILE=3
                if (validfile eq 1) then begin
                  if (Efitdata.npat eq 3) then Efit_showpattern else $
                    Core_Print,'Select three-pattern mode to use patterns 2 and 3'
                endif
        endcase

        'MPFILE': begin
; ask the user to select the data file
		Efitgetfilename,validfile,/MPFILE
                if (validfile eq 1) then begin
                  Efitinit
                  WIDGET_CONTROL, Efitwidget_s.compute, sensitive=1
                  WIDGET_CONTROL, Efitwidget_s.gofit, sensitive=1
                  WIDGET_CONTROL, Efitwidget_s.goconstrainedfit, sensitive=1
                  WIDGET_CONTROL, Efitwidget_s.goaltfit, sensitive=1
                  WIDGET_CONTROL, Efitwidget_s.golmfit, sensitive=1
                endif
        endcase

        'COMPUTE': begin
                EfitCalc
                WIDGET_CONTROL, Efitwidget_s.mknml5, sensitive=1
                WIDGET_CONTROL, Efitwidget_s.mknml6, sensitive=1
        endcase

        'GOFIT': begin
                if (Efitdata.displayoption eq 5) then begin
                  Efitdata.displayoption = 4
                  WIDGET_CONTROL, set_value=Efitdata.displayoption, Efitwidget_s.displayoption
                endif
                if (Efitdata.npat eq 3) then Efit_fit3 else Efit_fit
        endcase

        'GOALTFIT': begin
                if (Efitdata.displayoption eq 5) then begin
                  Efitdata.displayoption = 4
                  WIDGET_CONTROL, set_value=Efitdata.displayoption, Efitwidget_s.displayoption
                endif
                Efit_altfit
        endcase

        'BGWIDTH' : begin
                Efitdata.bgwidth = Core_WidgetEvent( Efitwidget_s.bgwidth, 'Band-only background width [pixels] (0 = automatic) set to ', '(I5)', /lng) > 0L
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.bgwidth,format="(I5)"), Efitwidget_s.bgwidth
                if (Efitdata.bgwidth eq 0) then Core_Print,'   automatic width = '+string(Efit_bgwidth(),format="(I4)")+' pixels'
        endcase

        'GOLMFIT': begin
                if (Efitdata.displayoption eq 5) then begin
                  Efitdata.displayoption = 4
                  WIDGET_CONTROL, set_value=Efitdata.displayoption, Efitwidget_s.displayoption
                endif
                Efit_lmfit, maxiter=Efitdata.lmmaxiter, coarse=Efitdata.lmcoarse
        endcase

        'LMMAXITER' : begin
                Efitdata.lmmaxiter = Core_WidgetEvent( Efitwidget_s.lmmaxiter, 'Joint LM fit: maximum number of iterations set to ', '(I4)', /lng) > 1L
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.lmmaxiter,format="(I4)"), Efitwidget_s.lmmaxiter
        endcase

        'LMCOARSE' : begin
                Efitdata.lmcoarse = Core_WidgetEvent( Efitwidget_s.lmcoarse, 'Joint LM fit: number of coarse alternating cycles set to ', '(I3)', /lng) > 0L
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.lmcoarse,format="(I3)"), Efitwidget_s.lmcoarse
        endcase

        'ALTMAXCYCLES' : begin
                Efitdata.altmaxcycles = Core_WidgetEvent( Efitwidget_s.altmaxcycles, 'Alternating fit: maximum number of cycles set to ', '(I4)', /lng) > 1L
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.altmaxcycles,format="(I4)"), Efitwidget_s.altmaxcycles
        endcase

        'ALTTOL' : begin
                Efitdata.alttol = abs(Core_WidgetEvent( Efitwidget_s.alttol, 'Alternating fit: similarity tolerance per cycle set to ', '(E8.1)', /flt))
        endcase

        'GOCONSTRAINEDFIT': begin
                if (Efitdata.displayoption eq 5) then begin
                  Efitdata.displayoption = 4
                  WIDGET_CONTROL, set_value=Efitdata.displayoption, Efitwidget_s.displayoption
                endif
                if (Efitdata.npat eq 3) then Efit_fit3,/constrained else Efit_constrainedfit,'NelderMead'
        endcase

 	'QUIT': begin
		Efit_storeEulers
		Efitwritepreferences
; do a general cleanup of potentially open widgets
                if (XRegistered("Efit_control") NE 0) then begin
		  WIDGET_CONTROL, Efitwidget_s.controlbase, /DESTROY
                endif
                if (XRegistered("Efit_display") NE 0) then begin
		  WIDGET_CONTROL, Efitwidget_s.displaybase, /DESTROY
                endif
                if (XRegistered("Efit_navigator") NE 0) then begin
      WIDGET_CONTROL, Efitwidget_s.navigatorbase, /DESTROY
                endif

 		Core_Print,'Quitting program',/blank
                wait,1.0
		WIDGET_CONTROL, Efitwidget_s.base, /DESTROY
		!EXCEPT=1
	endcase

; some image processing parameters
        'HIPASSCUTOFF' : begin
                Efitdata.hipasscutoff = Core_WidgetEvent( Efitwidget_s.hipasscutoff,  'hipass cut off set to ', '(F9.2)', /flt)
                if (Efitdata.hipasscutoff gt 0.5) then begin
                  Efitdata.hipasscutoff = 0.5
                  Core_Print,'Hipass filter cutoff should be smaller than 0.5'
                endif
                if (Efitdata.hipasscutoff lt 0.0) then begin
                  Efitdata.hipasscutoff = 0.0
                  Core_Print,'Hipass filter cutoff should be positive'
                endif
                Efit_showpattern
        endcase

        'MKNML5' : begin
; write an EMsoft 5.2 EMEBSDDI.nml name list file with name efit_EMEBSDDI.nml
                openw,1,Efitdata.pathname+'/efit_EMEBSDDI.nml'
                printf,1,'&EBSDIndexingdata'
                printf,1,'indexingmode = ''dynamic'','
                printf,1,'similaritymetric = ''ndp'','
                printf,1,'notify = ''off'','
                printf,1,'ipf_wd = 100,'
                printf,1,'ipf_ht = 100,'
                printf,1,'ROI = 0 0 0 0,'
                printf,1,'stepx = 1.0,'
                printf,1,'stepy = 1.0,'
                printf,1,'nnk = 50,'
                printf,1,'nosm = 20,'
                printf,1,'nism = 5,'
                printf,1,'isangle = 1.5,'
                printf,1,'maskfile = ''undefined'','
                printf,1,'maskpattern = ''n'','
                printf,1,'maskradius = 240,'
                printf,1,'hipassw = 0.05,'
                printf,1,'nregions = 10,'
                printf,1,'exptnumsx = '+string(efitdata.detnumsx,format="(I5)")+','
                printf,1,'exptnumsy = '+string(efitdata.detnumsy,format="(I5)")+','
                printf,1,'binning = 1, '
                printf,1,'numsx = '+string(efitdata.detnumsx,format="(I5)")+','
                printf,1,'numsy = '+string(efitdata.detnumsy,format="(I5)")+','
                printf,1,'ncubochoric = 100,'
                printf,1,'thetac = '+string(efitdata.dettheta,format="(F5.1)")+','
                printf,1,'omega = '+string(efitdata.detomega,format="(F5.1)")+','
                printf,1,'L = '+string(efitdata.detL,format="(F12.5)")+','
                printf,1,'delta = '+string(efitdata.detdelta,format="(F12.5)")+','
                printf,1,'xpc = '+string(efitdata.detxpc,format="(F12.5)")+','
                printf,1,'ypc = '+string(efitdata.detypc,format="(F12.5)")+','
                printf,1,'energymin = '+string(EkeV - float(numebins-1)*ebinsize,format="(F12.5)")+','
                printf,1,'energymax = '+string(EkeV,format="(F12.5)")+','
                printf,1,'beamcurrent = '+string(efitdata.detbeamcurrent,format="(F12.5)")+','
                printf,1,'dwelltime = '+string(efitdata.detdwelltime,format="(F12.5)")+','
                printf,1,'scalingmode = ''gam'','
                printf,1,'gammavalue = '+string(efitdata.detgamma,format="(F12.5)")+','
                printf,1,'exptfile = ''undefined'','
                printf,1,'inputtype = ''binary'','
                printf,1,'hdfstrings = '''' '''' '''' '''' '''' '''' '''' '''' '''' '''' ,'
                printf,1,'tmpfile = ''EMEBSDdict_tmp.data'','
                printf,1,'keeptmpfile = ''n'','
                printf,1,'usetmpfile = ''n'','
                printf,1,'datafile = ''undefined'','
                printf,1,'ctffile = ''undefined'','
                printf,1,'angfile = ''undefined'','
                printf,1,'eulerfile = ''undefined'','
                printf,1,'dictfile = ''undefined'','
                printf,1,'masterfile = '''+strtrim(Efitdata.mpfilename)+''','
                printf,1,'refinementnmlfile = ''undefined'','
                printf,1,'numdictsingle = 1024,'
                printf,1,'numexptsingle = 1024,'
                printf,1,'nthreads = 1,'
                printf,1,'platid = 1,'
                printf,1,'devid = 1,'
                printf,1,'multidevid = 0 0 0 0 0 0 0 0,'
                printf,1,'usenumd = 0,'
                printf,1,'/'
                close,1
                core_print,'fit data stored in EMsoft 5.2 name list file efit_EMEBSDDI.nml'
                Efit_PCreport
        endcase

        'MKNML6' : begin
; write an EMsoftOO 6.0 EMDI.nml name list file with name efit_EMDI.nml
                openw,1,Efitdata.pathname+'/efit_EMDI.nml'
                printf,1,'&DIdata'
                printf,1,'indexingmode = ''dynamic'','
                printf,1,'similaritymetric = ''ndp'','
                printf,1,'notify = ''off'','
                printf,1,'ipf_wd = 100,'
                printf,1,'ipf_ht = 100,'
                printf,1,'ROI = 0 0 0 0,'
                printf,1,'stepx = 1.0,'
                printf,1,'stepy = 1.0,'
                printf,1,'nnk = 50,'
                printf,1,'nosm = 20,'
                printf,1,'nism = 5,'
                printf,1,'isangle = 1.5,'
                printf,1,'maskfile = ''undefined'','
                printf,1,'maskpattern = ''n'','
                printf,1,'maskradius = 240,'
                printf,1,'hipassw = 0.05,'
                printf,1,'nregions = 10,'
                printf,1,'exptnumsx = '+string(efitdata.detnumsx,format="(I5)")+','
                printf,1,'exptnumsy = '+string(efitdata.detnumsy,format="(I5)")+','
                printf,1,'binning = 1, '
                printf,1,'numsx = '+string(efitdata.detnumsx,format="(I5)")+','
                printf,1,'numsy = '+string(efitdata.detnumsy,format="(I5)")+','
                printf,1,'doNLPAR = .FALSE.,'
                printf,1,'sw = 3,'
                printf,1,'lambda = 0.375,'
                printf,1,'ncubochoric = 100,'
                printf,1,'thetac = '+string(efitdata.dettheta,format="(F5.1)")+','
                printf,1,'omega = '+string(efitdata.detomega,format="(F5.1)")+','
                printf,1,'L = '+string(efitdata.detL,format="(F12.5)")+','
                printf,1,'delta = '+string(efitdata.detdelta,format="(F12.5)")+','
                printf,1,'xpc = '+string(efitdata.detxpc,format="(F12.5)")+','
                printf,1,'ypc = '+string(efitdata.detypc,format="(F12.5)")+','
                printf,1,'energymin = '+string(EkeV - float(numebins-1)*ebinsize,format="(F12.5)")+','
                printf,1,'energymax = '+string(EkeV,format="(F12.5)")+','
                printf,1,'beamcurrent = '+string(efitdata.detbeamcurrent,format="(F12.5)")+','
                printf,1,'dwelltime = '+string(efitdata.detdwelltime,format="(F12.5)")+','
                printf,1,'scalingmode = ''gam'','
                printf,1,'gammavalue = '+string(efitdata.detgamma,format="(F12.5)")+','
                printf,1,'exptfile = ''undefined'','
                printf,1,'inputtype = ''binary'','
                printf,1,'hdfstrings = '''' '''' '''' '''' '''' '''' '''' '''' '''' '''' ,'
                printf,1,'tmpfile = ''EMEBSDdict_tmp.data'','
                printf,1,'keeptmpfile = ''n'','
                printf,1,'usetmpfile = ''n'','
                printf,1,'datafile = ''undefined'','
                printf,1,'ctffile = ''undefined'','
                printf,1,'angfile = ''undefined'','
                printf,1,'eulerfile = ''undefined'','
                printf,1,'dictfile = ''undefined'','
                printf,1,'masterfile = '''+strtrim(Efitdata.mpfilename)+''','
                printf,1,'refinementnmlfile = ''undefined'','
                printf,1,'numdictsingle = 1024,'
                printf,1,'numexptsingle = 1024,'
                printf,1,'nthreads = 1,'
                printf,1,'platid = 1,'
                printf,1,'devid = 1,'
                printf,1,'multidevid = 0 0 0 0 0 0 0 0,'
                printf,1,'usenumd = 0,'
                printf,1,'/'
                close,1
                Core_print,'fit data stored in EMsoftOO 6.0 name list file efit_EMDI.nml'
                Efit_PCreport
        endcase

; next are the non-refinable parameter widgets
        'DETTHETA' : begin
                Efitdata.dettheta = Core_WidgetEvent( Efitwidget_s.dettheta,  'Detector tilt angle set to [degree] ', '(F9.2)', /flt)
                EfitCalc
	endcase
        'DETNUMSX' : begin
; the pattern dimensions are determined by the experimental pattern and cannot be edited
                WIDGET_CONTROL, set_value=string(Efitdata.detnumsx,format="(I4)"), Efitwidget_s.detnumsx
                Core_Print,'The pattern dimensions are set by the experimental pattern file'
	endcase
        'DETNUMSY' : begin
                WIDGET_CONTROL, set_value=string(Efitdata.detnumsy,format="(I4)"), Efitwidget_s.detnumsy
                Core_Print,'The pattern dimensions are set by the experimental pattern file'
	endcase
        'PATI1' : Efit_setij, 0, 'i'
        'PATI2' : Efit_setij, 1, 'i'
        'PATI3' : Efit_setij, 2, 'i'
        'PATJ1' : Efit_setij, 0, 'j'
        'PATJ2' : Efit_setij, 1, 'j'
        'PATJ3' : Efit_setij, 2, 'j'
        'SCANSTEPX' : begin
                Efitdata.scanstepx = Core_WidgetEvent( Efitwidget_s.scanstepx,  'Scan step size along i set to [micron] ', '(F8.3)', /flt)
                Efit_updatePC,/display
                if (Efitdata.npat eq 3) then Efit_showpattern
	endcase
        'SCANSTEPY' : begin
                Efitdata.scanstepy = Core_WidgetEvent( Efitwidget_s.scanstepy,  'Scan step size along j set to [micron] ', '(F8.3)', /flt)
                Efit_updatePC,/display
                if (Efitdata.npat eq 3) then Efit_showpattern
	endcase
        'DETDELTA' : begin
                Efitdata.detdelta = Core_WidgetEvent( Efitwidget_s.detdelta,  'Scintillator pixel size set to [micron] ', '(F9.2)', /flt)
		Efit_updatePC,/display
                EfitCalc
	endcase
        'DETBEAMCURRENT' : begin
                Efitdata.detbeamcurrent = Core_WidgetEvent( Efitwidget_s.detbeamcurrent,  'Beam current set to [nA] ', '(F9.2)', /flt)
                EfitCalc
	endcase
        'DETDWELLTIME' : begin
                Efitdata.detdwelltime = Core_WidgetEvent( Efitwidget_s.detdwelltime,  'Dwell time set to [mu s] ', '(F9.2)', /flt)
                EfitCalc
	endcase


;fitUserLabel = ['DETL','DETOMEGA','DETXPC','DETYPC','DETGAMMA','DETphi1','DETphi','DETphi2','DETtheta']]
        'DETL' : begin
                Efitdata.detL = Core_WidgetEvent( Efitwidget_s.fitValue[0],  'Scintillator distance set to [micron] ', '(F9.2)', /flt)
		Efit_updatePC,/display
	endcase
        'DETOMEGA' : begin
                Efitdata.detomega = Core_WidgetEvent( Efitwidget_s.fitValue[1],  'Sample omega angle set to [degrees] ', '(F9.2)', /flt)
	endcase
        'DETXPC' : begin
                newx = Core_WidgetEvent( Efitwidget_s.fitValue[2],  'Pattern center x set to [pixels] ', '(F9.2)', /flt)
                Efitdata.detxpc = newx
; we need to update the Euler angles to undo this shift in terms of a rotation, so that
; the pattern itself stays roughly stationary
                Efit_updateEulers, newx, Efitdata.detypc
                Efit_updatePC,/display
	endcase
        'DETYPC' : begin
               newy = Core_WidgetEvent( Efitwidget_s.fitValue[3],  'Pattern center y set to [pixels] ', '(F9.2)', /flt)
                Efitdata.detypc = newy
; we need to update the Euler angles to undo this shift in terms of a rotation, so that
; the pattern itself stays roughly stationary
                Efit_updateEulers, Efitdata.detxpc, newy
                Efit_updatePC,/display
	endcase
        'DETGAMMA' : begin
                Efitdata.detgamma = Core_WidgetEvent( Efitwidget_s.fitValue[4],  'Intensity gammma value set to ', '(F9.2)', /flt)
	endcase
        'DETphi1' : begin
                Efitdata.detphi1 = Core_WidgetEvent( Efitwidget_s.fitValue[5],  'Euler phi1 angle set to [degrees] ', '(F9.2)', /flt)
	endcase
        'DETphi' : begin
                Efitdata.detphi = Core_WidgetEvent( Efitwidget_s.fitValue[6],  'Euler Phi angle set to [degrees] ', '(F9.2)', /flt)
	endcase
        'DETphi2' : begin
                Efitdata.detphi2 = Core_WidgetEvent( Efitwidget_s.fitValue[7],  'Euler phi2 angle set to [degrees] ', '(F9.2)', /flt)
	endcase
        'DETtheta' : begin
                Efitdata.dettheta = Core_WidgetEvent( Efitwidget_s.fitValue[8],  'Detector tilt angle set to [degrees] ', '(F9.2)', /flt)
; next, update the rotation quaternions for navigation
		ang = Efitdata.navstepsize * !dtor * 0.5
		cang = cos(ang)
		sang = sin(ang)
		eta = (Efitdata.detMCsig - Efitdata.dettheta) * !dtor
		delta = !pi*0.5 - eta
		ceta = cos(eta)
		seta = sin(eta)
		cdelta = cos(delta)
		sdelta = sin(delta)
		Efitdata.navqx = [ cang, 0.0, sang, 0.0]
		Efitdata.navqy = [ cang, sang*cdelta, 0.0, -sang*sdelta]
		Efitdata.navqz = [ cang, sang*ceta, 0.0, sang*seta]
	endcase

;fitStepLabel = ['DETsL','DETsOMEGA','DETsXPC','DETsYPC','DETsGAMMA','DETsphi1','DETsphi','DETsphi2','DETstheta']
        'DETsL' : begin
                Efitdata.detsL = Core_WidgetEvent( Efitwidget_s.fitStep[0],  'Scintillator distance step size set to [micron] ', '(F9.2)', /flt)
                fitStep[0] = Efitdata.detsL
	endcase
        'DETsOMEGA' : begin
                Efitdata.detsomega = Core_WidgetEvent( Efitwidget_s.fitStep[1],  'Sample omega angle step size set to [degrees] ', '(F9.2)', /flt)
                fitStep[1] = Efitdata.detsomega
	endcase
        'DETsXPC' : begin
                Efitdata.detsxpc = Core_WidgetEvent( Efitwidget_s.fitStep[2],  'Pattern center x step size set to [pixels] ', '(F9.2)', /flt)
                fitStep[2] = Efitdata.detsxpc
	endcase
        'DETsYPC' : begin
                Efitdata.detsypc = Core_WidgetEvent( Efitwidget_s.fitStep[3],  'Pattern center y step size set to [pixels] ', '(F9.2)', /flt)
                fitStep[3] = Efitdata.detsypc
	endcase
        'DETsGAMMA' : begin
                Efitdata.detsgamma = Core_WidgetEvent( Efitwidget_s.fitStep[4],  'Intensity gammma step size value set to ', '(F9.2)', /flt)
                fitStep[4] = Efitdata.detsgamma
	endcase
        'DETsphi1' : begin
                Efitdata.detsphi1 = Core_WidgetEvent( Efitwidget_s.fitStep[5],  'Euler phi1 angle step size set to [degrees] ', '(F9.2)', /flt)
                fitStep[5] = Efitdata.detsphi1
	endcase
        'DETsphi' : begin
                Efitdata.detsphi = Core_WidgetEvent( Efitwidget_s.fitStep[6],  'Euler Phi angle step size set to [degrees] ', '(F9.2)', /flt)
                fitStep[6] = Efitdata.detsphi
	endcase
        'DETsphi2' : begin
                Efitdata.detsphi2 = Core_WidgetEvent( Efitwidget_s.fitStep[7],  'Euler phi2 angle step size set to [degrees] ', '(F9.2)', /flt)
                fitStep[7] = Efitdata.detsphi2
	endcase
        'DETstheta' : begin
                Efitdata.detstheta = Core_WidgetEvent( Efitwidget_s.fitStep[8],  'Detector tilt angle step size set to [degrees] ', '(F9.2)', /flt)
                fitStep[8] = Efitdata.detstheta
	endcase

;fitOnOffLabel = ['DEToL','DEToOMEGA','DEToXPC','DEToYPC','DEToGAMMA','DETophi1','DETophi','DETophi2','DETotheta']
; these are dealt with in Efitevent.pro

;fitUpLabel = ['DETuL','DETuOMEGA','DETuXPC','DETuYPC','DETuGAMMA','DETuphi1','DETuphi','DETuphi2','DETutheta']
        'DETuL' : begin
                Efitdata.detL += float(Efitdata.detmL)
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.detL,FORMAT='(F9.2)'), Efitwidget_s.fitValue[0]
                Core_Print, 'Scintillator distance set to [micron] '+string(Efitdata.detL,FORMAT='(F9.2)')
		Efit_updatePC,/display
                EfitCalc
	endcase
        'DETuOMEGA' : begin
                Efitdata.detomega += float(Efitdata.detmomega)
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.detomega,FORMAT='(F9.2)'), Efitwidget_s.fitValue[1]
                Core_Print, 'Sample omega angle set to [degree] '+string(Efitdata.detomega,FORMAT='(F9.2)')
                EfitCalc
	endcase
        'DETuXPC' : begin
                Efit_updateEulers, Efitdata.detxpc+Efitdata.detmxpc, Efitdata.detypc
                Efitdata.detxpc += float(Efitdata.detmxpc)
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.detxpc,FORMAT='(F9.2)'), Efitwidget_s.fitValue[2]
                Core_Print, 'Pattern center x set to [pixels] '+string(Efitdata.detxpc,FORMAT='(F9.2)')
		Efit_updatePC,/display
                EfitCalc
	endcase
        'DETuYPC' : begin
                Efit_updateEulers, Efitdata.detxpc, Efitdata.detypc+Efitdata.detmypc
                Efitdata.detypc += float(Efitdata.detmypc)
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.detypc,FORMAT='(F9.2)'), Efitwidget_s.fitValue[3]
                Core_Print, 'Pattern center y set to [pixels] '+string(Efitdata.detypc,FORMAT='(F9.2)')
		Efit_updatePC,/display
                EfitCalc
	endcase
        'DETuGAMMA' : begin
                Efitdata.detgamma += float(Efitdata.detmgamma)
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.detgamma,FORMAT='(F9.2)'), Efitwidget_s.fitValue[4]
                Core_Print, 'Intensity gamma value set to '+string(Efitdata.detgamma,FORMAT='(F9.2)')
                EfitCalc
	endcase
        'DETuphi1' : begin
                Efitdata.detphi1 += float(Efitdata.detmphi1)
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.detphi1,FORMAT='(F9.2)'), Efitwidget_s.fitValue[5]
                Core_Print, 'Euler angle phi1 set to '+string(Efitdata.detphi1,FORMAT='(F9.2)')
                EfitCalc
	endcase
        'DETuphi' : begin
                Efitdata.detphi += float(Efitdata.detmphi)
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.detphi,FORMAT='(F9.2)'), Efitwidget_s.fitValue[6]
                Core_Print, 'Euler angle phi set to '+string(Efitdata.detphi,FORMAT='(F9.2)')
                EfitCalc
	endcase
        'DETuphi2' : begin
                Efitdata.detphi2 += float(Efitdata.detmphi2)
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.detphi2,FORMAT='(F9.2)'), Efitwidget_s.fitValue[7]
                Core_Print, 'Euler angle phi2 set to '+string(Efitdata.detphi2,FORMAT='(F9.2)')
                EfitCalc
	endcase
        'DETutheta' : begin
                Efitdata.dettheta += float(Efitdata.detmtheta)
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.dettheta,FORMAT='(F9.2)'), Efitwidget_s.fitValue[8]
                Core_Print, 'Detector tilt angle set to '+string(Efitdata.dettheta,FORMAT='(F9.2)')
                EfitCalc
	endcase

;fitDownLabel = ['DETdL','DETdOMEGA','DETdXPC','DETdYPC','DETdGAMMA','DETdphi1','DETdphi','DETdphi2','DETdtheta']
        'DETdL' : begin
                Efitdata.detL -= float(Efitdata.detmL)
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.detL,FORMAT='(F9.2)'), Efitwidget_s.fitValue[0]
                Core_Print, 'Scintillator distance set to [micron] '+string(Efitdata.detL,FORMAT='(F9.2)')
		Efit_updatePC,/display
                EfitCalc
	endcase
        'DETdOMEGA' : begin
                Efitdata.detomega -= float(Efitdata.detmomega)
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.detomega,FORMAT='(F9.2)'), Efitwidget_s.fitValue[1]
                Core_Print, 'Sample omega angle set to [degree] '+string(Efitdata.detomega,FORMAT='(F9.2)')
                EfitCalc
	endcase
        'DETdXPC' : begin
                Efit_updateEulers, Efitdata.detxpc-Efitdata.detmxpc, Efitdata.detypc
                Efitdata.detxpc -= float(Efitdata.detmxpc)
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.detxpc,FORMAT='(F9.2)'), Efitwidget_s.fitValue[2]
                Core_Print, 'Pattern center x set to [pixels] '+string(Efitdata.detxpc,FORMAT='(F9.2)')
		Efit_updatePC,/display
                EfitCalc
	endcase
        'DETdYPC' : begin
                Efit_updateEulers, Efitdata.detxpc, Efitdata.detypc-Efitdata.detmypc 
                Efitdata.detypc -= float(Efitdata.detmypc)
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.detypc,FORMAT='(F9.2)'), Efitwidget_s.fitValue[3]
                Core_Print, 'Pattern center y set to [pixels] '+string(Efitdata.detypc,FORMAT='(F9.2)')
		Efit_updatePC,/display
                EfitCalc
	endcase
        'DETdGAMMA' : begin
                Efitdata.detgamma -= float(Efitdata.detmgamma)
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.detgamma,FORMAT='(F9.2)'), Efitwidget_s.fitValue[4]
                Core_Print, 'Intensity gamma value set to '+string(Efitdata.detgamma,FORMAT='(F9.2)')
                EfitCalc
	endcase
        'DETdphi1' : begin
                Efitdata.detphi1 -= float(Efitdata.detmphi1)
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.detphi1,FORMAT='(F9.2)'), Efitwidget_s.fitValue[5]
                Core_Print, 'Euler angle phi1 set to '+string(Efitdata.detphi1,FORMAT='(F9.2)')
                EfitCalc
	endcase
        'DETdphi' : begin
                Efitdata.detphi -= float(Efitdata.detmphi)
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.detphi,FORMAT='(F9.2)'), Efitwidget_s.fitValue[6]
                Core_Print, 'Euler angle phi set to '+string(Efitdata.detphi,FORMAT='(F9.2)')
                EfitCalc
	endcase
        'DETdphi2' : begin
                Efitdata.detphi2 -= float(Efitdata.detmphi2)
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.detphi2,FORMAT='(F9.2)'), Efitwidget_s.fitValue[7]
                Core_Print, 'Euler angle phi2 set to '+string(Efitdata.detphi2,FORMAT='(F9.2)')
                EfitCalc
	endcase
        'DETdtheta' : begin
                Efitdata.dettheta-= float(Efitdata.detmtheta)
                WIDGET_CONTROL, SET_VALUE=string(Efitdata.dettheta,FORMAT='(F9.2)'), Efitwidget_s.fitValue[8]
                Core_Print, 'Detector tilt angle set to '+string(Efitdata.dettheta,FORMAT='(F9.2)')
                EfitCalc
	endcase

;fitManualStepLabel = ['DETmL','DETmOMEGA','DETmXPC','DETmYPC','DETmGAMMA','DETmphi1','DETmphi','DETmphi2','DETmtheta']
        'DETmL' : begin
                Efitdata.detmL = Core_WidgetEvent( Efitwidget_s.fitManualStep[0],  'Scintillator distance manual step size set to [micron] ', '(F9.2)', /flt)
	endcase
        'DETmOMEGA' : begin
                Efitdata.detmomega = Core_WidgetEvent( Efitwidget_s.fitManualStep[1],  'Sample omega angle manual step size set to [degrees] ', '(F9.2)', /flt)
	endcase
        'DETmXPC' : begin
                Efitdata.detmxpc = Core_WidgetEvent( Efitwidget_s.fitManualStep[2],  'Pattern center x manual step size set to [pixels] ', '(F9.2)', /flt)
	endcase
        'DETmYPC' : begin
                Efitdata.detmypc = Core_WidgetEvent( Efitwidget_s.fitManualStep[3],  'Pattern center y manual step size set to [pixels] ', '(F9.2)', /flt)
	endcase
        'DETmGAMMA' : begin
                Efitdata.detmgamma = Core_WidgetEvent( Efitwidget_s.fitManualStep[4],  'Intensity gammma manual step size value set to ', '(F9.2)', /flt)
	endcase
        'DETmphi1' : begin
                Efitdata.detmphi1 = Core_WidgetEvent( Efitwidget_s.fitManualStep[5],  'Euler phi1 angle manual step size set to [degrees] ', '(F9.2)', /flt)
	endcase
        'DETmphi' : begin
                Efitdata.detmphi = Core_WidgetEvent( Efitwidget_s.fitManualStep[6],  'Euler Phi angle step manual size set to [degrees] ', '(F9.2)', /flt)
	endcase
        'DETmphi2' : begin
                Efitdata.detmphi2 = Core_WidgetEvent( Efitwidget_s.fitManualStep[7],  'Euler phi2 angle step manual size set to [degrees] ', '(F9.2)', /flt)
	endcase
        'DETmtheta' : begin
                Efitdata.detmtheta = Core_WidgetEvent( Efitwidget_s.fitManualStep[8],  'Detector tilt angle step manual size set to [degrees] ', '(F9.2)', /flt)
	endcase

  else: MESSAGE, "Efit_event: Event User Step "+eventval+" Not Found"

  endcase


endelse

end
