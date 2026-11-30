;+
; FUNCTION get_sd_ave
;
; :Description:
; 	Obtain a tplot variable-type structure storing a time series of the values
; 	averaged over the given latitude/longitude range.
;
; :PARAMTERS:
; vn : a tplot variable the values in which are to be averaged
;
; :KEYWORD:
; latrng: the geographical latitude range for which the given values are averaged
; lonrng: the geographical longitude range for averaging
; maglat: Set this keyword if you give the latrng in magnetic latitude
; maglon: Set this if you give the lonrng in magnetic longitude
; new_vn: Set a string to create a new tplot variable containing the averaged values
;
; :EXAMPLES:
;   erg_load_sdfit, site='hok',/get
;   dat = get_sd_ave( 'sd_hok_vlos_1', latrng=[60,70], lonrng=[140,170] )
;   dat2= get_sd_ave( 'sd_hok_vlos_1', latrng=[60,70], lonrng=[140,170], losv_thres=[-1000, 1000]
;
; :Author:
; 	Tomo Hori (E-mail: horit@isee.nagoya-u.ac.jp)
;
; :HISTORY:
; 	2011/07/03: Created
;
; $LastChangedBy:$
; $LastChangedDate:$
; $LastChangedRevision:$
; $URL:$
;-
; A helper function to check if the argument x (scalar or array) falls in the angular range given by
; the argument range (a 2-element 1-D array). Both x and range should be given in degree.
function in_phirng, x, range, west = west
  compile_opt idl2

  if dimen(range) ne 2 then RETURN, -1

  range = (range + 360.) mod 360.
  if range[0] lt 0. or range[1] lt 0. then RETURN, -1

  if range[0] lt range[1] then begin
    RETURN, (x ge range[0] and x lt range[1])
  endif else begin
    RETURN, (x ge range[0] or x lt range[1])
  endelse

  RETURN, -1
end

FUNCTION get_sd_ave, vn, latrng=latrng, lonrng=lonrng, maglat=maglat, maglon=maglon, new_vn=new_vn, losv_thres=losv_thres, debug=debug
  
  
  ;Check the arguments and keywords
  npar = n_params()
  if npar ne 1 then return, !values.f_nan
  if (tnames(vn[0])) eq '' then return, !values.f_nan
  if undefined(debug) then debug = 0

  if n_elements(latrng) ne 2 or n_elements(lonrng) ne 2 then return, !values.f_nan
  if defined(losv_thres) then begin
    if n_elements(losv_thres) eq 1 then losvrng = [-1, 1] * abs(losv_thres)
    if n_elements(losv_thres) eq 2 then losvrng = minmax( losv_thres)
  endif
  
  is_maglat = keyword_set(maglat)
  is_maglon = keyword_set(maglon)

  ; Initialize the AACGM environment
  if is_maglat then begin
    sd_init
    ; aacgmloadcoef, 2005
  endif

  ; Obtain parts of the variable name
  prefix = strmid(vn, 0, 7) ; e.g., 'sd_hok_'
  suf = strmid(vn, 0, 1, /reverse) ; e.g., '0'
  azmno_vn = prefix + 'azim_no_' + suf
  ptbl_vn = prefix + 'position_tbl_' + suf
  ctbl_vn = prefix + 'positioncnt_tbl_' + suf

  ; Get variable values
  get_timespan, tr ; Time range
  get_data, vn, data = d, lim = vn_lim
  vn_v = d.v
  vn_time = d.x
  get_data, azmno_vn, data = d
  azmno = d.y
  get_data, ctbl_vn, data = d
  lontbl = reform(d.y[0, *, *, 0])
  lattbl = reform(d.y[0, *, *, 1])

  scan_str = get_scan_struc_arr(vn)
  scant = scan_str.x
  scan = scan_str.y

  ; If maglat is set, use the AACGM lat table
  if is_maglat or is_maglon then begin
    glat = lattbl
    glon = lontbl
    alt = glat
    alt[*] = 400. ; [km]
    aacgmconvcoord, glat, glon, alt, mlat, mlon, err, /to_aacgm
    if is_maglat then lattbl = mlat
    if is_maglon then lontbl = (mlon + 360.) mod 360
  endif

  idx = where(lattbl ge latrng[0] and lattbl le latrng[1] $
    and in_phirng(lontbl, lonrng), nid)

  if nid eq 0 then begin
    print, 'No data found in the given range.'
    return, !values.f_nan
  endif
  if debug then begin
    print, 'given latrng: ', latrng
    print, 'given lonrng: ', lonrng
    print, 'Number of data points in the given range: ' + strtrim(string(nid), 2)
  endif

  val = fltarr(n_elements(scant))
  for i=0L, n_elements(scant)-1 do begin
    
    tmpscan = reform(scan[i,*,*])
    ;Exclude LOSV values behond the threshold from the following averag calc.
    if n_elements(losvrng) eq 2 then begin
      id2 = where( tmpscan lt losvrng[0] or tmpscan gt losvrng[1], nid2 )
      if nid2 gt 0 then tmpscan[id2] = !values.f_nan
    endif
    if idx[0] ne -1 then val[i] = mean( tmpscan[idx], /nan ) $
    else val[i] = !values.f_nan
    
  endfor

  ; Save as a tplot variable
  if keyword_set(new_vn) then begin
    if (size(new_vn))[1] eq 7 then begin
      store_data, new_vn, data = {x: scant, y: val}, $
        lim = {ytitle: vn_lim.ytitle, yrange: vn_lim.zrange, constant: 0}
    endif
  endif

  ; Return the data structure containing the average values
  return, {x: scant, y: val}
end
