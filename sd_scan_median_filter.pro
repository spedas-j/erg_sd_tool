;+
;  PROCEDURE sd_scan_median_filter
;
; :Description:
;    Detrend LOSV data by interpolating them by spatially median-filtering, then subtracting the smoothed-in-time trend.
;
; :Params:
;    vns: a tplot variable to be median-filtered. Currently only sd_???_vlos_? is acceptable.
;
; :Keywords:
;    swidth:  Spatial width in a 2D scan with which LOSV values are median-filtered
;    clipval:   a value to clip the input data. Data beyond +/- this value are replaced by NaN, then ignored.
;    detrend_t:   Time interval for which the median-interpolated data are running-averaged.
;
; :Author: horit
;-
pro sd_scan_median_filter, vns, swidth = swidth, clipval = clipval, detrend_t = detrend_t, pepper_salt = pepper_salt, $
  no_median_filter = no_median_filter, no_detrend = no_detrend
  compile_opt idl2

  npar = n_params()
  if npar ne 1 then begin
    print, 'Usage:'
    print, "   sd_scan_median_filter, 'sd_fhw_vlos_6', swidth=3, clipval=1000., detrend_t=600., pepper_salt=pepper_salt "
    print, ' the above command applies a median filter to 2D scans of LOSVs with a spatial width '
    print, ' of 3 pixel in RG and bm, after removing LOSV values greater than 1000 m/s. '
    print, ' Then the median-filtered LOSVs are detrended by subtracting 600-s running averages.'
    return
  endif
  if strlen(tnames(vns[0])) lt 6 then return

  if n_elements(vns) gt 1 then begin
    for i = 0l, n_elements(vns) - 1 do begin
      sd_scan_median_filter, vns[i], swidth = swidth, clipval = clipval, detrend_t = detrend_t, pepper_salt = pepper_salt, no_median_filter = no_median_filter
    endfor
    return
  endif
  ; ;tsmooth_in_time
  if ~keyword_set(swidth) then swidth = 3
  if ~keyword_set(clipval) then clipval = 1000. ; [m/s]
  if ~keyword_set(detrend_t) then detrend_t = 1000. ; [sec]
  if ~keyword_set(pepper_salt) then pepper_salt = 0b

  vn = (tnames(vns))[0] ; e.g., sd_fhw_vlos_6
  prefix = strmid(vn, 0, 7) ; sd_fhw_
  suf = strmid(vn, 0, 1, /rev) ; 6
  len = strlen(vn) ; 13
  trunk = strmid(vn, 0, len - 2) ; sd_fhw_vlos

  ; Obtain the scan structure for given data
  scanstr = get_scan_struc_arr(vn)
  if size(scanstr, /type) ne 8 then return
  nrg = n_elements(scanstr.y[0, *, 0])
  nbm = n_elements(scanstr.y[0, 0, *])

  ; Clip abnormal values and fill them with NaN
  idx = where(abs(scanstr.y) gt clipval)
  if idx[0] ne -1 then scanstr.y[idx] = !values.f_nan

  nscan = n_elements(scanstr.x)
  scanstr.y = spatial_est_filter_ts(scanstr.y, swidth, /median, /nan, /time_first, pepper_salt = pepper_salt, no_filter = no_median_filter)

  ; Reform the scan structure into the original tplot variable
  get_data, vn, data = d, dl = dl, lim = lim
  val = d.y
  bmtime = d.x
  v = d.v
  scanno_vn = prefix + 'scanno_' + suf
  get_data, scanno_vn, data = d
  scannoarr = d.y
  azmno_vn = prefix + 'azim_no_' + suf
  get_data, azmno_vn, data = d
  azmnoarr = d.y

  newval = val
  newval[*] = !values.f_nan
  iscan = 0l
  for j = 0l, n_elements(bmtime) - 1 do begin
    if j gt 0l then begin
      if scannoarr[j] ne scannoarr[j - 1] then iscan++
    endif
    azmno = azmnoarr[j]
    if iscan lt 0l or iscan ge nscan then continue
    if azmno lt 0 or azmno ge nbm then continue
    newval[j, *] = scanstr.y[iscan, *, azmno]
  endfor

  store_data, trunk + '_med-interp_' + suf, data = {x: bmtime, y: newval, v: v}, dl = dl, lim = lim

  if ~keyword_set(no_detrend) then begin
    tsmooth_in_time, trunk + '_med-interp_' + suf, detrend_t, newname = 'tmp'

    get_data, vn, data = d, dl = dl, lim = lim
    get_data, 'tmp', data = ds, dl = dls, lim = lims
    store_data, trunk + '_detrended_' + suf, data = {x: d.x, y: d.y - ds.y, v: d.v}, dl = dl, lim = lim
    store_data, delete = 'tmp'
    tplot_names, trunk + '_detrended_' + suf
  endif

  return
end
