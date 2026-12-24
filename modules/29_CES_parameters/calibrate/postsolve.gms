*** |  (C) 2006-2024 Potsdam Institute for Climate Impact Research (PIK)
*** |  authors, and contributors see CITATION.cff file. This file is part
*** |  of REMIND and licensed under AGPL-3.0-or-later. Under Section 7 of
*** |  AGPL-3.0, you are granted additional permissions described in the
*** |  REMIND License Exception, version 1.0 (see LICENSE file).
*** |  Contact: remind@pik-potsdam.de
*** SOF ./modules/29_CES_parameters/calibrate/postsolve.gms

*** Size of the next CES parameter update, for the stopping rule of calibrations
*** with regional rounds (scripts/start/calibrationRounds.R). This is calculated
*** here and not in output.gms, so that it belongs to the solution in
*** fulldata.gdx, which is written after every iteration.
if (%c_CES_calibration_regionalRounds% gt 0,

*** Prices as preloop.gms will derive them in the next round: in terms of GDP for
*** ppf_29, and in terms of the parent node for the leaves of the beyond calibration.
*** o01_CESderivatives keeps the values of earlier iterations for quantities below
*** 1e-6, so leave these out.
  p29_CESprice(t,regi,in) = 0;
  p29_CESprice(t_29(t),regi_dyn29(regi),in_CESprice_29(in))$(
                                                 vm_cesIO.l(t,regi,in) gt 1e-6 )
  = o01_CESderivatives(t,regi,"inco",in)$( ppf_29(in) )
  + sum(cesOut2cesIn(out,in),
      o01_CESderivatives(t,regi,out,in)
    )$( NOT ppf_29(in) );

*** Weights. The prices of 2005 are not used, and nodes need a price in both rounds.
  p29_CESvalueShare(t,regi,in) = 0;
  p29_CESvalueShare(t,regi,in)$(     t.val gt 2005
                                 AND p29_CESprice(t,regi,in) gt 0
                                 AND p29_CESprice_used(t,regi,in) gt 0 )
  = o01_CESderivatives(t,regi,"inco",in)
  * vm_cesIO.l(t,regi,in)
  / vm_cesIO.l(t,regi,"inco");

  p29_calibrationResidual(regi) = NA;
  p29_calibrationResidual(regi)$( sum((t,in), p29_CESvalueShare(t,regi,in)) gt 0 )
  = sqrt(
      sum((t,in)$( p29_CESvalueShare(t,regi,in) ),
        p29_CESvalueShare(t,regi,in)
      * sqr(log(p29_CESprice(t,regi,in) / p29_CESprice_used(t,regi,in)))
      )
    / sum((t,in), p29_CESvalueShare(t,regi,in))
    );

  s29_calibrationResidual = NA;
  if (sum((t,regi,in), p29_CESvalueShare(t,regi,in)) gt 0,
    s29_calibrationResidual
    = sqrt(
        sum((t,regi,in)$( p29_CESvalueShare(t,regi,in) ),
          p29_CESvalueShare(t,regi,in)
        * sqr(log(p29_CESprice(t,regi,in) / p29_CESprice_used(t,regi,in)))
        )
      / sum((t,regi,in), p29_CESvalueShare(t,regi,in))
      );
  );

  display "size of the next CES parameter update", p29_calibrationResidual, s29_calibrationResidual;
);

*** EOF ./modules/29_CES_parameters/calibrate/postsolve.gms
