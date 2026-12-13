These packages are Delphi only. Mostly so that dpm can compile the library during install.

If you load these in the Delphi IDE, it will make a mess of them - it will mangle the IFDEFS.

`Img32_Library` is the runtime package of the library. `Img32_FMX` (from Delphi 10.3) adds the FMX support of the `Img32.FMX` unit: it requires `fmx` and `Img32_Library`, so the library package itself stays free of FMX.
