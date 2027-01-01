# AudioMeter

![](./images/icon128.png)

An easy-to-use tool for **dynamic range** and **loudness** audio analysis.

## Appearance

Use **Appearance** to choose **Studio Dark** (the default), **Reference Light**,
or **Classic Amber**. The selection is saved in the existing `config.ini` as
`Theme` in the `[AudioFrm]` section. Unknown theme IDs fall back to Studio Dark.

The dashboard has a left-aligned text toolbar, file/PCM information, four KPI
cards (**DR**, **Integrated**, **Loudness Range**, **Peak / Loudness**), a channel
measurement table, and chart navigation tabs. **All** places a stereo/multichannel
waveform above a 2×2 grid: dynamic range, loudness, spectrum, and spectrogram.
Individual tabs expand one chart to the available viewport. Resizing reflows
the dashboard instead of cropping a previous layout.

Charts use design-time **TBCPlotter** controls in `src/mainfrm.lfm`:
`WavePlot`, `WaveRightPlot`, `RangePlot`, `LoudnessPlot`, `SpectrumPlot`, and
`SpectrogramPlot`. Waveforms have **one separate plotter per audio channel**,
with amplitude axes from -1 to +1. The stereo pair is editable in the designer;
mono hides the unused right plotter, and multichannel tracks add the necessary
extra plotters at runtime. `WavePanel` is a plain `TPanel` without scroll bars:
its height is split evenly among the channel plotters, each with its own axes.
Waveform cards are separated by a 12-pixel logical vertical gap.
`TBCPlotter` is in the [BCPlotter](https://github.com/melchiorrecaruso/bcplotter)
package, a git submodule in `packages/bcplotter`, built on BGRABitmap and
BGRAControls. Install `packages/bcplotter/packages/bcplotterdsgn.lpk` and
`AudioMeterControlsDesign` in Lazarus to edit the forms visually.
Titles, axes, and interaction options are available in the Object Inspector. Runtime layout is
managed by `TAudioFrm.LayoutDashboard` and `TAudioFrm.LayoutPlots`, with
lengths in points (1/72 inch) converted through the form DPI (`TAudioFrm.Pt`);
small plots use fewer ticks and show X units beside the tick labels; measured data is supplied by
`src/trackplots.pas` through `OnDrawPlot`, not by TAChart or a virtual screen.
The plotters provide native zoom/pan and home-view reset. Corners have a
10-pixel logical radius; axis captions show units only, with Y units vertical
at the top left and X units at the bottom right. Waveform amplitude uses FS
(normalized full scale); dynamic-range X values remain block indices.
They use separate channel colors and a Magma-inspired spectrogram palette. The report keeps its original
monospaced text and has a separate save toolbar. True-peak warning thresholds
are unchanged; DR ratings use red below 8, amber from 8 to 10, and the theme
accent from 11. Audio analysis and exported report text are unchanged. Window
decorations, the native menu, and file dialogs still follow the OS widgetset.

The application regression test saves actual dashboard and report screenshots
for each theme in `.regression-build/widgetset/<widgetset>/test_application/`.
Their `synthetic-preview.wav` input is a generated test signal; displayed
measurements are real analysis results, not the mockup's sample values.

Build with Lazarus and the existing registered packages:

```sh
git submodule update --init
lazbuild --add-package-link packages/bcplotter/packages/bcplotterpack.lpk packages/bcplotter/packages/bcplotterdsgn.lpk
lazbuild --build-mode=Release audiometer.lpi
```

The second command makes Lazarus find the copy of BCPlotter in the submodule
before any other; the regression runner does the same. It changes the configuration
of Lazarus (use `--pcp=FOLDER` in both commands for another one). The projects
also ask for the submodule by themselves (`Prefer` in the `.lpi` and `.lpk`
files), so that a different copy is not used by mistake. To work in the IDE
run the same command, or open the two packages from
`packages/bcplotter/packages`, and install `bcplotterdsgn.lpk` from there:
a design package installed from another copy brings in its own runtime package.

The executable is `build/audiometer` (`.exe` on Windows). Run regression tests as
described in [tests/regression/README.md](tests/regression/README.md).

## LICENSE

[GNU General Public License v3.0](LICENSE)

AudioMeter includes BCPlotter, Copyright (C) 2026 Melchiorre Caruso, under
the modified LGPL, like BGRABitmap and BGRAControls
([COPYING.modifiedLGPL.txt](packages/bcplotter/COPYING.modifiedLGPL.txt),
[COPYING.LGPL.txt](packages/bcplotter/COPYING.LGPL.txt)).

