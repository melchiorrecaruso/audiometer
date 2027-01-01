{ The plotters of the main form are loaded and written back unchanged: the
  BGRAPlotter package still has the properties stored in the LFM.
  The plotter itself is tested in packages/bgraplotter.
  Distributed under the GNU General Public License, version 3 or later.
  See LICENSE for details. }
program test_plotlfm;

{$mode objfpc}{$H+}

uses Interfaces, Classes, SysUtils, BGRAPlotter, PlotLFM;

begin
  try
    RegisterClass(TBGRAPlotter);
    CheckPlotFile('src/mainfrm.lfm', 1140, 725, 6);
    WriteLn('Plot LFM checks passed');
  except
    on E: Exception do
    begin
      WriteLn(StdErr, E.Message);
      Halt(1);
    end;
  end;
end.
