{ The plotters of the main form are loaded and written back unchanged: the
  BCPlotter package still has the properties stored in the LFM.
  The plotter itself is tested in packages/bcplotter.
  Distributed under the GNU General Public License, version 3 or later.
  See LICENSE for details. }
program test_plotlfm;

{$mode objfpc}{$H+}

uses Interfaces, Classes, SysUtils, BCPlotter, PlotLFM;

begin
  try
    RegisterClass(TBCPlotter);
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
