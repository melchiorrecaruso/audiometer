{
  Lazarus design-time registration. Keep IDE dependencies out of the application.
  SPDX-License-Identifier: GPL-3.0-or-later
}
unit AudioMeterControlsReg;

{$mode objfpc}{$H+}

interface

procedure Register;

implementation

uses
  Classes, DashboardControls, BGRAPlotter;

procedure Register;
begin
  RegisterComponents('AudioMeter', [TDashboardCard, TDashboardButton, TBGRAPlotter]);
end;

end.
