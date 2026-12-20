// SPDX-License-Identifier: LGPL-3.0-linking-exception

unit BGRAPlotter;

{$mode objfpc}{$H+}

interface

uses Classes, BGRACustomPlotter;

type
  { Palette component (registered by AudioMeterControlsReg); behavior and
    published API live in the reusable base. }
  TBGRAPlotter = class(TCustomBGRAPlotter);

implementation

end.
