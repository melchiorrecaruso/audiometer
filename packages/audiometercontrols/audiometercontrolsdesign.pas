{ This file was automatically created by Lazarus. Do not edit!
  This source is only used to compile and install the package.
 }

unit AudioMeterControlsDesign;

{$warn 5023 off : no warning about unused units}
interface

uses
  AudioMeterControlsReg, LazarusPackageIntf;

implementation

procedure Register;
begin
  RegisterUnit('AudioMeterControlsReg', @AudioMeterControlsReg.Register);
end;

initialization
  RegisterPackage('AudioMeterControlsDesign', @Register);
end.
