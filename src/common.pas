{
  Description: Common routines.

  Copyright (C) 2020-2026 Melchiorre Caruso <melchiorrecaruso@gmail.com>

  This source is free software; you can redistribute it and/or modify it under
  the terms of the GNU General Public License as published by the Free
  Software Foundation; either version 3 of the License, or (at your option)
  any later version.

  This code is distributed in the hope that it will be useful, but WITHOUT ANY
  WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
  FOR A PARTICULAR PURPOSE.  See the GNU General Public License for more
  details.

  You should have received a copy of the GNU General Public License along with
  this program. If not, see <https://www.gnu.org/licenses/>.
}

unit Common;

{$mode objfpc}{$h+}

interface

uses
  Classes, Fgl, SysUtils;

const
  APPVERSION = '0.6.2';
  APPTITLE   = 'AudioMeter ' + APPVERSION + ' - Dynamic Range Meter';

type
  TSingle       = single;
  TSingleVector = array of TSingle;
  TSingleMatrix = array of TSingleVector;

  TDouble       = double;
  TDoubleVector = array of TDouble;
  TDoubleMatrix = array of TDoubleVector;

  TListOfDouble = specialize TFPGList<double>;

  TTickMethod = procedure of object;

function Decibel(const AAmplitude: TDouble): TDouble;
function EnergyToDecibel(const AEnergy: TDouble): TDouble;
function EnergyToLufs(const AEnergy: TDouble): TDouble;
function EnergyToLu(const AEnergy: TDouble): TDouble;

function Peak(ASamples: PDouble; ASampleCount: longint): TDouble; inline;
function Rms2(ASamples: PDouble; ASampleCount: longint): TDouble; inline;
function Rms(ASamples: PDouble; ASampleCount: longint): TDouble; inline;
function TruePeak(ASamples: PDouble; ASampleCount, ASampleRate: longint): TDouble;
function CrestFactor(const APeak, ARms2: TDouble): TDouble; inline;

procedure QuickSort(var AValues: TDoubleVector; Low, High: longint);

function ChannelName(AChannelIndex, AChannelCount: longint): string;
function ChannelLayoutName(Channels: longint; ChannelMask: longword): string;

var
  { Folder of the settings files; empty for the program or user folder.
    The tests set it to leave the user's settings alone. }
  ConfigFolder: string = '';

function GetAppConfigFile(const FileName: string): string;

implementation

uses
  Math;

function GetAppConfigFile(const FileName: string): string;
begin
  if ConfigFolder <> '' then
    Exit(IncludeTrailingPathDelimiter(ConfigFolder) + FileName);
  Result := ExtractFilePath(ParamStr(0)) + FileName;
  if not FileExists(Result) then
  begin
    ForceDirectories(GetAppConfigDir(False));
    Result := IncludeTrailingBackSlash(GetAppConfigDir(False)) + FileName;
  end;
end;

function ChannelName(AChannelIndex, AChannelCount: longint): string;
begin
  case AChannelCount of
    1:
      Result := 'Mono';
    2:
      case AChannelIndex of
        0: Result := 'Left Channel';
        1: Result := 'Right Channel';
      end;
    5:
      case AChannelIndex of
        0: Result := 'Left Channel';
        1: Result := 'Right Channel';
        2: Result := 'Center Channel';
        3: Result := 'Left Surround Channel';
        4: Result := 'Right Surround Channel';
      end;
    6:
      case AChannelIndex of
        0: Result := 'Left Channel';
        1: Result := 'Right Channel';
        2: Result := 'Center Channel';
        3: Result := 'LFE Channel';
        4: Result := 'Left Surround Channel';
        5: Result := 'Right Surround Channel';
      end;
  else
    Result := '';
  end;
end;

function ChannelLayoutName(Channels: longint; ChannelMask: longword): string;
var
  HasLFE: boolean;
begin
  HasLFE := (ChannelMask and $8) <> 0;
  case Channels of
    1: Result := 'Mono';
    2: Result := 'Stereo';
    3:
      if HasLFE then
        Result := '2.1'
      else
        Result := '3.0';
    4:
      if HasLFE then
        Result := '3.1'
      else
        Result := 'Quad';
    5:
      if HasLFE then
        Result := '4.1'
      else
        Result := '5.0';
    6:
      if HasLFE or (ChannelMask = 0) then
        Result := '5.1'
      else
        Result := '6.0';
    7:
      if HasLFE or (ChannelMask = 0) then
        Result := '6.1'
      else
        Result := '7.0';
    8:
      if HasLFE or (ChannelMask = 0) then
        Result := '7.1'
      else
        Result := '8.0';
  else
    Result := IntToStr(Channels) + ' channels';
  end;
end;

procedure QuickSort(var AValues: TDoubleVector; Low, High: longint);
var
  i, j: Integer;
  pivot, temp: TDouble;
begin
  if Low >= High then
    Exit;

  i := Low;
  j := High;
  pivot := AValues[(Low + High) div 2];

  repeat
    while AValues[i] < pivot do
      Inc(i);
    while AValues[j] > pivot do
      Dec(j);
    if i <= j then
    begin
      temp := AValues[i];
      AValues[i] := AValues[j];
      AValues[j] := temp;
      Inc(i);
      Dec(j);
    end;
  until i > j;

  if Low < j then
    QuickSort(AValues, Low, j);
  if i < High then
    QuickSort(AValues, i, High);
end;

function Decibel(const AAmplitude: TDouble): TDouble;
begin
  if AAmplitude > 0 then
    result := 20 * Log10(AAmplitude)
  else
    result := NegInfinity;
end;

function EnergyToDecibel(const AEnergy: TDouble): TDouble;
begin
  if AEnergy > 0 then
    result := 10 * Log10(AEnergy)
  else
    result := NegInfinity;
end;

function EnergyToLufs(const AEnergy: TDouble): TDouble;
begin
  if AEnergy > 0 then
    result := -0.691 + 10 * Log10(AEnergy)
  else
    result := NegInfinity;
end;

function EnergyToLu(const AEnergy: TDouble): TDouble;
begin
  if AEnergy > 0 then
    result := 23 + EnergyToLufs(AEnergy)
  else
    result := NegInfinity;
end;

function Peak(ASamples: PDouble; ASampleCount: longint): TDouble;
var
  i: longint;
begin
  result := 0;
  for i := 0 to ASampleCount - 1 do
  begin
    result := Max(result, Abs(ASamples^));
    Inc(ASamples);
  end;
end;

function Rms2(ASamples: PDouble; ASampleCount: longint): TDouble; inline;
var
  i: longint;
begin
  if ASampleCount <= 0 then
    Exit(0);

  result := 0;
  for i := 0 to ASampleCount - 1 do
  begin
    result := result + Sqr(ASamples^);
    Inc(ASamples);
  end;
  result := result / ASampleCount;
end;

function Rms(ASamples: PDouble; ASampleCount: longint): TDouble; inline;
begin
  result := Sqrt(Rms2(ASamples, ASampleCount));
end;

function TruePeak(ASamples: PDouble; ASampleCount, ASampleRate: longint): TDouble;
const
  Taps = 24;
  HalfTaps = Taps div 2;

  Coeffs: array[0..3, 0..23] of TDouble = (
  (-0.002219053376896,  0.002948613536731, -0.004934828274959,  0.008482311536817, -0.013966189197941,  0.021907679957957,
   -0.033139556798674,  0.049198343624066, -0.073392328686107,  0.114431176231724, -0.204560620771758,  0.635244452219038,
    0.635244452219038, -0.204560620771758,  0.114431176231724, -0.073392328686107,  0.049198343624066, -0.033139556798674,
    0.021907679957957, -0.013966189197941,  0.008482311536817, -0.004934828274959,  0.002948613536731, -0.002219053376896),
  (-0.001536414565580,  0.002037414454575, -0.003401509805016,  0.005829157434461, -0.009561327080684,  0.014924048948865,
   -0.022424472405145,  0.032972363481558, -0.048458295901242,  0.073592298946080, -0.124038337433555,  0.299592070903024,
    0.898776212709072, -0.173653672406977,  0.089946143156320, -0.055913418347587,  0.036851465067624, -0.024560136443730,
    0.016117972864774, -0.010220728948318,  0.006182439703216, -0.003585375199882,  0.002136800525530, -0.001604699657383),
  (-0.000000000000000,  0.000000000000000, -0.000000000000000,  0.000000000000000, -0.000000000000000,  0.000000000000000,
   -0.000000000000000,  0.000000000000000, -0.000000000000000,  0.000000000000000, -0.000000000000000,  0.000000000000000,
    1.000000000000000,  0.000000000000000, -0.000000000000000,  0.000000000000000, -0.000000000000000,  0.000000000000000,
   -0.000000000000000,  0.000000000000000, -0.000000000000000,  0.000000000000000, -0.000000000000000,  0.000000000000000),
  ( 0.001481922844456, -0.001957720660232,  0.003253627849449, -0.005544820666195,  0.009031945916049, -0.013972297700045,
    0.020745574234394, -0.029998516911380,  0.042995784204457, -0.062617698643783,  0.097012314568961, -0.180757765774346,
    0.903788828871731,  0.291036943706882, -0.116290011767025,  0.066448030134161, -0.041997923675932,  0.027296808203149,
   -0.017617244926144,  0.011039045008504, -0.006618011762878,  0.003811392623640, -0.002258908454114,  0.001688702776240));

var
  i, Phase, Phases, PhaseStride, p, PadLen: longint;
  PadSamples: TDoubleVector;
  Sum: TDouble;
begin
  Result := 0;
  if ASampleCount <= 0 then
    Exit;

  // Fixed polyphase implementation: 4x below 96 kHz, 2x above.
  // This reaches 192 kHz at 48/96 kHz input, but only 176.4 kHz at 44.1 kHz.
  // Accuracy at other rates must be validated separately; this is not a
  // guarantee of a >=192 kHz reconstruction rate for every possible input.
  if ASampleRate < 96000 then
    Phases := 4
  else
    Phases := 2;

  // Phase stride into the 4-phase table: 4x uses phases {0,1,2,3};
  // 2x must use evenly spaced phases {0,2}, not the adjacent {0,1}.
  PhaseStride := 4 div Phases;

  // Add zero padding at both ends to avoid out-of-bound reads
  PadLen := HalfTaps;
  SetLength(PadSamples, ASampleCount + 2 * PadLen);

  FillChar(PadSamples[0], PadLen * SizeOf(TDouble), 0);
  Move(ASamples^, PadSamples[PadLen], ASampleCount * SizeOf(TDouble));
  FillChar(PadSamples[PadLen + ASampleCount], PadLen * SizeOf(TDouble), 0);

  // Compute the true peak value
  for i := PadLen to PadLen + ASampleCount - 1 do
  begin
    for Phase := 0 to Phases - 1 do
    begin
      p := Phase * PhaseStride;

      // Full 24-tap unrolling
      Sum :=
        PadSamples[i-12] * Coeffs[p][ 0] +
        PadSamples[i-11] * Coeffs[p][ 1] +
        PadSamples[i-10] * Coeffs[p][ 2] +
        PadSamples[i- 9] * Coeffs[p][ 3] +
        PadSamples[i- 8] * Coeffs[p][ 4] +
        PadSamples[i- 7] * Coeffs[p][ 5] +
        PadSamples[i- 6] * Coeffs[p][ 6] +
        PadSamples[i- 5] * Coeffs[p][ 7] +
        PadSamples[i- 4] * Coeffs[p][ 8] +
        PadSamples[i- 3] * Coeffs[p][ 9] +
        PadSamples[i- 2] * Coeffs[p][10] +
        PadSamples[i- 1] * Coeffs[p][11] +
        PadSamples[i   ] * Coeffs[p][12] +
        PadSamples[i+ 1] * Coeffs[p][13] +
        PadSamples[i+ 2] * Coeffs[p][14] +
        PadSamples[i+ 3] * Coeffs[p][15] +
        PadSamples[i+ 4] * Coeffs[p][16] +
        PadSamples[i+ 5] * Coeffs[p][17] +
        PadSamples[i+ 6] * Coeffs[p][18] +
        PadSamples[i+ 7] * Coeffs[p][19] +
        PadSamples[i+ 8] * Coeffs[p][20] +
        PadSamples[i+ 9] * Coeffs[p][21] +
        PadSamples[i+10] * Coeffs[p][22] +
        PadSamples[i+11] * Coeffs[p][23];

      if Sum < 0 then
        Sum := -Sum;
      if Sum > Result then
        Result := Sum;
    end;
  end;

  // The true peak can never be below the sample peak.
  Result := Max(Result, Peak(ASamples, ASampleCount));
end;

function CrestFactor(const APeak, ARms2: TDouble): TDouble;
begin
  if IsNan(APeak) or IsNan(ARms2) or (APeak < 0) or (ARms2 < 0) then
    Result := NaN
  else if ARms2 > 0 then
    Result := APeak / Sqrt(ARms2)
  else if APeak > 0 then
    Result := Infinity
  else
    // Silence: the linear ratio 0 / 0 is undefined.
    Result := NaN;
end;

end.
