{ Печать примеров ответов DRAW_SUPERLINE и DRAW_CIRCLE без ZCAD.
  Используется для DRAW_SUPERLINE.md и DRAW_CIRCLE.md (issue #1482).
  Слой, тип линии и цвет в ZCAD берутся из чертежа; здесь они заданы так,
  как их применила бы ZCAD для настроек по умолчанию. }
program print_sample;

{$mode objfpc}{$H+}

uses
  SysUtils, fpjson, jsonparser, uzvhttpdraw;

function ParseArgs(const AArgs: string): TJSONArray;
begin
  Result := GetJSON(AArgs) as TJSONArray;
end;

procedure PrintSuperLine(const AArgs, AName, AMethod, ALayer, ALineType: string;
  ABatch: Boolean; const AWarning: string = '');
var
  Args: TJSONArray;
  Request: TDrawSuperLineRequest;
  Applied: TDrawApplied;
begin
  Args := ParseArgs(AArgs);
  try
    WriteLn(DRAW_IPC_SUPERLINE, ' ', AArgs);
    try
      Request := DrawSuperLineParse(Args);
      Applied := Default(TDrawApplied);
      Applied.Name := AName;
      Applied.Method := AMethod;
      if Request.HasName then
        Applied.Name := Request.Name;
      if Request.HasMethod then
        Applied.Method := Request.Method;
      Applied.ChangeLayer := not Request.HasChangeLayer or Request.ChangeLayer;
      Applied.ChangeLineType := not Request.HasChangeLineType or Request.ChangeLineType;
      Applied.Layer := ALayer;
      Applied.LineType := ALineType;
      Applied.Color := DRAW_COLOR_BYLAYER;
      if Request.Style.HasColor then
        Applied.Color := Request.Style.Color;
      if AWarning <> '' then
        DrawAddWarning(Applied, AWarning);
      WriteLn('  -> ', DrawSuperLineSuccessJSON(Request, Applied, ABatch));
    except
      on E: EDrawRequest do
        WriteLn('  -> ', DrawErrorJSON(DRAW_COMMAND_SUPERLINE, E.Code, E.Message));
    end;
  finally
    Args.Free;
  end;
end;

procedure PrintCircle(const AArgs: string);
var
  Args: TJSONArray;
  Request: TDrawCircleRequest;
  Applied: TDrawApplied;
begin
  Args := ParseArgs(AArgs);
  try
    WriteLn(DRAW_IPC_CIRCLE, ' ', AArgs);
    try
      Request := DrawCircleParse(Args);
      Applied := Default(TDrawApplied);
      Applied.Layer := '0';
      if Request.Style.HasLayer then
        Applied.Layer := Request.Style.Layer;
      Applied.LineType := 'ByLayer';
      if Request.Style.HasLineType then
        Applied.LineType := Request.Style.LineType;
      Applied.Color := DRAW_COLOR_BYLAYER;
      if Request.Style.HasColor then
        Applied.Color := Request.Style.Color;
      WriteLn('  -> ', DrawCircleSuccessJSON(Request, Applied, False));
    except
      on E: EDrawRequest do
        WriteLn('  -> ', DrawErrorJSON(DRAW_COMMAND_CIRCLE, E.Code, E.Message));
    end;
  finally
    Args.Free;
  end;
end;

begin
  // Как в ZCAD: строки AnsiString в UTF-8
  SetMultiByteConversionCodePage(CP_UTF8);
  DefaultSystemCodePage := CP_UTF8;

  PrintSuperLine('[{"points":[[0,0],[6000,0],[6000,4000]],"name":"ЩР1-Гр1",' +
    '"mounting_method":"open~inMetalTray"}]',
    '??', '-', 'SYS_SL_ЩР1-Гр1', 'cablotok', False);
  PrintSuperLine('[0, 0, 3000, 0, "Гр2"]', '??', '-', '0', 'ByLayer', False,
    'Layer "SYS_SL_Гр2" not found, the current layer is used');
  PrintSuperLine('[{"points":[[0,0],[0,5000]],"preset":2}]',
    'ЩО1', 'hidden~inPipeMetal', 'SYS_SL_ЩО1', 'cabtruba', True);
  PrintSuperLine('[{"points":[[0,0],[1000,0]],"name":"Гр3","change_layer":false,' +
    '"layer":"EL_CABLE","color":1,"values":{"CABLE_VSLMarking":"ВВГнг 3x2.5"}}]',
    '??', '-', 'EL_CABLE', 'ByLayer', False);
  PrintSuperLine('[{"points":[[0,0],[0,0]]}]', '', '', '', '', False);
  PrintSuperLine('[{"points":[[0,0],[1,0]],"values":{"NMO_Name":"X"}}]',
    '', '', '', '', False);

  PrintCircle('[{"center":[1000,2000],"radius":500}]');
  PrintCircle('[{"mode":"CD","center":{"x":0,"y":0},"diameter":300,"layer":"EL_DEVICE","color":3}]');
  PrintCircle('[{"points":[[0,0],[100,0]]}]');
  PrintCircle('[{"points":[[0,0],[100,0],[50,50]]}]');
  PrintCircle('[1000, 2000, 500]');
  PrintCircle('[{"points":[[0,0],[1,1],[2,2]]}]');
  PrintCircle('[{"center":[0,0],"radius":5,"points":[[0,0],[1,0]]}]');
end.
