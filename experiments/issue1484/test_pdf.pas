program test_pdf;

{$mode objfpc}{$H+}
{$codepage utf8}

uses {$ifdef unix}cwstring,{$endif} SysUtils, uzvpdfexport_common, uzvpdfexport_backend;

var
  Items: TPDFLabels;
  Missing: Boolean;

procedure Report(const Message: string);
begin
  WriteLn(Message);
  if Pos('U+0378', Message) > 0 then
    Missing := True;
end;

begin
  SetLength(Items, 3);
  Items[0].FontPath := ParamStr(1);
  Items[0].FontName := 'DejaVu Sans';
  Items[0].Content := 'Привет Ёё Йй № 125';
  Items[0].Height := 5;
  Items[0].X := -100;
  Items[0].Y := 20;
  Items[0].MinX := -100;
  Items[0].MinY := 18;
  Items[0].MaxX := -40;
  Items[0].MaxY := 26;
  Items[1] := Items[0];
  Items[1].FontPath := ParamStr(2);
  Items[1].FontName := 'DejaVu Serif';
  Items[1].Content := 'Съёмка и подъём';
  Items[1].Y := 5;
  Items[1].MinY := 3;
  Items[1].MaxY := 11;
  Items[2] := Items[0];
  Items[2].Content := 'Поворот';
  Items[2].X := -20;
  Items[2].Angle := Pi / 2;
  Items[2].MinX := -26;
  Items[2].MaxX := -18;
  Items[2].MaxY := 50;
  SaveLabels(Items, ParamStr(3), @Report);
  SaveLabels(Items, ParamStr(3), @Report);
  Items[0].Content := UTF8Encode(WideChar($0378));
  SaveLabels(Items, ParamStr(3) + '.missing', @Report);
  if not Missing then Halt(1);
  Items[0].FontPath := 'absent-1484.ttf';
  try
    SaveLabels(Items, ParamStr(3), @Report);
    Halt(2);
  except
    on E: Exception do
      if Pos(Items[0].FontPath, E.Message) = 0 then raise;
  end;
end.
