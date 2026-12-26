unit uzvpdfexport_text;

{$mode objfpc}{$H+}

interface

uses UGDBSelectedObjArray, uzvpdfexport_common;

function SelectedLabels(var Selection: GDBSelectedObjArray; Log: TPDFLog): TPDFLabels;

implementation

uses SysUtils, gzctnrVectorTypes,
  uzeconsts, uzeenttext, uzefont;

function ReadLabel(Text: PGDBObjText; out Item: TPDFLabel; Log: TPDFLog): Boolean;
var
  Font: PGDBfont;
  Requested: string;
begin
  Result := False;
  if Text^.TXTStyle = nil then begin
    Log('Пропуск TEXT без стиля');
    Exit;
  end;
  Requested := Text^.TXTStyle^.FontFile;
  if Requested = '' then
    Requested := Text^.TXTStyle^.FontFamily;
  Font := Text^.TXTStyle^.pfont;
  // При неудачной загрузке стиля ZCAD может назначить базовый шрифт.
  if SameText(ExtractFileExt(Requested), '.shx') then begin
    Log('Пропуск SHX: ' + Requested);
    Exit;
  end;
  if (Font = nil) or ((Font = pbasefont) and
      not SameText(ExtractFileName(Requested), ExtractFileName(Font^.fontfile)) and
      not SameText(Requested, Font^.family) and
      not SameText(Requested, Font^.fullname)) then begin
    Log('Шрифт не найден, замена отключена: ' + Requested);
    Exit;
  end;
  Item.FontPath := Font^.fontfile;
  if not SameText(ExtractFileExt(Item.FontPath), '.ttf') then begin
    Log('Пропуск SHX или другого формата: ' + Item.FontPath);
    Exit;
  end;
  if not FileExists(Item.FontPath) then begin
    Log('Не найден файл TTF: ' + Item.FontPath);
    Exit;
  end;
  Item.FontName := Font^.fullname;
  if Item.FontName = '' then
    Item.FontName := ExtractFileName(Item.FontPath);
  Item.Content := UTF8Encode(Text^.Content);
  Item.Height := Text^.TextProp.Size;
  if (Item.Content = '') or (Item.Height <= 0) then begin
    Log('Пропуск TEXT без строки или с неверной высотой');
    Exit;
  end;
  Item.X := Text^.P_insert_in_WCS.x;
  Item.Y := Text^.P_insert_in_WCS.y;
  Item.Angle := Text^.CalcRotate;
  with Text^.VP.BoundingBox do begin
    Item.MinX := pMin.x;
    Item.MinY := pMin.y;
    Item.MaxX := pMax.x;
    Item.MaxY := pMax.y;
  end;
  Result := True;
end;

function SelectedLabels(var Selection: GDBSelectedObjArray; Log: TPDFLog): TPDFLabels;
var
  Desc: PSelectedObjDesc;
  Iter: itrec;
  N: Integer;
begin
  Result := nil;
  N := 0;
  with Selection do begin
    SetLength(Result, Count);
    Desc := beginiterate(Iter);
    while Desc <> nil do begin
      if (Desc^.objaddr <> nil) and (Desc^.objaddr^.GetObjType = GDBTextID) then
        if ReadLabel(PGDBObjText(Desc^.objaddr), Result[N], Log) then
          Inc(N);
      Desc := iterate(Iter);
    end;
  end;
  SetLength(Result, N);
end;

end.
