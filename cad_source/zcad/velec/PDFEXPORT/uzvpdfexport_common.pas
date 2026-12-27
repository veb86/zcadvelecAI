unit uzvpdfexport_common;

{$mode objfpc}{$H+}
{$codepage utf8}

interface

const
  ControlText: UTF8String = 'Проверка TTF: Привет, мир! Ёжик, подъём, съёмка, йод, № 125.';

type
  TPDFLabel = record
    Content: UTF8String;
    FontName, FontPath: string;
    X, Y, Height, Angle: Double; // Мировые координаты, угол в радианах
    MinX, MinY, MaxX, MaxY: Double;
  end;
  TPDFLabels = array of TPDFLabel;
  TPDFLog = procedure(const Message: string);

implementation
end.
