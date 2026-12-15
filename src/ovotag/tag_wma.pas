{
This file is part of OvoTag
Copyright (C) 2011 Marco Caselli

OvoTag is free software; you can redistribute it and/or
modify it under the terms of the GNU General Public License
as published by the Free Software Foundation; either version 2
of the License, or (at your option) any later version.

This program is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.

You should have received a copy of the GNU General Public License
along with this program; if not, write to the Free Software
Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA  02110-1301, USA.

}
{$I ovotag.inc}
unit tag_wma;

interface

uses
  Classes, SysUtils, baseTag, LazLoggerBase;

type

  { TWMAFrame }

  TWMAFrame = class(TFrameElement)
  private
    fValue: array of ansichar;
    fValueInt: QWord;
  public
    DataType: Word;
    function GetAsString: string; override;
    procedure SetAsString(const AValue: string); override;
    procedure SetAsWideString(AValue: Widestring);
    function ReadFromStream(AStream: TStream;ExtInfo:pointer=nil): boolean; override;
    function WriteToStream(AStream: TStream): DWord; override;
//    property AsWideString: WideString write SetAsWideString;
    procedure CopyBuffer(var P; DataSize: integer);
  end;

  { TWMATags }

  TWMATags = class(TTags)
  public
    Function GetCommonTags: TCommonTags; override;
    Procedure SetCommonTags(CommonTags: TCommonTags); override;
    function ReadFromStream(AStream: TStream;ExtInfo:pointer=nil): boolean; override;
    function WriteToStream(AStream: TStream): DWord; override;
  end;


implementation

{ TWMATags }
uses CommonFunctions, Lazutf8;

function TWMATags.GetCommonTags: TCommonTags;
var
  i: integer;
  Frame: TFrameElement;
  FID: string;
begin
  Result := inherited GetCommonTags;

  for i := 0 to Count - 1 do
  begin
    Frame := Frames[i];
    FID := Frame.ID;
    if SameText(FID, 'WM/ALBUMTITLE') then
    begin
      if Result.Album = '' then Result.Album := Frame.AsString;
    end
    else if SameText(FID, 'WM/ALBUMARTIST') then
    begin
      if Result.AlbumArtist = '' then Result.AlbumArtist := Frame.AsString;
    end
    else if SameText(FID, 'AUTHOR') then
    begin
      if Result.Artist = '' then Result.Artist := Frame.AsString;
    end
    else if SameText(FID, 'WM/DESCRIPTION') then
    begin
      if Result.Comment = '' then Result.Comment := Frame.AsString;
    end
    else if SameText(FID, 'WM/GENRE') then
    begin
      if Result.Genre = '' then Result.Genre := Frame.AsString;
    end
    else if SameText(FID, 'TITLE') then
    begin
      if Result.Title = '' then Result.Title := Frame.AsString;
    end
    else if SameText(FID, 'WM/TRACKNUMBER') then
    begin
      if Result.TrackString = '' then
      begin
        Result.TrackString := Frame.AsString;
        Result.Track := ExtractTrack(Result.TrackString);
      end;
    end
    else if SameText(FID, 'WM/YEAR') then
    begin
      if Result.Year = '' then Result.Year := Frame.AsString;
    end;
  end;

  if Result.AlbumArtist = '' then
    Result.AlbumArtist := Result.Artist;
end;

procedure TWMATags.SetCommonTags(CommonTags: TCommonTags);
begin
  inherited SetCommonTags(CommonTags);
  if CommonTags.Album <> '' then
     SetFrameValue('WM/ALBUMTITLE', CommonTags.Album, TWMAFrame);
  if CommonTags.AlbumArtist <> '' then
     SetFrameValue('WM/ALBUMARTIST', CommonTags.AlbumArtist, TWMAFrame);
  if CommonTags.Artist <> '' then
     SetFrameValue('AUTHOR', CommonTags.Artist, TWMAFrame);
  if CommonTags.Comment <> '' then
     SetFrameValue('WM/DESCRIPTION', CommonTags.Comment, TWMAFrame);
  if CommonTags.Genre <> '' then
     SetFrameValue('WM/GENRE', CommonTags.Genre, TWMAFrame);
  if CommonTags.Title <> '' then
     SetFrameValue('TITLE', CommonTags.Title, TWMAFrame);
  if CommonTags.TrackString <> '' then
     SetFrameValue('WM/TRACKNUMBER', CommonTags.TrackString, TWMAFrame);
  if CommonTags.Year <> '' then
     SetFrameValue('WM/YEAR', CommonTags.Year, TWMAFrame);

end;


function TWMATags.ReadFromStream(AStream: TStream;ExtInfo:pointer=nil): boolean;
var
  ContentCount: word;
  i: word;
  Frame: TWMAFrame;
  oldFrame: TFrameElement;
begin
  Result := False;
  ContentCount := AStream.ReadWord;
  for i := 0 to ContentCount -1 do
  begin
    Frame := TWMAFrame.Create;
    if Frame.ReadFromStream(AStream) then
      begin
        oldFrame := Self.FramesByID[frame.ID];
        if Assigned(oldFrame) then
           Remove(OldFrame);
        add(Frame)
      end
    else
      FreeAndNil(Frame);
  end;
  Result := count > 0;
end;

function TWMATags.WriteToStream(AStream: TStream): DWord;
var
  i: word;
begin
 result := 2;
 AStream.WriteWord(Count);
 for i := 0 to Count -1 do
  result := result + Frames[i].WriteToStream(AStream);
end;

{ TWMAFrame }

function TWMAFrame.GetAsString: string;
var
  CharCount: integer;
begin
  case DataType of
    0:
    begin
      CharCount := Length(fValue) div SizeOf(WideChar);
      while (CharCount > 0) and (PWord(@fValue[(CharCount - 1) * SizeOf(WideChar)])^ = 0) do
        Dec(CharCount);
      if CharCount > 0 then
        Result := Utf16toUtf8(@fValue[0], CharCount)
      else
        Result := '';
    end;
    1: Result := '<bytes>';
    2..5: Result := IntToStr(fValueInt);
  else
    Result := '';
  end;

end;

procedure TWMAFrame.SetAsString(const AValue: string);
var
  w: unicodestring;
  ByteLen, IntVal: integer;
begin
  case DataType of
    0: begin
        w := UTF8ToUTF16(AValue);
        ByteLen := Length(w) * SizeOf(WideChar);
        SetLength(fValue, ByteLen + 2);
        if ByteLen > 0 then
          Move(w[1], fValue[0], ByteLen);
        fValue[ByteLen] := #$00;
        fValue[ByteLen + 1] := #$00;
      end;
    1: raise Exception.Create('Unsupported');
    2..5: begin
            if not TryStrToInt(AValue, IntVal) then
              IntVal := ExtractTrack(AValue);
            fValueInt := IntVal;
          end;
  else
    setlength(fValue,0);
  end;

end;

procedure TWMAFrame.SetAsWideString(AValue: Widestring);
var
  ByteLen: Integer;
begin
 case DataType of
   0: Begin
      ByteLen := Length(AValue) * SizeOf(WideChar);
      SetLength(fValue, ByteLen + 2);
      if ByteLen > 0 then
        Move(AValue[1], fValue[0], ByteLen);
      fValue[ByteLen] := #$00;
      fValue[ByteLen + 1] := #$00;
   end;
   1: raise Exception.Create('Unsupported');
   2..5: fValueInt := StrToInt(Utf16toUtf8(AValue));
 end;
end;

function TWMAFrame.ReadFromStream(AStream: TStream;ExtInfo:pointer=nil): boolean;
var
  DataLength: word;
  CharCount: integer;
  tmpValue: array of ansichar;
begin
  Result := False;
  if AStream.Position + 4 > AStream.Size then
    Exit;
  DataLength := AStream.ReadWord;
  if AStream.Position + DataLength + 4 > AStream.Size then
    Exit;
  SetLength(tmpValue, DataLength);
  if DataLength > 0 then
    AStream.ReadBuffer(tmpValue[0], DataLength);
  DataType := AStream.ReadWord;
  CharCount := DataLength div SizeOf(WideChar);
  while (CharCount > 0) and (PWord(@tmpValue[(CharCount - 1) * SizeOf(WideChar)])^ = 0) do
    Dec(CharCount);
  if CharCount > 0 then
    ID := UTF16ToUTF8(@tmpValue[0], CharCount)
  else
    ID := '';

  DataLength := AStream.ReadWord;
  if AStream.Position + DataLength > AStream.Size then
    Exit;

  case DataType of
    2: fValueInt := AStream.ReadDWord;
    3: fValueInt := AStream.ReadDWord;
    4: fValueInt := AStream.ReadQWord;
    5: fValueInt := AStream.ReadWord;
    else
    begin
      SetLength(fValue, DataLength);
      if DataLength > 0 then
        AStream.ReadBuffer(fValue[0], DataLength);
    end;

  end;
  result:=true;
end;

function TWMAFrame.WriteToStream(AStream: TStream): DWord;
var
  DataLength: word;
  tmpValue: UnicodeString;
begin
  tmpValue:= UTF8ToUTF16(id + #0);
  DataLength := Length(tmpValue) * SizeOf(WideChar);
  AStream.WriteWord(DataLength);
  AStream.Write(tmpValue[1], DataLength);
  AStream.WriteWord(DataType);

  Result := 2* SizeOf(Word) + DataLength;

  case DataType of
    2: begin
         AStream.WriteWord(SizeOf(DWORD));
         AStream.WriteDWord(fValueInt);
         Result := Result + 6;
       end;
    3: begin
         AStream.WriteWord(SizeOf(DWORD));
         AStream.WriteDWord(fValueInt);
         Result := Result + 6;
       end;
    4: begin
        AStream.WriteWord(SizeOf(QWORD));
        AStream.WriteQWord(fValueInt);
        Result := Result + 10;

       end;
    5: begin
        AStream.WriteWord(SizeOf(WORD));
        AStream.WriteWord(fValueInt);
        Result := Result + 4;
       end;
    else
    begin
      DataLength := Length(fValue);
      AStream.WriteWord(DataLength);
      if DataLength <> 0 then
        AStream.Write(fValue[0], DataLength);
      Result := Result + SizeOf(Word) + DataLength;
    end;
 end;

end;

procedure TWMAFrame.CopyBuffer(var P; DataSize: integer);
begin
  SetLength(fValue, DataSize);
  move(p,fValue[0], DataSize);
end;

end.

