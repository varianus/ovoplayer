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
unit tag_APE;

interface

uses
  Classes, SysUtils, baseTag;

const
  APE_IDENTIFIER :string = 'APETAGEX';

type

  TAPEHeader = packed record
    Marker: array[1..8] of ansichar;
    versionNumber:dword;
    TagSize:DWORD;
    count:DWORD;
    flags:DWORD;
    reserved:array[1..8] of byte;
  end;


  { TAPEFrame }

  TAPEFrame = class(TFrameElement)
  Private
    fValue :string;
  protected
    DataType: Word;
    function GetAsString: string;  override;
    procedure SetAsString(const AValue: string); override;
  public
    function ReadFromStream(AStream: TStream;ExtInfo:pointer=nil): boolean; override;
    function WriteToStream(AStream: TStream): DWord; override;
  end;

  { TAPETags }

  TAPETags = class(TTags)
  private
    function ImportFromID3V1(AStream: TStream): boolean;
  public
    FromV1: Boolean;
    Function GetCommonTags: TCommonTags; override;
    procedure SetCommonTags(CommonTags: TCommonTags); override;
    function ReadFromStream(AStream: TStream;ExtInfo:pointer=nil): boolean; override;
    function WriteToStream(AStream: TStream): DWord; override;
  end;


implementation
uses
  tag_id3v2, id3v1genres, CommonFunctions;

{ TAPEFrame }

function TAPEFrame.GetAsString: string;
begin
  case DataType of
    0: Result := fValue;
    1: Result := '<bytes>';
  else
    result := '<unsupported>';
  end;
end;

procedure TAPEFrame.SetAsString(const AValue: string);
begin
  case DataType of
    0: fValue := (AValue);
  else
    raise Exception.Create('<unsupported>');
  end;
end;

function TAPEFrame.ReadFromStream(AStream: TStream;ExtInfo:pointer=nil): boolean;
var
  fSize:Cardinal;
  Data: array of ansichar;
  NextChar: ansiChar;
  fFlags: DWORD;
  tmpName:string;
begin
  Result := false;
  if AStream.Position + 8 > AStream.Size then
    exit;
  fSize:= (AStream.ReadDWord);
  fFlags:= (AStream.ReadDWord);

  tmpname:='';
  DataType := (fFlags shr 1) and $03;

  while AStream.Position < AStream.Size do
    begin
      NextChar:= ansichar(AStream.ReadByte);
      if Ord(NextChar) = 0 then
        break;
      tmpName := tmpName + NextChar;
    end;
  Id := tmpName;
  if fSize > cardinal(AStream.Size - AStream.Position) then
    exit;

  if fSize > 0 then
    begin
      SetLength(Data, fSize);
      AStream.ReadBuffer(Data[0], fSize);
      SetString(fValue, PAnsiChar(@Data[0]), fSize);
    end
  else
    fValue := '';
  result:=true;
end;

function TAPEFrame.WriteToStream(AStream: TStream): DWord;
var
  fSize:Cardinal;
begin
  fSize:= Length(fValue);
  AStream.WriteDWord(fSize);
  AStream.WriteDWord((DataType and $03) shl 1);
  if Length(id) > 0 then
    AStream.Write(ID[1],Length(id));
  AStream.WriteByte(0);
  if fSize > 0 then
    AStream.Write(fValue[1],fSize);
  Result := 9 + Length(id) +fSize;

end;

{ TAPETags }

function TAPETags.ImportFromID3V1(AStream: TStream): boolean;
var
  V1Rec : TID3V1Record;
  Frame : TAPEFrame;
  sComment: string;
begin
  result := false;
  if AStream.Size < SizeOf(V1Rec) then
    exit;
  AStream.Seek(AStream.Size - SizeOf(V1Rec), soFromBeginning);
  AStream.Read(V1Rec,  SizeOf(V1Rec));
  if V1Rec.Header <> 'TAG' then
    exit;

  Frame := TAPEFrame.Create('ARTIST');
  Frame.AsString := CleanFixedString(V1Rec.Artist);
  Add(Frame);

  Frame := TAPEFrame.Create('ALBUM');
  Frame.AsString := CleanFixedString(V1Rec.Album);
  Add(Frame);

  Frame := TAPEFrame.Create('TITLE');
  Frame.AsString := CleanFixedString(V1Rec.Title);
  Add(Frame);

  Frame := TAPEFrame.Create('YEAR');
  Frame.AsString := CleanFixedString(V1Rec.Year);
  Add(Frame);

  if V1Rec.Genre <= ID3_MaxGenreExtended then
    begin
      Frame := TAPEFrame.Create('GENRE');
      Frame.AsString := v1Genres[V1Rec.Genre];
      Add(Frame);
    end;

  if V1Rec.Stopper = #00 then
    begin
      Frame := TAPEFrame.Create('COMMENT');
      Frame.AsString := CleanFixedString(V1Rec.Comment);
      Add(Frame);

      if v1rec.track > 0 then
      begin
        Frame := TAPEFrame.Create('TRACK');
        Frame.AsString := inttostr(v1rec.track);
        Add(Frame);
      end;

    end
  else
  begin
    sComment := CleanFixedString(V1Rec.Comment);
    if V1Rec.Stopper <> #0 then
      sComment := Trim(sComment + V1Rec.Stopper + char(V1Rec.track));
    Frame := TAPEFrame.Create('COMMENT');
    Frame.AsString := sComment;
    Add(Frame);
  end;
  result:=true;

end;
function TAPETags.GetCommonTags: TCommonTags;
begin
  Result:=inherited GetCommonTags;

  Result.Album := GetFrameValue('ALBUM');
  Result.AlbumArtist := GetFrameValue('ALBUMARTIST');
  Result.Artist := GetFrameValue('ARTIST');
  Result.Comment := GetFrameValue('COMMENT');
  Result.Genre := GetFrameValue('GENRE');
  Result.Title := GetFrameValue('TITLE');
  Result.TrackString := GetFrameValue('TRACK');
  if Result.TrackString = '' then
     Result.TrackString := GetFrameValue('TRACKNUMBER');
  Result.Track := ExtractTrack(Result.TrackString);
  Result.Year := GetFrameValue('DATE');
  if Result.Year = '' then
     Result.Year := GetFrameValue('YEAR');

  if Result.AlbumArtist = '' then
     Result.AlbumArtist := result.Artist;
  Result.HasImage := ImageCount > 0;
end;

procedure TAPETags.SetCommonTags(CommonTags: TCommonTags);
begin
  inherited SetCommonTags(CommonTags);
  if CommonTags.Album <> '' then
     SetFrameValue('ALBUM', CommonTags.Album, TAPEFrame);
  if CommonTags.AlbumArtist <> '' then
     SetFrameValue('ALBUMARTIST', CommonTags.AlbumArtist, TAPEFrame);
  if CommonTags.Artist <> '' then
     SetFrameValue('ARTIST', CommonTags.Artist, TAPEFrame);
  if CommonTags.Comment <> '' then
     SetFrameValue('COMMENT', CommonTags.Comment, TAPEFrame);
  if CommonTags.Genre <> '' then
     SetFrameValue('GENRE', CommonTags.Genre, TAPEFrame);
  if CommonTags.Title <> '' then
     SetFrameValue('TITLE', CommonTags.Title, TAPEFrame);
  if CommonTags.TrackString <> '' then
     SetFrameValue('TRACK', CommonTags.TrackString, TAPEFrame);
  if CommonTags.Year <> '' then
     SetFrameValue('DATE', CommonTags.Year, TAPEFrame);

end;

function TAPETags.ReadFromStream(AStream: TStream;ExtInfo:pointer=nil): boolean;
var
  header :  TAPEHeader;
  i: longint;
  Frame: TAPEFrame;
  offset: Integer;
  V1Rec: TID3V1Record;
  FoundAPE: boolean;
  Img: TImageElement;
  NullPos, DataLen: integer;
  UpperID: string;
begin
  Clear;
  result := false;
  FromV1 := false;
  FoundAPE := false;
  offset := 0;

  if AStream.Size >= SizeOf(V1Rec) then
  begin
    AStream.Seek(AStream.Size - SizeOf(V1Rec), soFromBeginning);
    AStream.Read(V1Rec, SizeOf(V1Rec));
    if V1Rec.Header = 'TAG' then
      offset := SizeOf(V1Rec);
  end;

  if AStream.Size >= SizeOf(Header) + offset then
  begin
    AStream.Seek(AStream.Size - SizeOf(Header) - offset, soFromBeginning);
    AStream.Read(Header, sizeof(Header));
    if (String(Header.Marker) = APE_IDENTIFIER) and
       (header.TagSize >= SizeOf(Header)) and
       (AStream.Size >= int64(header.TagSize) + offset) then
    begin
      AStream.Seek(AStream.Size - int64(header.TagSize) - offset, soFromBeginning);
      FoundAPE := true;
    end;
  end;

  // Fallback: check APEv2 header at the beginning of the stream
  if (not FoundAPE) and (AStream.Size >= SizeOf(Header)) then
  begin
    AStream.Seek(0, soFromBeginning);
    AStream.Read(Header, sizeof(Header));
    if (String(Header.Marker) = APE_IDENTIFIER) and
       ((header.flags and (1 shl 29)) <> 0) and
       (header.TagSize >= SizeOf(Header)) then
      FoundAPE := true;
  end;

  if not FoundAPE then
  begin
    if offset = SizeOf(V1Rec) then
    begin
      FromV1 := ImportFromID3V1(AStream);
      result := FromV1;
    end;
    exit;
  end;

  for i := 0 to integer(header.count) - 1 do
  begin
    Frame := TAPEFrame.Create;
    if Frame.ReadFromStream(AStream) then
    begin
      Add(Frame);
      UpperID := UpperCase(Frame.ID);
      if (Frame.DataType = 1) and (Copy(UpperID, 1, 9) = 'COVER ART') then
      begin
        NullPos := Pos(#0, Frame.fValue);
        if NullPos > 0 then
          DataLen := Length(Frame.fValue) - NullPos
        else
          DataLen := Length(Frame.fValue);
        if DataLen > 0 then
        begin
          Img := TImageElement.Create;
          Img.ID := Frame.ID;
          Img.FrameRef := Frame;
          if NullPos > 0 then
            Img.Description := Copy(Frame.fValue, 1, NullPos - 1);
          Img.Image.WriteBuffer(Frame.fValue[NullPos + 1], DataLen);
          Img.Image.Position := 0;
          if (DataLen >= 2) and (Byte(Frame.fValue[NullPos + 1]) = $FF) and (Byte(Frame.fValue[NullPos + 2]) = $D8) then
            Img.MIMEType := 'image/jpeg'
          else if (DataLen >= 4) and (Copy(Frame.fValue, NullPos + 1, 4) = #137'PNG') then
            Img.MIMEType := 'image/png'
          else if (DataLen >= 4) and (Copy(Frame.fValue, NullPos + 1, 4) = 'GIF8') then
            Img.MIMEType := 'image/gif'
          else
            Img.MIMEType := 'application/octet-stream';
          if Pos('FRONT', UpperID) > 0 then
            Img.PictureType := 3
          else if Pos('BACK', UpperID) > 0 then
            Img.PictureType := 4
          else
            Img.PictureType := 0;
          AddImage(Img);
        end;
      end;
    end
    else
      FreeAndNil(Frame);
  end;
  Result := (Count > 0) or (ImageCount > 0);
end;

function TAPETags.WriteToStream(AStream: TStream): DWord;
var
  header :  TAPEHeader;
  i: longint;
  Totsize: DWOrd;
//  HeaderPos : integer;
  MemStream : Tmemorystream;
begin

//  HeaderPos:= AStream.Position;
  header.Marker := APE_IDENTIFIER;
  header.count:= Count;
  header.versionNumber:=2000;
  header.flags := 0;
  for i := 1 to 8 do
    header.reserved[i] := $0;
  header.flags := header.flags or (1 shl 31);
  header.flags := header.flags or (1 shl 29);

  MemStream := TMemoryStream.create;
  Totsize:=0;
  for i := 0 to Count -1 do
     Totsize := Totsize + Frames[i].WriteToStream(MemStream);

  header.TagSize:=Totsize + SizeOf(header);
  AStream.Write(header, SizeOf(header));
  MemStream.Position:=0;
  AStream.CopyFrom(MemStream, MemStream.size);
  MemStream.Free;

  header.flags := 0;
  header.flags :=  header.flags or (1 shl 31);
  AStream.Write(header, SizeOf(header));
  result := SizeOf(header) * 2 + Totsize;

end;

end.

