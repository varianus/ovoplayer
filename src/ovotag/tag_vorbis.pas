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
unit tag_vorbis;
interface

uses
  Classes, SysUtils, baseTag;

type

  { TVorbisFrame }

  TVorbisFrame = class(TFrameElement)
  Private
    fValue :string;
  protected
    function GetAsString: string;  override;
    procedure SetAsString(const AValue: string); override;
  public
    function ReadFromStream(AStream: TStream;ExtInfo:pointer=nil): boolean; override;
    function WriteToStream(AStream: TStream): DWord; override;
  end;

  { TVorbisTags }

  TVorbisTags = class(TTags)
  private
    procedure LoadLazyVorbisImage(Sender: TObject);
    procedure LoadLazyFlacPicture(Sender: TObject);
  public
    Vendor: string;
    function ReadImageIntoElement(AStream: TStream; img: TImageElement): boolean;
    function ReadImageFromStream(AStream: TStream): boolean;
    procedure AddLazyFlacPicture(const AFileName: string; AOffset, ASize: int64);
    Function GetCommonTags: TCommonTags; override;
    Procedure SetCommonTags(CommonTags :TCommonTags); override;
    function ReadFromStream(AStream: TStream;ExtInfo:pointer=nil): boolean; override;
    function WriteToStream(AStream: TStream): DWord; override;
  end;


implementation
uses CommonFunctions, base64;
{ TVorbisFrame }

function TVorbisFrame.GetAsString: string;
begin
  if fValue <> '' then
    Result := ExtractString_UTF8(PByte(@fValue[1]), Length(fValue))
  else
    Result := '';
end;

procedure TVorbisFrame.SetAsString(const AValue: string);
begin
  fValue:= AValue;
end;

function TVorbisFrame.ReadFromStream(AStream: TStream;ExtInfo:pointer=nil): boolean;
var
  fSize: Cardinal;
  Data: RawByteString;
  tmpID: string;
  P: PByte;
  SepPos, k: SizeInt;
  ValLen: DWord;
begin
  Result := False;
  if AStream.Position + 4 > AStream.Size then
    Exit;
  fSize := AStream.ReadDWord;
  if fSize > Cardinal(AStream.Size - AStream.Position) then
    Exit;
  if fSize = 0 then
    Exit;

  if AStream is TCustomMemoryStream then
  begin
    P := PByte(TCustomMemoryStream(AStream).Memory) + AStream.Position;
    AStream.Position := AStream.Position + fSize;
    SepPos := IndexByte(P^, fSize, Ord('='));
    if SepPos >= 0 then
    begin
      if SepPos > 0 then
      begin
        SetString(tmpID, PAnsiChar(P), SepPos);
        for k := 1 to Length(tmpID) do
          if tmpID[k] in ['a'..'z'] then
            Dec(tmpID[k], 32);
        ID := tmpID;
      end
      else
        ID := '';
      ValLen := fSize - DWord(SepPos) - 1;
      if ValLen > 0 then
        SetString(fValue, PAnsiChar(P + SepPos + 1), ValLen)
      else
        fValue := '';
      Result := True;
    end;
    Exit;
  end;

  SetLength(Data, fSize);
  AStream.ReadBuffer(Data[1], fSize);
  SepPos := IndexByte(Data[1], fSize, Ord('='));
  if SepPos >= 0 then
  begin
    if SepPos > 0 then
    begin
      SetString(tmpID, PAnsiChar(@Data[1]), SepPos);
      for k := 1 to Length(tmpID) do
        if tmpID[k] in ['a'..'z'] then
          Dec(tmpID[k], 32);
      ID := tmpID;
    end
    else
      ID := '';
    ValLen := fSize - DWord(SepPos) - 1;
    if ValLen > 0 then
      SetString(fValue, PAnsiChar(@Data[SepPos + 2]), ValLen)
    else
      fValue := '';
    Result := True;
  end;
end;

function TVorbisFrame.WriteToStream(AStream: TStream): DWord;
var
  fSize:Cardinal;
  Data: String;
begin
  Result := 0;
  Data:= (ID+'='+fValue);
  fSize:= Length(Data);
  AStream.WriteDWord(fSize);
  if fSize > 0 then
    AStream.Write(Data[1], fSize);
  Result:= SizeOf(DWord) + fSize;
end;

{ TVorbisTags }

function TVorbisTags.ReadImageIntoElement(AStream: TStream; img: TImageElement): boolean;
var
  size: DWord;
  tmpstr: array of Ansichar;
begin
  Result := False;
  if not Assigned(img) then
    Exit;
  if AStream.Position + 8 > AStream.Size then
    Exit;
  img.PictureType := BEtoN(AStream.ReadDWord);

  Size := BEtoN(AStream.ReadDWord);
  if Size > Cardinal(AStream.Size - AStream.Position) then
    Exit;
  if Size > 0 then
  begin
    SetLength(tmpstr, Size);
    AStream.ReadBuffer(tmpstr[0], Size);
    SetString(img.MIMEType, PAnsiChar(@tmpstr[0]), Size);
  end
  else
    img.MIMEType := '';

  if AStream.Position + 4 > AStream.Size then
    Exit;
  Size := BEtoN(AStream.ReadDWord);
  if Size > Cardinal(AStream.Size - AStream.Position) then
    Exit;
  if Size > 0 then
  begin
    SetLength(tmpstr, Size);
    AStream.ReadBuffer(tmpstr[0], Size);
    SetString(img.Description, PAnsiChar(@tmpstr[0]), Size);
  end
  else
    img.Description := '';

  if AStream.Position + 20 > AStream.Size then
    Exit;
  AStream.ReadDWord; // width
  AStream.ReadDWord; // height
  AStream.ReadDWord; // Color depth
  AStream.ReadDWord; // number of colors

  Size := BEtoN(AStream.ReadDWord);
  if (Size > 0) and (AStream.Position + Size <= AStream.Size) then
  begin
    img.Image.Size := 0;
    img.Image.CopyFrom(AStream, Size);
    img.Image.Position := 0;
  end;
  Result := True;
end;

function TVorbisTags.ReadImageFromStream(AStream: TStream): boolean;
var
  img: TImageElement;
begin
  img := TImageElement.Create;
  Result := ReadImageIntoElement(AStream, img);
  if Result then
    AddImage(img)
  else
    img.Free;
end;

procedure TVorbisTags.LoadLazyVorbisImage(Sender: TObject);
var
  Img: TImageElement;
  Decoded: RawByteString;
  Mem: TReadOnlyMemoryStream;
begin
  Img := TImageElement(Sender);
  if (not Assigned(Img)) or (not (Img.FrameRef is TVorbisFrame)) then
    Exit;
  Decoded := DecodeStringBase64(TVorbisFrame(Img.FrameRef).AsString);
  if Length(Decoded) = 0 then
    Exit;
  Mem := TReadOnlyMemoryStream.Create(@Decoded[1], Length(Decoded));
  try
    ReadImageIntoElement(Mem, Img);
  finally
    Mem.Free;
  end;
end;

procedure TVorbisTags.LoadLazyFlacPicture(Sender: TObject);
var
  Img: TImageElement;
  FS: TBaseStreamReader;
  Buf: TBytes;
  Mem: TReadOnlyMemoryStream;
begin
  Img := TImageElement(Sender);
  if (not Assigned(Img)) or (Img.SourceFileName = '') or (Img.SourceSize <= 0) or
     (not FileExists(Img.SourceFileName)) then
    Exit;
  FS := TBaseStreamReader.Create(Img.SourceFileName, fmOpenRead or fmShareDenyNone);
  try
    if (Img.SourceOffset < 0) or (Img.SourceOffset + Img.SourceSize > FS.Size) then
      Exit;
    FS.Seek(Img.SourceOffset, soFromBeginning);
    SetLength(Buf, Img.SourceSize);
    FS.ReadBuffer(Buf[0], Img.SourceSize);
    Mem := TReadOnlyMemoryStream.Create(@Buf[0], Length(Buf));
    try
      ReadImageIntoElement(Mem, Img);
    finally
      Mem.Free;
    end;
  finally
    FS.Free;
  end;
end;

procedure TVorbisTags.AddLazyFlacPicture(const AFileName: string; AOffset, ASize: int64);
var
  Img: TImageElement;
begin
  Img := TImageElement.Create;
  Img.ID := 'PICTURE';
  Img.SourceFileName := AFileName;
  Img.SourceOffset := AOffset;
  Img.SourceSize := ASize;
  Img.SetLazyLoader(@LoadLazyFlacPicture);
  AddImage(Img);
end;

function TVorbisTags.GetCommonTags: TCommonTags;
var
  i: integer;
  Frame: TFrameElement;
  FID: string;
  CommentPrimary, CommentFallback: string;
  TrackPrimary, TrackFallback: string;
  DatePrimary, DateFallback: string;
begin
  Result := inherited GetCommonTags;
  CommentPrimary := ''; CommentFallback := '';
  TrackPrimary := ''; TrackFallback := '';
  DatePrimary := ''; DateFallback := '';

  for i := 0 to Count - 1 do
  begin
    Frame := Frames[i];
    FID := Frame.ID;
    if SameText(FID, 'ALBUM') then
    begin
      if Result.Album = '' then Result.Album := Frame.AsString;
    end
    else if SameText(FID, 'ALBUMARTIST') then
    begin
      if Result.AlbumArtist = '' then Result.AlbumArtist := Frame.AsString;
    end
    else if SameText(FID, 'ARTIST') then
    begin
      if Result.Artist = '' then Result.Artist := Frame.AsString;
    end
    else if SameText(FID, 'COMMENT') then
    begin
      if CommentPrimary = '' then CommentPrimary := Frame.AsString;
    end
    else if SameText(FID, 'DESCRIPTION') then
    begin
      if CommentFallback = '' then CommentFallback := Frame.AsString;
    end
    else if SameText(FID, 'GENRE') then
    begin
      if Result.Genre = '' then Result.Genre := Frame.AsString;
    end
    else if SameText(FID, 'TITLE') then
    begin
      if Result.Title = '' then Result.Title := Frame.AsString;
    end
    else if SameText(FID, 'TRACKNUMBER') then
    begin
      if TrackPrimary = '' then TrackPrimary := Frame.AsString;
    end
    else if SameText(FID, 'TRACK') then
    begin
      if TrackFallback = '' then TrackFallback := Frame.AsString;
    end
    else if SameText(FID, 'DATE') then
    begin
      if DatePrimary = '' then DatePrimary := Frame.AsString;
    end
    else if SameText(FID, 'YEAR') then
    begin
      if DateFallback = '' then DateFallback := Frame.AsString;
    end;
  end;

  Result.Comment := GetContent(CommentPrimary, CommentFallback);
  Result.TrackString := GetContent(TrackPrimary, TrackFallback);
  Result.Track := ExtractTrack(Result.TrackString);
  Result.Year := GetContent(DatePrimary, DateFallback);

  if Result.AlbumArtist = '' then
     Result.AlbumArtist := Result.Artist;

  Result.HasImage := ImageCount > 0;
end;

procedure TVorbisTags.SetCommonTags(CommonTags: TCommonTags);
begin
  inherited SetCommonTags(CommonTags);
  if CommonTags.Album <> '' then
     SetFrameValue('ALBUM', CommonTags.Album, TVorbisFrame);
  if CommonTags.AlbumArtist <> '' then
     SetFrameValue('ALBUMARTIST', CommonTags.AlbumArtist, TVorbisFrame);
  if CommonTags.Artist <> '' then
     SetFrameValue('ARTIST', CommonTags.Artist, TVorbisFrame);
  if CommonTags.Comment <> '' then
     SetFrameValue('COMMENT', CommonTags.Comment, TVorbisFrame);
  if CommonTags.Genre <> '' then
     SetFrameValue('GENRE', CommonTags.Genre, TVorbisFrame);
  if CommonTags.Title <> '' then
     SetFrameValue('TITLE', CommonTags.Title, TVorbisFrame);
  if CommonTags.TrackString <> '' then
     SetFrameValue('TRACKNUMBER', CommonTags.TrackString, TVorbisFrame);
  if CommonTags.Year <> '' then
     SetFrameValue('DATE', CommonTags.Year, TVorbisFrame);

end;

function TVorbisTags.WriteToStream(AStream: TStream): DWord;
var
  fSize: cardinal;
  i: LongInt;
begin
  fSize:= Length(Vendor);

  if fSize = 0 then
     AStream.WriteDWord(FSize)
  else
    begin
      AStream.WriteDWord(FSize);
      AStream.Write(Vendor[1], fSize);
    end;

  Result := SizeOf(DWord) * 2 + fSize;
  AStream.WriteDWord(Count);
  for i := 0 to Count - 1 do
    Result := Result + Frames[i].WriteTostream (AStream);

end;

function TVorbisTags.ReadFromStream(AStream: TStream;ExtInfo:pointer=nil): boolean;
var
  fSize: cardinal;
  Data: rawbytestring;
  FrameCount: cardinal;
  i: longint;
  Frame: TVorbisFrame;
  Img: TImageElement;
begin
  Clear;
  Vendor := '';
  if AStream.Position + 8 > AStream.Size then
    Exit(False);

  fSize := AStream.ReadDWord;
  if fSize > Cardinal(AStream.Size - AStream.Position) then
    Exit(False);
  if fsize <> 0 then
     begin
       SetLength(Data, fSize);
       AStream.ReadBuffer(Data[1], fSize);
       Vendor := string(Data);
     end;

  if AStream.Position + 4 > AStream.Size then
    Exit(False);
  FrameCount := AStream.ReadDWord;
  for i := 0 to integer(FrameCount) - 1 do
    begin
      Frame := TVorbisFrame.Create;
      if Frame.ReadFromStream(AStream) then
         begin
           if Frame.ID = 'METADATA_BLOCK_PICTURE' then
             begin
               Img := TImageElement.Create;
               Img.ID := Frame.ID;
               Img.FrameRef := Frame;
               Img.SetLazyLoader(@LoadLazyVorbisImage);
               AddImage(Img);
             end;
           add(Frame);
         end
      else
         FreeAndNil(Frame);
    end;
  Result := Count > 0;
end;

end.

