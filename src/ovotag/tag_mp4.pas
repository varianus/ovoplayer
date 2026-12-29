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
unit tag_MP4;

interface

uses
  Classes, SysUtils, baseTag;

type
  { TMp4Tags }

  { TMp4Frame }

  TMp4Frame =  class(TFrameElement)
  Private
    fFlags: DWord;
    Data: RawByteString;
    PrefixAtoms: RawByteString;
    fSize: Integer;
  protected
    function GetAsString: string;  override;
    procedure SetAsString(const AValue: string); override;
    function GetSize: DWord; override;
  public
    constructor Create; override; overload;
    constructor Create(AID: string); override; overload;
    destructor Destroy; override;
    function ReadFromStream(AStream: TStream;ExtInfo:pointer=nil): boolean; override;
    function WriteToStream(AStream: TStream): DWord; override;
  end;

  TMp4Tags = class(TTags)
  private
    procedure LoadLazyImage(Sender: TObject);
  public
    SourceFileName: string;
    Function GetCommonTags: TCommonTags; override;
    procedure SetCommonTags(CommonTags: TCommonTags); override;
    function ReadFromStream(AStream: TStream;ExtInfo:pointer=nil): boolean; override;
    function WriteToStream(AStream: TStream): DWord; override;
  end;


implementation

{ TMp4Frame }
uses
  file_Mp4, CommonFunctions;

const
  knowntagCount = 10;
  knowntag: array [0..knowntagCount-1] of string = (
 #169+'nam', #169+'cmt', #169+'day', #169'ART', #169+'trk',
 #169+'alb', #169+'gen',  'gnre',   'trkn', 'aART'
 );
  ATOM_DATA: AtomName = 'data';
  ATOM_COVR: AtomName = 'covr';
  ATOM_ILST: AtomName = 'ilst';

function TMp4Frame.GetAsString: string;
var
  TypeFlag: DWord;
begin
  Result := '';
  if Length(Data) = 0 then
    Exit;

  TypeFlag := fFlags and $00ffffff;
  if TypeFlag = 1 then
    Result := ExtractString_UTF8(PByte(@Data[1]), Length(Data))
  else if TypeFlag = 2 then
    Result := ExtractString(2, PByte(@Data[1]), Length(Data))
  else if (TypeFlag = 0) or (TypeFlag = 21) then
  begin
    if Length(Data) >= 4 then
      Result := IntToStr(BEtoN(PDWord(@Data[1])^))
    else if Length(Data) >= 2 then
      Result := IntToStr(BEtoN(PWord(@Data[1])^))
    else if Length(Data) = 1 then
      Result := IntToStr(Byte(Data[1]));
  end;
end;

procedure TMp4Frame.SetAsString(const AValue: string);
var
  SlashPos, TrackNum, TotalNum, IntVal: integer;
  TypeFlag: DWord;
  DVal: DWord;
  WVal: Word;
begin
  if AValue = '' then
  begin
    SetLength(Data, 0);
    fSize := 0;
    Exit;
  end;

  if (ID = 'trkn') or (ID = 'disk') then
  begin
    SlashPos := Pos('/', AValue);
    if SlashPos > 0 then
    begin
      if not TryStrToInt(Trim(Copy(AValue, 1, SlashPos - 1)), TrackNum) then
        TrackNum := 0;
      if not TryStrToInt(Trim(Copy(AValue, SlashPos + 1, Length(AValue))), TotalNum) then
        TotalNum := 0;
    end
    else
    begin
      TrackNum := ExtractTrack(AValue);
      TotalNum := 0;
    end;
    if TrackNum > 0 then
    begin
      fFlags := 0;
      SetLength(Data, 8);
      Data[1] := #0;
      Data[2] := #0;
      Data[3] := AnsiChar((TrackNum shr 8) and $FF);
      Data[4] := AnsiChar(TrackNum and $FF);
      Data[5] := AnsiChar((TotalNum shr 8) and $FF);
      Data[6] := AnsiChar(TotalNum and $FF);
      Data[7] := #0;
      Data[8] := #0;
      fSize := 16 + 8;
    end
    else
    begin
      SetLength(Data, 0);
      fSize := 0;
    end;
    Exit;
  end;

  TypeFlag := fFlags and $00ffffff;
  if ((TypeFlag = 0) or (TypeFlag = 21)) and TryStrToInt(AValue, IntVal) then
  begin
    if Length(Data) = 1 then
    begin
      Data[1] := AnsiChar(Byte(IntVal));
      fSize := 16 + 1;
    end
    else if Length(Data) = 2 then
    begin
      WVal := NtoBE(Word(IntVal));
      Move(WVal, Data[1], 2);
      fSize := 16 + 2;
    end
    else
    begin
      SetLength(Data, 4);
      DVal := NtoBE(DWord(IntVal));
      Move(DVal, Data[1], 4);
      fSize := 16 + 4;
    end;
    Exit;
  end;

  fFlags := 1; // UTF-8
  Data := AValue;
  fSize := 16 + Length(Data);
end;

function TMp4Frame.GetSize: DWord;
begin
  Result:= fSize;
end;

constructor TMp4Frame.Create;
begin
  inherited Create;
  fFlags := 1;
end;

constructor TMp4Frame.Create(AID: string);
begin
  inherited Create(AID);
  fFlags := 1;
end;

destructor TMp4Frame.Destroy;
begin
  SetLength(Data, 0);
  SetLength(PrefixAtoms, 0);
  inherited Destroy;
end;

function TMp4Frame.ReadFromStream(AStream: TStream;ExtInfo:pointer=nil): boolean;
var
  wName: AtomName;
begin
  Result := False;
  SetLength(Data, 0);
  if AStream.Position + 16 > AStream.Size then
    Exit;
  fSize := BEtoN(AStream.ReadDWord);
  AStream.ReadBuffer(wName, 4);
  if (wName <> 'data') or (fSize < 16) or (AStream.Position + (fSize - 8) > AStream.Size) then
    Exit;
  fflags := BEtoN(AStream.ReadDWord);
  AStream.ReadDWord;
  if fSize > 16 then
  begin
    SetLength(Data, fSize - 16);
    AStream.ReadBuffer(Data[1], fSize - 16);
  end;
  Result := True;
end;

function TMp4Frame.WriteToStream(AStream: TStream): DWord;
var
  AtomID: AtomName;
  DataBoxSize, TotalAtomSize: DWord;
  i: integer;
begin
  Result := 0;
  if Length(Data) = 0 then
    Exit;

  FillChar(AtomID, SizeOf(AtomID), ' ');
  for i := 1 to 4 do
    if i <= Length(ID) then
      AtomID[i] := AnsiChar(ID[i]);

  DataBoxSize := 16 + DWord(Length(Data));
  TotalAtomSize := 8 + DWord(Length(PrefixAtoms)) + DataBoxSize;

  AStream.WriteDWord(NtoBE(TotalAtomSize));
  AStream.WriteBuffer(AtomID, 4);
  if Length(PrefixAtoms) > 0 then
    AStream.WriteBuffer(PrefixAtoms[1], Length(PrefixAtoms));
  AStream.WriteDWord(NtoBE(DataBoxSize));
  AStream.WriteBuffer(ATOM_DATA, 4);
  AStream.WriteDWord(NtoBE(fFlags));
  AStream.WriteDWord(0);
  AStream.WriteBuffer(Data[1], Length(Data));

  Result := TotalAtomSize;
end;

{ TMp4Tags }

procedure TMp4Tags.LoadLazyImage(Sender: TObject);
var
  Img: TImageElement;
  FS: TBaseStreamReader;
begin
  Img := TImageElement(Sender);
  if (not Assigned(Img)) or (Img.SourceFileName = '') or (Img.SourceSize <= 0) then
    Exit;
  if not FileExists(Img.SourceFileName) then
    Exit;
  FS := TBaseStreamReader.Create(Img.SourceFileName, fmOpenRead or fmShareDenyNone);
  try
    if Img.SourceOffset + Img.SourceSize <= FS.Size then
    begin
      FS.Seek(Img.SourceOffset, soFromBeginning);
      Img.Image.Size := 0;
      Img.Image.CopyFrom(FS, Img.SourceSize);
      Img.Image.Position := 0;
    end;
  finally
    FS.Free;
  end;
  Img.SourceFileName := '';
  Img.SourceOffset := 0;
  Img.SourceSize := 0;
end;

function TMp4Tags.GetCommonTags: TCommonTags;
var
  i: integer;
  Frame: TFrameElement;
  FID: string;
  GenPrimary, GenFallback, DayStr, TrkFallback, TrknStr: string;
  XInt: Longint;
begin
  Result := inherited GetCommonTags;
  GenPrimary := '';
  GenFallback := '';
  DayStr := '';
  TrkFallback := '';
  TrknStr := '';

  for i := 0 to Count - 1 do
  begin
    Frame := Frames[i];
    FID := Frame.ID;
    if Length(FID) <> 4 then
      Continue;
    if SameText(FID, #169+'alb') then
    begin
      if Result.Album = '' then Result.Album := Frame.AsString;
    end
    else if SameText(FID, #169+'ART') then
    begin
      if Result.Artist = '' then Result.Artist := Frame.AsString;
    end
    else if SameText(FID, 'aART') then
    begin
      if Result.AlbumArtist = '' then Result.AlbumArtist := Frame.AsString;
    end
    else if SameText(FID, #169+'cmt') then
    begin
      if Result.Comment = '' then Result.Comment := Frame.AsString;
    end
    else if SameText(FID, #169+'nam') then
    begin
      if Result.Title = '' then Result.Title := Frame.AsString;
    end
    else if SameText(FID, #169+'gen') then
    begin
      if GenPrimary = '' then GenPrimary := Frame.AsString;
    end
    else if SameText(FID, 'gnre') then
    begin
      if GenFallback = '' then GenFallback := Frame.AsString;
    end
    else if SameText(FID, #169+'day') then
    begin
      if DayStr = '' then DayStr := Frame.AsString;
    end
    else if SameText(FID, #169+'trk') then
    begin
      if TrkFallback = '' then TrkFallback := Frame.AsString;
    end
    else if SameText(FID, 'trkn') then
    begin
      if TrknStr = '' then TrknStr := Frame.AsString;
    end;
  end;

  if Result.AlbumArtist = '' then
    Result.AlbumArtist := Result.Artist;

  Result.Genre := '';
  if GenPrimary <> '' then
    Result.Genre := ExtractGenre(GenPrimary, 0);
  if Result.Genre = '' then
    Result.Genre := ExtractGenre(GenFallback, -1);

  Result.Year := ExtractYear('', DayStr);
  Result.TrackString := TrkFallback;
  if TryStrToInt(TrknStr, XInt) and (XInt > 0) then
  begin
    Result.Track := XInt;
    if Result.TrackString = '' then
      Result.TrackString := IntToStr(XInt);
  end
  else
    Result.Track := ExtractTrack(Result.TrackString);

  Result.HasImage := ImageCount > 0;
end;

procedure TMp4Tags.SetCommonTags(CommonTags: TCommonTags);
var
  TrackVal: string;
  OldFrame: TFrameElement;
begin
  inherited SetCommonTags(CommonTags);
  SetFrameValue(#169+'alb', CommonTags.Album, TMp4Frame);
  SetFrameValue(#169+'ART', CommonTags.Artist, TMp4Frame);
  SetFrameValue('aART', CommonTags.AlbumArtist, TMp4Frame);
  SetFrameValue(#169+'cmt', CommonTags.Comment, TMp4Frame);
  SetFrameValue(#169+'nam', CommonTags.Title, TMp4Frame);
  SetFrameValue(#169+'gen', CommonTags.Genre, TMp4Frame);
  OldFrame := FramesByID['gnre'];
  if Assigned(OldFrame) then
    Remove(OldFrame);
  SetFrameValue(#169+'day', CommonTags.Year, TMp4Frame);

  TrackVal := CommonTags.TrackString;
  if (TrackVal = '') and (CommonTags.Track > 0) then
    TrackVal := IntToStr(CommonTags.Track);
  SetFrameValue('trkn', TrackVal, TMp4Frame);
  OldFrame := FramesByID[#169+'trk'];
  if Assigned(OldFrame) then
    Remove(OldFrame);
end;

function TMp4Tags.ReadFromStream(AStream: TStream;ExtInfo:pointer=nil): boolean;
var
  frame: TMp4Frame;
  img: TImageElement;
  i: integer;
  ilst, CurrAtom: TMp4Atom;
  AtomEnd, SubPos: int64;
  SubSize, SubFlags, PayloadLen, TypeCode: DWord;
  SubName: AtomName;
  PrefixBuf, ChunkBuf: RawByteString;
begin
  Clear;
  result := false;
  ilst := TMp4Atom(ExtInfo);
  if Assigned(ilst) then
    for i := 0 to ilst.children.Count - 1 do
    begin
      CurrAtom := TMp4Atom(ilst.children[i]);
      AtomEnd := CurrAtom.Offset + CurrAtom.AtomLength;
      if AtomEnd > AStream.Size then
        AtomEnd := AStream.Size;
      SubPos := CurrAtom.Offset + 8;
      PrefixBuf := '';

      while SubPos + 8 <= AtomEnd do
      begin
        AStream.Seek(SubPos, soFromBeginning);
        SubSize := BEtoN(AStream.ReadDWord);
        AStream.ReadBuffer(SubName, 4);
        if (SubSize < 8) or (SubPos + SubSize > AtomEnd) then
          Break;

        if (SubName = 'data') and (SubSize >= 16) then
        begin
          if CurrAtom.Name = 'covr' then
          begin
            SubFlags := BEtoN(AStream.ReadDWord);
            AStream.ReadDWord; // reserved
            PayloadLen := SubSize - 16;
            if PayloadLen > 0 then
            begin
              img := TImageElement.Create;
              img.ID := 'covr';
              img.PictureType := 3;
              TypeCode := SubFlags and $00ffffff;
              if TypeCode = 14 then
                img.MIMEType := 'image/png'
              else
                img.MIMEType := 'image/jpeg';
              if (SourceFileName <> '') and FileExists(SourceFileName) then
              begin
                img.SourceFileName := SourceFileName;
                img.SourceOffset := SubPos + 16;
                img.SourceSize := PayloadLen;
                img.SourceTypeCode := TypeCode;
                img.SetLazyLoader(@LoadLazyImage);
              end
              else
              begin
                img.Image.CopyFrom(AStream, PayloadLen);
                img.Image.Position := 0;
              end;
              AddImage(img);
            end;
          end
          else
          begin
            AStream.Seek(SubPos, soFromBeginning);
            Frame := TMp4Frame.Create;
            Frame.Tagger := self;
            Frame.ID := CurrAtom.Name;
            Frame.PrefixAtoms := PrefixBuf;
            if Frame.ReadFromStream(AStream, CurrAtom) then
              Add(Frame)
            else
              Frame.Free;
          end;
        end
        else
        begin
          // Preserve non-data sub-atoms (e.g., mean/name inside '----')
          AStream.Seek(SubPos, soFromBeginning);
          SetLength(ChunkBuf, SubSize);
          AStream.ReadBuffer(ChunkBuf[1], SubSize);
          PrefixBuf := PrefixBuf + ChunkBuf;
        end;

        SubPos := SubPos + SubSize;
      end;
    end;
  result := (Count > 0) or (ImageCount > 0);
end;

function TMp4Tags.WriteToStream(AStream: TStream): DWord;
var
  ItemsMem, CovrMem: TMemoryStream;
  i: integer;
  Img: TImageElement;
  ImgLen, DataBoxSize, TypeCode, CovrAtomSize, IlstSize: DWord;
begin
  ItemsMem := TMemoryStream.Create;
  try
    for i := 0 to Count - 1 do
      Frames[i].WriteToStream(ItemsMem);

    if ImageCount > 0 then
    begin
      CovrMem := TMemoryStream.Create;
      try
        for i := 0 to ImageCount - 1 do
        begin
          Img := Images[i];
          if Assigned(Img.Image) and (Img.Image.Size > 0) then
          begin
            Img.Image.Position := 0;
            ImgLen := Img.Image.Size;
            DataBoxSize := 16 + ImgLen;
            if LowerCase(Img.MIMEType) = 'image/png' then
              TypeCode := 14
            else
              TypeCode := 13;
            CovrMem.WriteDWord(NtoBE(DataBoxSize));
            CovrMem.WriteBuffer(ATOM_DATA, 4);
            CovrMem.WriteDWord(NtoBE(TypeCode));
            CovrMem.WriteDWord(0);
            CovrMem.CopyFrom(Img.Image, ImgLen);
            Img.Image.Position := 0;
          end;
        end;
        if CovrMem.Size > 0 then
        begin
          CovrAtomSize := 8 + DWord(CovrMem.Size);
          ItemsMem.WriteDWord(NtoBE(CovrAtomSize));
          ItemsMem.WriteBuffer(ATOM_COVR, 4);
          CovrMem.Position := 0;
          ItemsMem.CopyFrom(CovrMem, CovrMem.Size);
        end;
      finally
        CovrMem.Free;
      end;
    end;

    IlstSize := 8 + DWord(ItemsMem.Size);
    AStream.WriteDWord(NtoBE(IlstSize));
    AStream.WriteBuffer(ATOM_ILST, 4);
    if ItemsMem.Size > 0 then
    begin
      ItemsMem.Position := 0;
      AStream.CopyFrom(ItemsMem, ItemsMem.Size);
    end;
    Result := IlstSize;
  finally
    ItemsMem.Free;
  end;
end;

end.

