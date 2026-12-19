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
unit tag_id3v2;

interface

uses
  Classes, SysUtils, basetag, LConvEncoding;

type

  TID3V1Record = packed record
    Header: array [1..3] of ansichar;
    Title: array [1..30] of ansichar;
    Artist: array [1..30] of ansichar;
    Album: array [1..30] of ansichar;
    Year: array [1..4] of ansichar;
    Comment: array [1..28] of ansichar;
    Stopper: ansichar;
    Track: byte;
    Genre: byte;
  end;

  { TID3Frame }

  TID3Frame = class(TFrameElement)
  protected
    fSize: DWord;
    fFlags: DWord;
    Data: rawbytestring;
    function IsValid: boolean;
  protected
    function GetSize: DWord; override;
  public
    destructor Destroy; override;
    function GetAsString: string; override;
    procedure SetAsString(const AValue: string); override;
    function ReadFromStream(AStream: TStream; ExtInfo: pointer = nil): boolean; override;
    function WriteToStream(AStream: TStream): DWord; override;
  end;

  { TID3FrameComment }

  TID3FrameComment = class(TID3Frame)
  private
    fLanguageID: string;
    fDescription: string;
    procedure SetLanguageID(AValue: string);
  public
    property LanguageID: string read FLanguageID write SetLanguageID;
    property Description: string read fDescription write fDescription;
    function GetAsString: string; override;
    procedure SetAsString(const AValue: string); override;
    constructor Create(AID: string); override; overload;
  end;

  { TID3Tags }
  RHeaderInfo = record
    ID: string;
    Flags: integer;
    DataSize: integer;
  end;

  TID3Tags = class(TTags)
  private
    fPadding: Integer;
    fTotalSize: DWORD;
    fTagUnsync: boolean;
    procedure DecodeFrameToImage(Frame: TID3Frame; Image: TImageElement);
    procedure LoadLazyImage(Sender: TObject);
    function GetRealSize: DWord;
    function ImportFromID3V1(AStream: TStream): boolean;
    function IsValid(ID: string): boolean;
    function ReadTagHeader(AStream: TStream; out ID: string; out DataSize,
      Flags: integer): boolean;
  public
    Version: word;
    FromV1: boolean;
  public
    property Size: DWORD read fTotalSize;
    property RealSize: DWord read GetRealSize;
    property Padding: Integer read fPadding write fPadding;
    function GetCommonTags: TCommonTags; override;
    procedure SetCommonTags(CommonTags: TCommonTags); override;
    function ReadFromStream(AStream: TStream; ExtInfo: pointer = nil): boolean; override;
    function WriteToStream(AStream: TStream): DWord; override;
  end;

  TID3Header = packed record
    Marker: array[0..2] of ansichar;
    Version: word;
    Flags: byte;
    size: dword;
  end;

const
    ID3_HEADER_MARKER = 'ID3';

implementation

uses CommonFunctions, ID3v1Genres, lazutf8, LazUTF16, zstream;

type

  { TID3Frame }

  TID3FrameHeader = packed record
    ID: array [0..3] of char;
    Size: DWord;
    Flags: word;
  end;

  TID3FrameHeaderOld = packed record
    ID: array [0..2] of ansichar;
    Size: array [0..2] of byte;
  end;

const
  //  ID3_FOOTER_MARKER = '3DI';

  TAG_VERSION_2_2 = 2;
  TAG_VERSION_2_3 = 3;
  TAG_VERSION_2_4 = 4;
  ID3V2_FRAME_COUNT = 18;

  { Names of supported tag frames (ID3v2.3.x & ID3v2.4.x) }
  ID3V2_KNOWNFRAME: array [1..ID3V2_FRAME_COUNT, boolean] of ansistring = (
    ('TIT2', 'TT2'),    // 1
    ('TPE1', 'TP1'),
    ('TALB', 'TAL'),
    ('TRCK', 'TRK'),
    ('TYER', 'TYE'),    // 5
    ('TCON', 'TCO'),
    ('COMM', 'COM'),
    ('TCOM', 'TCM'),
    ('TENC', 'TEN'),
    ('TCOP', 'TCR'),    //10
    ('TLAN', 'TLA'),
    ('WXXX', 'WXX'),
    ('TDRC', 'TOR'),
    ('TOPE', 'TOA'),
    ('TIT1', 'TT1'),    //15
    ('TOAL', 'TOT'),
    ('TSIZ', 'TSI'),
    ('TPE2', 'TP2')
    );

  { TID3Tags }

procedure TID3Tags.LoadLazyImage(Sender: TObject);
var
  Img: TImageElement;
begin
  Img := TImageElement(Sender);
  if Assigned(Img) and (Img.FrameRef is TID3Frame) then
    DecodeFrameToImage(TID3Frame(Img.FrameRef), Img);
end;

function TID3Tags.GetRealSize: DWord;
var
  HeadSize, i: Integer;
begin
  if Version >= TAG_VERSION_2_3 then
    HeadSize := 10
  else
    HeadSize := 6;

  Result := 0;
  for i := 0 to Count - 1 do
    if Frames[i].Size > 0 then
      Result := Result + Frames[i].Size + HeadSize;
end;

function TID3Tags.ImportFromID3V1(AStream: TStream): boolean;
var
  V1Rec: TID3V1Record;
  Frame: TID3Frame;
begin
  fTotalSize := 0;
  Result     := False;
  AStream.Seek(AStream.Size - SizeOf(V1Rec), soFromBeginning);
  AStream.Read(V1Rec, SizeOf(V1Rec));
  if V1Rec.Header <> 'TAG' then
    exit;

  version := TAG_VERSION_2_3;
  if CleanFixedString(V1Rec.Artist) <> '' then
  begin
    Frame := TID3Frame.Create('TPE1');
    Frame.Tagger := Self;
    frame.fFlags := 0;
    Frame.AsString := ISO_8859_1ToUTF8(CleanFixedString(V1Rec.Artist));
    Add(Frame);
  end;

  if CleanFixedString(V1Rec.Album) <> '' then
  begin
    Frame := TID3Frame.Create('TALB');
    Frame.Tagger := Self;
    frame.fFlags := 0;
    Frame.AsString := ISO_8859_1ToUTF8(CleanFixedString(V1Rec.Album));
    Add(Frame);
  end;

  if CleanFixedString(V1Rec.Title) <> '' then
  begin
    Frame := TID3Frame.Create('TIT2');
    Frame.Tagger := Self;
    frame.fFlags := 0;
    Frame.AsString := ISO_8859_1ToUTF8(CleanFixedString(V1Rec.Title));
    Add(Frame);
  end;

  if CleanFixedString(V1Rec.Year) <> '' then
  begin
    Frame := TID3Frame.Create('TYER');
    Frame.Tagger := Self;
    frame.fFlags := 0;
    Frame.AsString := ISO_8859_1ToUTF8(CleanFixedString(V1Rec.Year));
    Add(Frame);
  end;

  if V1Rec.Genre <= ID3_MaxGenreExtended then
  begin
    Frame := TID3Frame.Create('TCON');
    Frame.Tagger := Self;
    frame.fFlags := 0;
    Frame.AsString := ISO_8859_1ToUTF8(v1Genres[V1Rec.Genre]);
    Add(Frame);
  end;

  if V1Rec.Stopper = #00 then
  begin
    if CleanFixedString(V1Rec.Comment) <> '' then
    begin
      Frame := TID3FrameComment.Create('COMM');
      Frame.Tagger := Self;
      frame.fFlags := 0;
      Frame.AsString := ISO_8859_1ToUTF8(CleanFixedString(V1Rec.Comment));
      Add(Frame);
    end;

    if V1Rec.track > 0 then
    begin
      Frame := TID3Frame.Create('TRCK');
      Frame.Tagger := Self;
      frame.fFlags := 0;
      Frame.AsString := ISO_8859_1ToUTF8(IntToStr(v1rec.track));
      Add(Frame);
    end;

  end
  else
    if trim(CleanFixedString(V1Rec.Comment) + V1Rec.stopper + char(V1Rec.track)) <> '' then
    begin
      Frame := TID3FrameComment.Create('COMM');
      Frame.Tagger := Self;
      frame.fFlags := 0;
      Frame.AsString := ISO_8859_1ToUTF8(trim(V1Rec.Comment + V1Rec.stopper + char(V1Rec.track)));
      Add(Frame);
    end;
  Result := True;

end;

function TID3Tags.IsValid(ID: string): boolean;
var
  C: char;
begin
  Result := False;
  if length(Id) < 3 then
    exit;   // Corruption protection

  for C in ID do
    if not (C in ['A'..'Z', '0'..'9']) then
      Exit;   // Corruption protection

  Result := True;
end;

function TID3Tags.ReadTagHeader(AStream: TStream; out ID: string; out DataSize, Flags: integer): boolean;
var
  Header: TID3FrameHeader;
  HeaderOld: TID3FrameHeaderOld;
begin
  Result := False;
  if Version < TAG_VERSION_2_3 then
  begin
    if AStream.Read(HeaderOld, SizeOf(HeaderOld)) <> SizeOf(HeaderOld) then
      Exit;
    if HeaderOld.ID[0] = #0 then
      Exit;
    ID    := string(HeaderOld.ID);
    Flags := 0;
    if not IsValid(ID) then
      exit; // Corruption protection
    DataSize := HeaderOld.Size[0] shl 16 + HeaderOld.Size[1] shl 8 + HeaderOld.Size[2];
  end
  else
  begin
    if AStream.Read(Header, 10) <> 10 then
      Exit;
    if Header.ID[0] = #0 then
      Exit;
    id := string(Header.ID);
    if not IsValid(ID) then
      exit; // Corruption protection
    Flags := BEToN(Header.Flags);
    if Version >= TAG_VERSION_2_4 then
      DataSize := SyncSafe_Decode(Header.Size)
    else
      DataSize := {Swap32}BEToN(Header.Size);
  end;

  if DataSize > Size then
    exit; // Corruption protection
  Result := True;
end;

function TID3Tags.GetCommonTags: TCommonTags;
var
  UseOldTag: boolean;
  i: integer;
  Frame: TFrameElement;
  FID: string;
  ArtistPrimary, ArtistFallback: string;
  TitlePrimary, TitleFallback: string;
  AlbumPrimary, AlbumFallback: string;
  YearPrimary, YearFallback: string;
  AlbumArtistVal, TrackStr, GenreStr: string;
  CommEmptyDesc, CommAny, CommFallback: string;
  HasEmptyDescComm: boolean;
begin
  Result := inherited GetCommonTags;
  UseOldTag := (Version <= TAG_VERSION_2_2) and not FromV1;

  ArtistPrimary := ''; ArtistFallback := '';
  TitlePrimary := ''; TitleFallback := '';
  AlbumPrimary := ''; AlbumFallback := '';
  YearPrimary := ''; YearFallback := '';
  AlbumArtistVal := ''; TrackStr := ''; GenreStr := '';
  CommEmptyDesc := ''; CommAny := ''; CommFallback := '';
  HasEmptyDescComm := False;

  for i := 0 to Count - 1 do
  begin
    Frame := Frames[i];
    FID := Frame.ID;
    if SameText(FID, ID3V2_KNOWNFRAME[2, UseOldTag]) then
    begin
      if ArtistPrimary = '' then ArtistPrimary := Frame.AsString;
    end
    else if SameText(FID, ID3V2_KNOWNFRAME[14, UseOldTag]) then
    begin
      if ArtistFallback = '' then ArtistFallback := Frame.AsString;
    end
    else if SameText(FID, ID3V2_KNOWNFRAME[1, UseOldTag]) then
    begin
      if TitlePrimary = '' then TitlePrimary := Frame.AsString;
    end
    else if SameText(FID, ID3V2_KNOWNFRAME[15, UseOldTag]) then
    begin
      if TitleFallback = '' then TitleFallback := Frame.AsString;
    end
    else if SameText(FID, ID3V2_KNOWNFRAME[3, UseOldTag]) then
    begin
      if AlbumPrimary = '' then AlbumPrimary := Frame.AsString;
    end
    else if SameText(FID, ID3V2_KNOWNFRAME[16, UseOldTag]) then
    begin
      if AlbumFallback = '' then AlbumFallback := Frame.AsString;
    end
    else if SameText(FID, ID3V2_KNOWNFRAME[13, UseOldTag]) then
    begin
      if YearPrimary = '' then YearPrimary := Frame.AsString;
    end
    else if SameText(FID, ID3V2_KNOWNFRAME[5, UseOldTag]) then
    begin
      if YearFallback = '' then YearFallback := Frame.AsString;
    end
    else if SameText(FID, ID3V2_KNOWNFRAME[18, UseOldTag]) then
    begin
      if AlbumArtistVal = '' then AlbumArtistVal := Frame.AsString;
    end
    else if SameText(FID, ID3V2_KNOWNFRAME[4, UseOldTag]) then
    begin
      if TrackStr = '' then TrackStr := Frame.AsString;
    end
    else if SameText(FID, ID3V2_KNOWNFRAME[6, UseOldTag]) then
    begin
      if GenreStr = '' then GenreStr := Frame.AsString;
    end
    else if SameText(FID, ID3V2_KNOWNFRAME[7, UseOldTag]) then
    begin
      if Frame is TID3FrameComment then
      begin
        if not HasEmptyDescComm then
        begin
          if CommAny = '' then
          begin
            CommAny := Frame.AsString;
            if TID3FrameComment(Frame).Description = '' then
            begin
              CommEmptyDesc := CommAny;
              HasEmptyDescComm := True;
            end;
          end
          else
          begin
            if TID3FrameComment(Frame).Description = '' then
            begin
              CommEmptyDesc := Frame.AsString;
              HasEmptyDescComm := True;
            end;
          end;
        end;
      end
      else if CommFallback = '' then
        CommFallback := Frame.AsString;
    end;
  end;

  Result.Artist := GetContent(ArtistPrimary, ArtistFallback);
  Result.Title  := GetContent(TitlePrimary, TitleFallback);
  Result.Album  := GetContent(AlbumPrimary, AlbumFallback);
  Result.Year   := GetContent(YearPrimary, YearFallback);
  Result.AlbumArtist := GetContent(AlbumArtistVal, Result.Artist);
  Result.TrackString := TrackStr;
  Result.Track  := ExtractTrack(TrackStr);

  if HasEmptyDescComm then
    Result.Comment := CommEmptyDesc
  else if CommAny <> '' then
    Result.Comment := CommAny
  else
    Result.Comment := CommFallback;

  Result.Genre    := ExtractGenre(GenreStr);
  Result.HasImage := ImageCount > 0;
end;

procedure TID3Tags.SetCommonTags(CommonTags: TCommonTags);
var
  UseOldTag: boolean;
  CommID, YearID, DateID: string;
  i: integer;
  CommFrame: TID3FrameComment;
  FoundEmptyComm: boolean;
begin
  inherited SetCommonTags(CommonTags);
  if Version = 0 then
    Version := TAG_VERSION_2_3;

  UseOldTag := (Version <= TAG_VERSION_2_2) and not FromV1;
  SetFrameValue(ID3V2_KNOWNFRAME[2, UseOldTag], CommonTags.Artist, TID3Frame);
  SetFrameValue(ID3V2_KNOWNFRAME[1, UseOldTag], CommonTags.Title, TID3Frame);
  SetFrameValue(ID3V2_KNOWNFRAME[3, UseOldTag], CommonTags.Album, TID3Frame);

  YearID := ID3V2_KNOWNFRAME[5, UseOldTag];
  DateID := ID3V2_KNOWNFRAME[13, UseOldTag];
  // Use TYER instead of TDRC if it's only 4 chars, and keep TDRC updated on v2.4 or when already present
  if (CommonTags.Year.Length = 4) and isValidYear(CommonTags.Year) then
  begin
    SetFrameValue(YearID, CommonTags.Year, TID3Frame);
    if (Version >= TAG_VERSION_2_4) or Assigned(FramesByID[DateID]) then
      SetFrameValue(DateID, CommonTags.Year, TID3Frame);
  end
  else
    SetFrameValue(DateID, CommonTags.Year, TID3Frame);

  SetFrameValue(ID3V2_KNOWNFRAME[18, UseOldTag], CommonTags.AlbumArtist, TID3Frame);
  SetFrameValue(ID3V2_KNOWNFRAME[4, UseOldTag], CommonTags.TrackString, TID3Frame);

  CommID := ID3V2_KNOWNFRAME[7, UseOldTag];
  FoundEmptyComm := False;
  for i := 0 to Count - 1 do
    if (AnsiCompareText(Frames[i].ID, CommID) = 0) and (Frames[i] is TID3FrameComment) then
    begin
      CommFrame := TID3FrameComment(Frames[i]);
      CommFrame.AsString; // ensure Description and LanguageID are parsed
      if CommFrame.Description = '' then
      begin
        CommFrame.AsString := CommonTags.Comment;
        FoundEmptyComm := True;
        Break;
      end;
    end;
  if (not FoundEmptyComm) and (CommonTags.Comment <> '') then
  begin
    CommFrame := TID3FrameComment.Create(CommID);
    CommFrame.Tagger := Self;
    CommFrame.LanguageID := 'xxx';
    CommFrame.Description := '';
    CommFrame.AsString := CommonTags.Comment;
    Add(CommFrame);
  end;

  SetFrameValue(ID3V2_KNOWNFRAME[6, UseOldTag], CommonTags.Genre, TID3Frame);

end;

procedure TID3Tags.DecodeFrameToImage(Frame: TID3Frame; Image: TImageElement);
var
  wData: pbyte;
  wDatasize: Dword;
  Encoding: byte;
  i, strLen: DWord;
  picFmt: string;
begin
  if Frame.fSize < 4 then
    exit;
  image.FrameRef := Frame;
  wData     := pbyte(@Frame.Data[1]);
  wDatasize := Frame.fSize;
  Encoding  := wData^;
  Inc(wData);
  Dec(wDatasize);

  if (Version <= TAG_VERSION_2_2) and (Frame.ID = 'PIC') then
  begin
    if wDatasize < 3 then exit;
    SetString(picFmt, PAnsiChar(wData), 3);
    picFmt := UpperCase(picFmt);
    if picFmt = 'JPG' then
      image.MIMEType := 'image/jpeg'
    else if picFmt = 'PNG' then
      image.MIMEType := 'image/png'
    else
      image.MIMEType := picFmt;
    Inc(wData, 3);
    Dec(wDatasize, 3);
  end
  else
  begin
    strLen := 0;
    while (strLen < wDatasize) and (wData[strLen] <> 0) do
      Inc(strLen);
    SetString(image.MIMEType, PAnsiChar(wData), strLen);
    if strLen < wDatasize then
      Inc(strLen);
    Inc(wData, strLen);
    Dec(wDatasize, strLen);
  end;

  if wDatasize < 1 then exit;
  Image.PictureType := wData^;
  Inc(wData, 1);
  Dec(wDatasize, 1);

  if (encoding = 0) or (encoding = 3) then  //ISO-8859-1 or UTF-8
  begin
    strLen := 0;
    while (strLen < wDatasize) and (wData[strLen] <> 0) do
      Inc(strLen);
    image.Description := ExtractString(encoding, wData, strLen);
    if strLen < wDatasize then
      Inc(strLen);
    Inc(wData, strLen);
    Dec(wDatasize, strLen);
  end
  else  // UTF-16
  begin
    i := 0;
    while (i + 1 < wDatasize) and not ((wData[i] = 0) and (wData[i + 1] = 0)) do
      Inc(i, 2);
    image.Description := ExtractString(encoding, wData, i);
    if i + 2 <= wDatasize then
      Inc(i, 2)
    else
      i := wDatasize;
    Inc(wData, i);
    Dec(wDatasize, i);
  end;

  if wDatasize > 0 then
  begin
    Image.Image.WriteBuffer(wData^, wDatasize);
    image.Image.Position := 0;
  end;
end;

function TID3Tags.WriteToStream(AStream: TStream): DWord;
var
  header: TID3Header;
  tmpSize: DWORD;
  i: integer;
  HeadSize: integer;
  tmpbuf:array of byte;
  //  CurrPos: int64;
begin
  //  CurrPos := AStream.Position;
  header.Marker  := ID3_HEADER_MARKER;
  Header.Version := Version;
  if Version >= TAG_VERSION_2_3 then
    HeadSize := 10
  else
    HeadSize := 6;
  header.Flags := 0;
  tmpSize := 0;

  for i := 0 to Count - 1 do
    if Frames[i].Size > 0 then
      tmpSize := tmpSize + Frames[i].Size + HeadSize;

  if fPadding > 0 then
    inc(tmpSize, fPadding);

  header.size := SyncSafe_Encode(TmpSize);
  Astream.Write(header, SizeOf(header));

  for i := 0 to Count - 1 do
    Frames[i].WriteToStream(AStream);
  Result := tmpSize;

  if Padding > 0 then
    begin
      SetLength(tmpbuf, fPadding);
      FillByte(tmpbuf[0], fPadding, $00);
      AStream.Write(tmpbuf[0], fPadding);
    end;
end;

function TID3Tags.ReadFromStream(AStream: TStream; ExtInfo: pointer = nil): boolean;
var
  header: TID3Header;
  Frame: TID3Frame;
  Image: TImageElement;
  Stop: boolean;
  HeaderInfo: RHeaderInfo;
  TagStream: TStream;
  UnsyncStream: TMemoryStream;
  RawBuf: array of byte;
  ExtSize: DWord;
  i, outLen: DWord;
  TagEnd: int64;
begin
  Result := False;
  FromV1 := False;
  AStream.Read(header, SizeOf(header));
  if header.Marker <> ID3_HEADER_MARKER then
  begin
    FromV1 := ImportFromID3V1(AStream);
    Result := FromV1;
    exit;
  end;

  Version := header.Version and $FF;
  fTotalSize := SyncSafe_Decode(header.size);
  fPadding := fTotalSize;
  fTagUnsync := False;
  Stop := False;
  UnsyncStream := nil;
  TagStream := AStream;

  try
    if (Version in [TAG_VERSION_2_2..TAG_VERSION_2_4]) and (fTotalSize > 0) then
    begin
      if (header.Flags and $80) <> 0 then
      begin
        fTagUnsync := True;
        SetLength(RawBuf, fTotalSize);
        AStream.Read(RawBuf[0], fTotalSize);
        UnsyncStream := TMemoryStream.Create;
        UnsyncStream.SetSize(fTotalSize);
        outLen := 0;
        i := 0;
        while i < fTotalSize do
        begin
          PByte(UnsyncStream.Memory)[outLen] := RawBuf[i];
          Inc(outLen);
          if (RawBuf[i] = $FF) and (i + 1 < fTotalSize) and (RawBuf[i + 1] = $00) then
            Inc(i, 2)
          else
            Inc(i);
        end;
        UnsyncStream.SetSize(outLen);
        UnsyncStream.Position := 0;
        TagStream := UnsyncStream;
        TagEnd := outLen;
      end
      else if not (AStream is TCustomMemoryStream) then
      begin
        outLen := fTotalSize;
        if Int64(outLen) > AStream.Size - AStream.Position then
          outLen := DWord(AStream.Size - AStream.Position);
        if outLen > 0 then
        begin
          SetLength(RawBuf, outLen);
          AStream.ReadBuffer(RawBuf[0], outLen);
          UnsyncStream := TMemoryStream(TReadOnlyMemoryStream.Create(@RawBuf[0], outLen));
          TagStream := UnsyncStream;
          TagEnd := outLen;
        end
        else
          TagEnd := 0;
      end
      else
        TagEnd := AStream.Position + fTotalSize;

      // Skip ID3v2.3 / ID3v2.4 Extended Header if present (Flags bit 6 = $40)
      if (Version >= TAG_VERSION_2_3) and ((header.Flags and $40) <> 0) and (TagStream.Position + 4 <= TagEnd) then
      begin
        TagStream.Read(ExtSize, SizeOf(ExtSize));
        if Version >= TAG_VERSION_2_4 then
        begin
          ExtSize := SyncSafe_Decode(ExtSize);
          if ExtSize > 4 then
            TagStream.Seek(ExtSize - 4, soFromCurrent);
        end
        else
        begin
          ExtSize := BEToN(ExtSize);
          TagStream.Seek(ExtSize, soFromCurrent);
        end;
      end;

      while (TagStream.Position < TagEnd) and not stop do
      begin
        if not ReadTagHeader(TagStream, HeaderInfo.ID, HeaderInfo.DataSize, HeaderInfo.Flags) then
        begin
          Stop := True;
          Continue;
        end;
        if (HeaderInfo.ID = 'COMM') or (HeaderInfo.ID = 'COM') then
          Frame := TID3FrameComment.Create
        else
          Frame := TID3Frame.Create;

        Frame.Tagger := self;
        if Frame.ReadFromStream(TagStream, @HeaderInfo) then
        begin
          Add(Frame);
          if (Frame.ID = 'APIC') or (Frame.ID = 'PIC') then
          begin
            image := TImageElement.Create;
            image.ID := Frame.ID;
            image.FrameRef := Frame;
            image.SetLazyLoader(@LoadLazyImage);
            AddImage(Image);
          end;
        end
        else
        begin
          FreeAndNil(Frame);
          Stop := True;
        end;
        if not stop then
          Dec(fPadding, HeaderInfo.DataSize);
      end;
    end;
  finally
    UnsyncStream.Free;
  end;

  Result := Count > 0;
  if Result then
    fTotalSize := fTotalSize + SizeOf(header);

end;


{ TID3Frame }

procedure TID3FrameComment.SetLanguageID(AValue: string);
begin
  if FLanguageID = AValue then Exit;
  if Length(AValue) < 3 then
    fLanguageID := 'xxx'
  else
    fLanguageID := Copy(AValue, 1, 3);
end;

function TID3FrameComment.GetAsString: string;
var
  EncodingByte: byte;
  I: integer;
  SeparatorIdx: integer;
  DescBytes, CommentBytes: rawbytestring;
  HasBOM: boolean;
begin
  Result := '';
  if (fSize < 4) or (Length(Data) < 4) then
    Exit;
  EncodingByte := byte(Data[1]);
  fLanguageID := copy(Data, 2, 3);

  SeparatorIdx := -1;
  if (EncodingByte = $01) or (EncodingByte = $02) then
  begin
    I := 5;
    while I + 1 <= size do
    begin
      if (Data[I] = #00) and (Data[I + 1] = #00) then
      begin
        SeparatorIdx := I;
        Break;
      end;
      Inc(I, 2);
    end;

    if SeparatorIdx <> -1 then
    begin
      DescBytes    := Copy(Data, 5, SeparatorIdx - 5);
      if SeparatorIdx + 2 <= size then
        CommentBytes := Copy(Data, SeparatorIdx + 2, size - SeparatorIdx - 1)
      else
        SetLength(CommentBytes, 0);
    end
    else
    begin
      if size >= 5 then
        DescBytes := Copy(Data, 5, size - 4)
      else
        SetLength(DescBytes, 0);
      SetLength(CommentBytes, 0);
    end;
  end
  else
  begin
    for I := 5 to size do
      if Data[I] = #00 then
      begin
        SeparatorIdx := I;
        Break;
      end;

    if SeparatorIdx <> -1 then
  begin
      DescBytes    := Copy(Data, 5, SeparatorIdx - 5);
      if SeparatorIdx + 1 <= size then
        CommentBytes := Copy(Data, SeparatorIdx + 1, size - SeparatorIdx)
      else
        SetLength(CommentBytes, 0);
  end
  else
  begin
      if size >= 5 then
        DescBytes := Copy(Data, 5, size - 4)
      else
        SetLength(DescBytes, 0);
      SetLength(CommentBytes, 0);
    end;
  end;

  if Length(DescBytes) > 0 then
    fDescription := ExtractString(EncodingByte, pbyte(@DescBytes[1]), Length(DescBytes))
  else
    fDescription := '';

  if Length(CommentBytes) > 0 then
    Result := ExtractString(EncodingByte, pbyte(@CommentBytes[1]), Length(CommentBytes))
  else
    Result := '';

  if (EncodingByte = $01) and (Length(Result) > 0) then
  begin
    HasBOM := (Result[1] = widechar($FEFF)) or (Result[1] = widechar($FFFE));
    if HasBOM then
      Delete(Result, 1, 1);
  end;
end;

procedure TID3FrameComment.SetAsString(const AValue: string);
var
  UTF8_Value: utf8string;
  UTF16_Value: unicodestring;
  UTF16_Description: unicodestring;
  LanguageOffset: integer;
  DescriptionLength, Offset: integer;
begin
  UTF8_Value     := (AValue);
  LanguageOffset := 3;

  fSize := Length(UTF8_Value);

  if fSize = 0 then
  begin
    SetLength(Data, 0);
    exit;
  end;

  if Length(fLanguageID) < 3 then
    fLanguageID := '   ';

  if TID3Tags(Tagger).Version >= TAG_VERSION_2_4 then
  begin
    DescriptionLength := Length(fDescription) + 1;
    fSize := 1 + LanguageOffset + DescriptionLength + Length(UTF8_Value);

    SetLength(Data, fSize);
    Data[1] := #03;  // UTF-8
    Data[2] := fLanguageID[1];
    Data[3] := fLanguageID[2];
    Data[4] := fLanguageID[3];
    if Length(fDescription) > 0 then
      Move(fDescription[1], Data[5], Length(fDescription));
    Data[5 + Length(fDescription)] := #00;
    if Length(UTF8_Value) > 0 then
      Move(UTF8_Value[1], Data[6 + Length(fDescription)], Length(UTF8_Value));
  end
  else
  begin
    UTF16_Value := UTF8ToUTF16(UTF8_Value);
    UTF16_Description := UTF8ToUTF16(fDescription);
    DescriptionLength := Length(UTF16_Description);
    fSize := Length(UTF16_Value) * sizeof(unicodechar) +
      7 + // 1 for encoding, 2 for description BOM, 2 for description teminator, 2 for value BOM
      LanguageOffset + DescriptionLength * sizeof(unicodechar);
    SetLength(Data, fSize);
    Data[1] := #01;  //UTF-16
    Data[2] := fLanguageID[1];
    Data[3] := fLanguageID[2];
    Data[4] := fLanguageID[3];
    Offset  := 4;

    Data[Offset + 1] := #$FF;
    Data[Offset + 2] := #$FE;
    Inc(offset, 2);

    if DescriptionLength > 0 then
      Move(UTF16_Description[1], Data[Offset + 1], DescriptionLength * SizeOf(unicodechar));
    Inc(offset, DescriptionLength * SizeOf(unicodechar));
    Data[Offset + 1] := #00;
    Data[Offset + 2] := #00;
    Inc(offset, 2);
    Data[Offset + 1] := #$FF;
    Data[Offset + 2] := #$FE;
    Inc(offset, 2);
    if Length(UTF16_Value) > 0 then
      Move(UTF16_Value[1], Data[Offset + 1], Length(UTF16_Value) * SizeOf(unicodechar));
  end;

end;

constructor TID3FrameComment.Create(AID: string);
begin
  inherited Create(AID);
  fDescription := '';
  fLanguageID  := '   ';
end;

{ TID3Frame }

function TID3Frame.GetAsString: string;
begin
  if (fSize = 0) or (Length(Data) = 0) or (Length(ID) = 0) then
    Exit('');
  case
    ID[1] of
    'T', 'W':
      Result := ExtractString(pbyte(@Data[1]), size);
    else
      Result := '<unknown>';
  end;
end;


procedure TID3Frame.SetAsString(const AValue: string);
var
  xValue: utf8string;
  wValue: unicodestring;
begin
  xValue := (AValue);

  fSize := Length(xValue);
  if fSize = 0 then
  begin
    SetLength(Data, 0);
    exit;
  end;

  if TID3Tags(Tagger).Version >= TAG_VERSION_2_4 then
  begin
    Inc(fSize, 1);
    SetLength(Data, fSize);
    Data[1] := #03;  // UTF-8
    if Length(xValue) > 0 then
      Move(xValue[1], Data[2], Length(xValue));
  end
  else
  begin
    wvalue := UTF8ToUTF16(xValue);
    fSize  := Length(wValue) * sizeof(unicodechar) + 3;
    SetLength(Data, fSize);
    Data[1] := #01;  //UTF-16
    Data[2] := #$FF;
    Data[3] := #$FE;

    if Length(wValue) > 0 then
      Move(pbyte(wValue)^, pbyte(@Data[4])^, Length(wValue) * SizeOf(unicodechar));
  end;

end;

function TID3Frame.IsValid: boolean;
var
  C: char;
begin
  Result := False;
  if length(Id) < 3 then
    exit;   // Corruption protection

  for C in ID do
    if not (C in ['A'..'Z', '0'..'9']) then
      Exit;   // Corruption protection

  Result := True;
end;

function TID3Frame.GetSize: DWord;
begin
  Result := fSize;
end;

destructor TID3Frame.Destroy;
begin
  self.Tagger := nil;
  SetLength(Data, 0);
  inherited Destroy;
end;


function TID3Frame.WriteToStream(AStream: TStream): DWord;
var
  Header: TID3FrameHeader;
  HeaderOld: TID3FrameHeaderOld;
  DataSize: DWord;
  headsize: DWord;
begin
  Result := 0;

  if fSize = 0 then
    exit;

  if TID3Tags(Tagger).Version >= TAG_VERSION_2_3 then
  begin
    Header.ID := ID;
    if TID3Tags(Tagger).Version >= TAG_VERSION_2_4 then
      header.Size := SyncSafe_Encode(fSize)
    else
      Header.Size := NtoBE(fSize);
    Header.Flags := NtoBE(Word(fFlags));
    headsize := 10;
    AStream.Write(Header, headsize);
  end
  else
  begin
    HeaderOld.ID := ID;
    DataSize     := fSize;
    HeaderOld.Size[0] := DataSize and $ff0000 shr 16;
    HeaderOld.Size[1] := DataSize and $00ff00 shr 8;
    HeaderOld.Size[2] := DataSize and $0000ff;
    headsize     := 6;
    AStream.Write(HeaderOld, headsize);
  end;
  AStream.Write(Data[1], fSize);
  Result := fSize + headsize;
end;

function TID3Frame.ReadFromStream(AStream: TStream; ExtInfo: pointer = nil): boolean;
const
  MAX_DECOMP_SIZE = 64 * 1024 * 1024;
var
  HeaderInfo: RHeaderInfo;
  RawData, UnsyncBuf: array of byte;
  ActualRead, BytesRead: LongInt;
  TagVer: word;
  TagUnsync, HasGroupID, IsCompressed, IsEncrypted, IsFrameUnsync, HasDataLen: boolean;
  FrameFlags: Word;
  Offset, PayloadLen, ExpectedSize, i, OutIdx: DWord;
  InStream: TReadOnlyMemoryStream;
  DecompStream: TDecompressionStream;
  OutStream: TMemoryStream;
  Chunk: array[0..16383] of byte;
begin
  Result := False;
  HeaderInfo := RHeaderInfo(ExtInfo^);
  if HeaderInfo.DataSize <= 0 then
    Exit;

  SetLength(RawData, HeaderInfo.DataSize);
  ActualRead := AStream.Read(RawData[0], HeaderInfo.DataSize);
  if ActualRead <= 0 then
    Exit;
  if ActualRead < HeaderInfo.DataSize then
    SetLength(RawData, ActualRead);

  ID := HeaderInfo.ID;
  fFlags := 0;
  FrameFlags := Word(HeaderInfo.Flags);

  TagVer := TAG_VERSION_2_3;
  TagUnsync := False;
  if Assigned(Tagger) and (Tagger is TID3Tags) then
  begin
    TagVer := TID3Tags(Tagger).Version;
    TagUnsync := TID3Tags(Tagger).fTagUnsync;
  end;

  IsCompressed := False;
  IsEncrypted := False;
  IsFrameUnsync := False;
  HasGroupID := False;
  HasDataLen := False;
  ExpectedSize := 0;

  if TagVer = TAG_VERSION_2_3 then
  begin
    IsCompressed := (FrameFlags and $0080) <> 0;
    IsEncrypted := (FrameFlags and $0040) <> 0;
    HasGroupID := (FrameFlags and $0020) <> 0;
  end
  else if TagVer >= TAG_VERSION_2_4 then
  begin
    HasGroupID := (FrameFlags and $0040) <> 0;
    IsCompressed := (FrameFlags and $0008) <> 0;
    IsEncrypted := (FrameFlags and $0004) <> 0;
    IsFrameUnsync := (FrameFlags and $0002) <> 0;
    HasDataLen := (FrameFlags and $0001) <> 0;
  end;

  if IsFrameUnsync and (not TagUnsync) then
  begin
    SetLength(UnsyncBuf, Length(RawData));
    OutIdx := 0;
    i := 0;
    while i < DWord(Length(RawData)) do
    begin
      UnsyncBuf[OutIdx] := RawData[i];
      Inc(OutIdx);
      if (RawData[i] = $FF) and (i + 1 < DWord(Length(RawData))) and (RawData[i + 1] = $00) then
        Inc(i, 2)
      else
        Inc(i);
    end;
    SetLength(UnsyncBuf, OutIdx);
    RawData := UnsyncBuf;
  end;

  Offset := 0;
  PayloadLen := DWord(Length(RawData));

  if TagVer = TAG_VERSION_2_3 then
  begin
    if IsCompressed then
    begin
      if Offset + 4 > PayloadLen then
        Exit;
      ExpectedSize := (DWord(RawData[Offset]) shl 24) or
                      (DWord(RawData[Offset + 1]) shl 16) or
                      (DWord(RawData[Offset + 2]) shl 8) or
                      DWord(RawData[Offset + 3]);
      Inc(Offset, 4);
    end;
    if IsEncrypted then
    begin
      if Offset + 1 > PayloadLen then
        Exit;
      Inc(Offset, 1);
    end;
    if HasGroupID then
    begin
      if Offset + 1 > PayloadLen then
        Exit;
      Inc(Offset, 1);
    end;
  end
  else if TagVer >= TAG_VERSION_2_4 then
  begin
    if HasGroupID then
    begin
      if Offset + 1 > PayloadLen then
        Exit;
      Inc(Offset, 1);
    end;
    if IsEncrypted then
    begin
      if Offset + 1 > PayloadLen then
        Exit;
      Inc(Offset, 1);
    end;
    if HasDataLen then
    begin
      if Offset + 4 > PayloadLen then
        Exit;
      ExpectedSize := ((DWord(RawData[Offset]) and $7F) shl 21) or
                      ((DWord(RawData[Offset + 1]) and $7F) shl 14) or
                      ((DWord(RawData[Offset + 2]) and $7F) shl 7) or
                      (DWord(RawData[Offset + 3]) and $7F);
      Inc(Offset, 4);
    end;
  end;

  if IsCompressed and (not IsEncrypted) and (Offset < PayloadLen) then
  begin
    InStream := TReadOnlyMemoryStream.Create(@RawData[Offset], PayloadLen - Offset);
    OutStream := TMemoryStream.Create;
    DecompStream := nil;
    try
      if (ExpectedSize > 0) and (ExpectedSize <= MAX_DECOMP_SIZE) then
        OutStream.SetSize(ExpectedSize);
      OutStream.Position := 0;
      try
        DecompStream := TDecompressionStream.Create(InStream, False);
        repeat
          BytesRead := DecompStream.Read(Chunk[0], SizeOf(Chunk));
          if BytesRead > 0 then
          begin
            if OutStream.Position + BytesRead > MAX_DECOMP_SIZE then
              Break;
            OutStream.WriteBuffer(Chunk[0], BytesRead);
          end;
        until BytesRead = 0;
        fSize := DWord(OutStream.Position);
        SetLength(Data, fSize + 1);
        if fSize > 0 then
          Move(PByte(OutStream.Memory)^, Data[1], fSize);
        Data[fSize + 1] := #0;
      except
        fSize := 0;
        SetLength(Data, 0);
      end;
    finally
      DecompStream.Free;
      OutStream.Free;
      InStream.Free;
    end;
    Result := True;
    Exit;
  end;

  if PayloadLen > Offset then
  begin
    fSize := PayloadLen - Offset;
    SetLength(Data, fSize + 1);
    Move(RawData[Offset], Data[1], fSize);
    Data[fSize + 1] := #0;
  end
  else
  begin
    fSize := 0;
    SetLength(Data, 0);
  end;
  Result := True;
end;

end.
