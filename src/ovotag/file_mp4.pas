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
unit file_Mp4;

interface

uses
  Classes,  SysUtils, AudioTag, baseTag, tag_Mp4, tag_id3v2, CommonFunctions;

const
  Mp4FileMask: string = '*.aac;*.m4a;';

type
  AtomName = packed array[1..4] of ansichar;

  StreamKind = (skMp4, skADTS, skADIF, skRaw);

  RAtomHeader = packed record
    Size: dword;
    Name: AtomName;
  end;

const
  EmptyAtom: AtomName = (#0, #0, #0, #0);
  ATOM_FREE: AtomName = 'free';
  ATOM_META: AtomName = 'meta';
  ATOM_UDTA: AtomName = 'udta';
  ATOM_MOOV: AtomName = 'moov';

type

  TADTSHeader = bitpacked record
    b: array [1..7] of byte;
  end;

type
  { TMp4Atom }

  TMp4Atom = class;

  { TMP4AtomList }

  TMP4AtomList = class(TFPList)
  private
  public
    function Find(Name0: AtomName; Name1: AtomName; Name2: AtomName; Name3: AtomName): TMp4Atom;
    constructor Create(Stream: TStream); overload;
    constructor Create(Stream: TStream; ForTagReading: boolean); overload;
    constructor Create; overload;

    destructor Destroy; override;
  end;

  TMp4Atom = class
  public
    Offset: int64;
    AtomLength: int64;
    children: TMP4AtomList;
    Name: string;
    function Find(Name0: AtomName; Name1: AtomName; Name2: AtomName; Name3: AtomName): TMp4Atom;
    function FindAll(AName: AtomName; Recursive: boolean = False): TMp4AtomList;
    constructor Create(Stream: TStream); overload;
    constructor Create(Stream: TStream; ForTagReading: boolean); overload;
    destructor Destroy; override;
  end;

  { TMp4Reader }

  TMp4Reader = class(TTagReader)
  private
    fKind: StreamKind;
    fTagsID3: TID3Tags;
    fTags: TMp4Tags;
    FSampleRate: integer;
    FSamples: int64;
    fDuration: int64;
    fMediaProperty: TMediaProperty;
    function DetectKind(AStream: TStream; Out HaveID3: boolean; out Offset:integer): StreamKind;
    //function FindAtom(Stream: TBaseStreamReader; AtomName: string; var Atom: RAtomHeader): boolean;
  protected
    function GetDuration: int64; override;
    function GetTags: TTags; override;
    Function DumpInfo: TMediaProperty; override;
  public
    function isUpdateable: boolean; override;
    function LoadFromFile(AFileName: Tfilename): boolean; override;
    function SaveToFile(AFileName: Tfilename): boolean; override;
  end;


implementation

{ TMp4Atom }
const
  AACFreq: array [0..15] of integer = (96000, 88200, 64000, 48000, 44100, 32000, 24000, 22050, 16000, 12000, 11025, 8000, 7350, 1, 1, 1);

function IsMp4Container(const AName: AtomName; ForTagReading: boolean): boolean; inline;
begin
  Result := (AName = 'moov') or (AName = 'udta') or (AName = 'mdia') or
            (AName = 'meta') or (AName = 'ilst') or (AName = 'trak');
  if (not Result) and (not ForTagReading) then
    Result := (AName = 'stbl') or (AName = 'minf') or (AName = 'moof') or
              (AName = 'traf') or (AName = 'stsd');
end;

{ TMP4AtomList }

constructor TMP4AtomList.Create(Stream: TStream);
begin
  Create(Stream, False);
end;

constructor TMP4AtomList.Create(Stream: TStream; ForTagReading: boolean);
var
  end_: int64;
  Atom: TMp4Atom;
begin
  inherited Create;
  end_ := Stream.Size;
  Stream.Seek(0, soFromBeginning);
  while Stream.Position + 8 <= end_ do
    begin
      Atom := TMp4Atom.Create(Stream, ForTagReading);
      Add(Atom);
      if (Atom.AtomLength = 0) or (ForTagReading and (Atom.Name = 'moov')) then
        Break;
    end;
end;

destructor TMP4AtomList.Destroy;
var
  i: integer;
begin
  for i := 0 to Count - 1 do
    TMp4Atom(Items[i]).Free;
  Clear;
  inherited Destroy;
end;

function TMP4AtomList.Find(Name0: AtomName; Name1: AtomName; Name2: AtomName; Name3: AtomName): TMp4Atom;
var
  i: integer;
begin
  for i := 0 to Count - 1 do
    if (TMp4Atom(Items[i]).Name = name0) then
      begin
        Result := TMp4Atom(Items[i]).find(Name1, name2, name3, EmptyAtom);
        exit;
      end;

  Result := nil;
end;

function TMp4Atom.Find(Name0: AtomName; Name1: AtomName; Name2: AtomName; Name3: AtomName): TMp4Atom;
var
  i: integer;
begin
  if name0 = EmptyAtom then
    begin
      Result := self;
      exit;
    end;
  for i := 0 to children.Count - 1 do
    if TMp4Atom(children[i]).Name = name0 then
      begin
        Result := TMp4Atom(children[i]).find(Name1, name2, name3, EmptyAtom);
        exit;
      end;

  Result := nil;
end;

function TMp4Atom.FindAll(AName: AtomName; Recursive: boolean): TMp4AtomList;
var
  i, j: integer;
  tmpList: TMp4AtomList;
begin
  Result := TMP4AtomList.Create;
  for  i := 0 to children.Count - 1 do
    begin
      if (TMp4Atom(children[i]).Name = Aname) then
        Result.add(children[i]);

      if (recursive) then
        begin
          TmpList := TMp4Atom(children[i]).findall(Aname, recursive);
          for j := 0 to tmpList.Count - 1 do
            Result.Add(tmpList[j]);
          tmpList.Free;
        end;
    end;
end;


constructor TMp4Atom.Create(Stream: TStream);
begin
  Create(Stream, False);
end;

constructor TMp4Atom.Create(Stream: TStream; ForTagReading: boolean);
var
  Header: RAtomHeader;
  Transferred: integer;
  Child: TMp4Atom;
  longLength: int64;
begin
  offset := Stream.Position;
  Transferred := Stream.Read(Header, SizeOf(Header));
  if Transferred < 8 then
    begin
      AtomLength := 0;
      Stream.Seek(0, soFromEnd);
      exit;
    end;

  AtomLength := BEtoN(Header.Size);

  if (AtomLength = 1) then
    begin
      longLength := beton(Stream.ReadQWord);
      if (longLength >= 8) and (longLength <= $FFFFFFFF) then
        // The atom has a 64-bit AtomLength, but it's actually a 32-bit value
        AtomLength := longLength
      else
        begin
          //debug("MP4: 64-bit atoms are not supported");
          AtomLength := 0;
          Stream.seek(0, soFromEnd);
          exit;
        end;
    end;

  if (AtomLength < 8) then
    begin
      //    debug("MP4: Invalid atom size");
      AtomLength := 0;
      Stream.seek(0, soFromEnd);
      exit;
    end;

  Name := Header.Name;
  children := TMP4AtomList.Create;

  if IsMp4Container(Header.Name, ForTagReading) then
    begin
      if (Header.Name = 'meta') then
        stream.seek(4, soFromCurrent)
      else if (Header.Name = 'stsd') then
        stream.seek(8, soFromCurrent);

      while (Stream.Position < offset + AtomLength) and (Stream.Position < Stream.Size) do
        begin
          child := TMP4Atom.Create(Stream, ForTagReading);
          children.Add(child);
          if (child.AtomLength = 0) then
            Break;
        end;
      stream.seek(offset + AtomLength, soFromBeginning);
      exit;
    end;

  stream.seek(offset + AtomLength, soFromBeginning);
end;

constructor TMp4AtomList.Create;
begin
  Clear;
end;

destructor TMp4Atom.Destroy;
var
  i: integer;
begin
  for i := 0 to children.Count - 1 do
    TMp4Atom(children[i]).Free;

  children.Clear;

  children.Free;

end;


{ TMp4Reader }

function TMp4Reader.GetDuration: int64;
begin
  Result := fDuration;
end;

function TMp4Reader.GetTags: TTags;
begin
  if Assigned(fTagsID3) then
    Result := fTagsID3
  else
    Result := fTags;
end;

function TMp4Reader.DumpInfo: TMediaProperty;
begin
  Result := fMediaProperty;
end;

function TMp4Reader.isUpdateable: boolean;
begin
  Result := (fKind = skMp4) and Assigned(fTags);
end;

function TMp4Reader.DetectKind(AStream: TStream; out HaveID3: boolean; out
  Offset: integer): StreamKind;
var
  ID1, ID2: AtomName;
  IDB: array [0..3] of byte absolute ID1;
  Resync : array [0..14] of byte;
  vsize: dword;
  b: byte;
  i: Integer;
begin
  AStream.Seek(0, soFromBeginning);
  AStream.Read(ID1, SizeOf(AtomName));
  AStream.Read(ID2, SizeOf(AtomName));

  if ID2 = 'ftyp' then  // there are MP4 atoms
    begin
      Result := skMp4;
      exit;
    end;

  HaveID3 := (ID1[1] = 'I') and (ID1[2] = 'D') and (ID1[3] = '3');
  if HaveID3 then  // ID3V2 tags present, skip it
    begin
      HaveID3 := True;
      AStream.Seek(6, soFromBeginning);
      AStream.Read(vsize, SizeOf(DWORD));
      vsize := SyncSafe_Decode(VSize);
      AStream.Seek(VSize + 10, soFromBeginning);
    end
  else
    AStream.seek(0, soFromBeginning);

  AStream.Read(Resync, SizeOf(Resync));

  // I've found  AAC files with some garbage byte between ID3 and first audio frame
  // Parse some bytes to find first frame...
  i:= 0;
  Offset := 0;
  while i < 10 do
    begin
      if  (Resync[i] = $ff) and  ((Resync[i+1] and $f0) = $f0) then
        begin
          Result := skADTS;
          Offset := i;
          exit;
        end;
      move(Resync[i], ID1,4);
      if (ID1 = 'adif') or (ID1 = 'ADIF') then  // quite obvious..
        begin
          Result := skADIF;
          Offset := i;
          exit;
        end;
      inc(i);
    end;

  Result := skRaw;

end;

function TMp4Reader.LoadFromFile(AFileName: Tfilename): boolean;
var
  fStream: TBaseStreamReader;
  HaveID3: boolean;
  Offset:integer;
  ADTSHeader: TADTSHeader;
  AtomList: TMP4AtomList;
  moov, trak, mdhd, ilst, CurrAtom: TMp4Atom;
  Data: array of byte;
  version: byte;
  unit_, length_, SSize: int64;
  FoundAtoms: boolean;
  i, StreamPos, FrameCount: integer;

  function SkipToNextFrame: boolean;
  begin
    Result := False;
    if (ADTSHeader.b[1] <> $ff) or ((ADTSHeader.b[2] and $f0) <> $f0) then
      Exit;
    length_ := ((ADTSHeader.b[4] and $03) shl 11) or ((ADTSHeader.b[5]) shl 3) or ((ADTSHeader.b[6]) shr 5);
    if length_ < SizeOf(ADTSHeader) then
      Exit;
    FrameCount := (ADTSHeader.b[7] and $03) + FrameCount + 1;
    StreamPos := StreamPos + length_;
    fStream.Seek(length_ - SizeOf(ADTSHeader), soFromCurrent);
    Result := True;
  end;

begin
  Result := inherited LoadFromFile(AFileName);
  fKind := skRaw;
  fTags := nil;
  fTagsID3 := nil;
  fDuration := 0;
  fStream := TBaseStreamReader.Create(fileName, fmOpenRead or fmShareDenyNone);
  try
    fKind := DetectKind(fStream, HaveID3, offset);
    case fKind of
      skMp4:
      begin
        AtomList := TMP4AtomList.Create(fStream, True);
        try
          Result := False;
          moov := AtomList.Find('moov', EmptyAtom, EmptyAtom, EmptyAtom);
          FoundAtoms := False;
          if Assigned(moov) then
            begin
              trak := moov.Find('trak', EmptyAtom, EmptyAtom, EmptyAtom);
              if Assigned(trak) then
                begin
                  mdhd := trak.find('mdia', 'mdhd', EmptyAtom, EmptyAtom);
                  if Assigned(mdhd) then
                    FoundAtoms := True;
                end;
            end;

          if FoundAtoms then
            begin
              SetLength(Data, mdhd.AtomLength);
              fStream.Seek(mdhd.Offset, soFromBeginning);
              fStream.Read(Data[0], mdhd.AtomLength);
              Version := Data[8];
              if (version = 1) and (mdhd.AtomLength >= 44) then
                begin
                  unit_ := BEtoN(pInt64(@Data[28])^);
                  length_ := BEtoN(pInt64(@Data[36])^);
                  if unit_ > 0 then
                    fDuration := Trunc((length_ / unit_) * 1000);
                  fMediaProperty.Sampling := unit_;
                end
              else if mdhd.AtomLength >= 28 then
                begin
                  unit_ := BEtoN(PDWord(@Data[20])^);
                  length_ := BEtoN(PDWord(@Data[24])^);
                  if unit_ > 0 then
                    fDuration := Trunc((length_ / unit_) * 1000);
                  fMediaProperty.Sampling := unit_;
                end;

              if fDuration > 0 then
                fMediaProperty.BitRate := Round((fStream.Size * 8) / fDuration);

              ilst := AtomList.find('moov', 'udta', 'meta', 'ilst');
              if Assigned(ilst) then
                begin
                  fTags := TMp4Tags.Create;
                  fTags.SourceFileName := FileName;
                  fTags.ReadFromStream(fStream, ilst);
                  Result := True;
                end;
            end;

          if not Assigned(fTags) and HaveID3 then  // the file do no contain MP4 tags, let's try ID3
            begin
              fTagsID3 := TID3Tags.Create;
              fStream.Seek(0, soFromBeginning);
              fTagsid3.ReadFromStream(fStream);
              if fTagsID3.Count = 0 then
                FreeAndNil(fTagsID3)
              else
                Result := True;
            end;

          if (not Assigned(fTags)) and (not Assigned(fTagsID3)) and Assigned(moov) then
            begin
              fTags := TMp4Tags.Create;
              Result := True;
            end;
        finally
          AtomList.Free;
          SetLength(Data, 0);
        end;
      end;
      skADTS, skADIF:
      begin
        if HaveID3 then
          begin
            fTagsID3 := TID3Tags.Create;
            fStream.Seek(0, soFromBeginning);
            fTagsid3.ReadFromStream(fStream);
            if fTagsID3.Count = 0 then
              FreeAndNil(fTagsID3)
            else
              Result := True;
          end;

        if assigned(fTagsID3) then
          StreamPos := fTagsID3.Size
        else
          StreamPos := 0;

        FrameCount := 0;
        fStream.Seek(StreamPos + offset, soFromBeginning);
        SSize := fStream.Size;
        if (fStream.Read(ADTSHeader, SizeOf(ADTSHeader)) = SizeOf(ADTSHeader)) and
           (ADTSHeader.b[1] = $ff) and ((ADTSHeader.b[2] and $f0) = $f0) then // found ADTS header
          begin
            unit_ := AACFreq[(ADTSHeader.b[3] and $3c) shr 2];
            fMediaProperty.Sampling := unit_;
            fMediaProperty.ChannelMode := DecodeChannelNumber(((ADTSHeader.b[3] and $01) shl 2) or ((ADTSHeader.b[4] and $c0) shr 6));
            if SkipToNextFrame then
              while (StreamPos <= SSize - SizeOf(ADTSHeader)) do // loop all ADTS frames to get accurate duration
                begin
                  if fStream.Read(ADTSHeader, SizeOf(ADTSHeader)) <> SizeOf(ADTSHeader) then
                    Break;
                  if not SkipToNextFrame then
                    Break;
                end;
            if unit_ > 0 then
              begin
                fDuration := trunc((FrameCount * 1024) / (unit_ / 1000));
                if fDuration > 0 then
                  fMediaProperty.BitRate := Round((SSize * 8) / fDuration);
              end;
          end;
      end;

      skRaw: ;//TBD

     end;

  finally
    fstream.Free;
  end;

end;

procedure CopyAtomRaw(Dest, Src: TStream; Atom: TMp4Atom);
var
  CopyLen: int64;
begin
  if (not Assigned(Atom)) or (Atom.AtomLength <= 0) or (Atom.Offset >= Src.Size) then
    Exit;
  CopyLen := Atom.AtomLength;
  if Atom.Offset + CopyLen > Src.Size then
    CopyLen := Src.Size - Atom.Offset;
  Src.Seek(Atom.Offset, soFromBeginning);
  Dest.CopyFrom(Src, CopyLen);
end;

procedure WriteFreeAtom(Dest: TStream; TotalSize: DWord);
var
  ZeroBuf: array of byte;
begin
  if TotalSize < 8 then
    Exit;
  Dest.WriteDWord(NtoBE(TotalSize));
  Dest.WriteBuffer(ATOM_FREE, 4);
  if TotalSize > 8 then
  begin
    SetLength(ZeroBuf, TotalSize - 8);
    FillByte(ZeroBuf[0], TotalSize - 8, 0);
    Dest.WriteBuffer(ZeroBuf[0], TotalSize - 8);
  end;
end;

procedure WriteDefaultMetaHdlr(Dest: TStream);
const
  DefaultHdlr: array[0..32] of byte = (
    $00, $00, $00, $21, // size = 33
    Ord('h'), Ord('d'), Ord('l'), Ord('r'),
    $00, $00, $00, $00, // version + flags
    $00, $00, $00, $00, // pre_defined
    Ord('m'), Ord('d'), Ord('i'), Ord('r'), // handler_type = 'mdir'
    Ord('a'), Ord('p'), Ord('p'), Ord('l'), // manufacturer = 'appl'
    $00, $00, $00, $00, // reserved
    $00, $00, $00, $00, // reserved
    $00                 // name (empty null-terminated string)
  );
begin
  Dest.WriteBuffer(DefaultHdlr[0], SizeOf(DefaultHdlr));
end;

function BuildNewMetaAtom(Src: TStream; MetaAtom: TMp4Atom; IlstMem: TStream): TMemoryStream;
var
  BodyMem: TMemoryStream;
  VerFlags: DWord;
  i: integer;
  Child: TMp4Atom;
  HasHdlr: boolean;
  FreeSpace, TotalSize: int64;
begin
  Result := TMemoryStream.Create;
  BodyMem := TMemoryStream.Create;
  try
    VerFlags := 0;
    HasHdlr := False;
    if Assigned(MetaAtom) then
    begin
      if MetaAtom.AtomLength >= 12 then
      begin
        Src.Seek(MetaAtom.Offset + 8, soFromBeginning);
        Src.ReadBuffer(VerFlags, 4);
      end;
      for i := 0 to MetaAtom.children.Count - 1 do
      begin
        Child := TMp4Atom(MetaAtom.children[i]);
        if Child.Name = 'hdlr' then
          HasHdlr := True;
      end;
      if not HasHdlr then
        WriteDefaultMetaHdlr(BodyMem);
      for i := 0 to MetaAtom.children.Count - 1 do
      begin
        Child := TMp4Atom(MetaAtom.children[i]);
        if (Child.Name <> 'ilst') and (Child.Name <> 'free') then
          CopyAtomRaw(BodyMem, Src, Child);
      end;
    end
    else
      WriteDefaultMetaHdlr(BodyMem);

    IlstMem.Position := 0;
    if IlstMem.Size > 0 then
      BodyMem.CopyFrom(IlstMem, IlstMem.Size);

    if Assigned(MetaAtom) then
    begin
      FreeSpace := MetaAtom.AtomLength - (12 + BodyMem.Size);
      if (FreeSpace >= 8) and (FreeSpace <= $FFFFFFFF) then
        WriteFreeAtom(BodyMem, DWord(FreeSpace));
    end;

    TotalSize := 12 + BodyMem.Size;
    Result.WriteDWord(NtoBE(DWord(TotalSize)));
    Result.WriteBuffer(ATOM_META, 4);
    Result.WriteBuffer(VerFlags, 4);
    if BodyMem.Size > 0 then
    begin
      BodyMem.Position := 0;
      Result.CopyFrom(BodyMem, BodyMem.Size);
    end;
    Result.Position := 0;
  finally
    BodyMem.Free;
  end;
end;

function BuildNewUdtaAtom(Src: TStream; UdtaAtom: TMp4Atom; NewMeta: TStream): TMemoryStream;
var
  BodyMem: TMemoryStream;
  i: integer;
  Child: TMp4Atom;
  ReplacedMeta: boolean;
  FreeSpace, TotalSize: int64;
begin
  Result := TMemoryStream.Create;
  BodyMem := TMemoryStream.Create;
  try
    ReplacedMeta := False;
    if Assigned(UdtaAtom) then
    begin
      for i := 0 to UdtaAtom.children.Count - 1 do
      begin
        Child := TMp4Atom(UdtaAtom.children[i]);
        if Child.Name = 'meta' then
        begin
          NewMeta.Position := 0;
          BodyMem.CopyFrom(NewMeta, NewMeta.Size);
          ReplacedMeta := True;
        end
        else if Child.Name <> 'free' then
          CopyAtomRaw(BodyMem, Src, Child);
      end;
    end;

    if not ReplacedMeta then
    begin
      NewMeta.Position := 0;
      BodyMem.CopyFrom(NewMeta, NewMeta.Size);
    end;

    if Assigned(UdtaAtom) then
    begin
      FreeSpace := UdtaAtom.AtomLength - (8 + BodyMem.Size);
      if (FreeSpace >= 8) and (FreeSpace <= $FFFFFFFF) then
        WriteFreeAtom(BodyMem, DWord(FreeSpace));
    end;

    TotalSize := 8 + BodyMem.Size;
    Result.WriteDWord(NtoBE(DWord(TotalSize)));
    Result.WriteBuffer(ATOM_UDTA, 4);
    if BodyMem.Size > 0 then
    begin
      BodyMem.Position := 0;
      Result.CopyFrom(BodyMem, BodyMem.Size);
    end;
    Result.Position := 0;
  finally
    BodyMem.Free;
  end;
end;

function BuildNewMoovAtom(Src: TStream; MoovAtom: TMp4Atom; NewUdta: TStream): TMemoryStream;
var
  BodyMem: TMemoryStream;
  i: integer;
  Child: TMp4Atom;
  ReplacedUdta: boolean;
  TotalSize: int64;
begin
  Result := TMemoryStream.Create;
  BodyMem := TMemoryStream.Create;
  try
    ReplacedUdta := False;
    for i := 0 to MoovAtom.children.Count - 1 do
    begin
      Child := TMp4Atom(MoovAtom.children[i]);
      if Child.Name = 'udta' then
      begin
        NewUdta.Position := 0;
        BodyMem.CopyFrom(NewUdta, NewUdta.Size);
        ReplacedUdta := True;
      end
      else
        CopyAtomRaw(BodyMem, Src, Child);
    end;

    if not ReplacedUdta then
    begin
      NewUdta.Position := 0;
      BodyMem.CopyFrom(NewUdta, NewUdta.Size);
    end;

    TotalSize := 8 + BodyMem.Size;
    Result.WriteDWord(NtoBE(DWord(TotalSize)));
    Result.WriteBuffer(ATOM_MOOV, 4);
    if BodyMem.Size > 0 then
    begin
      BodyMem.Position := 0;
      Result.CopyFrom(BodyMem, BodyMem.Size);
    end;
    Result.Position := 0;
  finally
    BodyMem.Free;
  end;
end;

procedure PatchChunkOffsetsInRange(Buf: PByte; StartPos, EndPos, OldMoovEnd, Delta: int64);
var
  Pos, AtomSize, HeaderSize, EntryCount, k: int64;
  Name: AtomName;
  Off32: DWord;
  Off64: QWord;
  NewVal32: DWord;
  NewVal64: QWord;
begin
  if Delta = 0 then
    Exit;
  Pos := StartPos;
  while Pos + 8 <= EndPos do
  begin
    AtomSize := BEtoN(PDWord(Buf + Pos)^);
    Move((Buf + Pos + 4)^, Name[1], 4);
    HeaderSize := 8;
    if AtomSize = 1 then
    begin
      if Pos + 16 > EndPos then
        Break;
      AtomSize := BEtoN(PQWord(Buf + Pos + 8)^);
      HeaderSize := 16;
    end;
    if (AtomSize < HeaderSize) or (Pos + AtomSize > EndPos) then
      Break;

    if Name = 'stco' then
    begin
      if AtomSize >= 16 then
      begin
        EntryCount := BEtoN(PDWord(Buf + Pos + 12)^);
        k := 0;
        while k < EntryCount do
        begin
          if Pos + 16 + (k + 1) * 4 > Pos + AtomSize then
            Break;
          Off32 := BEtoN(PDWord(Buf + Pos + 16 + k * 4)^);
          if int64(Off32) >= OldMoovEnd then
          begin
            NewVal32 := NtoBE(DWord(int64(Off32) + Delta));
            Move(NewVal32, (Buf + Pos + 16 + k * 4)^, 4);
          end;
          Inc(k);
        end;
      end;
    end
    else if Name = 'co64' then
    begin
      if AtomSize >= 16 then
      begin
        EntryCount := BEtoN(PDWord(Buf + Pos + 12)^);
        k := 0;
        while k < EntryCount do
        begin
          if Pos + 16 + (k + 1) * 8 > Pos + AtomSize then
            Break;
          Off64 := BEtoN(PQWord(Buf + Pos + 16 + k * 8)^);
          if int64(Off64) >= OldMoovEnd then
          begin
            NewVal64 := NtoBE(QWord(int64(Off64) + Delta));
            Move(NewVal64, (Buf + Pos + 16 + k * 8)^, 8);
          end;
          Inc(k);
        end;
      end;
    end
    else if (Name = 'moov') or (Name = 'trak') or (Name = 'mdia') or
            (Name = 'minf') or (Name = 'stbl') then
    begin
      PatchChunkOffsetsInRange(Buf, Pos + HeaderSize, Pos + AtomSize, OldMoovEnd, Delta);
    end;

    Pos := Pos + AtomSize;
  end;
end;

function TMp4Reader.SaveToFile(AFileName: Tfilename): boolean;
var
  SourceStream, DestStream: TBaseStreamReader;
  AtomList: TMP4AtomList;
  MoovAtom, UdtaAtom, MetaAtom: TMp4Atom;
  IlstMem, NewMetaMem, NewUdtaMem, NewMoovMem: TMemoryStream;
  OldMoovEnd, Delta, RemainingAfter: int64;
  SameFile: boolean;
  TargetWriteName, BackupFile: Tfilename;
begin
  Result := False;
  if (fKind <> skMp4) or (not Assigned(fTags)) then
    Exit;
  if not FileExists(FileName) then
    Exit;

  SameFile := ExpandFileName(AFileName) = ExpandFileName(FileName);
  if SameFile then
    TargetWriteName := ChangeFileExt(AFileName, '.~.' + ExtractFileExt(AFileName))
  else
    TargetWriteName := AFileName;

  SourceStream := nil;
  AtomList := nil;
  IlstMem := nil;
  NewMetaMem := nil;
  NewUdtaMem := nil;
  NewMoovMem := nil;
  DestStream := nil;
  try
    try
      SourceStream := TBaseStreamReader.Create(FileName, fmOpenRead or fmShareDenyNone);
      AtomList := TMP4AtomList.Create(SourceStream);
      MoovAtom := AtomList.Find('moov', EmptyAtom, EmptyAtom, EmptyAtom);
      if not Assigned(MoovAtom) then
        Exit;

      UdtaAtom := MoovAtom.Find('udta', EmptyAtom, EmptyAtom, EmptyAtom);
      if Assigned(UdtaAtom) then
        MetaAtom := UdtaAtom.Find('meta', EmptyAtom, EmptyAtom, EmptyAtom)
      else
        MetaAtom := nil;

      IlstMem := TMemoryStream.Create;
      fTags.WriteToStream(IlstMem);

      NewMetaMem := BuildNewMetaAtom(SourceStream, MetaAtom, IlstMem);
      NewUdtaMem := BuildNewUdtaAtom(SourceStream, UdtaAtom, NewMetaMem);
      NewMoovMem := BuildNewMoovAtom(SourceStream, MoovAtom, NewUdtaMem);

      OldMoovEnd := MoovAtom.Offset + MoovAtom.AtomLength;
      Delta := int64(NewMoovMem.Size) - MoovAtom.AtomLength;
      if Delta <> 0 then
        PatchChunkOffsetsInRange(PByte(NewMoovMem.Memory), 0, NewMoovMem.Size, OldMoovEnd, Delta);

      DestStream := TBaseStreamReader.Create(TargetWriteName, fmCreate or fmOpenReadWrite or fmShareDenyNone);
      SourceStream.Seek(0, soFromBeginning);
      if MoovAtom.Offset > 0 then
        DestStream.CopyFrom(SourceStream, MoovAtom.Offset);

      NewMoovMem.Position := 0;
      DestStream.CopyFrom(NewMoovMem, NewMoovMem.Size);

      SourceStream.Seek(OldMoovEnd, soFromBeginning);
      RemainingAfter := SourceStream.Size - OldMoovEnd;
      if RemainingAfter > 0 then
        DestStream.CopyFrom(SourceStream, RemainingAfter);

      Result := True;
    except
      Result := False;
    end;
  finally
    FreeAndNil(NewMoovMem);
    FreeAndNil(NewUdtaMem);
    FreeAndNil(NewMetaMem);
    FreeAndNil(IlstMem);
    FreeAndNil(AtomList);
    FreeAndNil(SourceStream);
    FreeAndNil(DestStream);
  end;

  if not Result then
  begin
    if SameFile and FileExists(TargetWriteName) then
      DeleteFile(TargetWriteName);
    Exit;
  end;

  if SameFile then
  begin
    BackupFile := AFileName + '.~bak';
    if FileExists(BackupFile) then
      DeleteFile(BackupFile);
    if not RenameFile(AFileName, BackupFile) then
    begin
      DeleteFile(TargetWriteName);
      Result := False;
      Exit;
    end;
    if RenameFile(TargetWriteName, AFileName) then
      DeleteFile(BackupFile)
    else
    begin
      RenameFile(BackupFile, AFileName);
      DeleteFile(TargetWriteName);
      Result := False;
    end;
  end;
end;

initialization

  RegisterTagReader(Mp4FileMask, TMP4Reader);
end.
