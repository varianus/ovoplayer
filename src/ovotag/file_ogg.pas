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
unit file_ogg;

interface

uses
  Classes,   SysUtils, AudioTag, baseTag, tag_Vorbis;

const
  OGGFileMask: string = '*.ogg;';

type

  { TOGGReader }

  TOGGReader = class(TTagReader)
  private
    fTags: TVorbisTags;
    FChannelModeID: integer;
    FSampleRate: integer;
    fBitRate: integer;
    FSamples: int64;
    function FGetChannelMode: string;
    function GetSamples(const Source: TBaseStreamReader): int64;
  protected
    function GetDuration: int64; override;
    function GetTags: TTags; override;
    function DumpInfo: TMediaProperty; override;
  public
    function isUpdateable: boolean; override;
    function LoadFromFile(AFileName: Tfilename): boolean; override;
    function SaveToFile(AFileName: Tfilename): boolean; override;
  end;

implementation

uses LazFileUtils;

{ TOGGReader }
const
  OGG_IDENTIFIER: string = 'OggS';

const
//  BLOCK_TYPE_STREAMINFO = 0;
//  BLOCK_TYPE_PADDING = 1;
//  BLOCK_TYPE_APPLICATION = 2;
//  BLOCK_TYPE_SEEKTABLE = 3;
//  BLOCK_TYPE_VORBIS_COMMENT = 4;
//  BLOCK_TYPE_CUESHEET = 5;
//  BLOCK_TYPE_PICTURE = 6;
  VORBIS_PARAMETERS_ID = #1 + 'vorbis';
  VORBIS_TAG_ID = #3 + 'vorbis';

//  VORBIS_CM_MONO = 1;                                    { Code for mono mode }
//  VORBIS_CM_STEREO = 2;                                { Code for stereo mode }
//  VORBIS_CM_MULTICHANNEL = 6;                    { Code for Multichannel Mode }

  VORBIS_MODE: array [0..3] of string = ('Unknown', 'Mono', 'Stereo', 'Multichannel');


type

  TOggHeader = packed record
    Marker: array[1..4] of char;
    stream_structure_version: byte;
    header_type_flag: byte;
    absolute_granule_position: int64;
    stream_serial_number: cardinal;
    page_sequence_no: cardinal;
    page_checksum: cardinal;
    page_segments: byte;
  end;


  { Vorbis parameter header }
  VorbisHeader = packed record
    ID: array [1..7] of char;                          { Always #1 + "vorbis" }
    BitstreamVersion: array [1..4] of byte;        { Bitstream version number }
    ChannelMode: byte;                                   { Number of channels }
    SampleRate: integer;                                   { Sample rate (hz) }
    BitRateMaximal: integer;                           { Bit rate upper limit }
    BitRateNominal: integer;                               { Nominal bit rate }
    BitRateMinimal: integer;                           { Bit rate lower limit }
    BlockSize: byte;                   { Coded size for small and long blocks }
    StopFlag: byte;                                                { Always 1 }
  end;

  { Vorbis tag data }
  VorbisTag = packed record
    ID: array [1..7] of char;                          { Always #3 + "vorbis" }
    //    Fields: integer;                                   { Number of tag fields }
  end;

const
  { CRC table for checksum calculating }
  CRC_TABLE: array [0..$FF] of cardinal = (
    $00000000, $04C11DB7, $09823B6E, $0D4326D9, $130476DC, $17C56B6B,
    $1A864DB2, $1E475005, $2608EDB8, $22C9F00F, $2F8AD6D6, $2B4BCB61,
    $350C9B64, $31CD86D3, $3C8EA00A, $384FBDBD, $4C11DB70, $48D0C6C7,
    $4593E01E, $4152FDA9, $5F15ADAC, $5BD4B01B, $569796C2, $52568B75,
    $6A1936C8, $6ED82B7F, $639B0DA6, $675A1011, $791D4014, $7DDC5DA3,
    $709F7B7A, $745E66CD, $9823B6E0, $9CE2AB57, $91A18D8E, $95609039,
    $8B27C03C, $8FE6DD8B, $82A5FB52, $8664E6E5, $BE2B5B58, $BAEA46EF,
    $B7A96036, $B3687D81, $AD2F2D84, $A9EE3033, $A4AD16EA, $A06C0B5D,
    $D4326D90, $D0F37027, $DDB056FE, $D9714B49, $C7361B4C, $C3F706FB,
    $CEB42022, $CA753D95, $F23A8028, $F6FB9D9F, $FBB8BB46, $FF79A6F1,
    $E13EF6F4, $E5FFEB43, $E8BCCD9A, $EC7DD02D, $34867077, $30476DC0,
    $3D044B19, $39C556AE, $278206AB, $23431B1C, $2E003DC5, $2AC12072,
    $128E9DCF, $164F8078, $1B0CA6A1, $1FCDBB16, $018AEB13, $054BF6A4,
    $0808D07D, $0CC9CDCA, $7897AB07, $7C56B6B0, $71159069, $75D48DDE,
    $6B93DDDB, $6F52C06C, $6211E6B5, $66D0FB02, $5E9F46BF, $5A5E5B08,
    $571D7DD1, $53DC6066, $4D9B3063, $495A2DD4, $44190B0D, $40D816BA,
    $ACA5C697, $A864DB20, $A527FDF9, $A1E6E04E, $BFA1B04B, $BB60ADFC,
    $B6238B25, $B2E29692, $8AAD2B2F, $8E6C3698, $832F1041, $87EE0DF6,
    $99A95DF3, $9D684044, $902B669D, $94EA7B2A, $E0B41DE7, $E4750050,
    $E9362689, $EDF73B3E, $F3B06B3B, $F771768C, $FA325055, $FEF34DE2,
    $C6BCF05F, $C27DEDE8, $CF3ECB31, $CBFFD686, $D5B88683, $D1799B34,
    $DC3ABDED, $D8FBA05A, $690CE0EE, $6DCDFD59, $608EDB80, $644FC637,
    $7A089632, $7EC98B85, $738AAD5C, $774BB0EB, $4F040D56, $4BC510E1,
    $46863638, $42472B8F, $5C007B8A, $58C1663D, $558240E4, $51435D53,
    $251D3B9E, $21DC2629, $2C9F00F0, $285E1D47, $36194D42, $32D850F5,
    $3F9B762C, $3B5A6B9B, $0315D626, $07D4CB91, $0A97ED48, $0E56F0FF,
    $1011A0FA, $14D0BD4D, $19939B94, $1D528623, $F12F560E, $F5EE4BB9,
    $F8AD6D60, $FC6C70D7, $E22B20D2, $E6EA3D65, $EBA91BBC, $EF68060B,
    $D727BBB6, $D3E6A601, $DEA580D8, $DA649D6F, $C423CD6A, $C0E2D0DD,
    $CDA1F604, $C960EBB3, $BD3E8D7E, $B9FF90C9, $B4BCB610, $B07DABA7,
    $AE3AFBA2, $AAFBE615, $A7B8C0CC, $A379DD7B, $9B3660C6, $9FF77D71,
    $92B45BA8, $9675461F, $8832161A, $8CF30BAD, $81B02D74, $857130C3,
    $5D8A9099, $594B8D2E, $5408ABF7, $50C9B640, $4E8EE645, $4A4FFBF2,
    $470CDD2B, $43CDC09C, $7B827D21, $7F436096, $7200464F, $76C15BF8,
    $68860BFD, $6C47164A, $61043093, $65C52D24, $119B4BE9, $155A565E,
    $18197087, $1CD86D30, $029F3D35, $065E2082, $0B1D065B, $0FDC1BEC,
    $3793A651, $3352BBE6, $3E119D3F, $3AD08088, $2497D08D, $2056CD3A,
    $2D15EBE3, $29D4F654, $C5A92679, $C1683BCE, $CC2B1D17, $C8EA00A0,
    $D6AD50A5, $D26C4D12, $DF2F6BCB, $DBEE767C, $E3A1CBC1, $E760D676,
    $EA23F0AF, $EEE2ED18, $F0A5BD1D, $F464A0AA, $F9278673, $FDE69BC4,
    $89B8FD09, $8D79E0BE, $803AC667, $84FBDBD0, $9ABC8BD5, $9E7D9662,
    $933EB0BB, $97FFAD0C, $AFB010B1, $AB710D06, $A6322BDF, $A2F33668,
    $BCB4666D, $B8757BDA, $B5365D03, $B1F740B4);

procedure CalculateCRC(var CRC: cardinal; const Data; Size: cardinal);
var
  Buffer: ^byte;
  Index: cardinal;
begin
  { Calculate CRC through data }
  Buffer := Addr(Data);
  for Index := 1 to Size do
  begin
    CRC := (CRC shl 8) xor CRC_TABLE[((CRC shr 24) and $FF) xor Buffer^];
    Inc(Buffer);
  end;
end;

function TOGGReader.GetDuration: int64;
begin
  if  (FSampleRate > 0) and  (FSamples > 0)  then
  begin
    Result := trunc((FSamples / FSampleRate) * 1000);
  end
  else
  if (FBitRate > 0) and (FChannelModeID > 0) then
    Result := trunc(FileSizeUtf8(FileName) / FBitRate / FChannelModeID / 125 * 2000)
  else
    Result := 0;

end;

function TOGGReader.GetTags: TTags;
begin
  Result := fTags;
end;

function TOGGReader.DumpInfo: TMediaProperty;
begin
  Result := inherited DumpInfo;
  Result.Sampling := FSampleRate;
  Result.ChannelMode := FGetChannelMode;
  Result.BitRate := fBitRate;

end;

function TOGGReader.isUpdateable: boolean;
begin
  Result := Assigned(fTags);
end;

function TOGGReader.FGetChannelMode: string;
begin
  if FChannelModeID > 2 then
    Result := VORBIS_MODE[3]
  else
    Result := VORBIS_MODE[FChannelModeID];
end;

function ReadOggPage(Stream: TStream; out Header: TOggHeader;
  out Lacing: TBytes; out Payload: TBytes): boolean;
var
  i, PayloadLen: integer;
begin
  Result := False;
  if Stream.Read(Header, SizeOf(Header)) <> SizeOf(Header) then
    Exit;
  if string(Header.Marker) <> OGG_IDENTIFIER then
    Exit;
  SetLength(Lacing, Header.page_segments);
  if Header.page_segments > 0 then
    if Stream.Read(Lacing[0], Header.page_segments) <> Header.page_segments then
      Exit;
  PayloadLen := 0;
  for i := 0 to Header.page_segments - 1 do
    Inc(PayloadLen, Lacing[i]);
  SetLength(Payload, PayloadLen);
  if PayloadLen > 0 then
    if Stream.Read(Payload[0], PayloadLen) <> PayloadLen then
      Exit;
  Result := True;
end;

procedure WriteOggPageWithCRC(Stream: TStream; var Header: TOggHeader;
  const Lacing: array of byte; LacingCount: integer;
  Payload: PByte; PayloadSize: integer);
var
  PageMem: TMemoryStream;
  crc: cardinal;
begin
  Header.page_segments := LacingCount;
  Header.page_checksum := 0;
  PageMem := TMemoryStream.Create;
  try
    PageMem.WriteBuffer(Header, SizeOf(Header));
    if LacingCount > 0 then
      PageMem.WriteBuffer(Lacing[0], LacingCount);
    if PayloadSize > 0 then
      PageMem.WriteBuffer(Payload^, PayloadSize);
    crc := 0;
    CalculateCRC(crc, PageMem.Memory^, PageMem.Size);
    Header.page_checksum := crc;
    PageMem.Position := 0;
    PageMem.WriteBuffer(Header, SizeOf(Header));
    Stream.WriteBuffer(PageMem.Memory^, PageMem.Size);
  finally
    PageMem.Free;
  end;
end;

procedure PacketizeVorbisPackets(Stream: TStream;
  const Packets: array of TBytes; Serial: cardinal; StartSeqNo: cardinal;
  out NextSeqNo: cardinal);
var
  Lacing: array [0..254] of byte;
  LacingCount: integer;
  PayloadMem: TMemoryStream;
  PageContinuation: boolean;
  SeqNo: cardinal;
  pIdx, Offset, Remaining, SegSize: integer;
  PktFinished: boolean;

  procedure FlushPage(IsContinuedNext: boolean);
  var
    Hdr: TOggHeader;
  begin
    Hdr.Marker := 'OggS';
    Hdr.stream_structure_version := 0;
    if PageContinuation then
      Hdr.header_type_flag := $01
    else
      Hdr.header_type_flag := $00;
    if IsContinuedNext then
      Hdr.absolute_granule_position := -1
    else
      Hdr.absolute_granule_position := 0;
    Hdr.stream_serial_number := Serial;
    Hdr.page_sequence_no := SeqNo;
    Inc(SeqNo);
    Hdr.page_checksum := 0;
    Hdr.page_segments := LacingCount;
    WriteOggPageWithCRC(Stream, Hdr, Lacing, LacingCount, PayloadMem.Memory, PayloadMem.Size);
    LacingCount := 0;
    PayloadMem.Clear;
    PageContinuation := IsContinuedNext;
  end;

begin
  SeqNo := StartSeqNo;
  LacingCount := 0;
  PageContinuation := False;
  PayloadMem := TMemoryStream.Create;
  try
    for pIdx := 0 to High(Packets) do
    begin
      Offset := 0;
      if Length(Packets[pIdx]) = 0 then
      begin
        Lacing[LacingCount] := 0;
        Inc(LacingCount);
        if LacingCount = 255 then
          FlushPage(False);
        Continue;
      end;

      while Offset < Length(Packets[pIdx]) do
      begin
        Remaining := Length(Packets[pIdx]) - Offset;
        if Remaining >= 255 then
          SegSize := 255
        else
          SegSize := Remaining;

        Lacing[LacingCount] := SegSize;
        Inc(LacingCount);
        if SegSize > 0 then
        begin
          PayloadMem.WriteBuffer(Packets[pIdx][Offset], SegSize);
          Inc(Offset, SegSize);
        end;

        PktFinished := SegSize < 255;
        if LacingCount = 255 then
          FlushPage(not PktFinished);

        if PktFinished then
          Break;

        if (Offset = Length(Packets[pIdx])) and (SegSize = 255) then
        begin
          Lacing[LacingCount] := 0;
          Inc(LacingCount);
          if LacingCount = 255 then
            FlushPage(False);
          Break;
        end;
      end;
    end;

    if LacingCount > 0 then
      FlushPage(False);
  finally
    PayloadMem.Free;
  end;
  NextSeqNo := SeqNo;
end;

function ExtractVorbisHeaderPackets(Stream: TStream; out Page0Header: TOggHeader;
  out Page0Lacing, Page0Payload, CommentPacket, SetupPacket: TBytes;
  out AudioStartOffset: int64; NeedSetupPacket: boolean = True): boolean;
var
  PageHdr: TOggHeader;
  Lacing, Payload: TBytes;
  PktMem: TMemoryStream;
  TargetPackets, Collected, i, pOff, Seg: integer;
begin
  Result := False;
  Stream.Seek(0, soFromBeginning);
  if not ReadOggPage(Stream, Page0Header, Page0Lacing, Page0Payload) then
    Exit;

  AudioStartOffset := Stream.Position;
  SetLength(CommentPacket, 0);
  SetLength(SetupPacket, 0);
  if NeedSetupPacket then
    TargetPackets := 2
  else
    TargetPackets := 1;
  Collected := 0;
  PktMem := TMemoryStream.Create;
  try
    while (Collected < TargetPackets) and (Stream.Position < Stream.Size) do
    begin
      if not ReadOggPage(Stream, PageHdr, Lacing, Payload) then
        Break;
      pOff := 0;
      for i := 0 to Length(Lacing) - 1 do
      begin
        Seg := Lacing[i];
        if Seg > 0 then
        begin
          PktMem.WriteBuffer(Payload[pOff], Seg);
          Inc(pOff, Seg);
        end;
        if Seg < 255 then
        begin
          Inc(Collected);
          if Collected = 1 then
          begin
            SetLength(CommentPacket, PktMem.Size);
            if PktMem.Size > 0 then
              Move(PktMem.Memory^, CommentPacket[0], PktMem.Size);
            if TargetPackets = 1 then
              Break;
          end
          else if Collected = 2 then
          begin
            SetLength(SetupPacket, PktMem.Size);
            if PktMem.Size > 0 then
              Move(PktMem.Memory^, SetupPacket[0], PktMem.Size);
            Break;
          end;
          PktMem.Clear;
        end;
      end;
      AudioStartOffset := Stream.Position;
    end;
  finally
    PktMem.Free;
  end;

  Result := Collected >= 1;
end;

function TOGGReader.SaveToFile(AFileName: Tfilename): boolean;
var
  SourceStream: TBaseStreamReader;
  DestStream: TBaseStreamReader;
  CommentMem: TMemoryStream;
  Page0Header, AudioHdr: TOggHeader;
  Page0Lacing, Page0Payload, CommentPacket, SetupPacket: TBytes;
  AudioLacing, AudioPayload: TBytes;
  NewCommentPacket: TBytes;
  PacketsToWrite: array of TBytes;
  AudioStartOffset: int64;
  NextSeqNo: cardinal;
  FramingByte: byte;
  SameFile: boolean;
  TargetWriteName, BackupFile: Tfilename;
begin
  Result := False;
  if (not Assigned(fTags)) or (fileName = '') or (not FileExists(fileName)) then
    Exit;

  inherited SaveToFile(AFileName);
  SameFile := ExpandFileName(AFileName) = ExpandFileName(fileName);
  if SameFile then
    TargetWriteName := ChangeFileExt(AFileName, '.~.' + ExtractFileExt(AFileName))
  else
    TargetWriteName := AFileName;

  SourceStream := TBaseStreamReader.Create(fileName, fmOpenRead or fmShareDenyNone);
  DestStream := nil;
  try
    if not ExtractVorbisHeaderPackets(SourceStream, Page0Header, Page0Lacing, Page0Payload,
      CommentPacket, SetupPacket, AudioStartOffset) then
      Exit;

    DestStream := TBaseStreamReader.Create(TargetWriteName, fmCreate or fmOpenReadWrite or
      fmShareDenyNone);

    // Write Page 0 verbatim
    DestStream.WriteBuffer(Page0Header, SizeOf(Page0Header));
    if Length(Page0Lacing) > 0 then
      DestStream.WriteBuffer(Page0Lacing[0], Length(Page0Lacing));
    if Length(Page0Payload) > 0 then
      DestStream.WriteBuffer(Page0Payload[0], Length(Page0Payload));

    CommentMem := TMemoryStream.Create;
    try
      CommentMem.WriteBuffer(VORBIS_TAG_ID[1], Length(VORBIS_TAG_ID));
      fTags.WriteToStream(CommentMem);
      FramingByte := $01;
      CommentMem.WriteBuffer(FramingByte, 1);
      SetLength(NewCommentPacket, CommentMem.Size);
      Move(CommentMem.Memory^, NewCommentPacket[0], CommentMem.Size);
    finally
      CommentMem.Free;
    end;

    if Length(SetupPacket) > 0 then
    begin
      SetLength(PacketsToWrite, 2);
      PacketsToWrite[0] := NewCommentPacket;
      PacketsToWrite[1] := SetupPacket;
    end
    else
    begin
      SetLength(PacketsToWrite, 1);
      PacketsToWrite[0] := NewCommentPacket;
    end;

    PacketizeVorbisPackets(DestStream, PacketsToWrite, Page0Header.stream_serial_number, 1, NextSeqNo);

    SourceStream.Seek(AudioStartOffset, soFromBeginning);
    while SourceStream.Position < SourceStream.Size do
    begin
      if not ReadOggPage(SourceStream, AudioHdr, AudioLacing, AudioPayload) then
      begin
        if SourceStream.Size > SourceStream.Position then
          DestStream.CopyFrom(SourceStream, SourceStream.Size - SourceStream.Position);
        Break;
      end;
      if AudioHdr.stream_serial_number = Page0Header.stream_serial_number then
      begin
        AudioHdr.page_sequence_no := NextSeqNo;
        Inc(NextSeqNo);
        if Length(AudioPayload) > 0 then
          WriteOggPageWithCRC(DestStream, AudioHdr, AudioLacing, Length(AudioLacing),
            @AudioPayload[0], Length(AudioPayload))
        else
          WriteOggPageWithCRC(DestStream, AudioHdr, AudioLacing, Length(AudioLacing),
            nil, 0);
      end
      else
      begin
        DestStream.WriteBuffer(AudioHdr, SizeOf(AudioHdr));
        if Length(AudioLacing) > 0 then
          DestStream.WriteBuffer(AudioLacing[0], Length(AudioLacing));
        if Length(AudioPayload) > 0 then
          DestStream.WriteBuffer(AudioPayload[0], Length(AudioPayload));
      end;
    end;

    Result := True;
  finally
    SourceStream.Free;
    DestStream.Free;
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

function TOGGReader.GetSamples(const Source: TBaseStreamReader): int64;
const
  CHUNK_SIZE = 16384;
var
  ChunkEnd, DataIndex: int64;
  ToRead, BytesRead, Iterator, Attempt: integer;
  Data: array [0..CHUNK_SIZE - 1] of char;
  Header: TOggHeader;
begin
  { Get total number of samples }
  Result := 0;
  ChunkEnd := Source.Size;
  for Attempt := 1 to 5 do
  begin
    if ChunkEnd <= 0 then
      Break;
    if ChunkEnd > CHUNK_SIZE then
      DataIndex := ChunkEnd - CHUNK_SIZE
    else
      DataIndex := 0;
    ToRead := Integer(ChunkEnd - DataIndex);
    if ToRead < SizeOf(Header) then
      Break;
    Source.Seek(DataIndex, soFromBeginning);
    BytesRead := Source.Read(Data[0], ToRead);
    if BytesRead < SizeOf(Header) then
      Break;
    for Iterator := BytesRead - SizeOf(Header) downto 0 do
      if (Data[Iterator] = 'O') and (Data[Iterator + 1] = 'g') and
         (Data[Iterator + 2] = 'g') and (Data[Iterator + 3] = 'S') and
         (Data[Iterator + 4] = #0) then
      begin
        Move(Data[Iterator], Header, SizeOf(Header));
        if Header.absolute_granule_position >= 0 then
        begin
          Result := Header.absolute_granule_position;
          Exit;
        end;
      end;
    if DataIndex = 0 then
      Break;
    ChunkEnd := DataIndex + SizeOf(Header) - 1;
  end;
end;

function TOGGReader.LoadFromFile(AFileName: Tfilename): boolean;
var
  fStream: TBaseStreamReader;
  Page0Header: TOggHeader;
  Page0Lacing, Page0Payload, CommentPacket, SetupPacket: TBytes;
  BlockHeader: VorbisHeader;
  TagHeader: VorbisTag;
  AudioStartOffset: int64;
  CommentStream: TReadOnlyMemoryStream;
begin
  Result := inherited LoadFromFile(AFileName);
  fStream := TBaseStreamReader.Create(fileName, fmOpenRead or fmShareDenyNone);
  try
    if not ExtractVorbisHeaderPackets(fStream, Page0Header, Page0Lacing, Page0Payload,
      CommentPacket, SetupPacket, AudioStartOffset, False) then
      exit;

    if Length(Page0Payload) < SizeOf(BlockHeader) then
      exit;
    Move(Page0Payload[0], BlockHeader, SizeOf(BlockHeader));
    if BlockHeader.ID <> VORBIS_PARAMETERS_ID then
      exit;

    FChannelModeID := BlockHeader.ChannelMode;
    FSampleRate := BlockHeader.SampleRate;
    fBitRate := BlockHeader.BitRateNominal div 1000;

    if Length(CommentPacket) < SizeOf(TagHeader) then
      exit;
    Move(CommentPacket[0], TagHeader, SizeOf(TagHeader));
    if TagHeader.ID <> VORBIS_TAG_ID then
      exit;

    ftags := TVorbisTags.Create;
    if Length(CommentPacket) > SizeOf(TagHeader) then
    begin
      CommentStream := TReadOnlyMemoryStream.Create(@CommentPacket[SizeOf(TagHeader)],
        Length(CommentPacket) - SizeOf(TagHeader));
      try
        ftags.ReadFromStream(CommentStream);
      finally
        CommentStream.Free;
      end;
    end;

    FSamples := GetSamples(fStream);
    Result := Assigned(fTags) and (fTags.Count > 0);
  finally
    fstream.Free;
  end;
end;

initialization
  RegisterTagReader(OGGFileMask, TOGGReader);

end.
