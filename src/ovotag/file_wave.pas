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
unit file_wave;

interface

uses
  Classes, SysUtils, AudioTag, baseTag, tag_Dummy, tag_Vorbis, tag_id3v2;

const
  WaveFileMask: string = '*.wav;';

type
  WAVHeader = packed record
    { RIFF file header }
    RIFFHeader: array [1..4] of char;   { Must be "RIFF" }
    FileSize: integer;                { Must be "RealFileSize - 8" }
    WAVEHeader: array [1..4] of char;   { Must be "WAVE" }
  end;

  ChunkHeader = packed record  { Format information }
    ChunkName: array [1..4] of char;
    ChunkSize: cardinal;               { Format size }
  end;

  FmtHeader = packed record
    FormatID: word;                   { Format type code }
    ChannelNumber: word;                   { Number of channels }
    SampleRate: integer;                { Sample rate (hz) }
    BytesPerSecond: integer;               { Bytes/second }
    BlockAlign: word;                   { Block alignment }
    BitsPerSample: word;                   { Bits/sample }
  end;

  { TWaveReader }

  TWaveReader = class(TTagReader)
  private
    fTags: TTags;
    fMediaProperty: TMediaProperty;
    fFileSize: int64;
    fmt: FmtHeader;
    DataPos: int64;
    SampleNumber: cardinal;
  protected
    function GetDuration: int64; override;
    function GetTags: TTags; override;
    function DumpInfo: TMediaProperty; override;
  public
    function LoadFromFile(AFileName: Tfilename): boolean; override;
    function SaveToFile(AFileName: Tfilename): boolean; override;
  end;

implementation

uses
  CommonFunctions;

{ TWaveReader }

function TWaveReader.GetDuration: int64;
begin
  Result := 0;
  if (SampleNumber = 0) and (fmt.BytesPerSecond > 0) then
    Result := trunc(((ffilesize - DataPos) / fmt.BytesPerSecond) * 1000)
  else if (SampleNumber > 0) and (fmt.SampleRate > 0) and
          (fmt.ChannelNumber > 0) and (fmt.BitsPerSample > 0) then
    Result := trunc((SampleNumber / (fmt.SampleRate * fmt.ChannelNumber * (fmt.BitsPerSample / 8))) * 1000)
  else if (SampleNumber > 0) and (fmt.BytesPerSecond > 0) then
    Result := trunc((SampleNumber / fmt.BytesPerSecond) * 1000);
end;

function TWaveReader.GetTags: TTags;
begin
  Result := fTags;
end;

function TWaveReader.DumpInfo: TMediaProperty;
begin
  Result := fMediaProperty;
end;

function HeaderIsValid(const WAVData: WAVHeader): boolean;
begin
  Result := True;
  { Header validation }
  if WAVData.RIFFHeader <> 'RIFF' then
    Result := False;
  if WAVData.WAVEHeader <> 'WAVE' then
    Result := False;
end;


function TWaveReader.LoadFromFile(AFileName: Tfilename): boolean;
var
  fStream: TBaseStreamReader;
  WaveH: WAVHeader;
  Chunk, SubChunk: ChunkHeader;
  ChunkStart, NextPos, ListEnd, SubStart, SubNext: int64;
  ToRead: cardinal;
  ListType: array [1..4] of ansichar;
  InfoTags: TVorbisTags;
  ID3Tags: TID3Tags;
  ID3Buf: array of byte;
  ID3Mem: TReadOnlyMemoryStream;
  InfoBuf: array of ansichar;
  InfoStr, MappedKey: string;
  InfoFrame: TVorbisFrame;
begin
  Result := inherited LoadFromFile(AFileName);
  fTags := nil;
  InfoTags := nil;
  Initialize(fmt);
  DataPos := 0;
  SampleNumber := 0;
  fStream := TBaseStreamReader.Create(fileName, fmOpenRead or fmShareDenyNone);
  try
    fFileSize := fStream.Size;
    if fStream.Read(WaveH, SizeOf(WaveH)) = SizeOf(WaveH) then
    begin
      if HeaderIsValid(WaveH) then
      begin
        while fStream.Position + SizeOf(Chunk) <= fFileSize do
        begin
          if fStream.Read(Chunk, SizeOf(Chunk)) <> SizeOf(Chunk) then
            Break;
          ChunkStart := fStream.Position;
          NextPos := ChunkStart + int64(Chunk.ChunkSize) + int64(Chunk.ChunkSize and 1);
          if NextPos > fFileSize then
            NextPos := fFileSize;

          if Chunk.ChunkName = 'fmt ' then
          begin
            ToRead := Chunk.ChunkSize;
            if ToRead > SizeOf(fmt) then
              ToRead := SizeOf(fmt);
            if ToRead > 0 then
              fStream.Read(fmt, ToRead);
          end
          else if Chunk.ChunkName = 'data' then
          begin
            DataPos := ChunkStart;
            SampleNumber := Chunk.ChunkSize;
          end
          else if ((Chunk.ChunkName = 'id3 ') or (Chunk.ChunkName = 'ID3 ')) and (Chunk.ChunkSize >= 10) then
          begin
            ToRead := Chunk.ChunkSize;
            if ChunkStart + Int64(ToRead) > fFileSize then
              ToRead := Cardinal(fFileSize - ChunkStart);
            if ToRead >= 10 then
            begin
              SetLength(ID3Buf, ToRead);
              fStream.ReadBuffer(ID3Buf[0], ToRead);
              ID3Mem := TReadOnlyMemoryStream.Create(@ID3Buf[0], ToRead);
              try
                ID3Tags := TID3Tags.Create;
                if ID3Tags.ReadFromStream(ID3Mem) then
                begin
                  FreeAndNil(fTags);
                  fTags := ID3Tags;
                end
                else
                  ID3Tags.Free;
              finally
                ID3Mem.Free;
                SetLength(ID3Buf, 0);
              end;
            end;
          end
          else if (Chunk.ChunkName = 'LIST') and (Chunk.ChunkSize >= 4) then
          begin
            ListEnd := ChunkStart + int64(Chunk.ChunkSize);
            if ListEnd > fFileSize then
              ListEnd := fFileSize;
            if (fStream.Read(ListType, 4) = 4) and (ListType = 'INFO') then
            begin
              if not Assigned(InfoTags) then
                InfoTags := TVorbisTags.Create;
              while fStream.Position + SizeOf(SubChunk) <= ListEnd do
              begin
                if fStream.Read(SubChunk, SizeOf(SubChunk)) <> SizeOf(SubChunk) then
                  Break;
                SubStart := fStream.Position;
                SubNext := SubStart + int64(SubChunk.ChunkSize) + int64(SubChunk.ChunkSize and 1);
                if SubNext > ListEnd then
                  SubNext := ListEnd;
                if (SubChunk.ChunkSize > 0) and (SubStart + SubChunk.ChunkSize <= ListEnd) then
                begin
                  SetLength(InfoBuf, SubChunk.ChunkSize);
                  fStream.ReadBuffer(InfoBuf[0], SubChunk.ChunkSize);
                  InfoStr := CleanFixedString(InfoBuf);
                  if InfoStr <> '' then
                  begin
                    MappedKey := '';
                    if SubChunk.ChunkName = 'INAM' then MappedKey := 'TITLE'
                    else if SubChunk.ChunkName = 'IART' then MappedKey := 'ARTIST'
                    else if SubChunk.ChunkName = 'IPRD' then MappedKey := 'ALBUM'
                    else if SubChunk.ChunkName = 'ICRD' then MappedKey := 'DATE'
                    else if SubChunk.ChunkName = 'ICMT' then MappedKey := 'COMMENT'
                    else if SubChunk.ChunkName = 'IGNR' then MappedKey := 'GENRE'
                    else if (SubChunk.ChunkName = 'ITRK') or (SubChunk.ChunkName = 'TRCK') then MappedKey := 'TRACKNUMBER';
                    if MappedKey <> '' then
                    begin
                      InfoFrame := TVorbisFrame.Create(MappedKey);
                      InfoFrame.Tagger := InfoTags;
                      InfoFrame.AsString := InfoStr;
                      InfoTags.Add(InfoFrame);
                    end;
                  end;
                end;
                fStream.Seek(SubNext, soFromBeginning);
              end;
            end;
          end;

          fStream.Seek(NextPos, soFromBeginning);
        end;

        fMediaProperty.ChannelMode := DecodeChannelNumber(fmt.ChannelNumber);
        fMediaProperty.BitRate := fmt.BytesPerSecond * 8 div 1000;
        fMediaProperty.Sampling := fmt.SampleRate;
        Result := True;
      end;
    end;
  finally
    if not Assigned(fTags) then
    begin
      if Assigned(InfoTags) and (InfoTags.Count > 0) then
        fTags := InfoTags
      else
      begin
        InfoTags.Free;
        fTags := TDummyTags.Create;
      end;
    end
    else
      InfoTags.Free;
    fStream.Free;
  end;

end;

function TWaveReader.SaveToFile(AFileName: Tfilename): boolean;
begin
  Result := False;
end;

initialization
  RegisterTagReader(WaveFileMask, TWaveReader);
end.

