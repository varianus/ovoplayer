{
This file is part of OvoPlayer
Copyright (C) 2011 Marco Caselli

OvoPlayer is free software; you can redistribute it and/or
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
{$I codegen.inc}
{$DEFINE EXTRA}
program ovoplayer;

{$I ovoplayer.inc}
{$I backend.inc}// needed here to add units to project

uses
  {$IFDEF UNIX}
  {$IFDEF UseCThreads}
  cthreads,
  {$ENDIF}
  clocale,
  {$ENDIF}

  Interfaces, // this includes the LCL widgetset
  {$IFDEF STACKTRACEDUMP}
  LCLExceptionStackTrace,
  LazLogger,
  {$ENDIF}
  Forms,
  {$IFDEF DARKSTYLE}
  uDarkStyleParams,
  uDarkStyleSchemes,
  uMetaDarkStyle,
  MetaDarkStyle,
  {$ENDIF}
  singleinstance,
  // general functions
  AppConsts,
  GeneralFunc,
  decoupler,
  FilesSupport,
  CommonFunctions,
  CustomSong,
  PlayList,
  PlayListManager,
  ExtendedInfo,
  MediaLibrary,
  Config,
  BaseTypes,
  coreinterfaces,
  GUIBackEnd,

  // Audio Engines
  audioengine,
  audioengine_dummy,
  AudioEngine_MPlayer,
  {$IFDEF GSTREAMER} gstreamer, audioengine_gstreamer, {$ENDIF}
  {$IFDEF VLC} PasLibVlcUnit, audioengine_vlc, {$ENDIF}
  {$IFDEF XINE} xine, audioengine_Xine,{$ENDIF}
  {$IFDEF BASS} lazdynamic_bass, audioengine_bass,{$ENDIF}
  {$IFDEF DSHOW} mediadshow, audioengine_dshow,{$ENDIF}
  {$IFDEF MEDIAFOUNDATION} mediafoundation, audioengine_mf,{$ENDIF}
  {$IF defined(OPENSOURCELIB) OR defined(UOS)}  uos_libsndfile, uos_mpg123, uos_portaudio,{$ENDIF}
  {$IFDEF OPENSOURCELIB}audioengine_OpenLib, OL_Classes, OL_RendererPortAudio, OL_DecoderDummy, OL_DecoderMPG123, OL_DecoderSndFile, OL_FilterVolume,{$ENDIF}
  {$IFDEF UOS} UOS, audioengine_UOS,{$ENDIF}
  {$IFDEF FFMPEG} ffmpeg, audioengine_FFMPEG,{$ENDIF}
  {$IFDEF LIBMPV} libmpv, audioengine_libmpv,{$ENDIF}
  {$IFDEF LIBZPLAY} libZPlay, audioengine_libzplay,{$ENDIF}
    // Platform related
  {$IFDEF MPRIS2} mpris2,{$ENDIF}
  {$IFDEF NOTIFYDBUS}notification,{$ENDIF}
  {$IFDEF TASKBAR_EXTENSION}taskbar_ext,{$ENDIF}
  //Other Features
  {$IFDEF NETWORK_SS}NetIntf,{$ENDIF}
  {$IFDEF NETWORK_WS}NetIntfWS,{$ENDIF}
  {$IFDEF CATCH_SIGNAL}catch_signal,{$ENDIF}
  {$IFDEF SCREEN_LOCK}screenlock,{$ENDIF}
  {$IFDEF MULTIMEDIA_KEYS} MultimediaKeys,{$ENDIF}
  // ovotag
  song,
  AudioTag,
  basetag,
  tag_vorbis,
  file_flac,
  file_ogg,
  id3v1genres,
  tag_id3v2,
  file_mp3,
  tag_wma,
  file_wma,
  file_monkey,
  tag_ape,
  tag_MP4,
  file_Mp4,
  tag_Dummy,
  file_Wave,
  file_Dummy,
  file_opus,

  // Application forms and related
  Udm,
  uMain,
  uAbout,
  ulicense,
  uConfig,
  uOSD,
  uMiniPlayer,
  uSongInfo,
  uCover,
  DefaultTranslator,
  LCLVersion,
  ucustomplaylist,
  ufrfield,
  playlistbuilder,
  netprotocol,
  ImagesSupport,
  netsupport,
  guiconfig,
  SimpleSingleInstance,
  equalizerband,
  uequalizer,
  equalizer,
  backendconfig,
  uscanresult,
  ovocomponents;

  {.$DEFINE MEMLEAKDUMP}

  {$R *.res}
begin
  {$IFDEF MEMLEAKDUMP}
  SetHeapTraceOutput('heaptrace.log');
  {$ENDIF}

  CheckRestarting(Application);

  Application.SingleInstanceClass   := DefaultSingleInstanceClass;
  Application.SingleInstanceEnabled := True;
  TSimpleSingleInstance(Application.SingleInstance).DefaultMessage := BuildCommand(CATEGORY_APP, COMMAND_ACTIVATE);
  Application.Initialize;

  Application.Scaled := True;
  {$IFDEF DARKSTYLE}
  PreferredAppMode   := pamDefault;
  uMetaDarkStyle.ApplyMetaDarkStyle(DefaultDark);
  {$ENDIF}

  {$IFDEF WINDOWS}
  Application.MainFormOnTaskBar := True;
  {$ENDIF WINDOWS}
  // needed to output exception to a file
  Application.Flags := Application.Flags + [appNoExceptionMessages];

  if Application.SingleInstance.StartResult <> siClient then
  begin
  Application.Title := 'OvoPlayer';
    Application.CreateForm(TDM, dm);
    Application.CreateForm(TfMainForm, fMainForm);
    {$IFDEF CATCH_SIGNAL}
    Init_SignalHandler;
    {$ENDIF}
    Application.Run;
  end
  else
    Application.Free;
end.
