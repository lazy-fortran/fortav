# fortav

<a href="https://fortran-lang.org/"><img src="https://raw.githubusercontent.com/fortran-lang/assets/cc6fafc67918ea2daef46b965dcec67ed19ef585/powered_by_fortran/wide/powered_by_Fortran_wide.svg" alt="Powered by Fortran" width="240"></a>

Video and sound files in Fortran, for the slide shows of
[fortoffice](https://github.com/lazy-fortran/fortoffice).

| Part | What it does | How |
|---|---|---|
| `av_probe` | tells MP4, MOV, M4V, M4A, AVI, WAV, WMV, MPEG, Ogg, Matroska, MP3 and FLAC files apart; for MP4 and MOV gives each track's codec, length, picture size and sound rate | pure Fortran |
| `wav_decode`, `wav_encode` | WAV sound: integer PCM of 8 to 32 bits and floats | pure Fortran |
| `av_frames_command`, `av_frames` | a stretch of a video as frames of RGBA pixels | the system's `ffmpeg`, run as its own program |
| `av_sound_command` | plays a file's sound | the system's `ffplay`, run as its own program |

```fortran
use fortav
type(av_info_t) :: info
call av_probe(bytes, info)          ! info%container, info%seconds, info%tracks(:)%codec
args = av_frames_command(av_tool("ffmpeg"), "clip.mp4", 0.0, 2.0, 15.0, 640, 360)
```

fortav starts no program itself: the caller runs the commands it gives, so a
program with a window can do so without blocking.

## Codecs and licences

The video and sound inside most presentations use H.264 and AAC. These
formats are covered by patent pools, so fortav does not decode them itself.
It hands them to the FFmpeg programs installed on the system, which carry
their own licences and run as separate processes. Without FFmpeg, fortav still
tells what a file holds and decodes WAV.

fortav is MIT licensed ([LICENSE](LICENSE)).
