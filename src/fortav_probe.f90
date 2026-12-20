module fortav_probe
    !! What a video or sound file holds, read from its bytes: the container
    !! (ISO base media: MP4, MOV, M4V, M4A; RIFF: AVI, WAV; ASF: WMV, WMA;
    !! MPEG program streams; Ogg; Matroska and WebM; MP3; FLAC), and for ISO
    !! base media its tracks with their codecs, durations, picture sizes and
    !! sound rates, from the movie box alone, without the media data.
    use iso_fortran_env, only: int8, int64
    implicit none
    private

    type, public :: av_track_t
        !! A track: "video" or "sound", its codec's four-character code
        !! (avc1, hvc1, mp4v, mp4a, ...), its length in seconds, its picture
        !! size in pixels and its sound's rate and channels.
        character(len=8) :: kind = "", codec = ""
        real(8) :: seconds = 0.0d0
        integer :: width = 0, height = 0, rate = 0, channels = 0
    end type av_track_t

    type, public :: av_info_t
        !! A file: its container ("mp4", "avi", "wav", "wmv", "mpeg", "ogg",
        !! "mkv", "mp3", "flac", "" unknown), its length in seconds (0 when
        !! the container does not say) and its tracks.
        character(len=8) :: container = ""
        real(8) :: seconds = 0.0d0
        type(av_track_t), allocatable :: tracks(:)
    end type av_info_t

    public :: av_probe, av_has_video, av_has_sound

contains

    subroutine av_probe(b, info)
        !! The container of bytes b and, for ISO base media, its tracks.
        integer(int8), intent(in) :: b(:)
        type(av_info_t), intent(out) :: info
        allocate (info%tracks(0))
        if (size(b) < 12) return
        if (fourcc(b, 5_int64) == "ftyp" .or. fourcc(b, 5_int64) == "moov" .or. fourcc(b, 5_int64) == "mdat" .or. &
            fourcc(b, 5_int64) == "wide" .or. fourcc(b, 5_int64) == "free" .or. fourcc(b, 5_int64) == "skip") then
            info%container = "mp4"
            call boxes(b, 1_int64, int(size(b), int64), info)
        else if (fourcc(b, 1_int64) == "RIFF" .and. fourcc(b, 9_int64) == "AVI ") then
            info%container = "avi"
        else if (fourcc(b, 1_int64) == "RIFF" .and. fourcc(b, 9_int64) == "WAVE") then
            info%container = "wav"
        else if (all(b(1:4) == int([48, 38, -78, 117], int8))) then
            ! the ASF header object's GUID 75B22630-668E-11CF-A6D9-00AA0062CE6C
            info%container = "wmv"
        else if (all(b(1:4) == int([0, 0, 1, -70], int8)) .or. all(b(1:4) == int([0, 0, 1, -77], int8))) then
            info%container = "mpeg"
        else if (fourcc(b, 1_int64) == "OggS") then
            info%container = "ogg"
        else if (all(b(1:4) == int([26, 69, -33, -93], int8))) then
            info%container = "mkv"
        else if (all(b(1:3) == int([73, 68, 51], int8)) .or. (b(1) == -1_int8 .and. iand(int(b(2)), 224) == 224)) then
            info%container = "mp3"
        else if (fourcc(b, 1_int64) == "fLaC") then
            info%container = "flac"
        end if
    end subroutine av_probe

    logical function av_has_video(info)
        type(av_info_t), intent(in) :: info
        av_has_video = any(info%tracks(:)%kind == "video")
    end function av_has_video

    logical function av_has_sound(info)
        type(av_info_t), intent(in) :: info
        av_has_sound = any(info%tracks(:)%kind == "sound")
    end function av_has_sound

    recursive subroutine boxes(b, from, upto, info)
        !! The boxes from byte `from` up to byte `upto`: containers entered,
        !! the movie's and tracks' headers read.
        integer(int8), intent(in) :: b(:)
        integer(int64), intent(in) :: from, upto
        type(av_info_t), intent(inout) :: info
        integer(int64) :: at, size_, body
        character(len=4) :: kind
        type(av_track_t) :: t
        at = from
        do while (at + 7 <= upto)
            size_ = u32(b, at)
            kind = fourcc(b, at + 4)
            body = at + 8
            if (size_ == 1) then
                if (at + 15 > upto) return
                size_ = u64(b, at + 8)
                body = at + 16
            else if (size_ == 0) then
                size_ = upto - at + 1
            end if
            if (size_ < 8 .or. at + size_ - 1 > upto) return
            select case (kind)
            case ("moov", "mdia", "minf", "stbl")
                call boxes(b, body, at + size_ - 1, info)
            case ("trak")
                ! a track: its boxes into a new track
                info%tracks = [info%tracks, av_track_t()]
                call boxes(b, body, at + size_ - 1, info)
                t = info%tracks(size(info%tracks))
                if (len_trim(t%kind) == 0) info%tracks = info%tracks(:size(info%tracks) - 1)
            case ("mvhd")
                call header(body, info%seconds)
            case ("mdhd")
                if (size(info%tracks) > 0) call header(body, info%tracks(size(info%tracks))%seconds)
            case ("hdlr")
                if (size(info%tracks) > 0 .and. body + 11 <= upto) then
                    select case (fourcc(b, body + 8))
                    case ("vide"); info%tracks(size(info%tracks))%kind = "video"
                    case ("soun"); info%tracks(size(info%tracks))%kind = "sound"
                    end select
                end if
            case ("stsd")
                if (size(info%tracks) > 0) call sample_entry(body, info%tracks(size(info%tracks)))
            end select
            at = at + size_
        end do
    contains
        subroutine header(p, seconds)
            !! A movie or media header (mvhd, mdhd): its length in seconds.
            integer(int64), intent(in) :: p
            real(8), intent(out) :: seconds
            integer(int64) :: scale, length
            seconds = 0.0d0
            if (b(p) == 1_int8) then
                if (p + 31 > upto) return
                scale = u32(b, p + 20)
                length = u64(b, p + 24)
            else
                if (p + 19 > upto) return
                scale = u32(b, p + 12)
                length = u32(b, p + 16)
            end if
            if (scale > 0) seconds = real(length, 8) / real(scale, 8)
        end subroutine header

        subroutine sample_entry(p, tr)
            !! The first sample description: its codec, picture size (video)
            !! or channels and rate (sound).
            integer(int64), intent(in) :: p
            type(av_track_t), intent(inout) :: tr
            integer(int64) :: e
            ! version and flags, entry count, then the entry: size, format
            e = p + 8
            if (e + 15 > upto) return
            tr%codec = fourcc(b, e + 4)
            if (tr%kind == "video" .and. e + 35 <= upto) then
                tr%width = int(u16(b, e + 32))
                tr%height = int(u16(b, e + 34))
            else if (tr%kind == "sound" .and. e + 33 <= upto) then
                tr%channels = int(u16(b, e + 24))
                tr%rate = int(u32(b, e + 32) / 65536)
            end if
        end subroutine sample_entry
    end subroutine boxes

    function fourcc(b, at) result(s)
        integer(int8), intent(in) :: b(:)
        integer(int64), intent(in) :: at
        character(len=4) :: s
        integer :: k
        s = ""
        do k = 0, 3
            if (at + k <= size(b)) s(k + 1:k + 1) = achar(iand(int(b(at + k)), 255))
        end do
    end function fourcc

    integer(int64) function u16(b, at)
        integer(int8), intent(in) :: b(:)
        integer(int64), intent(in) :: at
        u16 = iand(int(b(at), int64), 255_int64) * 256 + iand(int(b(at + 1), int64), 255_int64)
    end function u16

    integer(int64) function u32(b, at)
        integer(int8), intent(in) :: b(:)
        integer(int64), intent(in) :: at
        integer :: k
        u32 = 0
        do k = 0, 3
            u32 = u32 * 256 + iand(int(b(at + k), int64), 255_int64)
        end do
    end function u32

    integer(int64) function u64(b, at)
        integer(int8), intent(in) :: b(:)
        integer(int64), intent(in) :: at
        u64 = u32(b, at) * 4294967296_int64 + u32(b, at + 4)
    end function u64
end module fortav_probe
