program test_fortav
    !! A movie built here (an H.264 picture track of 320 by 240 pixels over
    !! 2.5 s and an AAC stereo sound track at 48 kHz) probed from its boxes;
    !! a WAV file encoded and decoded again; other containers by their
    !! signatures; and, where FFmpeg is installed, a real clip probed and
    !! cut into frames by the command fortav gives.
    use iso_fortran_env, only: int8, int32
    use fortav
    implicit none
    integer :: failures = 0
    call check_movie()
    call check_wav()
    call check_signatures()
    call check_ffmpeg()
    if (failures > 0) then
        print '(i0, a)', failures, " fortav checks failed"
        error stop 1
    end if
    print '(a)', "fortav: all checks passed"

contains

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (ok) return
        failures = failures + 1
        print '(a)', "FAIL: " // what
    end subroutine check

    function be(v, n) result(b)
        !! v as n big-endian bytes.
        integer, intent(in) :: v, n
        integer(int8) :: b(n)
        integer :: k, w
        do k = n, 1, -1
            w = iand(ishft(v, -8 * (n - k)), 255)
            b(k) = int(w - merge(256, 0, w > 127), int8)
        end do
    end function be

    function chars(s) result(b)
        character(*), intent(in) :: s
        integer(int8) :: b(len(s))
        integer :: k
        do k = 1, len(s)
            b(k) = int(iachar(s(k:k)), int8)
        end do
    end function chars

    function box(kind, body) result(b)
        character(*), intent(in) :: kind
        integer(int8), intent(in) :: body(:)
        integer(int8), allocatable :: b(:)
        b = [be(8 + size(body), 4), chars(kind), body]
    end function box

    function track(handler, entry, scale, length) result(b)
        character(*), intent(in) :: handler
        integer(int8), intent(in) :: entry(:)
        integer, intent(in) :: scale, length
        integer(int8), allocatable :: b(:)
        integer(int8) :: z(100)
        z = 0
        b = box("trak", [box("tkhd", z(1:84)), box("mdia", [ &
            box("mdhd", [z(1:12), be(scale, 4), be(length, 4), z(1:4)]), &
            box("hdlr", [z(1:8), chars(handler), z(1:13)]), &
            box("minf", [box("stbl", [box("stsd", [z(1:4), be(1, 4), entry])])])])])
    end function track

    subroutine check_movie()
        integer(int8), allocatable :: movie(:), video(:), sound(:)
        integer(int8) :: z(100)
        type(av_info_t) :: info
        z = 0
        ! sample entries: size, format, 6 reserved, data reference index, then
        ! for video 16 bytes before width and height, for sound 8 before the
        ! channel count and 8 before the rate in 16.16
        video = [be(86, 4), chars("avc1"), z(1:6), be(1, 2), z(1:16), be(320, 2), be(240, 2), z(1:50)]
        sound = [be(36, 4), chars("mp4a"), z(1:6), be(1, 2), z(1:8), be(2, 2), be(16, 2), z(1:4), &
            be(48000 * 65536, 4)]
        movie = [box("ftyp", [chars("isom"), be(512, 4), chars("isomavc1")]), &
            box("moov", [box("mvhd", [z(1:12), be(1000, 4), be(2500, 4), z(1:80)]), &
            track("vide", video, 90000, 225000), track("soun", sound, 48000, 120000)]), &
            box("mdat", z(1:16))]
        call av_probe(movie, info)
        call check(info%container == "mp4" .and. abs(info%seconds - 2.5d0) < 1d-9, "a movie of 2.5 s")
        call check(size(info%tracks) == 2, "two tracks")
        if (size(info%tracks) /= 2) return
        call check(info%tracks(1)%kind == "video" .and. info%tracks(1)%codec == "avc1" .and. &
            info%tracks(1)%width == 320 .and. info%tracks(1)%height == 240 .and. &
            abs(info%tracks(1)%seconds - 2.5d0) < 1d-9, "an H.264 picture track of 320 by 240")
        call check(info%tracks(2)%kind == "sound" .and. info%tracks(2)%codec == "mp4a" .and. &
            info%tracks(2)%channels == 2 .and. info%tracks(2)%rate == 48000, "an AAC stereo sound track at 48 kHz")
        call check(av_has_video(info) .and. av_has_sound(info), "video and sound")
    end subroutine check_movie

    subroutine check_wav()
        integer(int8), allocatable :: b(:)
        real :: s(2, 3)
        real, allocatable :: back(:, :)
        integer :: rate
        logical :: ok
        type(av_info_t) :: info
        s = reshape([0.0, 0.5, -0.5, 1.0, 0.25, -1.0], [2, 3])
        call wav_encode(22050, s, b)
        call av_probe(b, info)
        call check(info%container == "wav", "a WAV file by its header")
        call wav_decode(b, rate, back, ok)
        call check(ok .and. rate == 22050 .and. all(shape(back) == [2, 3]), "a WAV file of 2 channels and 3 frames")
        if (ok) call check(maxval(abs(back - s)) < 1.0e-4, "its samples back to 16 bits")
    end subroutine check_wav

    subroutine check_signatures()
        type(av_info_t) :: info
        integer(int8) :: b(16)
        b = 0
        b(1:4) = chars("RIFF")
        b(9:12) = chars("AVI ")
        call av_probe(b, info)
        call check(info%container == "avi", "an AVI file")
        b(1:4) = int([48, 38, -78, 117], int8)
        call av_probe(b, info)
        call check(info%container == "wmv", "a Windows Media file")
        b(1:4) = int([26, 69, -33, -93], int8)
        call av_probe(b, info)
        call check(info%container == "mkv", "a Matroska file")
    end subroutine check_signatures

    subroutine check_ffmpeg()
        !! A clip of 1 s at 10 frames a second made by FFmpeg, probed, and
        !! its first half second cut into frames of 32 by 24 pixels.
        character(len=:), allocatable :: ffmpeg, cmd, out
        character(len=512), allocatable :: args(:)
        integer(int8), allocatable :: b(:)
        integer(int32), allocatable :: frames(:, :, :)
        type(av_info_t) :: info
        integer :: k, n, ios, u, size_
        ffmpeg = av_tool("ffmpeg")
        if (len(ffmpeg) == 0) then
            print '(a)', "fortav: no ffmpeg, its checks skipped"
            return
        end if
        call execute_command_line(ffmpeg // " -v error -y -f lavfi -i testsrc=size=64x48:rate=10:duration=1 " // &
            "-c:v libx264 -pix_fmt yuv420p /tmp/fortav-clip.mp4", exitstat=ios)
        if (ios /= 0) then
            print '(a)', "fortav: ffmpeg cannot make an H.264 clip, its checks skipped"
            return
        end if
        open (newunit=u, file="/tmp/fortav-clip.mp4", access="stream", form="unformatted", iostat=ios)
        inquire (unit=u, size=size_)
        allocate (b(size_))
        read (u) b
        close (u)
        call av_probe(b, info)
        call check(info%container == "mp4" .and. abs(info%seconds - 1.0d0) < 0.05d0, "a real clip of 1 s")
        if (size(info%tracks) > 0) call check(info%tracks(1)%codec == "avc1" .and. info%tracks(1)%width == 64, &
            "its H.264 track of 64 pixels")
        args = av_frames_command(ffmpeg, "/tmp/fortav-clip.mp4", 0.0, 0.5, 10.0, 32, 24)
        cmd = ""
        do k = 1, size(args)
            cmd = cmd // " '" // trim(args(k)) // "'"
        end do
        call execute_command_line(cmd // " > /tmp/fortav-frames.rgba", exitstat=ios)
        call check(ios == 0, "ffmpeg cuts it into frames")
        open (newunit=u, file="/tmp/fortav-frames.rgba", access="stream", form="unformatted", iostat=ios)
        inquire (unit=u, size=size_)
        allocate (character(len=size_) :: out)
        read (u) out
        close (u, status="delete")
        call av_frames(out, 32, 24, frames, n)
        call check(n == 5 .and. all(shape(frames) == [32, 24, 5]), "five frames of 32 by 24 in half a second")
        open (newunit=u, file="/tmp/fortav-clip.mp4")
        close (u, status="delete")
    end subroutine check_ffmpeg
end program test_fortav
