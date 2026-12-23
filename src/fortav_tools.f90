module fortav_tools
    !! Codecs fortav does not decode itself (H.264, H.265, MPEG-4, AAC, WMV,
    !! ...) go to the system's FFmpeg programs, run as programs of their own:
    !! the commands that turn a stretch of a video into frames of RGBA pixels
    !! and that play a file's sound, where they are installed, and the
    !! frames cut from what the first prints. Running them is the caller's
    !! (fortui's process_start, say), so fortav itself starts nothing.
    use iso_fortran_env, only: int8, int32
    implicit none
    private

    public :: av_tool, av_frames_command, av_sound_command, av_frames

contains

    function av_tool(name) result(path)
        !! The program `name` (ffmpeg, ffplay) found on the PATH, "" when
        !! it is not installed; `name.exe` too on Windows.
        character(*), intent(in) :: name
        character(len=:), allocatable :: path
        character(len=4096) :: dirs
        character(len=1) :: sep
        integer :: n, st, a, b
        logical :: there
        path = ""
        call get_environment_variable("PATH", dirs, n, st)
        if (st /= 0 .or. n == 0) return
        sep = ":"
        if (index(dirs(1:n), ";") > 0) sep = ";"
        a = 1
        do while (a <= n)
            b = index(dirs(a:n), sep)
            if (b == 0) then
                b = n + 1
            else
                b = a + b - 1
            end if
            if (b > a) then
                inquire (file=dirs(a:b - 1) // "/" // name, exist=there)
                if (there) then
                    path = dirs(a:b - 1) // "/" // name
                    return
                end if
                inquire (file=dirs(a:b - 1) // "\" // name // ".exe", exist=there)
                if (there) then
                    path = dirs(a:b - 1) // "\" // name // ".exe"
                    return
                end if
            end if
            a = b + 1
        end do
    end function av_tool

    function av_frames_command(ffmpeg, file, from, seconds, fps, width, height) result(args)
        !! ffmpeg's arguments for the frames of `file` from `from` for
        !! `seconds` seconds, `fps` a second, each width by height RGBA
        !! pixels (letterboxed to keep the picture's shape), printed one after
        !! the other.
        character(*), intent(in) :: ffmpeg, file
        real, intent(in) :: from, seconds, fps
        integer, intent(in) :: width, height
        character(len=512), allocatable :: args(:)
        character(len=128) :: vf
        write (vf, '("fps=", f0.3, ",scale=", i0, ":", i0, ":force_original_aspect_ratio=decrease,pad=", &
            & i0, ":", i0, ":(ow-iw)/2:(oh-ih)/2")') fps, width, height, width, height
        args = [character(len=512) :: ffmpeg, "-v", "error", "-nostdin", "-ss", num(from), "-t", &
            num(seconds), "-i", file, "-an", "-vf", vf, "-f", "rawvideo", "-pix_fmt", "rgba", "-"]
    end function av_frames_command

    function av_sound_command(ffplay, file, from) result(args)
        !! ffplay's arguments that play the sound of `file` from `from`
        !! seconds, without a window, and end with it.
        character(*), intent(in) :: ffplay, file
        real, intent(in) :: from
        character(len=512), allocatable :: args(:)
        args = [character(len=512) :: ffplay, "-v", "error", "-nodisp", "-autoexit", "-vn", "-ss", num(from), file]
    end function av_sound_command

    subroutine av_frames(bytes, width, height, frames, n)
        !! The width by height RGBA frames in what av_frames_command's
        !! program printed, packed for FortUI (R, G, B, A in memory).
        character(*), intent(in) :: bytes
        integer, intent(in) :: width, height
        integer(int32), allocatable, intent(out) :: frames(:, :, :)
        integer, intent(out) :: n
        integer :: each, k, i, j, p
        each = 4 * width * height
        n = 0
        if (each > 0) n = len(bytes) / each
        allocate (frames(width, height, n))
        do k = 1, n
            p = (k - 1) * each
            do j = 1, height
                do i = 1, width
                    frames(i, j, k) = ior(ior(iachar(bytes(p + 1:p + 1)), ishft(iachar(bytes(p + 2:p + 2)), 8)), &
                        ior(ishft(iachar(bytes(p + 3:p + 3)), 16), ishft(iachar(bytes(p + 4:p + 4)), 24)))
                    p = p + 4
                end do
            end do
        end do
    end subroutine av_frames

    function num(x) result(s)
        real, intent(in) :: x
        character(len=:), allocatable :: s
        character(len=32) :: t
        write (t, '(f0.3)') max(0.0, x)
        s = trim(t)
        if (s(1:1) == ".") s = "0" // s
    end function num
end module fortav_tools
