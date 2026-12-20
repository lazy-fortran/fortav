module fortav_wav
    !! WAV sound (RIFF WAVE): integer PCM of 8, 16, 24 or 32 bits and
    !! IEEE float of 32 or 64 bits, decoded into samples from -1 to 1, and
    !! samples encoded back as 16-bit PCM.
    use iso_fortran_env, only: int8, int64, real32, real64
    implicit none
    private

    public :: wav_decode, wav_encode

contains

    subroutine wav_decode(b, rate, samples, ok)
        !! Bytes b of a WAV file: its rate in samples a second and its
        !! samples(channel, frame); ok false for a file it cannot read.
        integer(int8), intent(in) :: b(:)
        integer, intent(out) :: rate
        real, allocatable, intent(out) :: samples(:, :)
        logical, intent(out) :: ok
        integer(int64) :: at, size_
        integer :: fmt, channels, bits, frames, f, c, width, data_at, data_size
        ok = .false.
        rate = 0
        allocate (samples(0, 0))
        if (size(b) < 12) return
        if (text(b, 1) /= "RIFF" .or. text(b, 9) /= "WAVE") return
        fmt = 0
        channels = 0
        bits = 0
        data_at = 0
        data_size = 0
        at = 13
        do while (at + 7 <= size(b))
            size_ = le(b, at + 4, 4)
            select case (text(b, int(at)))
            case ("fmt ")
                if (at + 23 > size(b)) return
                fmt = int(le(b, at + 8, 2))
                channels = int(le(b, at + 10, 2))
                rate = int(le(b, at + 12, 4))
                bits = int(le(b, at + 22, 2))
                ! WAVE_FORMAT_EXTENSIBLE: the sub-format's first two bytes
                if (fmt == 65534 .and. at + 33 <= size(b)) fmt = int(le(b, at + 32, 2))
            case ("data")
                data_at = int(at + 8)
                data_size = int(min(size_, size(b) - at - 7))
            end select
            at = at + 8 + size_ + mod(size_, 2_int64)
        end do
        if (channels < 1 .or. data_at == 0 .or. bits < 8) return
        if (fmt /= 1 .and. fmt /= 3) return
        if (fmt == 3 .and. bits /= 32 .and. bits /= 64) return
        width = bits / 8
        frames = data_size / (width * channels)
        deallocate (samples)
        allocate (samples(channels, frames))
        do f = 1, frames
            do c = 1, channels
                samples(c, f) = sample(int(data_at, int64) + int(((f - 1) * channels + c - 1) * width, int64))
            end do
        end do
        ok = .true.
    contains
        real function sample(p)
            integer(int64), intent(in) :: p
            integer(int64) :: v
            if (fmt == 3) then
                ! little-endian floats, as the hosts this runs on
                if (bits == 32) then
                    sample = transfer(b(p:p + 3), 1.0_real32)
                else
                    sample = real(transfer(b(p:p + 7), 1.0_real64))
                end if
                return
            end if
            v = le(b, p, width)
            if (width == 1) then
                ! 8-bit PCM is unsigned
                sample = real(v - 128) / 128.0
            else
                if (v >= 2_int64 ** (bits - 1)) v = v - 2_int64 ** bits
                sample = real(real(v, 8) / 2.0d0 ** (bits - 1))
            end if
        end function sample
    end subroutine wav_decode

    subroutine wav_encode(rate, samples, b)
        !! samples(channel, frame) from -1 to 1 as a 16-bit PCM WAV file.
        integer, intent(in) :: rate
        real, intent(in) :: samples(:, :)
        integer(int8), allocatable, intent(out) :: b(:)
        integer :: channels, frames, f, c, n, at, v
        channels = size(samples, 1)
        frames = size(samples, 2)
        n = 2 * channels * frames
        allocate (b(44 + n))
        b(1:4) = chars("RIFF")
        call put(5, 36 + n, 4)
        b(9:16) = chars("WAVEfmt ")
        call put(17, 16, 4)
        call put(21, 1, 2)
        call put(23, channels, 2)
        call put(25, rate, 4)
        call put(29, rate * channels * 2, 4)
        call put(33, channels * 2, 2)
        call put(35, 16, 2)
        b(37:40) = chars("data")
        call put(41, n, 4)
        at = 45
        do f = 1, frames
            do c = 1, channels
                v = nint(max(-1.0, min(1.0, samples(c, f))) * 32767.0)
                call put(at, v, 2)
                at = at + 2
            end do
        end do
    contains
        subroutine put(p, v, n)
            integer, intent(in) :: p, v, n
            integer :: k
            integer(int64) :: w
            w = int(v, int64)
            if (w < 0) w = w + 2_int64 ** (8 * n)
            do k = 0, n - 1
                b(p + k) = int(iand(ishft(w, -8 * k), 255_int64) - merge(256, 0, iand(ishft(w, -8 * k), &
                    255_int64) > 127), int8)
            end do
        end subroutine put
    end subroutine wav_encode

    function chars(s) result(b)
        character(*), intent(in) :: s
        integer(int8) :: b(len(s))
        integer :: k
        do k = 1, len(s)
            b(k) = int(iachar(s(k:k)), int8)
        end do
    end function chars

    function text(b, at) result(s)
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at
        character(len=4) :: s
        integer :: k
        s = ""
        do k = 0, 3
            if (at + k <= size(b)) s(k + 1:k + 1) = achar(iand(int(b(at + k)), 255))
        end do
    end function text

    integer(int64) function le(b, at, n)
        !! An unsigned little-endian number of n bytes at `at`.
        integer(int8), intent(in) :: b(:)
        integer(int64), intent(in) :: at
        integer, intent(in) :: n
        integer :: k
        le = 0
        do k = n - 1, 0, -1
            le = le * 256 + iand(int(b(at + k), int64), 255_int64)
        end do
    end function le
end module fortav_wav
