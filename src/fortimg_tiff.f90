module fortimg_tiff
    !! Baseline TIFF images decoded: either byte order, the first image of
    !! the file in strips or tiles, uncompressed, PackBits, LZW or Deflate
    !! (with the horizontal predictor), bilevel, grey, palette, RGB and RGBA
    !! (associated or unassociated alpha) of 1, 2, 4, 8 or 16 bits per
    !! sample, chunky or planar.
    use iso_fortran_env, only: int8, int64
    use fortzip, only: zlib_decompress, ZIP_OK
    use fortimg_image, only: image_t, IMG_OK, IMG_ERR_FORMAT, IMG_ERR_CORRUPT, IMG_ERR_UNSUPPORTED
    implicit none
    private

    public :: is_tiff, tiff_decode

    type :: ifd_t
        integer :: width = 0, height = 0, bits = 1, samples = 1, compression = 1
        integer :: photometric = 1, planar = 1, predictor = 1, rows_per_strip = 0
        integer :: tile_w = 0, tile_h = 0, extra = 0
        integer(int64), allocatable :: offsets(:), counts(:)
        integer, allocatable :: colormap(:)
    end type ifd_t

contains

    logical function is_tiff(b)
        integer(int8), intent(in) :: b(:)
        is_tiff = .false.
        if (size(b) < 8) return
        is_tiff = (u8(b, 1) == 73 .and. u8(b, 2) == 73 .and. u8(b, 3) == 42 .and. u8(b, 4) == 0) .or. &
            (u8(b, 1) == 77 .and. u8(b, 2) == 77 .and. u8(b, 3) == 0 .and. u8(b, 4) == 42)
    end function is_tiff

    subroutine tiff_decode(b, img, status)
        integer(int8), intent(in) :: b(:)
        type(image_t), intent(out) :: img
        integer, intent(out) :: status
        type(ifd_t) :: d
        logical :: big
        integer(int8), allocatable :: raw(:)
        integer :: chunks, k, across, down, cw, ch, x0, y0, plane, per_plane
        status = IMG_ERR_FORMAT
        if (.not. is_tiff(b)) return
        big = u8(b, 1) == 77
        status = IMG_ERR_CORRUPT
        call read_ifd(b, big, int(u32(b, 5, big)), d)
        if (d%width <= 0 .or. d%height <= 0 .or. .not. allocated(d%offsets)) return
        status = IMG_ERR_UNSUPPORTED
        if (.not. any(d%compression == [1, 5, 8, 32946, 32773])) return
        if (.not. any(d%bits == [1, 2, 4, 8, 16])) return
        img%width = d%width
        img%height = d%height
        img%channels = 4
        allocate (img%pixels(4, d%width, d%height))
        img%pixels = 0_int8
        img%pixels(4, :, :) = -1_int8
        if (d%tile_w > 0 .and. d%tile_h > 0) then
            cw = d%tile_w
            ch = d%tile_h
            across = (d%width + cw - 1) / cw
            down = (d%height + ch - 1) / ch
        else
            cw = d%width
            ch = d%rows_per_strip
            if (ch <= 0 .or. ch > d%height) ch = d%height
            across = 1
            down = (d%height + ch - 1) / ch
        end if
        per_plane = across * down
        chunks = min(size(d%offsets), size(d%counts))
        do k = 1, chunks
            plane = 0
            if (d%planar == 2) plane = (k - 1) / per_plane
            x0 = mod(mod(k - 1, per_plane), across) * cw
            y0 = (mod(k - 1, per_plane) / across) * ch
            if (d%offsets(k) < 0 .or. d%offsets(k) + d%counts(k) > size(b)) cycle
            call decompress(b(d%offsets(k) + 1:d%offsets(k) + d%counts(k)), d, &
                row_bytes(d, cw) * ch, raw)
            if (.not. allocated(raw)) cycle
            call put_chunk(raw, d, big, cw, ch, x0, y0, plane, img)
        end do
        status = IMG_OK
    end subroutine tiff_decode

    integer function row_bytes(d, w) result(n)
        !! Bytes of one row of a chunk w pixels wide.
        type(ifd_t), intent(in) :: d
        integer, intent(in) :: w
        integer :: spp
        spp = d%samples
        if (d%planar == 2) spp = 1
        n = (w * spp * d%bits + 7) / 8
    end function row_bytes

    subroutine read_ifd(b, big, at, d)
        integer(int8), intent(in) :: b(:)
        logical, intent(in) :: big
        integer, intent(in) :: at
        type(ifd_t), intent(inout) :: d
        integer :: n, k, e, tag, kind, count
        integer(int64), allocatable :: v(:)
        if (at < 8 .or. at + 2 > size(b)) return
        n = u16(b, at + 1, big)
        do k = 0, n - 1
            e = at + 2 + 12 * k
            if (e + 12 > size(b)) exit
            tag = u16(b, e + 1, big)
            kind = u16(b, e + 3, big)
            count = int(u32(b, e + 5, big))
            call values(b, big, e, kind, count, v)
            if (size(v) == 0) cycle
            select case (tag)
            case (256)
                d%width = int(v(1))
            case (257)
                d%height = int(v(1))
            case (258)
                d%bits = int(v(1))
            case (259)
                d%compression = int(v(1))
            case (262)
                d%photometric = int(v(1))
            case (273, 324)
                d%offsets = v
            case (277)
                d%samples = int(v(1))
            case (278)
                d%rows_per_strip = int(min(v(1), int(huge(1), int64)))
            case (279, 325)
                d%counts = v
            case (284)
                d%planar = int(v(1))
            case (317)
                d%predictor = int(v(1))
            case (320)
                d%colormap = int(v)
            case (322)
                d%tile_w = int(v(1))
            case (323)
                d%tile_h = int(v(1))
            case (338)
                d%extra = int(v(1))
            end select
        end do
    end subroutine read_ifd

    subroutine values(b, big, e, kind, count, v)
        !! The values of the entry at e: inline when they fit in 4 bytes.
        integer(int8), intent(in) :: b(:)
        logical, intent(in) :: big
        integer, intent(in) :: e, kind, count
        integer(int64), allocatable, intent(out) :: v(:)
        integer :: size_of, at, k
        select case (kind)
        case (1, 2, 6, 7)
            size_of = 1
        case (3, 8)
            size_of = 2
        case (4, 9)
            size_of = 4
        case default
            allocate (v(0))
            return
        end select
        if (count <= 0 .or. count > 10000000) then
            allocate (v(0))
            return
        end if
        at = e + 9
        if (count * size_of > 4) at = int(u32(b, e + 9, big)) + 1
        if (at < 1 .or. at + count * size_of - 1 > size(b)) then
            allocate (v(0))
            return
        end if
        allocate (v(count))
        do k = 0, count - 1
            select case (size_of)
            case (1)
                v(k + 1) = u8(b, at + k)
            case (2)
                v(k + 1) = u16(b, at + 2 * k, big)
            case (4)
                v(k + 1) = u32(b, at + 4 * k, big)
            end select
        end do
    end subroutine values

    subroutine decompress(src, d, expected, out)
        integer(int8), intent(in) :: src(:)
        type(ifd_t), intent(in) :: d
        integer, intent(in) :: expected
        integer(int8), allocatable, intent(out) :: out(:)
        integer :: st
        select case (d%compression)
        case (1)
            out = src
        case (32773)
            call packbits(src, expected, out)
        case (5)
            call lzw(src, expected, out)
        case (8, 32946)
            call zlib_decompress(src, out, st)
            if (st /= ZIP_OK .and. allocated(out)) deallocate (out)
        end select
    end subroutine decompress

    subroutine packbits(src, expected, out)
        integer(int8), intent(in) :: src(:)
        integer, intent(in) :: expected
        integer(int8), allocatable, intent(out) :: out(:)
        integer :: p, n, c, k
        allocate (out(max(expected, 1)))
        n = 0
        p = 1
        do while (p <= size(src) .and. n < expected)
            c = int(src(p))
            p = p + 1
            if (c >= 0) then
                do k = 0, c
                    if (p > size(src) .or. n >= expected) exit
                    n = n + 1
                    out(n) = src(p)
                    p = p + 1
                end do
            else if (c /= -128) then
                if (p > size(src)) exit
                do k = 1, 1 - c
                    if (n >= expected) exit
                    n = n + 1
                    out(n) = src(p)
                end do
                p = p + 1
            end if
        end do
        out = out(1:n)
    end subroutine packbits

    subroutine lzw(src, expected, out)
        !! TIFF's LZW: codes of 9 to 12 bits, most significant bit first,
        !! the width growing one code early; 256 clears, 257 ends.
        integer(int8), intent(in) :: src(:)
        integer, intent(in) :: expected
        integer(int8), allocatable, intent(out) :: out(:)
        integer :: prefix(0:4095), first(0:4095), length(0:4095)
        integer(int8) :: last(0:4095)
        integer :: bitpos, width, next, code, old, n, k, c, total_bits
        integer(int8), allocatable :: stack(:)
        allocate (out(max(expected, 16)), stack(4096))
        do k = 0, 255
            prefix(k) = -1
            last(k) = int(k - merge(256, 0, k > 127), int8)
            first(k) = k
            length(k) = 1
        end do
        n = 0
        bitpos = 0
        total_bits = 8 * size(src)
        width = 9
        next = 258
        old = -1
        do while (bitpos + width <= total_bits)
            code = 0
            do k = 0, width - 1
                c = iand(int(src((bitpos + k) / 8 + 1)), 255)
                code = 2 * code + iand(ishft(c, -(7 - mod(bitpos + k, 8))), 1)
            end do
            bitpos = bitpos + width
            if (code == 257) exit
            if (code == 256) then
                width = 9
                next = 258
                old = -1
                cycle
            end if
            if (old < 0) then
                if (code > 255) exit
                call emit(code)
                old = code
                cycle
            end if
            if (code < next) then
                call emit(code)
                if (next < 4096) call add(old, first(code))
            else
                if (next < 4096) call add(old, first(old))
                call emit(next - 1)
            end if
            old = code
            if (next + 1 >= ishft(1, width) .and. width < 12) width = width + 1
        end do
        out = out(1:n)
    contains
        subroutine add(p, f)
            integer, intent(in) :: p, f
            prefix(next) = p
            last(next) = int(f - merge(256, 0, f > 127), int8)
            first(next) = first(p)
            length(next) = length(p) + 1
            next = next + 1
        end subroutine add

        subroutine emit(cd)
            integer, intent(in) :: cd
            integer :: j, m, q
            integer(int8), allocatable :: more(:)
            m = length(cd)
            q = cd
            do j = m, 1, -1
                stack(j) = last(q)
                q = prefix(q)
            end do
            if (n + m > size(out)) then
                allocate (more(2 * (n + m)))
                more(1:n) = out(1:n)
                call move_alloc(more, out)
            end if
            out(n + 1:n + m) = stack(1:m)
            n = n + m
        end subroutine emit
    end subroutine lzw

    subroutine put_chunk(raw, d, big, cw, ch, x0, y0, plane, img)
        !! A decoded strip or tile at (x0, y0) into RGBA pixels.
        integer(int8), intent(in) :: raw(:)
        type(ifd_t), intent(in) :: d
        logical, intent(in) :: big
        integer, intent(in) :: cw, ch, x0, y0, plane
        type(image_t), intent(inout) :: img
        integer :: x, y, s, spp, rb, idx, v, vmax, nc, c(4)
        integer, allocatable :: row(:)
        spp = d%samples
        if (d%planar == 2) spp = 1
        rb = row_bytes(d, cw)
        vmax = ishft(1, min(d%bits, 8)) - 1
        allocate (row(cw * spp))
        do y = 0, ch - 1
            if (y0 + y >= d%height) exit
            if ((y + 1) * rb > size(raw)) exit
            ! the samples of the row, then the predictor's differences undone
            do x = 0, cw * spp - 1
                row(x + 1) = sample(raw, y * rb, x, d%bits, big)
            end do
            if (d%predictor == 2) then
                do x = spp + 1, cw * spp
                    row(x) = iand(row(x) + row(x - spp), merge(65535, vmax, d%bits == 16))
                end do
            end if
            do x = 0, cw - 1
                if (x0 + x >= d%width) exit
                nc = 0
                do s = 1, spp
                    v = row(x * spp + s)
                    if (d%bits == 16) v = ishft(v, -8)
                    if (d%bits < 8) v = v * 255 / vmax
                    nc = nc + 1
                    if (nc <= 4) c(nc) = v
                end do
                if (d%planar == 2) then
                    if (plane + 1 <= 4) img%pixels(plane + 1, x0 + x + 1, y0 + y + 1) = b8(c(1))
                    cycle
                end if
                select case (d%photometric)
                case (0, 1)
                    v = c(1)
                    if (d%photometric == 0) v = 255 - v
                    img%pixels(1:3, x0 + x + 1, y0 + y + 1) = b8(v)
                    if (spp >= 2) img%pixels(4, x0 + x + 1, y0 + y + 1) = b8(c(2))
                case (3)
                    idx = row(x * spp + 1)
                    if (allocated(d%colormap)) then
                        if (size(d%colormap) >= 3 * ishft(1, d%bits)) then
                            img%pixels(1, x0 + x + 1, y0 + y + 1) = b8(ishft(d%colormap(idx + 1), -8))
                            img%pixels(2, x0 + x + 1, y0 + y + 1) = &
                                b8(ishft(d%colormap(idx + 1 + ishft(1, d%bits)), -8))
                            img%pixels(3, x0 + x + 1, y0 + y + 1) = &
                                b8(ishft(d%colormap(idx + 1 + 2 * ishft(1, d%bits)), -8))
                        end if
                    end if
                case default
                    if (spp >= 3) then
                        img%pixels(1:3, x0 + x + 1, y0 + y + 1) = [b8(c(1)), b8(c(2)), b8(c(3))]
                        if (spp >= 4) then
                            img%pixels(4, x0 + x + 1, y0 + y + 1) = b8(c(4))
                            ! associated alpha: colours back to straight
                            if (d%extra == 1 .and. c(4) > 0) img%pixels(1:3, x0 + x + 1, y0 + y + 1) = &
                                [b8(min(255, c(1) * 255 / c(4))), b8(min(255, c(2) * 255 / c(4))), &
                                b8(min(255, c(3) * 255 / c(4)))]
                        end if
                    end if
                end select
            end do
        end do
    end subroutine put_chunk

    integer function sample(raw, base, i, bits, big) result(v)
        !! Sample i (from 0) of a row starting after byte `base`.
        integer(int8), intent(in) :: raw(:)
        integer, intent(in) :: base, i, bits
        logical, intent(in) :: big
        integer :: bit, byte
        select case (bits)
        case (8)
            v = u8(raw, base + i + 1)
        case (16)
            v = u16(raw, base + 2 * i + 1, big)
        case default
            bit = i * bits
            byte = u8(raw, base + bit / 8 + 1)
            v = iand(ishft(byte, -(8 - bits - mod(bit, 8))), ishft(1, bits) - 1)
        end select
    end function sample

    pure integer(int8) function b8(v)
        integer, intent(in) :: v
        integer :: w
        w = max(0, min(255, v))
        if (w > 127) w = w - 256
        b8 = int(w, int8)
    end function b8

    pure integer function u8(b, at)
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at
        u8 = 0
        if (at >= 1 .and. at <= size(b)) u8 = iand(int(b(at)), 255)
    end function u8

    pure integer function u16(b, at, big)
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at
        logical, intent(in) :: big
        if (big) then
            u16 = 256 * u8(b, at) + u8(b, at + 1)
        else
            u16 = u8(b, at) + 256 * u8(b, at + 1)
        end if
    end function u16

    pure integer(int64) function u32(b, at, big)
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at
        logical, intent(in) :: big
        if (big) then
            u32 = 65536_int64 * u16(b, at, big) + u16(b, at + 2, big)
        else
            u32 = u16(b, at, big) + 65536_int64 * u16(b, at + 2, big)
        end if
    end function u32

end module fortimg_tiff
