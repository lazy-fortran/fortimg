module fortimg_gif
    !! GIF (87a and 89a) and BMP images, decoded to RGBA. A GIF gives its
    !! first frame with its transparent colour. A BMP may be 1, 4, 8, 16, 24
    !! or 32 bits per pixel, uncompressed or with bit fields, bottom-up or
    !! top-down.
    use iso_fortran_env, only: int8
    use fortimg_image, only: image_t, IMG_OK, IMG_ERR_FORMAT, IMG_ERR_CORRUPT, IMG_ERR_UNSUPPORTED
    implicit none
    private

    public :: is_gif, gif_decode, is_bmp, bmp_decode

contains

    logical function is_gif(bytes)
        integer(int8), intent(in) :: bytes(:)
        is_gif = .false.
        if (size(bytes) < 13) return
        is_gif = all(u8s(bytes(1:4)) == [71, 73, 70, 56])
    end function is_gif

    logical function is_bmp(bytes)
        integer(int8), intent(in) :: bytes(:)
        is_bmp = .false.
        if (size(bytes) < 30) return
        is_bmp = u8(bytes(1)) == 66 .and. u8(bytes(2)) == 77
    end function is_bmp

    subroutine gif_decode(bytes, img, status)
        integer(int8), intent(in) :: bytes(:)
        type(image_t), intent(out) :: img
        integer, intent(out) :: status
        integer :: pos, flags, gct_size, transparent, n, k
        integer :: fx, fy, fw, fh, lflags, lct_size, min_code
        integer, allocatable :: palette(:, :), indices(:)
        logical :: interlaced
        integer(int8), allocatable :: data(:)
        status = IMG_ERR_FORMAT
        if (.not. is_gif(bytes)) return
        status = IMG_ERR_CORRUPT
        n = size(bytes)
        img%width = u16(bytes, 7)
        img%height = u16(bytes, 9)
        if (img%width <= 0 .or. img%height <= 0) return
        flags = u8(bytes(11))
        pos = 14
        allocate (palette(3, 0:255))
        palette = 0
        if (iand(flags, 128) /= 0) then
            gct_size = 2**(iand(flags, 7) + 1)
            if (pos + 3 * gct_size - 1 > n) return
            do k = 0, gct_size - 1
                palette(:, k) = u8s(bytes(pos + 3 * k:pos + 3 * k + 2))
            end do
            pos = pos + 3 * gct_size
        end if
        transparent = -1
        allocate (img%pixels(4, img%width, img%height))
        img%channels = 4
        img%pixels = 0_int8
        do while (pos <= n)
            select case (u8(bytes(pos)))
            case (33) ! extension: a graphic control extension sets transparency
                if (pos + 1 > n) return
                if (u8(bytes(pos + 1)) == 249 .and. pos + 6 <= n) then
                    if (iand(u8(bytes(pos + 3)), 1) /= 0) transparent = u8(bytes(pos + 6))
                end if
                pos = pos + 2
                call skip_blocks(pos)
            case (44) ! image descriptor
                if (pos + 9 > n) return
                fx = u16(bytes, pos + 1)
                fy = u16(bytes, pos + 3)
                fw = u16(bytes, pos + 5)
                fh = u16(bytes, pos + 7)
                lflags = u8(bytes(pos + 9))
                pos = pos + 10
                interlaced = iand(lflags, 64) /= 0
                if (iand(lflags, 128) /= 0) then
                    lct_size = 2**(iand(lflags, 7) + 1)
                    if (pos + 3 * lct_size - 1 > n) return
                    do k = 0, lct_size - 1
                        palette(:, k) = u8s(bytes(pos + 3 * k:pos + 3 * k + 2))
                    end do
                    pos = pos + 3 * lct_size
                end if
                if (pos > n) return
                min_code = u8(bytes(pos))
                pos = pos + 1
                call gather_blocks(pos, data)
                if (min_code < 1 .or. min_code > 11) return
                call lzw(data, min_code, fw * fh, indices)
                call paint(fx, fy, fw, fh, interlaced)
                status = IMG_OK
                return
            case (59)
                exit
            case default
                return
            end select
        end do
    contains
        subroutine skip_blocks(p)
            integer, intent(inout) :: p
            do while (p <= n)
                if (u8(bytes(p)) == 0) then
                    p = p + 1
                    return
                end if
                p = p + u8(bytes(p)) + 1
            end do
        end subroutine skip_blocks

        subroutine gather_blocks(p, out)
            integer, intent(inout) :: p
            integer(int8), allocatable, intent(out) :: out(:)
            integer :: total, q, len_
            total = 0
            q = p
            do while (q <= n)
                len_ = u8(bytes(q))
                if (len_ == 0) exit
                total = total + len_
                q = q + len_ + 1
            end do
            allocate (out(total))
            total = 0
            do while (p <= n)
                len_ = u8(bytes(p))
                p = p + 1
                if (len_ == 0) exit
                len_ = min(len_, n - p + 1)
                out(total + 1:total + len_) = bytes(p:p + len_ - 1)
                total = total + len_
                p = p + len_
            end do
        end subroutine gather_blocks

        subroutine paint(x0, y0, w, h, inter)
            !! The frame's indices row by row (interlaced: rows 0, 8, 16, ...,
            !! then 4, 12, ..., then 2, 6, ..., then the odd ones).
            integer, intent(in) :: x0, y0, w, h
            logical, intent(in) :: inter
            integer, parameter :: START(4) = [0, 4, 2, 1], STEP(4) = [8, 8, 4, 2]
            integer :: order(h), r, x, i, c, y, pass
            if (inter) then
                r = 0
                do pass = 1, 4
                    do y = START(pass), h - 1, STEP(pass)
                        r = r + 1
                        order(r) = y
                    end do
                end do
            else
                order = [(y, y = 0, h - 1)]
            end if
            i = 0
            do r = 1, h
                y = order(r)
                do x = 0, w - 1
                    i = i + 1
                    if (i > size(indices)) return
                    c = indices(i)
                    if (x0 + x >= img%width .or. y0 + y >= img%height) cycle
                    if (c == transparent) cycle
                    img%pixels(1:3, x0 + x + 1, y0 + y + 1) = byte(palette(:, c))
                    img%pixels(4, x0 + x + 1, y0 + y + 1) = -1_int8
                end do
            end do
        end subroutine paint
    end subroutine gif_decode

    subroutine lzw(data, min_code, count, out)
        !! GIF's variable-width LZW: `count` indices from the code stream.
        integer(int8), intent(in) :: data(:)
        integer, intent(in) :: min_code, count
        integer, allocatable, intent(out) :: out(:)
        integer :: prefix(0:4095), suffix(0:4095), first(0:4095), stack(4097)
        integer :: clear, eoi, next, width, code, old, bitpos, nbits, sp, c, k, j
        allocate (out(count))
        out = 0
        clear = 2**min_code
        eoi = clear + 1
        do j = 0, clear - 1
            prefix(j) = -1
            suffix(j) = j
            first(j) = j
        end do
        next = clear + 2
        width = min_code + 1
        old = -1
        bitpos = 0
        nbits = 8 * size(data)
        k = 0
        do while (k < count .and. bitpos + width <= nbits)
            code = read_bits(bitpos, width)
            bitpos = bitpos + width
            if (code == clear) then
                next = clear + 2
                width = min_code + 1
                old = -1
                cycle
            end if
            if (code == eoi) exit
            if (old < 0) then
                if (code >= clear) exit
                k = k + 1
                out(k) = code
                old = code
                cycle
            end if
            if (code > next) exit
            if (code < next) then
                c = first(code)
            else
                c = first(old)
            end if
            if (next < 4096) then
                prefix(next) = old
                suffix(next) = c
                first(next) = first(old)
                next = next + 1
                if (next == 2**width .and. width < 12) width = width + 1
            end if
            ! the string of `code`, last index first
            sp = 0
            j = code
            do while (j > eoi .and. sp < 4096)
                sp = sp + 1
                stack(sp) = suffix(j)
                j = prefix(j)
            end do
            sp = sp + 1
            stack(sp) = j
            do while (sp > 0 .and. k < count)
                k = k + 1
                out(k) = stack(sp)
                sp = sp - 1
            end do
            old = code
        end do
    contains
        integer function read_bits(at, w) result(v)
            integer, intent(in) :: at, w
            integer :: b, i
            v = 0
            do i = 0, w - 1
                b = u8(data((at + i) / 8 + 1))
                if (btest(b, mod(at + i, 8))) v = ibset(v, i)
            end do
        end function read_bits
    end subroutine lzw

    subroutine bmp_decode(bytes, img, status)
        integer(int8), intent(in) :: bytes(:)
        type(image_t), intent(out) :: img
        integer, intent(out) :: status
        integer :: offset, hsize, w, h, bpp, compression, colors, stride, x, y, row, p, v, k, i
        integer :: masks(4), shifts(4), widths(4)
        integer, allocatable :: palette(:, :)
        logical :: top_down
        status = IMG_ERR_FORMAT
        if (.not. is_bmp(bytes)) return
        status = IMG_ERR_CORRUPT
        offset = s32(bytes, 11)
        hsize = s32(bytes, 15)
        if (hsize < 12) return
        if (hsize == 12) then
            w = u16(bytes, 19)
            h = u16(bytes, 21)
            bpp = u16(bytes, 25)
            compression = 0
            colors = 0
        else
            if (size(bytes) < 14 + 40) return
            w = s32(bytes, 19)
            h = s32(bytes, 23)
            bpp = u16(bytes, 29)
            compression = s32(bytes, 31)
            colors = s32(bytes, 47)
        end if
        top_down = h < 0
        h = abs(h)
        if (w <= 0 .or. h <= 0) return
        if (compression /= 0 .and. compression /= 3) then
            status = IMG_ERR_UNSUPPORTED
            return
        end if
        if (bpp <= 8) then
            if (colors <= 0) colors = 2**bpp
            allocate (palette(4, 0:colors - 1))
            palette = 0
            k = 14 + hsize + 1
            do i = 0, colors - 1
                if (hsize == 12) then
                    if (k + 2 > size(bytes)) exit
                    palette(1:3, i) = u8s(bytes([k + 2, k + 1, k]))
                    k = k + 3
                else
                    if (k + 3 > size(bytes)) exit
                    palette(1:3, i) = u8s(bytes([k + 2, k + 1, k]))
                    k = k + 4
                end if
            end do
        end if
        ! bit fields: red, green, blue and alpha masks
        masks = [int(z'00FF0000'), int(z'0000FF00'), int(z'000000FF'), 0]
        if (bpp == 16) masks = [int(z'7C00'), int(z'03E0'), int(z'001F'), 0]
        if (compression == 3 .and. size(bytes) >= 14 + 40 + 12) then
            masks(1) = s32(bytes, 55)
            masks(2) = s32(bytes, 59)
            masks(3) = s32(bytes, 63)
            if (hsize >= 56) masks(4) = s32(bytes, 67)
        end if
        do k = 1, 4
            shifts(k) = 0
            widths(k) = 0
            if (masks(k) == 0) cycle
            do while (.not. btest(masks(k), shifts(k)))
                shifts(k) = shifts(k) + 1
            end do
            do while (shifts(k) + widths(k) < 32)
                if (.not. btest(masks(k), shifts(k) + widths(k))) exit
                widths(k) = widths(k) + 1
            end do
        end do
        stride = ((w * bpp + 31) / 32) * 4
        if (offset + stride * h > size(bytes)) return
        img%width = w
        img%height = h
        img%channels = 4
        allocate (img%pixels(4, w, h))
        img%pixels(4, :, :) = -1_int8
        do y = 1, h
            row = merge(y - 1, h - y, top_down)
            p = offset + row * stride + 1
            do x = 1, w
                select case (bpp)
                case (1, 2, 4, 8)
                    v = u8(bytes(p + ((x - 1) * bpp) / 8))
                    v = iand(ishft(v, -(8 - bpp - mod((x - 1) * bpp, 8))), 2**bpp - 1)
                    v = min(v, size(palette, 2) - 1)
                    img%pixels(1:3, x, y) = byte(palette(1:3, v))
                case (24)
                    k = p + 3 * (x - 1)
                    img%pixels(1:3, x, y) = [bytes(k + 2), bytes(k + 1), bytes(k)]
                case (16, 32)
                    k = p + (bpp / 8) * (x - 1)
                    v = u8(bytes(k)) + 256 * u8(bytes(k + 1))
                    if (bpp == 32) v = ior(v, ior(ishft(u8(bytes(k + 2)), 16), ishft(u8(bytes(k + 3)), 24)))
                    do i = 1, 4
                        if (masks(i) == 0) cycle
                        img%pixels(i, x, y) = byte(scale(iand(ishft(v, -shifts(i)), 2**widths(i) - 1), &
                            widths(i)))
                    end do
                case default
                    status = IMG_ERR_UNSUPPORTED
                    return
                end select
            end do
        end do
        status = IMG_OK
    contains
        integer function scale(c, bits)
            integer, intent(in) :: c, bits
            scale = c
            if (bits > 0 .and. bits /= 8) scale = (c * 255) / (2**bits - 1)
        end function scale
    end subroutine bmp_decode

    elemental integer(int8) function byte(v)
        !! 0..255 as a byte.
        integer, intent(in) :: v
        byte = int(merge(v - 256, v, v > 127), int8)
    end function byte

    elemental integer function u8(b)
        integer(int8), intent(in) :: b
        u8 = iand(int(b), 255)
    end function u8

    pure function u8s(b) result(v)
        integer(int8), intent(in) :: b(:)
        integer :: v(size(b))
        v = iand(int(b), 255)
    end function u8s

    integer function u16(b, at)
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at
        u16 = u8(b(at)) + 256 * u8(b(at + 1))
    end function u16

    integer function s32(b, at)
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at
        s32 = ior(ior(u8(b(at)), ishft(u8(b(at + 1)), 8)), ior(ishft(u8(b(at + 2)), 16), &
            ishft(u8(b(at + 3)), 24)))
    end function s32

end module fortimg_gif
