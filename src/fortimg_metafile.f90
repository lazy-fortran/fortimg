module fortimg_metafile
    !! Windows metafiles (EMF and WMF, with or without the placeable header)
    !! drawn into RGBA images: polygons, polylines, rectangles, ellipses,
    !! rounded rectangles, Bezier curves and paths with pens and brushes,
    !! device-independent bitmaps, and the window, viewport and world
    !! transforms. Shapes are filled by scanlines with the even-odd or winding
    !! rule at twice the size and averaged down, so edges are smoothed. Text
    !! is drawn by the glyph renderer the application sets with
    !! metafile_set_text (this library opens no fonts), else skipped.
    use iso_fortran_env, only: int8, int32, int64
    use fortimg_image, only: image_t, IMG_OK, IMG_ERR_FORMAT, IMG_ERR_CORRUPT
    implicit none
    private

    public :: is_emf, is_wmf, metafile_decode, metafile_set_text, metafile_text_i

    abstract interface
        subroutine metafile_text_i(face, height, weight, italic, text, cov, left, top, advance, ascent)
            !! `text` (UTF-8) in the font `face` of `height` pixels (negative:
            !! the em, positive: the cell of ascent and descent, as in a
            !! LOGFONT), weight 100 to 900: its coverage (0 to 1, columns by
            !! rows) whose top left pixel lies `left` right of the pen and
            !! `top` above the baseline, the pen's advance and the font's
            !! ascent, in pixels.
            character(*), intent(in) :: face, text
            real, intent(in) :: height
            integer, intent(in) :: weight
            logical, intent(in) :: italic
            real, allocatable, intent(out) :: cov(:, :)
            integer, intent(out) :: left, top
            real, intent(out) :: advance, ascent
        end subroutine metafile_text_i
    end interface

    procedure(metafile_text_i), pointer, save :: text_hook => null()

    integer, parameter :: SS = 2              ! supersampling per axis
    integer, parameter :: MAX_OBJECTS = 512

    type :: gdi_object_t
        integer :: kind = 0                   ! 0 none, 1 pen, 2 brush
        integer :: color = 0                  ! 0xRRGGBB
        logical :: null = .false.
        real :: width = 1.0                   ! pens, logical units
        ! fonts (kind 4): LOGFONT height in logical units, weight, charset
        real :: height = 0.0
        integer :: weight = 400, charset = 0, escapement = 0
        logical :: italic = .false.
        character(len=32) :: face = ""
    end type gdi_object_t

    type :: dc_t
        real :: win_org(2) = 0.0, win_ext(2) = 1.0, vp_org(2) = 0.0, vp_ext(2) = 1.0
        logical :: scaled = .false.
        ! GDI's mapping mode: window and viewport extents count only in
        ! MM_ISOTROPIC (7) and MM_ANISOTROPIC (8), not in the default MM_TEXT (1)
        integer :: map_mode = 1
        real :: world(6) = [1.0, 0.0, 0.0, 1.0, 0.0, 0.0]
        type(gdi_object_t) :: pen, brush, font
        integer :: text_color = 0, text_align = 0
        logical :: winding = .false.
        real :: pos(2) = 0.0
    end type dc_t

    type :: canvas_t
        integer :: w = 0, h = 0
        real, allocatable :: rgba(:, :, :)    ! 4, w, h in 0..1, premultiplied
        ! device units of the picture's frame -> canvas pixels
        real :: dev0(2) = 0.0, scale(2) = 1.0
        ! the path being collected: points and the start of each figure
        real, allocatable :: path(:, :)
        integer, allocatable :: starts(:)
        integer :: np = 0, nf = 0
        logical :: in_path = .false.
    end type canvas_t

contains

    subroutine metafile_set_text(hook)
        !! The glyph renderer that draws the text of metafiles.
        procedure(metafile_text_i) :: hook
        text_hook => hook
    end subroutine metafile_set_text

    ! --- bytes -------------------------------------------------------------


    integer function colorref(b, at) result(c)
        !! COLORREF bytes R, G, B as 0xRRGGBB.
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at
        c = 65536 * u8(b, at) + 256 * u8(b, at + 1) + u8(b, at + 2)
    end function colorref

    integer function u8(b, at)
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at
        u8 = 0
        if (at >= 1 .and. at <= size(b)) u8 = iand(int(b(at)), 255)
    end function u8

    integer function u16(b, at)
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at
        u16 = u8(b, at) + 256 * u8(b, at + 1)
    end function u16

    integer function s16(b, at)
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at
        s16 = u16(b, at)
        if (s16 >= 32768) s16 = s16 - 65536
    end function s16

    integer(int64) function u32(b, at)
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at
        u32 = int(u16(b, at), int64) + 65536_int64 * int(u16(b, at + 2), int64)
    end function u32

    integer function s32(b, at)
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at
        integer(int64) :: v
        v = u32(b, at)
        if (v >= 2147483648_int64) v = v - 4294967296_int64
        s32 = int(v)
    end function s32

    real function f32(b, at)
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at
        f32 = 0.0
        if (at >= 1 .and. at + 3 <= size(b)) f32 = transfer(b(at:at + 3), f32)
    end function f32

    function rect_at(b, at) result(r)
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at
        real :: r(4)
        r = [real(s32(b, at)), real(s32(b, at + 4)), real(s32(b, at + 8)), real(s32(b, at + 12))]
    end function rect_at

    logical function is_emf(bytes)
        integer(int8), intent(in) :: bytes(:)
        is_emf = .false.
        if (size(bytes) < 88) return
        is_emf = u32(bytes, 1) == 1 .and. u32(bytes, 41) == int(z'464D4520', int64)
    end function is_emf

    logical function is_wmf(bytes)
        integer(int8), intent(in) :: bytes(:)
        is_wmf = .false.
        if (size(bytes) < 18) return
        is_wmf = u32(bytes, 1) == int(z'9AC6CDD7', int64) .or. &
            ((u16(bytes, 1) == 1 .or. u16(bytes, 1) == 2) .and. u16(bytes, 3) == 9)
    end function is_wmf

    subroutine metafile_decode(bytes, img, status, max_side)
        !! The metafile as an RGBA image whose longer side is at most
        !! `max_side` pixels (default 1024).
        integer(int8), intent(in) :: bytes(:)
        type(image_t), intent(out) :: img
        integer, intent(out) :: status
        integer, intent(in), optional :: max_side
        integer :: side
        side = 1024
        if (present(max_side)) side = max_side
        if (is_emf(bytes)) then
            call emf_draw(bytes, img, status, side)
        else if (is_wmf(bytes)) then
            call wmf_draw(bytes, img, status, side)
        else
            status = IMG_ERR_FORMAT
        end if
    end subroutine metafile_decode

    ! --- EMF ---------------------------------------------------------------

    subroutine emf_draw(b, img, status, side)
        integer(int8), intent(in) :: b(:)
        type(image_t), intent(out) :: img
        integer, intent(out) :: status
        integer, intent(in) :: side
        type(canvas_t) :: cv
        type(dc_t) :: dc, saved(16)
        type(gdi_object_t) :: objects(MAX_OBJECTS)
        integer :: pos, kind, rsize, nsaved, ih, n, k, cnt, total
        real :: l, t, r, bt
        real, allocatable :: pts(:, :)
        status = IMG_ERR_CORRUPT
        ! rclBounds in device units frames the picture
        l = real(s32(b, 9))
        t = real(s32(b, 13))
        r = real(s32(b, 17))
        bt = real(s32(b, 21))
        if (r <= l .or. bt <= t) return
        call canvas_open(cv, l, t, r + 1.0, bt + 1.0, side)
        dc%pen = gdi_object_t(kind=1, color=0, width=1.0)
        dc%brush = gdi_object_t(kind=2, color=int(z'FFFFFF'))
        nsaved = 0
        pos = 1
        do while (pos + 7 <= size(b))
            kind = int(u32(b, pos))
            rsize = int(u32(b, pos + 4))
            if (rsize < 8 .or. pos + rsize - 1 > size(b)) exit
            select case (kind)
            case (14)                                    ! EOF
                exit
            case (9)                                     ! SETWINDOWEXTEX
                dc%win_ext = [real(s32(b, pos + 8)), real(s32(b, pos + 12))]
                dc%scaled = dc%map_mode == 7 .or. dc%map_mode == 8
            case (10)                                    ! SETWINDOWORGEX
                dc%win_org = [real(s32(b, pos + 8)), real(s32(b, pos + 12))]
            case (11)                                    ! SETVIEWPORTEXTEX
                dc%vp_ext = [real(s32(b, pos + 8)), real(s32(b, pos + 12))]
                dc%scaled = dc%map_mode == 7 .or. dc%map_mode == 8
            case (17)                                    ! SETMAPMODE
                dc%map_mode = int(u32(b, pos + 8))
                dc%scaled = dc%map_mode == 7 .or. dc%map_mode == 8
            case (12)                                    ! SETVIEWPORTORGEX
                dc%vp_org = [real(s32(b, pos + 8)), real(s32(b, pos + 12))]
            case (19)                                    ! SETPOLYFILLMODE
                dc%winding = u32(b, pos + 8) == 2
            case (27)                                    ! MOVETOEX
                dc%pos = [real(s32(b, pos + 8)), real(s32(b, pos + 12))]
                if (cv%in_path) call path_move(cv, dc, dc%pos)
            case (54)                                    ! LINETO
                call line_to(cv, dc, [real(s32(b, pos + 8)), real(s32(b, pos + 12))])
            case (33)                                    ! SAVEDC
                if (nsaved < size(saved)) then
                    nsaved = nsaved + 1
                    saved(nsaved) = dc
                end if
            case (34)                                    ! RESTOREDC
                if (nsaved > 0) then
                    dc = saved(nsaved)
                    nsaved = nsaved - 1
                end if
            case (35)                                    ! SETWORLDTRANSFORM
                dc%world = [(f32(b, pos + 8 + 4 * k), k = 0, 5)]
            case (36)                                    ! MODIFYWORLDTRANSFORM
                call modify_world(dc, [(f32(b, pos + 8 + 4 * k), k = 0, 5)], int(u32(b, pos + 32)))
            case (38)                                    ! CREATEPEN
                ih = int(u32(b, pos + 8))
                if (ih >= 0 .and. ih < MAX_OBJECTS) objects(ih + 1) = gdi_object_t(kind=1, &
                    color=colorref(b, pos + 24), null=u32(b, pos + 12) == 5, &
                    width=max(1.0, real(s32(b, pos + 16))))
            case (95)                                    ! EXTCREATEPEN
                ih = int(u32(b, pos + 8))
                if (ih >= 0 .and. ih < MAX_OBJECTS) objects(ih + 1) = gdi_object_t(kind=1, &
                    color=colorref(b, pos + 40), null=iand(u32(b, pos + 28), 15_int64) == 5, &
                    width=max(1.0, real(u32(b, pos + 32))))
            case (39)                                    ! CREATEBRUSHINDIRECT
                ih = int(u32(b, pos + 8))
                if (ih >= 0 .and. ih < MAX_OBJECTS) objects(ih + 1) = gdi_object_t(kind=2, &
                    color=colorref(b, pos + 16), null=u32(b, pos + 12) == 1)
            case (37)                                    ! SELECTOBJECT
                call select_object(dc, objects, u32(b, pos + 8))
            case (40)                                    ! DELETEOBJECT
                ih = int(u32(b, pos + 8))
                if (ih >= 0 .and. ih < MAX_OBJECTS) objects(ih + 1) = gdi_object_t()
            case (43)                                    ! RECTANGLE
                call rectangle(cv, dc, rect_at(b, pos + 8))
            case (42)                                    ! ELLIPSE
                call ellipse(cv, dc, rect_at(b, pos + 8))
            case (44)                                    ! ROUNDRECT
                call rectangle(cv, dc, rect_at(b, pos + 8))
            case (3, 4, 2, 5, 6)                         ! POLYGON, POLYLINE, POLYBEZIER(TO), POLYLINETO
                n = int(u32(b, pos + 24))
                if (pos + 28 + 8 * n - 1 > pos + rsize - 1) n = 0
                allocate (pts(2, n))
                do k = 1, n
                    pts(:, k) = [real(s32(b, pos + 28 + 8 * (k - 1))), real(s32(b, pos + 32 + 8 * (k - 1)))]
                end do
                call poly(cv, dc, kind, pts)
                deallocate (pts)
            case (86, 87, 85, 88, 89)                    ! the same with 16-bit points
                n = int(u32(b, pos + 24))
                if (pos + 28 + 4 * n - 1 > pos + rsize - 1) n = 0
                allocate (pts(2, n))
                do k = 1, n
                    pts(:, k) = [real(s16(b, pos + 28 + 4 * (k - 1))), real(s16(b, pos + 30 + 4 * (k - 1)))]
                end do
                call poly(cv, dc, kind - 83, pts)
                deallocate (pts)
            case (8, 7, 91, 90)                          ! POLYPOLYGON(16), POLYPOLYLINE(16)
                cnt = int(u32(b, pos + 24))
                total = int(u32(b, pos + 28))
                call poly_poly(cv, dc, b, pos, cnt, total, kind == 91 .or. kind == 90, &
                    kind == 8 .or. kind == 91)
            case (59)                                    ! BEGINPATH
                cv%in_path = .true.
                cv%np = 0
                cv%nf = 0
            case (60)                                    ! ENDPATH
                cv%in_path = .false.
            case (61)                                    ! CLOSEFIGURE
                continue
            case (62, 63, 64)                            ! FILLPATH, STROKEANDFILLPATH, STROKEPATH
                call finish_path(cv, dc, kind /= 64, kind /= 62)
            case (81)                                    ! STRETCHDIBITS
                call stretch_dib(cv, dc, b, pos, rsize, emf=.true.)
            case (82)                                    ! EXTCREATEFONTINDIRECTW
                ih = int(u32(b, pos + 8))
                if (ih >= 0 .and. ih < MAX_OBJECTS) objects(ih + 1) = gdi_object_t(kind=4, &
                    height=real(s32(b, pos + 12)), escapement=s32(b, pos + 20), weight=s32(b, pos + 28), &
                    italic=u8(b, pos + 32) /= 0, &
                    charset=u8(b, pos + 35), face=utf16_text(b, pos + 40, 32))
            case (24)                                    ! SETTEXTCOLOR
                dc%text_color = colorref(b, pos + 8)
            case (22)                                    ! SETTEXTALIGN
                dc%text_align = int(u32(b, pos + 8))
            case (83, 84)                                ! EXTTEXTOUTA, EXTTEXTOUTW
                call emf_text(cv, dc, b, pos, rsize, kind == 84)
            case default
                continue
            end select
            pos = pos + rsize
        end do
        call canvas_close(cv, img)
        status = IMG_OK
    end subroutine emf_draw

    ! --- WMF ---------------------------------------------------------------

    subroutine wmf_draw(b, img, status, side)
        integer(int8), intent(in) :: b(:)
        type(image_t), intent(out) :: img
        integer, intent(out) :: status
        integer, intent(in) :: side
        type(canvas_t) :: cv
        type(dc_t) :: dc, saved(16)
        type(gdi_object_t) :: objects(MAX_OBJECTS)
        integer :: pos, words, fn, n, k, nsaved, slot, cnt, total, q
        real :: l, t, r, bt
        real, allocatable :: pts(:, :)
        integer, allocatable :: counts(:)
        status = IMG_ERR_CORRUPT
        pos = 1
        l = 0.0
        t = 0.0
        r = 0.0
        bt = 0.0
        if (u32(b, 1) == int(z'9AC6CDD7', int64)) then
            l = real(s16(b, 7))
            t = real(s16(b, 9))
            r = real(s16(b, 11))
            bt = real(s16(b, 13))
            pos = 23
        end if
        pos = pos + 2 * u16(b, pos + 2)                  ! header size in words
        dc%pen = gdi_object_t(kind=1, color=0, width=1.0)
        dc%brush = gdi_object_t(kind=2, color=int(z'FFFFFF'))
        ! without a placeable header the window decides the frame
        if (r <= l .or. bt <= t) call wmf_window(b, pos, l, t, r, bt)
        if (r <= l .or. bt <= t) return
        call canvas_open(cv, min(l, r), min(t, bt), max(l, r), max(t, bt), side)
        dc%win_org = [l, t]
        dc%win_ext = [r - l, bt - t]
        dc%vp_org = [l, t]
        dc%vp_ext = [r - l, bt - t]
        nsaved = 0
        do while (pos + 5 <= size(b))
            words = int(u32(b, pos))
            fn = u16(b, pos + 4)
            if (words < 3 .or. pos + 2 * words - 1 > size(b)) exit
            select case (fn)
            case (0)
                exit
            case (int(z'020B'))                          ! SETWINDOWORG (y, x)
                dc%win_org = [real(s16(b, pos + 8)), real(s16(b, pos + 6))]
            case (int(z'020C'))                          ! SETWINDOWEXT (y, x)
                dc%win_ext = [real(s16(b, pos + 8)), real(s16(b, pos + 6))]
            case (int(z'0106'))                          ! SETPOLYFILLMODE
                dc%winding = u16(b, pos + 6) == 2
            case (int(z'0214'))                          ! MOVETO (y, x)
                dc%pos = [real(s16(b, pos + 8)), real(s16(b, pos + 6))]
            case (int(z'0213'))                          ! LINETO (y, x)
                call line_to(cv, dc, [real(s16(b, pos + 8)), real(s16(b, pos + 6))])
            case (int(z'001E'))                          ! SAVEDC
                if (nsaved < size(saved)) then
                    nsaved = nsaved + 1
                    saved(nsaved) = dc
                end if
            case (int(z'0127'))                          ! RESTOREDC
                if (nsaved > 0) then
                    dc = saved(nsaved)
                    nsaved = nsaved - 1
                end if
            case (int(z'02FA'))                          ! CREATEPENINDIRECT
                slot = free_slot(objects)
                if (slot > 0) objects(slot) = gdi_object_t(kind=1, color=colorref(b, pos + 12), &
                    null=u16(b, pos + 6) == 5, width=max(1.0, real(s16(b, pos + 8))))
            case (int(z'02FC'))                          ! CREATEBRUSHINDIRECT
                slot = free_slot(objects)
                if (slot > 0) objects(slot) = gdi_object_t(kind=2, color=colorref(b, pos + 8), &
                    null=u16(b, pos + 6) == 1)
            case (int(z'02FB'))                          ! CREATEFONTINDIRECT
                slot = free_slot(objects)
                if (slot > 0) objects(slot) = gdi_object_t(kind=4, height=real(s16(b, pos + 6)), &
                    escapement=s16(b, pos + 10), weight=s16(b, pos + 14), italic=u8(b, pos + 16) /= 0, charset=u8(b, pos + 19), &
                    face=byte_text(b, pos + 24, min(32, 2 * words - 24)))
            case (int(z'0209'))                          ! SETTEXTCOLOR
                dc%text_color = colorref(b, pos + 6)
            case (int(z'012E'))                          ! SETTEXTALIGN
                dc%text_align = u16(b, pos + 6)
            case (int(z'0521'))                          ! TEXTOUT
                n = u16(b, pos + 6)
                q = pos + 8 + 2 * ((n + 1) / 2)
                call draw_text(cv, dc, [real(s16(b, q + 2)), real(s16(b, q))], &
                    decode_bytes(b, pos + 8, n, text_kind(dc%font)), [real ::])
            case (int(z'0A32'))                          ! EXTTEXTOUT (y, x, count, options[, rect])
                call wmf_ext_text(cv, dc, b, pos, words)
            case (int(z'00F7'), int(z'01F9'), int(z'0142'), int(z'06FF'), int(z'00FB'))
                ! palettes, patterns, regions, fonts take a slot too
                slot = free_slot(objects)
                if (slot > 0) objects(slot) = gdi_object_t(kind=3)
            case (int(z'012D'))                          ! SELECTOBJECT
                call select_object(dc, objects, int(u16(b, pos + 6), int64))
            case (int(z'01F0'))                          ! DELETEOBJECT
                k = u16(b, pos + 6) + 1
                if (k >= 1 .and. k <= MAX_OBJECTS) objects(k) = gdi_object_t()
            case (int(z'041B'))                          ! RECTANGLE (b, r, t, l)
                call rectangle(cv, dc, [real(s16(b, pos + 12)), real(s16(b, pos + 10)), &
                    real(s16(b, pos + 8)), real(s16(b, pos + 6))])
            case (int(z'061C'))                          ! ROUNDRECT (h, w, b, r, t, l)
                call rectangle(cv, dc, [real(s16(b, pos + 16)), real(s16(b, pos + 14)), &
                    real(s16(b, pos + 12)), real(s16(b, pos + 10))])
            case (int(z'0418'))                          ! ELLIPSE (b, r, t, l)
                call ellipse(cv, dc, [real(s16(b, pos + 12)), real(s16(b, pos + 10)), &
                    real(s16(b, pos + 8)), real(s16(b, pos + 6))])
            case (int(z'0324'), int(z'0325'))            ! POLYGON, POLYLINE
                n = u16(b, pos + 6)
                if (pos + 8 + 4 * n - 1 > pos + 2 * words - 1) n = 0
                allocate (pts(2, n))
                do k = 1, n
                    pts(:, k) = [real(s16(b, pos + 8 + 4 * (k - 1))), real(s16(b, pos + 10 + 4 * (k - 1)))]
                end do
                call poly(cv, dc, merge(3, 4, fn == int(z'0324')), pts)
                deallocate (pts)
            case (int(z'0538'))                          ! POLYPOLYGON
                cnt = u16(b, pos + 6)
                allocate (counts(cnt))
                total = 0
                do k = 1, cnt
                    counts(k) = u16(b, pos + 8 + 2 * (k - 1))
                    total = total + counts(k)
                end do
                q = pos + 8 + 2 * cnt
                if (q + 4 * total - 1 <= pos + 2 * words - 1) then
                    allocate (pts(2, total))
                    do k = 1, total
                        pts(:, k) = [real(s16(b, q + 4 * (k - 1))), real(s16(b, q + 2 + 4 * (k - 1)))]
                    end do
                    call fill_figures(cv, dc, pts, counts)
                    deallocate (pts)
                end if
                deallocate (counts)
            case (int(z'0F43'))                          ! STRETCHDIB
                call stretch_dib(cv, dc, b, pos, 2 * words, emf=.false.)
            case (int(z'0B41'))                          ! DIBSTRETCHBLT
                call stretch_dib(cv, dc, b, pos, 2 * words, emf=.false., blt=.true.)
            case default
                continue
            end select
            pos = pos + 2 * words
        end do
        call canvas_close(cv, img)
        status = IMG_OK
    end subroutine wmf_draw

    subroutine wmf_window(b, start, l, t, r, bt)
        !! The first window origin and extent of a WMF without placeable header.
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: start
        real, intent(inout) :: l, t, r, bt
        integer :: pos, words, fn
        real :: org(2), ext(2)
        org = 0.0
        ext = 0.0
        pos = start
        do while (pos + 5 <= size(b))
            words = int(u32(b, pos))
            fn = u16(b, pos + 4)
            if (words < 3 .or. fn == 0) exit
            if (fn == int(z'020B')) org = [real(s16(b, pos + 8)), real(s16(b, pos + 6))]
            if (fn == int(z'020C')) then
                ext = [real(s16(b, pos + 8)), real(s16(b, pos + 6))]
                exit
            end if
            pos = pos + 2 * words
        end do
        l = org(1)
        t = org(2)
        r = org(1) + ext(1)
        bt = org(2) + ext(2)
    end subroutine wmf_window

    integer function free_slot(objects) result(k)
        type(gdi_object_t), intent(in) :: objects(:)
        do k = 1, size(objects)
            if (objects(k)%kind == 0) return
        end do
        k = 0
    end function free_slot

    ! --- state -------------------------------------------------------------

    subroutine select_object(dc, objects, handle)
        !! A created pen or brush, or a stock object (high bit set).
        type(dc_t), intent(inout) :: dc
        type(gdi_object_t), intent(in) :: objects(:)
        integer(int64), intent(in) :: handle
        integer :: k
        if (handle >= int(z'80000000', int64)) then
            select case (int(handle - int(z'80000000', int64)))
            case (0)
                dc%brush = gdi_object_t(kind=2, color=int(z'FFFFFF'))
            case (1)
                dc%brush = gdi_object_t(kind=2, color=int(z'C0C0C0'))
            case (2)
                dc%brush = gdi_object_t(kind=2, color=int(z'808080'))
            case (3)
                dc%brush = gdi_object_t(kind=2, color=int(z'404040'))
            case (4)
                dc%brush = gdi_object_t(kind=2, color=0)
            case (5)
                dc%brush = gdi_object_t(kind=2, null=.true.)
            case (6)
                dc%pen = gdi_object_t(kind=1, color=int(z'FFFFFF'), width=1.0)
            case (7)
                dc%pen = gdi_object_t(kind=1, color=0, width=1.0)
            case (8)
                dc%pen = gdi_object_t(kind=1, null=.true.)
            end select
            return
        end if
        k = int(handle) + 1
        if (k < 1 .or. k > size(objects)) return
        if (objects(k)%kind == 1) dc%pen = objects(k)
        if (objects(k)%kind == 2) dc%brush = objects(k)
        if (objects(k)%kind == 4) dc%font = objects(k)
    end subroutine select_object

    subroutine modify_world(dc, m, mode)
        type(dc_t), intent(inout) :: dc
        real, intent(in) :: m(6)
        integer, intent(in) :: mode
        real :: a(6)
        a = dc%world
        select case (mode)
        case (1)
            dc%world = [1.0, 0.0, 0.0, 1.0, 0.0, 0.0]
        case (2)                                         ! left multiply: m then world
            dc%world = compose(m, a)
        case (3)
            dc%world = compose(a, m)
        case (4)
            dc%world = m
        end select
    end subroutine modify_world

    pure function compose(p, q) result(r)
        !! The transform that applies p, then q (eM11 eM12 eM21 eM22 eDx eDy).
        real, intent(in) :: p(6), q(6)
        real :: r(6)
        r(1) = p(1) * q(1) + p(2) * q(3)
        r(2) = p(1) * q(2) + p(2) * q(4)
        r(3) = p(3) * q(1) + p(4) * q(3)
        r(4) = p(3) * q(2) + p(4) * q(4)
        r(5) = p(5) * q(1) + p(6) * q(3) + q(5)
        r(6) = p(5) * q(2) + p(6) * q(4) + q(6)
    end function compose

    function to_px(cv, dc, p) result(q)
        !! A logical point in canvas pixels (supersampled).
        type(canvas_t), intent(in) :: cv
        type(dc_t), intent(in) :: dc
        real, intent(in) :: p(2)
        real :: q(2), w(2)
        w = [dc%world(1) * p(1) + dc%world(3) * p(2) + dc%world(5), &
            dc%world(2) * p(1) + dc%world(4) * p(2) + dc%world(6)]
        if (dc%scaled) then
            w = (w - dc%win_org) * dc%vp_ext / sign(max(abs(dc%win_ext), 1.0e-6), dc%win_ext) + dc%vp_org
        end if
        q = (w - cv%dev0) * cv%scale
    end function to_px

    real function pen_px(cv, dc) result(wp)
        type(canvas_t), intent(in) :: cv
        type(dc_t), intent(in) :: dc
        real :: s
        s = 1.0
        if (dc%scaled) s = abs(dc%vp_ext(1) / max(abs(dc%win_ext(1)), 1.0e-6))
        wp = max(real(SS), dc%pen%width * s * cv%scale(1))
    end function pen_px

    ! --- drawing -----------------------------------------------------------

    subroutine canvas_open(cv, l, t, r, b, side)
        type(canvas_t), intent(out) :: cv
        real, intent(in) :: l, t, r, b
        integer, intent(in) :: side
        real :: s
        s = real(side) / max(r - l, b - t)
        cv%w = max(1, nint((r - l) * s)) * SS
        cv%h = max(1, nint((b - t) * s)) * SS
        allocate (cv%rgba(4, cv%w, cv%h))
        cv%rgba = 0.0
        cv%dev0 = [l, t]
        cv%scale = [real(cv%w) / (r - l), real(cv%h) / (b - t)]
        allocate (cv%path(2, 256), cv%starts(32))
    end subroutine canvas_open

    subroutine canvas_close(cv, img)
        !! Averaged down by SS, as straight-alpha RGBA bytes.
        type(canvas_t), intent(in) :: cv
        type(image_t), intent(out) :: img
        integer :: x, y
        real :: px(4)
        img%width = cv%w / SS
        img%height = cv%h / SS
        img%channels = 4
        allocate (img%pixels(4, img%width, img%height))
        do y = 1, img%height
            do x = 1, img%width
                px = sum(sum(cv%rgba(:, SS * (x - 1) + 1:SS * x, SS * (y - 1) + 1:SS * y), 3), 2) / &
                    real(SS * SS)
                if (px(4) > 0.0) px(1:3) = px(1:3) / px(4)
                img%pixels(:, x, y) = int(nint(255.0 * min(1.0, max(0.0, px))), int8)
            end do
        end do
    end subroutine canvas_close

    subroutine blend(cv, x, y, color)
        type(canvas_t), intent(inout) :: cv
        integer, intent(in) :: x, y, color
        if (x < 1 .or. y < 1 .or. x > cv%w .or. y > cv%h) return
        cv%rgba(:, x, y) = [real(iand(ishft(color, -16), 255)) / 255.0, &
            real(iand(ishft(color, -8), 255)) / 255.0, real(iand(color, 255)) / 255.0, 1.0]
    end subroutine blend

    subroutine fill_polygons(cv, pts, starts, nf, color, winding)
        !! Scanline fill of figures (pixel coordinates), even-odd or winding.
        type(canvas_t), intent(inout) :: cv
        real, intent(in) :: pts(:, :)
        integer, intent(in) :: starts(:), nf
        integer, intent(in) :: color
        logical, intent(in) :: winding
        real, allocatable :: xs(:)
        integer, allocatable :: dirs(:)
        integer :: y, f, k, a, z, n, i, j, x0, x1, acc, last
        real :: yc, ya, yb, xt
        integer :: di
        allocate (xs(size(pts, 2) + 4), dirs(size(pts, 2) + 4))
        do y = 1, cv%h
            yc = real(y) - 0.5
            n = 0
            do f = 1, nf
                a = starts(f)
                last = size(pts, 2)
                if (f < nf) last = starts(f + 1) - 1
                do k = a, last
                    z = k + 1
                    if (z > last) z = a
                    ya = pts(2, k)
                    yb = pts(2, z)
                    if (ya == yb) cycle
                    if ((yc >= min(ya, yb)) .and. (yc < max(ya, yb))) then
                        n = n + 1
                        if (n > size(xs)) then
                            xs = [xs, xs]
                            dirs = [dirs, dirs]
                        end if
                        xs(n) = pts(1, k) + (yc - ya) * (pts(1, z) - pts(1, k)) / (yb - ya)
                        dirs(n) = merge(1, -1, yb > ya)
                    end if
                end do
            end do
            if (n < 2) cycle
            do i = 2, n
                xt = xs(i)
                di = dirs(i)
                j = i - 1
                do while (j >= 1)
                    if (xs(j) <= xt) exit
                    xs(j + 1) = xs(j)
                    dirs(j + 1) = dirs(j)
                    j = j - 1
                end do
                xs(j + 1) = xt
                dirs(j + 1) = di
            end do
            acc = 0
            do i = 1, n - 1
                acc = acc + dirs(i)
                if (winding) then
                    if (acc == 0) cycle
                else
                    if (mod(i, 2) == 0) cycle
                end if
                x0 = max(1, nint(xs(i) + 0.5))
                x1 = min(cv%w, nint(xs(i + 1) - 0.5))
                do k = x0, x1
                    call blend(cv, k, y, color)
                end do
            end do
        end do
    end subroutine fill_polygons

    subroutine stroke(cv, dc, pts, closed)
        !! Pen lines along points (pixels) as quads of the pen's width.
        type(canvas_t), intent(inout) :: cv
        type(dc_t), intent(in) :: dc
        real, intent(in) :: pts(:, :)
        logical, intent(in) :: closed
        integer :: k, n, z
        real :: d(2), nrm(2), len, hw, quad(2, 4)
        integer :: one(1)
        if (dc%pen%null .or. size(pts, 2) < 2) return
        hw = 0.5 * pen_px(cv, dc)
        n = size(pts, 2)
        one(1) = 1
        do k = 1, merge(n, n - 1, closed)
            z = k + 1
            if (z > n) z = 1
            d = pts(:, z) - pts(:, k)
            len = sqrt(sum(d * d))
            if (len < 1.0e-6) cycle
            nrm = [-d(2), d(1)] / len * hw
            d = d / len * hw
            quad(:, 1) = pts(:, k) + nrm - d
            quad(:, 2) = pts(:, z) + nrm + d
            quad(:, 3) = pts(:, z) - nrm + d
            quad(:, 4) = pts(:, k) - nrm - d
            call fill_polygons(cv, quad, one, 1, dc%pen%color, .true.)
        end do
    end subroutine stroke

    subroutine poly(cv, dc, kind, pts)
        !! kind 3 polygon, 4 polyline, 2 Bezier, 5 Bezier from the current
        !! position, 6 polyline from the current position.
        type(canvas_t), intent(inout) :: cv
        type(dc_t), intent(inout) :: dc
        integer, intent(in) :: kind
        real, intent(in) :: pts(:, :)
        real, allocatable :: p(:, :), q(:, :)
        integer :: k, one(1)
        if (size(pts, 2) == 0) return
        select case (kind)
        case (2)
            p = bezier(pts)
        case (5)
            p = bezier(reshape([dc%pos, reshape(pts, [size(pts)])], [2, size(pts, 2) + 1]))
        case (6)
            p = reshape([dc%pos, reshape(pts, [size(pts)])], [2, size(pts, 2) + 1])
        case default
            p = pts
        end select
        if (kind == 5 .or. kind == 6) dc%pos = pts(:, size(pts, 2))
        if (cv%in_path) then
            do k = 1, size(p, 2)
                if (k == 1 .and. kind /= 5 .and. kind /= 6) then
                    call path_move(cv, dc, p(:, k))
                else
                    call path_add(cv, dc, p(:, k))
                end if
            end do
            return
        end if
        allocate (q(2, size(p, 2)))
        do k = 1, size(p, 2)
            q(:, k) = to_px(cv, dc, p(:, k))
        end do
        one(1) = 1
        if (kind == 3 .and. .not. dc%brush%null) &
            call fill_polygons(cv, q, one, 1, dc%brush%color, dc%winding)
        call stroke(cv, dc, q, kind == 3)
    end subroutine poly

    function bezier(c) result(p)
        !! Cubic Bezier segments (start, then 3 points each) as 8 lines each.
        real, intent(in) :: c(:, :)
        real, allocatable :: p(:, :)
        integer :: s, k, n
        real :: t, u
        n = (size(c, 2) - 1) / 3
        allocate (p(2, 1 + 8 * n))
        p(:, 1) = c(:, 1)
        do s = 0, n - 1
            do k = 1, 8
                t = real(k) / 8.0
                u = 1.0 - t
                p(:, 1 + 8 * s + k) = u**3 * c(:, 1 + 3 * s) + 3.0 * u * u * t * c(:, 2 + 3 * s) + &
                    3.0 * u * t * t * c(:, 3 + 3 * s) + t**3 * c(:, 4 + 3 * s)
            end do
        end do
    end function bezier

    subroutine poly_poly(cv, dc, b, pos, cnt, total, small, polygon)
        type(canvas_t), intent(inout) :: cv
        type(dc_t), intent(inout) :: dc
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: pos, cnt, total
        logical, intent(in) :: small, polygon
        integer, allocatable :: counts(:)
        real, allocatable :: pts(:, :)
        integer :: k, q, step, a
        if (cnt <= 0 .or. total <= 0 .or. cnt > 100000) return
        allocate (counts(cnt), pts(2, total))
        do k = 1, cnt
            counts(k) = int(u32(b, pos + 32 + 4 * (k - 1)))
        end do
        q = pos + 32 + 4 * cnt
        step = merge(4, 8, small)
        if (q + step * total - 1 > size(b)) return
        do k = 1, total
            if (small) then
                pts(:, k) = [real(s16(b, q + 4 * (k - 1))), real(s16(b, q + 2 + 4 * (k - 1)))]
            else
                pts(:, k) = [real(s32(b, q + 8 * (k - 1))), real(s32(b, q + 4 + 8 * (k - 1)))]
            end if
        end do
        if (polygon) then
            call fill_figures(cv, dc, pts, counts)
        else
            a = 1
            do k = 1, cnt
                call poly(cv, dc, 4, pts(:, a:a + counts(k) - 1))
                a = a + counts(k)
            end do
        end if
    end subroutine poly_poly

    subroutine fill_figures(cv, dc, pts, counts)
        !! Several polygons filled together and outlined.
        type(canvas_t), intent(inout) :: cv
        type(dc_t), intent(in) :: dc
        real, intent(in) :: pts(:, :)
        integer, intent(in) :: counts(:)
        real, allocatable :: q(:, :)
        integer, allocatable :: starts(:)
        integer :: k, a
        allocate (q(2, size(pts, 2)), starts(size(counts)))
        do k = 1, size(pts, 2)
            q(:, k) = to_px(cv, dc, pts(:, k))
        end do
        a = 1
        do k = 1, size(counts)
            starts(k) = a
            a = a + counts(k)
        end do
        if (.not. dc%brush%null) call fill_polygons(cv, q, starts, size(counts), dc%brush%color, dc%winding)
        a = 1
        do k = 1, size(counts)
            if (counts(k) > 1) call stroke(cv, dc, q(:, a:a + counts(k) - 1), .true.)
            a = a + counts(k)
        end do
    end subroutine fill_figures

    subroutine rectangle(cv, dc, r)
        type(canvas_t), intent(inout) :: cv
        type(dc_t), intent(inout) :: dc
        real, intent(in) :: r(4)                     ! left, top, right, bottom
        call poly(cv, dc, 3, reshape([r(1), r(2), r(3), r(2), r(3), r(4), r(1), r(4)], [2, 4]))
    end subroutine rectangle

    subroutine ellipse(cv, dc, r)
        type(canvas_t), intent(inout) :: cv
        type(dc_t), intent(inout) :: dc
        real, intent(in) :: r(4)
        real :: pts(2, 48), c(2), a(2)
        integer :: k
        c = [0.5 * (r(1) + r(3)), 0.5 * (r(2) + r(4))]
        a = [0.5 * abs(r(3) - r(1)), 0.5 * abs(r(4) - r(2))]
        do k = 1, 48
            pts(:, k) = c + a * [cos(0.1308997 * k), sin(0.1308997 * k)]
        end do
        call poly(cv, dc, 3, pts)
    end subroutine ellipse

    subroutine line_to(cv, dc, p)
        type(canvas_t), intent(inout) :: cv
        type(dc_t), intent(inout) :: dc
        real, intent(in) :: p(2)
        real :: q(2, 2)
        if (cv%in_path) then
            call path_add(cv, dc, p)
        else
            q(:, 1) = to_px(cv, dc, dc%pos)
            q(:, 2) = to_px(cv, dc, p)
            call stroke(cv, dc, q, .false.)
        end if
        dc%pos = p
    end subroutine line_to

    subroutine path_move(cv, dc, p)
        type(canvas_t), intent(inout) :: cv
        type(dc_t), intent(in) :: dc
        real, intent(in) :: p(2)
        if (cv%nf == size(cv%starts)) cv%starts = [cv%starts, cv%starts]
        cv%nf = cv%nf + 1
        cv%starts(cv%nf) = cv%np + 1
        call path_add(cv, dc, p)
    end subroutine path_move

    subroutine path_add(cv, dc, p)
        type(canvas_t), intent(inout) :: cv
        type(dc_t), intent(in) :: dc
        real, intent(in) :: p(2)
        real, allocatable :: grown(:, :)
        if (cv%nf == 0) then
            cv%nf = 1
            cv%starts(1) = cv%np + 1
        end if
        if (cv%np == size(cv%path, 2)) then
            allocate (grown(2, 2 * cv%np))
            grown(:, 1:cv%np) = cv%path(:, 1:cv%np)
            call move_alloc(grown, cv%path)
        end if
        cv%np = cv%np + 1
        cv%path(:, cv%np) = to_px(cv, dc, p)
    end subroutine path_add

    subroutine finish_path(cv, dc, fill, outline)
        type(canvas_t), intent(inout) :: cv
        type(dc_t), intent(in) :: dc
        logical, intent(in) :: fill, outline
        integer :: f, a, z
        if (cv%np == 0) return
        if (fill .and. .not. dc%brush%null) &
            call fill_polygons(cv, cv%path(:, 1:cv%np), cv%starts(1:cv%nf), cv%nf, dc%brush%color, dc%winding)
        if (outline) then
            do f = 1, cv%nf
                a = cv%starts(f)
                z = cv%np
                if (f < cv%nf) z = cv%starts(f + 1) - 1
                call stroke(cv, dc, cv%path(:, a:z), .false.)
            end do
        end if
        cv%np = 0
        cv%nf = 0
    end subroutine finish_path

    subroutine stretch_dib(cv, dc, b, pos, rsize, emf, blt)
        !! A device-independent bitmap (1, 4, 8, 24 or 32 bits, uncompressed)
        !! stretched into its destination rectangle.
        type(canvas_t), intent(inout) :: cv
        type(dc_t), intent(in) :: dc
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: pos, rsize
        logical, intent(in) :: emf
        logical, intent(in), optional :: blt
        integer :: hdr, bits, w, h, bpp, ncolors, stride, x, y, sx, sy, pix, idx, comp
        real :: dst(4), p0(2), p1(2)
        integer :: palette(256)
        if (emf) then
            dst = [real(s32(b, pos + 24)), real(s32(b, pos + 28)), &
                real(s32(b, pos + 24) + s32(b, pos + 72)), real(s32(b, pos + 28) + s32(b, pos + 76))]
            hdr = pos + int(u32(b, pos + 48))
            bits = pos + int(u32(b, pos + 56))
        else
            if (present(blt)) then
                dst = [real(s16(b, pos + 24)), real(s16(b, pos + 22)), &
                    real(s16(b, pos + 24) + s16(b, pos + 20)), real(s16(b, pos + 22) + s16(b, pos + 18))]
                hdr = pos + 26
            else
                dst = [real(s16(b, pos + 26)), real(s16(b, pos + 24)), &
                    real(s16(b, pos + 26) + s16(b, pos + 22)), real(s16(b, pos + 24) + s16(b, pos + 20))]
                hdr = pos + 28
            end if
            bits = 0
        end if
        if (hdr + 40 > size(b)) return
        w = s32(b, hdr + 4)
        h = s32(b, hdr + 8)
        bpp = u16(b, hdr + 14)
        comp = int(u32(b, hdr + 16))
        if (w <= 0 .or. h == 0 .or. comp /= 0) return
        ncolors = int(u32(b, hdr + 32))
        if (ncolors == 0 .and. bpp <= 8) ncolors = 2**bpp
        if (bpp > 8) ncolors = 0
        do idx = 1, min(ncolors, 256)
            palette(idx) = 65536 * u8(b, hdr + 40 + 4 * (idx - 1) + 2) + &
                256 * u8(b, hdr + 40 + 4 * (idx - 1) + 1) + u8(b, hdr + 40 + 4 * (idx - 1))
        end do
        if (bits == 0) bits = hdr + int(u32(b, hdr)) + 4 * ncolors
        stride = 4 * ((w * bpp + 31) / 32)
        if (bits + stride * abs(h) - 1 > size(b)) return
        p0 = to_px(cv, dc, dst(1:2))
        p1 = to_px(cv, dc, dst(3:4))
        do y = max(1, nint(min(p0(2), p1(2))) + 1), min(cv%h, nint(max(p0(2), p1(2))))
            sy = int((real(y) - 0.5 - min(p0(2), p1(2))) / abs(p1(2) - p0(2)) * abs(h))
            sy = max(0, min(abs(h) - 1, sy))
            if (h > 0) sy = abs(h) - 1 - sy
            do x = max(1, nint(min(p0(1), p1(1))) + 1), min(cv%w, nint(max(p0(1), p1(1))))
                sx = int((real(x) - 0.5 - min(p0(1), p1(1))) / abs(p1(1) - p0(1)) * w)
                sx = max(0, min(w - 1, sx))
                select case (bpp)
                case (24, 32)
                    idx = bits + sy * stride + sx * (bpp / 8)
                    pix = 65536 * u8(b, idx + 2) + 256 * u8(b, idx + 1) + u8(b, idx)
                case (8)
                    pix = palette(min(256, u8(b, bits + sy * stride + sx) + 1))
                case (4)
                    idx = u8(b, bits + sy * stride + sx / 2)
                    if (mod(sx, 2) == 0) then
                        idx = ishft(idx, -4)
                    else
                        idx = iand(idx, 15)
                    end if
                    pix = palette(idx + 1)
                case (1)
                    idx = iand(ishft(u8(b, bits + sy * stride + sx / 8), -(7 - mod(sx, 8))), 1)
                    pix = palette(idx + 1)
                case default
                    return
                end select
                call blend(cv, x, y, pix)
            end do
        end do
    end subroutine stretch_dib

    ! --- text --------------------------------------------------------------

    subroutine wmf_ext_text(cv, dc, b, pos, words)
        !! META_EXTTEXTOUT: y, x, count, options, the rectangle where the
        !! options clip or fill, the string and, where the record holds them,
        !! the advances of its characters.
        type(canvas_t), intent(inout) :: cv
        type(dc_t), intent(inout) :: dc
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: pos, words
        integer :: n, opts, at, k, nd
        real, allocatable :: dx(:)
        n = u16(b, pos + 10)
        opts = u16(b, pos + 12)
        at = pos + 14
        if (iand(opts, 6) /= 0) at = at + 8                ! ETO_OPAQUE, ETO_CLIPPED
        if (at + n - 1 > pos + 2 * words - 1) return
        nd = (pos + 2 * words - (at + 2 * ((n + 1) / 2))) / 2
        allocate (dx(0))
        if (nd >= n) dx = [(real(s16(b, at + 2 * ((n + 1) / 2) + 2 * k)), k = 0, n - 1)]
        call draw_text(cv, dc, [real(s16(b, pos + 8)), real(s16(b, pos + 6))], &
            decode_bytes(b, at, n, text_kind(dc%font)), dx)
    end subroutine wmf_ext_text

    subroutine emf_text(cv, dc, b, pos, rsize, wide)
        !! EMR_EXTTEXTOUTA/W: the EMRTEXT after bounds, graphics mode and
        !! scales: reference point, length, string offset, options, rectangle
        !! and the advances' offset (pairs of x and y with ETO_PDY).
        type(canvas_t), intent(inout) :: cv
        type(dc_t), intent(inout) :: dc
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: pos, rsize
        logical, intent(in) :: wide
        integer :: n, off_s, off_dx, opts, k, stride
        real, allocatable :: dx(:)
        character(len=:), allocatable :: s
        n = int(u32(b, pos + 44))
        off_s = int(u32(b, pos + 48))
        opts = int(u32(b, pos + 52))
        off_dx = int(u32(b, pos + 72))
        if (n <= 0 .or. off_s <= 0 .or. off_s + n * merge(2, 1, wide) > rsize) return
        if (wide) then
            s = utf16_text(b, pos + off_s, n)
            s = symbol_text(s, dc%font)
        else
            s = decode_bytes(b, pos + off_s, n, text_kind(dc%font))
        end if
        stride = 1
        if (iand(opts, int(z'2000')) /= 0) stride = 2   ! ETO_PDY
        allocate (dx(0))
        if (off_dx > 0 .and. off_dx + 4 * stride * n <= rsize) &
            dx = [(real(s32(b, pos + off_dx + 4 * stride * k)), k = 0, n - 1)]
        call draw_text(cv, dc, [real(s32(b, pos + 36)), real(s32(b, pos + 40))], s, dx)
    end subroutine emf_text

    subroutine draw_text(cv, dc, ref, text, dx)
        !! `text` at the reference point `ref` (logical units) aligned by the
        !! text alignment, each character at its advance `dx` where given.
        type(canvas_t), intent(inout) :: cv
        type(dc_t), intent(inout) :: dc
        real, intent(in) :: ref(2), dx(:)
        character(*), intent(in) :: text
        real, allocatable :: cov(:, :)
        integer :: left, top, k, i, next
        real :: o(2), sx(2), h, adv, asc, total, x, y, ang
        character(len=:), allocatable :: face
        if (.not. associated(text_hook) .or. len(text) == 0) return
        o = to_px(cv, dc, ref)
        if (iand(dc%text_align, 1) /= 0) o = to_px(cv, dc, dc%pos)      ! TA_UPDATECP
        sx = to_px(cv, dc, ref + [1.0, 1.0]) - to_px(cv, dc, ref)
        h = dc%font%height * abs(sx(2))
        if (abs(h) < 0.5) h = -12.0 * real(SS)
        face = trim(dc%font%face)
        ! Symbol's and MT Extra's characters are drawn as Unicode
        if (dc%font%charset == 2 .or. face == "Symbol" .or. face == "MT Extra") face = "Times New Roman"
        call text_hook(face, h, dc%font%weight, dc%font%italic, text, cov, left, top, adv, asc)
        total = adv
        if (size(dx) > 0) total = sum(dx) * abs(sx(1))
        ! x along the text from the reference point, y down from it
        x = 0.0
        select case (iand(dc%text_align, 6))
        case (2)
            x = -total
        case (6)
            x = -0.5 * total
        end select
        y = 0.0
        select case (iand(dc%text_align, 24))
        case (0)
            y = asc
        case (8)
            y = -0.25 * asc
        end select
        if (iand(dc%text_align, 1) /= 0) dc%pos = dc%pos + [total / max(abs(sx(1)), 1.0e-6), 0.0]
        ! the escapement turns the text counterclockwise by tenths of a degree
        ang = real(dc%font%escapement) * 3.14159265 / 1800.0
        if (size(dx) == 0 .or. dc%font%escapement /= 0) then
            call put(cov, left, top)
            return
        end if
        i = 1
        k = 0
        do while (i <= len(text))
            next = i + 1
            do while (next <= len(text))
                if (iand(iachar(text(next:next)), 192) /= 128) exit
                next = next + 1
            end do
            k = k + 1
            call text_hook(face, h, dc%font%weight, dc%font%italic, text(i:next - 1), cov, left, top, adv, asc)
            call put(cov, left, top)
            if (k <= size(dx)) x = x + dx(k) * abs(sx(1))
            i = next
        end do
    contains
        subroutine put(c, l, t)
            !! Coverage c, its top left pixel l right of and t above the pen,
            !! turned about the reference point, each canvas pixel taking the
            !! coverage it falls on.
            real, intent(in) :: c(:, :)
            integer, intent(in) :: l, t
            integer :: ii, jj, px, py, px0, px1, py0, py1
            real :: a, col(3), cs, sn, u, v, corner(2, 4)
            col = [real(iand(ishft(dc%text_color, -16), 255)), real(iand(ishft(dc%text_color, -8), 255)), &
                real(iand(dc%text_color, 255))] / 255.0
            cs = cos(ang)
            sn = sin(ang)
            ! the box of the coverage on the canvas
            corner(:, 1) = [x + l, y - t]
            corner(:, 2) = [x + l + size(c, 1), y - t]
            corner(:, 3) = [x + l, y - t + size(c, 2)]
            corner(:, 4) = [x + l + size(c, 1), y - t + size(c, 2)]
            px0 = floor(o(1) + minval(corner(1, :) * cs + corner(2, :) * sn)) - 1
            px1 = ceiling(o(1) + maxval(corner(1, :) * cs + corner(2, :) * sn)) + 1
            py0 = floor(o(2) + minval(-corner(1, :) * sn + corner(2, :) * cs)) - 1
            py1 = ceiling(o(2) + maxval(-corner(1, :) * sn + corner(2, :) * cs)) + 1
            do py = max(1, py0), min(cv%h, py1)
                do px = max(1, px0), min(cv%w, px1)
                    ! back into text coordinates: the pixel's centre
                    u = (real(px) - 0.5 - o(1)) * cs - (real(py) - 0.5 - o(2)) * sn
                    v = (real(px) - 0.5 - o(1)) * sn + (real(py) - 0.5 - o(2)) * cs
                    ii = floor(u - x - l) + 1
                    jj = floor(v - y + t) + 1
                    if (ii < 1 .or. jj < 1 .or. ii > size(c, 1) .or. jj > size(c, 2)) cycle
                    a = min(1.0, max(0.0, c(ii, jj)))
                    if (a <= 0.0) cycle
                    cv%rgba(1:3, px, py) = col * a + cv%rgba(1:3, px, py) * (1.0 - a)
                    cv%rgba(4, px, py) = a + cv%rgba(4, px, py) * (1.0 - a)
                end do
            end do
        end subroutine put
    end subroutine draw_text

    function byte_text(b, at, n) result(s)
        !! A zero-ended string of at most n bytes.
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at, n
        character(len=:), allocatable :: s
        integer :: k
        s = ""
        do k = 0, n - 1
            if (u8(b, at + k) == 0) exit
            s = s // achar(u8(b, at + k))
        end do
    end function byte_text

    function utf16_text(b, at, n) result(s)
        !! At most n UTF-16LE units, up to a zero, as UTF-8.
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at, n
        character(len=:), allocatable :: s
        integer :: k, c, lo
        s = ""
        k = 0
        do while (k < n)
            c = u16(b, at + 2 * k)
            if (c == 0) exit
            if (c >= int(z'D800') .and. c < int(z'DC00') .and. k + 1 < n) then
                lo = u16(b, at + 2 * k + 2)
                c = 65536 + (c - int(z'D800')) * 1024 + (lo - int(z'DC00'))
                k = k + 1
            end if
            s = s // utf8(c)
            k = k + 1
        end do
    end function utf16_text

    logical function symbolic(font)
        !! The font is Symbol or has its character set (SYMBOL_CHARSET).
        type(gdi_object_t), intent(in) :: font
        symbolic = font%charset == 2 .or. trim(font%face) == "Symbol"
    end function symbolic

    integer function text_kind(font) result(k)
        !! The encoding of a font's text: 0 Windows-1252, 1 Symbol, 2 MT Extra
        !! (MathType's and Equation Editor's symbols).
        type(gdi_object_t), intent(in) :: font
        k = 0
        if (symbolic(font)) k = 1
        if (trim(font%face) == "MT Extra") k = 2
    end function text_kind

    function decode_bytes(b, at, n, kind) result(s)
        !! n bytes of text in Windows-1252, Symbol's or MT Extra's encoding
        !! (kind 0, 1, 2).
        integer(int8), intent(in) :: b(:)
        integer, intent(in) :: at, n, kind
        character(len=:), allocatable :: s
        integer :: k, c
        integer, parameter :: CP1252(128:159) = [8364, 129, 8218, 402, 8222, 8230, 8224, 8225, 710, 8240, &
            352, 8249, 338, 141, 381, 143, 144, 8216, 8217, 8220, 8221, 8226, 8211, 8212, 732, 8482, 353, &
            8250, 339, 157, 382, 376]
        s = ""
        do k = 0, n - 1
            c = u8(b, at + k)
            if (kind == 2) then
                c = mt_extra_char(c)
            else if (kind == 1) then
                c = symbol_char(c)
            else if (c >= 128 .and. c <= 159) then
                c = CP1252(c)
            end if
            s = s // utf8(c)
        end do
    end function decode_bytes

    function symbol_text(s, font) result(t)
        !! Wide text of the Symbol font, which places its characters at
        !! U+F020 to U+F0FF or at their byte codes, in Unicode.
        character(*), intent(in) :: s
        type(gdi_object_t), intent(in) :: font
        character(len=:), allocatable :: t
        integer :: i, c, next
        if (text_kind(font) == 0) then
            t = s
            return
        end if
        t = ""
        i = 1
        do while (i <= len(s))
            next = i
            c = cp_at(s, next)
            if (c >= int(z'F020') .and. c <= int(z'F0FF')) c = c - int(z'F000')
            if (c < 256) then
                if (text_kind(font) == 2) then
                    c = mt_extra_char(c)
                else
                    c = symbol_char(c)
                end if
            end if
            t = t // utf8(c)
            i = next
        end do
    end function symbol_text

    integer function cp_at(s, i) result(c)
        character(*), intent(in) :: s
        integer, intent(inout) :: i
        integer :: b0, n, k
        b0 = iachar(s(i:i))
        if (b0 < 128) then
            n = 0
            c = b0
        else if (b0 >= 240) then
            n = 3
            c = iand(b0, 7)
        else if (b0 >= 224) then
            n = 2
            c = iand(b0, 15)
        else
            n = 1
            c = iand(b0, 31)
        end if
        do k = 1, n
            if (i + k > len(s)) exit
            c = c * 64 + iand(iachar(s(i + k:i + k)), 63)
        end do
        i = i + n + 1
    end function cp_at

    integer function mt_extra_char(c) result(u)
        !! The Unicode character of byte c in MathType's MT Extra font, as its
        !! glyphs show them (accents, arrows, dots and operators).
        integer, intent(in) :: c
        select case (c)
        case (35)
            u = 715      ! grave accent above
        case (36)
            u = 710      ! circumflex
        case (37)
            u = 732      ! tilde
        case (38)
            u = 729      ! dot above
        case (40)
            u = 8255     ! undertie
        case (41)
            u = 8256     ! tie above
        case (60)
            u = 9665     ! white left triangle
        case (62)
            u = 9655     ! white right triangle
        case (67)
            u = 8720     ! coproduct
        case (68)
            u = 411      ! lambda with stroke
        case (73)
            u = 8898     ! n-ary intersection
        case (75)
            u = 8230     ! ellipsis on the baseline
        case (76)
            u = 8943     ! midline ellipsis
        case (77)
            u = 8942     ! vertical ellipsis
        case (78)
            u = 8944     ! up right diagonal ellipsis
        case (79)
            u = 8945     ! down right diagonal ellipsis
        case (81)
            u = 8757     ! because
        case (85)
            u = 8899     ! n-ary union
        case (96)
            u = 8245     ! reversed prime
        case (97)
            u = 8614     ! maps to
        case (98)
            u = 8597     ! up down arrow
        case (99)
            u = 8661     ! up down double arrow
        case (102)
            u = 8827     ! succeeds
        case (104)
            u = 8463     ! h bar
        case (108)
            u = 8467     ! script l
        case (109)
            u = 8723     ! minus-or-plus
        case (111)
            u = 8728     ! ring operator
        case (112)
            u = 8826     ! precedes
        case (114)
            u = 8594     ! vector arrow
        case (115)
            u = 8592     ! left arrow
        case (116)
            u = 8596     ! left right arrow
        case (117)
            u = 175      ! bar accent
        case (118)
            u = 8640     ! right harpoon
        case (119)
            u = 8636     ! left harpoon
        case (32)
            u = 32
        case default
            u = c
        end select
    end function mt_extra_char

    integer function symbol_char(c) result(u)
        !! The Unicode character of byte c in Adobe's Symbol encoding.
        integer, intent(in) :: c
        integer, parameter :: UPPER(65:90) = [913, 914, 935, 916, 917, 934, 915, 919, 921, 977, 922, 923, &
            924, 925, 927, 928, 920, 929, 931, 932, 933, 962, 937, 926, 936, 918]
        integer, parameter :: LOWER(97:122) = [945, 946, 967, 948, 949, 966, 947, 951, 953, 981, 954, 955, &
            956, 957, 959, 960, 952, 961, 963, 964, 965, 982, 969, 958, 968, 950]
        integer, parameter :: HIGH(160:254) = [8364, 978, 8242, 8804, 8260, 8734, 402, 9827, 9830, 9829, &
            9824, 8596, 8592, 8593, 8594, 8595, 176, 177, 8243, 8805, 215, 8733, 8706, 8226, 247, 8800, &
            8801, 8776, 8230, 9168, 9135, 8629, 8501, 8465, 8476, 8472, 8855, 8853, 8709, 8745, 8746, &
            8835, 8839, 8836, 8834, 8838, 8712, 8713, 8736, 8711, 174, 169, 8482, 8719, 8730, 8901, 172, &
            8743, 8744, 8660, 8656, 8657, 8658, 8659, 9674, 9001, 174, 169, 8482, 8721, 9115, 9116, 9117, &
            9121, 9122, 9123, 9127, 9128, 9129, 9130, 63743, 9002, 8747, 8992, 9134, 8993, 9118, 9119, &
            9120, 9124, 9125, 9126, 9131, 9132, 9133]
        u = c
        select case (c)
        case (65:90)
            u = UPPER(c)
        case (97:122)
            u = LOWER(c)
        case (160:254)
            u = HIGH(c)
        case (34)
            u = 8704
        case (36)
            u = 8707
        case (39)
            u = 8715
        case (42)
            u = 8727
        case (45)
            u = 8722
        case (64)
            u = 8773
        case (92)
            u = 8756
        case (94)
            u = 8869
        case (96)
            u = 8254
        case (126)
            u = 8764
        end select
    end function symbol_char

    function utf8(u) result(s)
        integer, intent(in) :: u
        character(len=:), allocatable :: s
        if (u < 128) then
            s = achar(u)
        else if (u < 2048) then
            s = achar(192 + u / 64) // achar(128 + mod(u, 64))
        else if (u < 65536) then
            s = achar(224 + u / 4096) // achar(128 + mod(u / 64, 64)) // achar(128 + mod(u, 64))
        else
            s = achar(240 + u / 262144) // achar(128 + mod(u / 4096, 64)) // &
                achar(128 + mod(u / 64, 64)) // achar(128 + mod(u, 64))
        end if
    end function utf8

end module fortimg_metafile
