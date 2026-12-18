module fortimg
    !! PNG and JPEG images in Fortran, decoded and encoded, and GIF, BMP,
    !! TIFF, EMF and WMF decoded.
    use iso_fortran_env, only: int8
    use fortimg_image, only: image_t, image_convert, image_orient, IMG_OK, IMG_ERR_FORMAT, &
        IMG_ERR_CORRUPT, IMG_ERR_UNSUPPORTED
    use fortimg_png, only: png_decode, png_encode, is_png
    use fortimg_jpeg, only: jpeg_decode, jpeg_exif_orientation, is_jpeg
    use fortimg_jpeg_encode, only: jpeg_encode
    use fortimg_metafile, only: is_emf, is_wmf, metafile_decode, metafile_set_text, metafile_text_i
    use fortimg_gif, only: is_gif, gif_decode, is_bmp, bmp_decode
    use fortimg_gif_encode, only: gif_encode
    use fortimg_tiff, only: is_tiff, tiff_decode
    implicit none
    private
    public :: image_t, image_convert, image_orient, image_decode
    public :: png_decode, png_encode, is_png, jpeg_decode, jpeg_encode, jpeg_exif_orientation, is_jpeg
    public :: IMG_OK, IMG_ERR_FORMAT, IMG_ERR_CORRUPT, IMG_ERR_UNSUPPORTED
    public :: is_emf, is_wmf, metafile_decode, metafile_set_text, metafile_text_i, is_gif, gif_decode, is_bmp, bmp_decode, gif_encode
    public :: is_tiff, tiff_decode

contains

    subroutine image_decode(bytes, img, status, upright)
        !! A PNG, JPEG, GIF, BMP, TIFF, EMF or WMF file by its signature. With `upright`, a
        !! JPEG's EXIF orientation is applied, so the image is as a viewer
        !! shows it. Metafiles are drawn at most 1024 pixels on their longer side.
        integer(int8), intent(in) :: bytes(:)
        type(image_t), intent(out) :: img
        integer, intent(out) :: status
        logical, intent(in), optional :: upright
        if (is_png(bytes)) then
            call png_decode(bytes, img, status)
        else if (is_jpeg(bytes)) then
            call jpeg_decode(bytes, img, status)
            if (status /= IMG_OK) return
            if (present(upright)) then
                if (upright) call image_orient(img, jpeg_exif_orientation(bytes))
            end if
        else if (is_emf(bytes) .or. is_wmf(bytes)) then
            call metafile_decode(bytes, img, status)
        else if (is_gif(bytes)) then
            call gif_decode(bytes, img, status)
        else if (is_bmp(bytes)) then
            call bmp_decode(bytes, img, status)
        else if (is_tiff(bytes)) then
            call tiff_decode(bytes, img, status)
        else
            status = IMG_ERR_FORMAT
        end if
    end subroutine image_decode

end module fortimg
