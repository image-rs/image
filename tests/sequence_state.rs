//! Sequence state: how many images a decoder says remain, against how many
//! it has actually yielded. The fuzz targets decode one image from memory,
//! so they never ask a decoder for a second one.

/// Two 2x1 planar RGB8 pages (red/green, then blue/white), uncompressed.
/// Verified as a valid two-page file with Pillow before it was embedded.
#[cfg(feature = "tiff")]
const TWO_PAGE_PLANAR: &[u8] = &[
    73, 73, 42, 0, 8, 0, 0, 0, 10, 0, 0, 1, 4, 0, 1, 0, 0, 0, 2, 0, 0, 0, 1, 1, 4, 0, 1, 0, 0, 0,
    1, 0, 0, 0, 2, 1, 3, 0, 3, 0, 0, 0, 134, 0, 0, 0, 3, 1, 3, 0, 1, 0, 0, 0, 1, 0, 0, 0, 6, 1, 3,
    0, 1, 0, 0, 0, 2, 0, 0, 0, 17, 1, 4, 0, 3, 0, 0, 0, 142, 0, 0, 0, 21, 1, 3, 0, 1, 0, 0, 0, 3,
    0, 0, 0, 22, 1, 4, 0, 1, 0, 0, 0, 1, 0, 0, 0, 23, 1, 4, 0, 3, 0, 0, 0, 154, 0, 0, 0, 28, 1, 3,
    0, 1, 0, 0, 0, 2, 0, 0, 0, 172, 0, 0, 0, 8, 0, 8, 0, 8, 0, 0, 0, 166, 0, 0, 0, 168, 0, 0, 0,
    170, 0, 0, 0, 2, 0, 0, 0, 2, 0, 0, 0, 2, 0, 0, 0, 255, 0, 0, 255, 0, 0, 10, 0, 0, 1, 4, 0, 1,
    0, 0, 0, 2, 0, 0, 0, 1, 1, 4, 0, 1, 0, 0, 0, 1, 0, 0, 0, 2, 1, 3, 0, 3, 0, 0, 0, 42, 1, 0, 0,
    3, 1, 3, 0, 1, 0, 0, 0, 1, 0, 0, 0, 6, 1, 3, 0, 1, 0, 0, 0, 2, 0, 0, 0, 17, 1, 4, 0, 3, 0, 0,
    0, 50, 1, 0, 0, 21, 1, 3, 0, 1, 0, 0, 0, 3, 0, 0, 0, 22, 1, 4, 0, 1, 0, 0, 0, 1, 0, 0, 0, 23,
    1, 4, 0, 3, 0, 0, 0, 62, 1, 0, 0, 28, 1, 3, 0, 1, 0, 0, 0, 2, 0, 0, 0, 0, 0, 0, 0, 8, 0, 8, 0,
    8, 0, 0, 0, 74, 1, 0, 0, 76, 1, 0, 0, 78, 1, 0, 0, 2, 0, 0, 0, 2, 0, 0, 0, 2, 0, 0, 0, 0, 255,
    0, 255, 255, 255,
];

#[test]
#[cfg(feature = "tiff")]
fn multi_page_planar_tiff_terminates() {
    let decoder =
        image::codecs::tiff::TiffDecoder::new(std::io::Cursor::new(TWO_PAGE_PLANAR)).unwrap();
    let frames = image::ImageReader::from_decoder(Box::new(decoder))
        .into_frames()
        // Bounded on purpose: the regression is an iterator that never ends.
        .take(8)
        .collect::<image::ImageResult<Vec<_>>>()
        .unwrap();
    assert_eq!(frames.len(), 2);
    assert_eq!(frames[0].buffer().get_pixel(0, 0).0, [255, 0, 0, 255]);
    assert_eq!(frames[1].buffer().get_pixel(0, 0).0, [0, 0, 255, 255]);
}

#[test]
#[cfg(feature = "tiff")]
fn single_page_tiff_yields_one_frame() {
    let data = std::fs::read("tests/images/tiff/testsuite/planar.tiff").unwrap();
    let decoder = image::codecs::tiff::TiffDecoder::new(std::io::Cursor::new(data)).unwrap();
    let frames = image::ImageReader::from_decoder(Box::new(decoder))
        .into_frames()
        .take(8)
        .collect::<image::ImageResult<Vec<_>>>()
        .unwrap();
    assert_eq!(frames.len(), 1);
}

#[test]
#[cfg(feature = "webp")]
fn still_webp_yields_one_frame() {
    let data = std::fs::read("tests/images/webp/lossless_images/simple.webp").unwrap();
    let decoder = image::codecs::webp::WebPDecoder::new(std::io::Cursor::new(data)).unwrap();
    let frames = image::ImageReader::from_decoder(Box::new(decoder))
        .into_frames()
        .take(8)
        .collect::<image::ImageResult<Vec<_>>>()
        .unwrap();
    assert_eq!(frames.len(), 1);
}
