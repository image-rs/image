#[cfg(test)]
mod test_into_frames_single_image {
    use image::ImageReader;

    /// Single-image PNG should produce exactly one frame via into_frames.
    /// Regression test for https://github.com/image-rs/image/issues/3037
    #[test]
    fn png() {
        let reader = ImageReader::open("tests/images/png/16bpc/basn2c16.png").unwrap();
        // Bounded: take at most 2 to detect off-by-one without infinite loop.
        let frames: Vec<_> = reader.into_frames().take(2).collect();
        assert_eq!(frames.len(), 1, "single PNG should produce one frame");
        assert!(frames[0].is_ok());
    }

    /// Single-image QOI should produce exactly one frame.
    #[test]
    fn qoi() {
        let reader = ImageReader::open("tests/images/qoi/basic-test.qoi").unwrap();
        let frames: Vec<_> = reader.into_frames().take(2).collect();
        assert_eq!(frames.len(), 1, "single QOI should produce one frame");
        assert!(frames[0].is_ok());
    }

    /// Single-image BMP should produce exactly one frame (not loop infinitely).
    #[test]
    fn bmp() {
        let reader = ImageReader::open("tests/images/bmp/images/pal8v5.bmp").unwrap();
        let frames: Vec<_> = reader.into_frames().take(2).collect();
        assert_eq!(frames.len(), 1, "single BMP should produce one frame");
        assert!(frames[0].is_ok());
    }

    /// Single-image JPEG should produce exactly one frame.
    #[test]
    fn jpeg() {
        let reader = ImageReader::open("tests/images/jpg/progressive/cat.jpg").unwrap();
        let frames: Vec<_> = reader.into_frames().take(2).collect();
        assert_eq!(frames.len(), 1, "single JPEG should produce one frame");
        assert!(frames[0].is_ok());
    }

    /// Animated GIF should still produce multiple frames.
    #[test]
    fn animated_gif_unaffected() {
        let reader =
            ImageReader::open("tests/images/gif/anim/large-gif-anim-full-frame-replace.gif")
                .unwrap();
        let frames: Vec<_> = reader.into_frames().take(100).collect();
        assert!(frames.len() > 1, "animated GIF should have multiple frames");
        assert!(frames.iter().all(|f| f.is_ok()));
    }

    /// Animated WebP should still produce multiple frames.
    #[test]
    fn animated_webp_unaffected() {
        let reader = ImageReader::open("tests/images/webp/extended_images/anim.webp").unwrap();
        let frames: Vec<_> = reader.into_frames().take(100).collect();
        assert!(
            frames.len() > 1,
            "animated WebP should have multiple frames"
        );
        assert!(frames.iter().all(|f| f.is_ok()));
    }

    /// First-frame decoding errors should still propagate.
    #[test]
    fn corrupted_first_frame_errors() {
        // Cargo.toml is not a valid image
        if let Ok(reader) = ImageReader::open("Cargo.toml") {
            let frames: Vec<_> = reader.into_frames().take(2).collect();
            assert!(frames.is_empty() || frames[0].is_err());
        }
    }

    /// Single-image TGA should produce exactly one frame.
    #[test]
    fn tga() {
        let reader = ImageReader::open("tests/images/tga/testsuite/ubw8.tga").unwrap();
        let frames: Vec<_> = reader.into_frames().take(2).collect();
        assert_eq!(frames.len(), 1, "single TGA should produce one frame");
        assert!(frames[0].is_ok());
    }
}
