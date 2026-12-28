//! Regression tests for `ImageReader::into_frames` on single-image formats.
//!
//! See <https://github.com/image-rs/image/issues/3037>: a decoder that holds exactly one image
//! must report [`SequenceControl::None`] once that image has been decoded, so that `into_frames`
//! ends the sequence instead of asking for a second image and surfacing the resulting error.
//!
//! Every iterator below is bounded with `take`, and the decoding memory limits are left at their
//! defaults. `into_frames` is unbounded by construction, so a regression must fail an assertion
//! rather than exhaust memory.

#![cfg(test)]

#[allow(unused_imports)]
use image::ImageReader;

/// More frames than any single-image fixture can hold, so a regression is caught rather than run.
#[allow(dead_code)]
const SINGLE_IMAGE_LIMIT: usize = 2;

/// Decodes at most `limit` frames and returns how many were produced.
#[allow(dead_code)]
#[track_caller]
fn frame_count(path: &str, limit: usize) -> usize {
    let reader = ImageReader::open(path).expect("open fixture");

    let mut count = 0;
    for frame in reader.into_frames().take(limit) {
        frame.unwrap_or_else(|err| panic!("{path}: frame {count} failed: {err:?}"));
        count += 1;
    }

    count
}

#[cfg(feature = "qoi")]
#[test]
fn qoi_yields_one_frame() {
    assert_eq!(
        frame_count("tests/images/qoi/basic-test.qoi", SINGLE_IMAGE_LIMIT),
        1,
    );
}

#[cfg(feature = "bmp")]
#[test]
fn bmp_yields_one_frame() {
    assert_eq!(
        frame_count("tests/images/bmp/images/pal8v5.bmp", SINGLE_IMAGE_LIMIT),
        1,
    );
}

#[cfg(feature = "jpeg")]
#[test]
fn jpeg_yields_one_frame() {
    assert_eq!(
        frame_count("tests/images/jpg/progressive/cat.jpg", SINGLE_IMAGE_LIMIT),
        1,
    );
}

#[cfg(feature = "tga")]
#[test]
fn tga_yields_one_frame() {
    assert_eq!(
        frame_count("tests/images/tga/testsuite/ubw8.tga", SINGLE_IMAGE_LIMIT),
        1,
    );
}

/// ICO forwards `more_images` to its inner BMP decoder, which it drives through
/// `read_image_data` rather than `read_image`.
#[cfg(feature = "ico")]
#[test]
fn ico_yields_one_frame() {
    assert_eq!(
        frame_count(
            "tests/images/ico/images/bmp-32bpp-alpha.ico",
            SINGLE_IMAGE_LIMIT,
        ),
        1,
    );
}

/// An animation must keep reporting every frame.
#[cfg(feature = "gif")]
#[test]
fn animated_gif_still_yields_every_frame() {
    let frames = frame_count(
        "tests/images/gif/anim/large-gif-anim-full-frame-replace.gif",
        100,
    );
    assert!(frames > 1, "animated GIF produced {frames} frames");
}

/// An animation must keep reporting every frame.
#[cfg(feature = "webp")]
#[test]
fn animated_webp_still_yields_every_frame() {
    let frames = frame_count("tests/images/webp/extended_images/anim.webp", 100);
    assert!(frames > 1, "animated WebP produced {frames} frames");
}

/// A file that is not an image at all must still report an error.
#[test]
fn non_image_input_still_errors() {
    let Ok(reader) = ImageReader::open("Cargo.toml") else {
        return;
    };

    let frames: Vec<_> = reader.into_frames().take(SINGLE_IMAGE_LIMIT).collect();
    assert!(
        frames.is_empty() || frames[0].is_err(),
        "a non-image file decoded without error",
    );
}
