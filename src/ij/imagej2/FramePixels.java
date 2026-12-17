package ij.imagej2;

import ij.process.ByteProcessor;
import ij.process.FloatProcessor;
import ij.process.ImageProcessor;
import ij.process.ShortProcessor;

import java.io.IOException;
import java.nio.Buffer;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.nio.channels.FileChannel;
import java.nio.file.Path;

final class FramePixels {
    private FramePixels() {}

    // Reads only the worker's own single-strip, little-endian TIFFs.
    static ImageProcessor open(Path path, int width, int height, int bytes, int format)
            throws IOException {
        int count = Math.multiplyExact(width, height);
        try (FileChannel input = FileChannel.open(path)) {
            ByteBuffer header = ByteBuffer.allocate(10).order(ByteOrder.LITTLE_ENDIAN);
            readFully(input, header);
            if (header.getInt() != 0x002a4949 || header.getInt() != 8) {
                throw new IOException("Unexpected frame TIFF header: " + path);
            }

            int entries = header.getShort() & 0xffff;
            ByteBuffer directory = ByteBuffer.allocate(entries * 12).order(ByteOrder.LITTLE_ENDIAN);
            readFully(input, directory);
            int stripOffset = 0;
            int stripBytes = 0;
            for (int i = 0; i < entries; i++) {
                int tag = directory.getShort() & 0xffff;
                directory.getShort(); // field type
                directory.getInt();   // field count
                int value = directory.getInt();
                if (tag == 273) {
                    stripOffset = value;
                } else if (tag == 279) {
                    stripBytes = value;
                }
            }
            if (stripOffset < 10 + entries * 12 + 4 || stripBytes != (long) count * bytes
                    || input.size() != (long) stripOffset + stripBytes) {
                throw new IOException("Unexpected frame TIFF strip: " + path);
            }
            input.position(stripOffset);

            if (format == 1 && bytes == 1) {
                byte[] pixels = new byte[count];
                readFully(input, ByteBuffer.wrap(pixels));
                return new ByteProcessor(width, height, pixels, null);
            }

            ByteBuffer pixels = ByteBuffer.allocate(stripBytes).order(ByteOrder.LITTLE_ENDIAN);
            readFully(input, pixels);
            if (format == 1 && bytes == 2) {
                short[] values = new short[count];
                pixels.asShortBuffer().get(values);
                return new ShortProcessor(width, height, values, null);
            }
            float[] values = new float[count];
            if (format == 3 && bytes == 4) {
                pixels.asFloatBuffer().get(values);
            } else if (format == 3 && bytes == 8) {
                for (int i = 0; i < count; i++) {
                    values[i] = (float) pixels.getDouble();
                }
            } else if (format == 2 && bytes == 1) {
                for (int i = 0; i < count; i++) {
                    values[i] = pixels.get();
                }
            } else if (format == 2 && bytes == 2) {
                for (int i = 0; i < count; i++) {
                    values[i] = pixels.getShort();
                }
            } else if (format == 2 && bytes == 4) {
                for (int i = 0; i < count; i++) {
                    values[i] = pixels.getInt();
                }
            } else if (format == 1 && bytes == 4) {
                for (int i = 0; i < count; i++) {
                    values[i] = Integer.toUnsignedLong(pixels.getInt());
                }
            } else {
                throw new IOException("Unsupported detector sample format: " + bytes + "/" + format);
            }
            return new FloatProcessor(width, height, values);
        }
    }

    private static void readFully(FileChannel input, ByteBuffer buffer) throws IOException {
        while (buffer.hasRemaining()) {
            if (input.read(buffer) < 0) {
                throw new IOException("The frame TIFF ended prematurely.");
            }
        }
        ((Buffer) buffer).flip();
    }
}
