
using System;
using System.IO;

namespace Utils {
    public class FileTypeDetector {
        // NOTE: caching
        private const int length = 8;
        private byte[] bytes = new byte[length];

        public FileTypeDetector(string filename) {
            using (FileStream stream = File.OpenRead(filename)) {
                int count = 0;
                while (count < bytes.Length) {
                    int read = stream.Read(bytes, count,
                        bytes.Length - count);

                    if (read == 0)
                        break;

                    count += read;
                }

                if (count != length)
                    throw new InvalidDataException(String.Format( "File is shorter than {} bytes", length));
            }
        }

        public string Detect() {
            FileHeader OLE = new FileHeader(new byte[] {
                0xD0, 0xCF, 0x11, 0xE0,
                0xA1, 0xB1, 0x1A, 0xE1
            });

            FileHeader ZIP = new FileHeader(new byte[] {
                0x50, 0x4B, 0x03, 0x04
            });

            return OLE.Matches(bytes) ? "OLE" :
                ZIP.Matches(bytes) ? "ZIP" : "unknown";
        }

        public class FileHeader {
            private readonly byte[] data;

            public FileHeader(byte[] data)  {
                if (data == null || data.Length == 0)
                    throw new ArgumentException("Invalid header");
                this.data = (byte[])data.Clone();
            }

            public bool Matches(byte[] bytes) {
                if (bytes == null || bytes.Length < data.Length)
                    return false;

                for (int cnt = 0; cnt < data.Length; cnt++) {
                    if (bytes[cnt] != data[cnt])
                        return false;
                }
                return true;
            }
        }
    }
}
