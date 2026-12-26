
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
					throw new InvalidDataException(String.Format("File {} is shorter than {} bytes", filename, length));
			}
		}
		private  FileHeader[] headers = new FileHeader[] { 
			new FileHeader(new byte[] { 0xD0, 0xCF, 0x11, 0xE0, 0xA1, 0xB1, 0x1A, 0xE1 }, "OLE"),

			new FileHeader(new byte[] { 0x50, 0x4B, 0x03, 0x04 }, "ZIP"),
			new FileHeader(new byte[] { 0x00, 0x01, 0x00, 0x00 }, "Microsoft Access Database")
		};

		public string Detect() {
			foreach (FileHeader header in headers)
				if (header.Matches(bytes))
					return header.Name;

			return "unknown";
		}
		/*
   List<string> entries = new List<string>();

using (ZipArchive archive = ZipFile.OpenRead(filename))
{
    foreach (ZipArchiveEntry entry in archive.Entries)
        entries.Add(entry.FullName);
}

bool isVisio = entries.Contains("visio/document.xml");
bool isExcel = entries.Contains("xl/workbook.xml");
 */
	}

	public class FileHeader {
		private readonly byte[] data;
		private string name;
		public string Name { get { return this.name; } set { name = value; } }
		public FileHeader(byte[] data, String name) {
			if (data == null || data.Length == 0)
				throw new ArgumentException("Invalid header");
			this.data = (byte[])data.Clone();
			this.name = name;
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
