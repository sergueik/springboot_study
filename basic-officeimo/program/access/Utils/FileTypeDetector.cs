using System;
using System.IO;
using ICSharpCode.SharpZipLib.Core;
using ICSharpCode.SharpZipLib.Zip;
using System.IO.Compression;
using System.Collections.Generic;
using System.Linq;

namespace Utils
{
	public class FileTypeDetector
	{
		// NOTE: caching
		private const int length = 8;
		private byte[] bytes = new byte[length];
		private string filename;
		public FileTypeDetector(string filename)
		{
			this.filename = filename;
		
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

		private  readonly FileHeader[] headers = new FileHeader[] {
			new FileHeader(new byte[] { 0xD0, 0xCF, 0x11, 0xE0, 0xA1, 0xB1, 0x1A, 0xE1 }, "OLE"),
			new FileHeader(new byte[] { 0x50, 0x4B, 0x03, 0x04 }, "ZIP"),
			new FileHeader(new byte[] { 0x00, 0x01, 0x00, 0x00 }, "Microsoft Access Database")
		};

		public string Detect()
		{
			string result = null;
			foreach (FileHeader header in headers)
				if (header.Matches(bytes)) {
					result = header.Name;
					break;
				}
			var entries = new List<string>();
			
			if (result.Equals("ZIP")) {
				entries.AddRange(viewZip(filename));
			}
			if (entries.Contains("visio/document.xml"))
				result += " visio";
			if (entries.Contains("xl/workbook.xml"))
				result += " excel";
			if (entries.Contains("ppt/presentation.xml"))
				result += " power point";
			return result ?? "unknown";
			
		}
		
		private List<string> viewZip(string filePath) {

			FileStream fs = File.OpenRead(filePath);
			var zipFile = new ZipFile(fs);
			var entries = new List<string>();

			foreach (ZipEntry entry in zipFile) {
				if (entry.IsFile) {
					entries.Add(entry.Name);
					// continue; // Skip directory entries
				}
			}
			zipFile.Close();
			fs.Close();
			return entries;
		}
	}

	public class FileHeader{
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
