using System;
using System.IO;
using System.IO.Compression;
// SharpZipLib is not available for .net 8.0
using System.Collections.Generic;
using System.Linq;

/**
 * Copyright 2026 Serguei Kouzmine
 */

namespace AccessVBAInspect {
	public class FileTypeDetector {
		// NOTE: caching
		private const int length = 8;
		private byte[] bytes = new byte[length];
		private string filename;

		// NOTE : the modern syntax is 8.0/12x + only
		private Dictionary<string,string[]> knownEntries = new Dictionary<string,string[]>() {
			{ "OOXML visio",  new[]  { "visio/document.xml" }},
			{ "OOXML excel", new[] { "xl/workbook.xml" }},
			{ "OOXML macro enabled excel",new[] { "xl/workbook.xml", "xl/vbaProject.bin"}},
			{ "OOXML power point",new[] { "ppt/presentation.xml"}},
		};
		public FileTypeDetector(string filename) {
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

		private  readonly FileHeader[] knownHeaders = new FileHeader[] {
			new FileHeader(new byte[] { 0xD0, 0xCF, 0x11, 0xE0, 0xA1, 0xB1, 0x1A, 0xE1 }, "OLE"),
			new FileHeader(new byte[] { 0x50, 0x4B, 0x03, 0x04 }, "ZIP"),
			new FileHeader(new byte[] { 0x00, 0x01, 0x00, 0x00 }, "Microsoft Access Database")
		};

		public string Detect() {
			string result = null;
			result =  knownHeaders.FirstOrDefault((FileHeader header)=> header.Matches(bytes))?.Name;
			var entries = new List<string>();
			
			if ("ZIP".Equals(result)) {
				entries.AddRange(viewZip(filename));
			}
			foreach( KeyValuePair<string, string[]> entry in knownEntries)
				if ( entry.Value.All(entries.Contains))
					result = entry.Key;
			
			return result ?? "unknown";
			
		}
		
		private List<string> viewZip(string filePath) {

			var entries = new List<string>();
			// https://learn.microsoft.com/en-us/dotnet/api/system.io.compression.zipfile?view=net-8.0
			using (var zipFile = ZipFile.OpenRead(filePath)) {

			// https://learn.microsoft.com/en-us/dotnet/api/system.io.compression.ziparchiveentry.fullname?view=net-8.0
			foreach (ZipArchiveEntry entry in zipFile.Entries) 
				// NOTE: external attributes is host-system dependent
				// https://learn.microsoft.com/en-us/dotnet/api/system.io.compression.ziparchiveentry.externalattributes?view=net-8.0
				// if (entry.IsFile) 
					entries.Add(entry.FullName);
			}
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

