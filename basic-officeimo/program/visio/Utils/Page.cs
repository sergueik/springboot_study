using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.IO;
using System.Linq;
using System.Text.RegularExpressions;
using System.Text;
using System.IO.Compression;
using System.Xml;
using System.Xml.Linq;
using System.Xml.XPath;

namespace Utils
{
	// NOTE: do not name "File"
	public class Page
	{
		// constant 'Utils.Page.filename' cannot be marked static
		private static string filename = (Environment.GetEnvironmentVariable("ProgramW6432") ?? Environment.SpecialFolder.ProgramFiles.ToString())
		                                 + @"\7-zip\7z.exe";

		private static string visioNamespace = "http://schemas.microsoft.com/office/visio/2012/main";

		private static string relationshipsNamespace = "http://schemas.openxmlformats.org/officeDocument/2006/relationships";


		public static string dumpXML(string sourceFilePath, string selectedName) {

			string archivePath = Path.IsPathRooted(sourceFilePath) ? sourceFilePath : Path.Combine(AppContext.BaseDirectory, sourceFilePath);
			string rId = null;
			string id = null;
			string name = null;
			XmlDocument document = null;
			XmlNodeList elements = null;
			XmlAttribute attribute = null;
			XmlNode node2;
			using (ZipArchive archive = ZipFile.OpenRead(archivePath)) {
				document = LoadZipXml( archive, "visio/pages/pages.xml");
				elements = document.GetElementsByTagName("Page", visioNamespace);

				foreach (XmlNode node in elements) {
					attribute = node.Attributes["ID"];
					id = attribute != null ? attribute.Value : null;

					attribute = node.Attributes["NameU"];
					name = attribute != null ? attribute.Value : null;

					if (name != null && name.IndexOf(selectedName, StringComparison.OrdinalIgnoreCase) >= 0) {
						node2 = node.SelectSingleNode( "*[local-name()='Rel']");

						if (node2 != null) {
							attribute = node2.Attributes.GetNamedItem( "id", relationshipsNamespace) as XmlAttribute;
							rId = attribute != null ? attribute.Value : null;
						}
						break;
					}
				}

				if (rId == null)
					throw new Exception( String.Format("Failed to resolve relationship for visio page name: {0}", selectedName));

				// 2. Read pages.xml.rels
				document = LoadZipXml( archive, "visio/pages/_rels/pages.xml.rels");

				elements = document.GetElementsByTagName("Relationship");

				string targetPage = null;

				foreach (XmlNode node in elements) {
					attribute = node.Attributes["Id"];

					if (attribute != null && attribute.Value == rId) {
						attribute = node.Attributes["Target"];
						targetPage = attribute != null ? attribute.Value : null;
						break;
					}
				}

				if (targetPage == null)
					throw new Exception( String.Format("Failed to resolve page target of rID: {0} " , rId));

				// 3. Resolve the relationship target relative to pages.xml
				string packageEntry;
				Uri targetUri = new Uri(new Uri( "http://package/visio/pages/pages.xml"), targetPage);

				packageEntry = Uri.UnescapeDataString( targetUri.AbsolutePath.TrimStart('/'));

				// 4. Load the actual page XML
				document = LoadZipXml(archive, packageEntry);

				// 5. Return formatted XML
				using (StringWriter writer = new StringWriter()) {
					XmlWriterSettings settings = new XmlWriterSettings {
						Indent = true,
						OmitXmlDeclaration = true
					};

					using (XmlWriter xmlWriter = XmlWriter.Create(writer, settings)) {
						document.Save(xmlWriter);
					}
					return writer.ToString();
				}
			}
		}

		private static XmlDocument LoadZipXml(ZipArchive archive, string entryName) {
			entryName = entryName.Replace('\\', '/');

			ZipArchiveEntry entry = archive.GetEntry(entryName);

			if (entry == null)
				throw new FileNotFoundException( String.Format("Package entry not found: {0}", entryName));

			XmlDocument document = new XmlDocument();

			using (Stream stream = entry.Open()) {
				document.Load(stream);
			}
			return document;
		}


		// legacy version
		// NOTE: a lot of debugging information
		public static String dumpXML7zip(string sourceFilePath, string selectedName) {
			string result = null;
			string resourceFilename = null;
			string tempDir = null;
			string arguments = null;
			string resourceFilePath = null;
			string payload = null;
			string suffix = Guid.NewGuid().ToString("N");
			XmlDocument document = null;
			XmlNodeList elements = null;
			XmlAttribute attribute = null;
			XmlNode node2 = null;
			string id = null;
			string rId = null;
			string name = null;
			string targetPage = null;
			ProcessStartInfo processStartInfo;

			resourceFilename = @"visio\pages\pages.xml";
			
			tempDir = Path.Combine(Path.GetTempPath(), String.Format("pages_{0}", suffix));
			Directory.CreateDirectory(tempDir);
			try {
				// NOTE: whitespace sensitive
				arguments = string.Format("x \"{0}\" {1} -o\"{2}\"", Path.Combine(AppContext.BaseDirectory, sourceFilePath), resourceFilename, tempDir);

				processStartInfo = new ProcessStartInfo {
					FileName = filename,
					UseShellExecute = false,
					Arguments = arguments,
					WorkingDirectory = tempDir,
					CreateNoWindow = true,
					RedirectStandardOutput = true,
					RedirectStandardError = true
				};

				using (var process = Process.Start(processStartInfo)) {
					const int waitForExit = 10000;
					if (!process.WaitForExit(waitForExit)) {
						process.Kill();
						throw new Exception("7-Zip process timed out");
					}

					if (process.ExitCode != 0) {
						string error = process.StandardError.ReadToEnd();
						throw new Exception(String.Format("7-Zip failed with exit code {0}: {1}", process.ExitCode, error));
					}
				}

				// Read the extracted ""
				resourceFilePath = Path.Combine(tempDir, resourceFilename);
				if (!File.Exists(resourceFilePath))
					throw new FileNotFoundException(String.Format("file {0} not found after extraction: {1}\n{2} {3}", resourceFilename, resourceFilePath, processStartInfo.FileName, processStartInfo.Arguments));
				payload = File.ReadAllText(resourceFilePath, Encoding.UTF8);
				Logger.Log(String.Format("Examine payload: \"{0}...\"", payload.Substring(0, 160)));
				document = new XmlDocument();
				document.LoadXml(payload);
				var namespaceManager = new XmlNamespaceManager(document.NameTable);
				namespaceManager.AddNamespace("", "http://schemas.microsoft.com/office/visio/2012/main");
				namespaceManager.AddNamespace("r", "http://schemas.openxmlformats.org/officeDocument/2006/relationships");
				// https://learn.microsoft.com/en-us/dotnet/api/system.xml.xmlnodelist?view=netframework-4.5
				elements = document.GetElementsByTagName("Page");
				Logger.Log(String.Format("examine {0} pages", elements.Count));

				id = null;
				// Find the matching page elements
				foreach (XmlNode node in elements) {
					// c# 5.0
					// Error CS1525: Invalid expression term '.'
					// id = element?.Attribute("Id")?.Value;
					attribute = (node != null) ? node.Attributes["ID"] : null;
					id = attribute != null ? attribute.Value : null;
					attribute = (node != null) ? node.Attributes["NameU"] : null;
					name = attribute != null ? attribute.Value : null;
					Logger.Log(String.Format("ID=\"{0}\" NameU=\"{1}\" selectedName=\"{2}\"", id, name, selectedName));
					if (name != null && name.IndexOf(selectedName, StringComparison.OrdinalIgnoreCase) >= 0) {
						Logger.Log("looking for child");
						node2 = node.SelectSingleNode("*[local-name()='Rel']");
						if (node2 != null) {
							// does not work
							// attribute = node2.Attributes["id", "http://schemas.openxmlformats.org/officeDocument/2006/relationships"];
							Logger.Log(String.Format("parse attributes of the node: {0} ", node2.OuterXml.ToString()));
							// parse attributes of the node: <Rel r:id="rId2" xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships" xmlns="http://schemas.microsoft.com/office/visio/2012/main" />
							attribute = node2.Attributes.GetNamedItem("id", "http://schemas.openxmlformats.org/officeDocument/2006/relationships") as XmlAttribute;
							rId = attribute != null ? attribute.Value : null;
						} else {
							Logger.Log("failed to find child");
						}
						break;
					}
				}
				// NOTE: we do not realy need the @ID
				Logger.Log(String.Format("id={0} rIDd={1}", id, rId));
				if (id == null)
					throw new Exception(String.Format("Failed to find id of name {0}", selectedName));			
				resourceFilename = @"visio\pages\_rels\pages.xml.rels";
				try {
					// NOTE: whitespace sensitive
					arguments = string.Format("x \"{0}\" {1} -o\"{2}\"", Path.Combine(AppContext.BaseDirectory, sourceFilePath), resourceFilename, tempDir);	
					processStartInfo = new ProcessStartInfo {
						FileName = filename,
						UseShellExecute = false,
						Arguments = arguments,
						WorkingDirectory = tempDir,
						CreateNoWindow = true,
						RedirectStandardOutput = true,
						RedirectStandardError = true
					};
	
					using (var process = Process.Start(processStartInfo)) {
						const int waitForExit = 10000;
						if (!process.WaitForExit(waitForExit)) {
							process.Kill();
							throw new Exception("7-Zip process timed out");
						}
	
						if (process.ExitCode != 0) {
							string error = process.StandardError.ReadToEnd();
							throw new Exception(String.Format("7-Zip failed with exit code {0}: {1}", process.ExitCode, error));
						}
					}
	
					// Read the extracted ""
					resourceFilePath = Path.Combine(tempDir, resourceFilename);
					if (!File.Exists(resourceFilePath))
						throw new FileNotFoundException(String.Format("file {0} not found after extraction: {1}\n{2} {3}", resourceFilename, resourceFilePath, processStartInfo.FileName, processStartInfo.Arguments));
					payload = File.ReadAllText(resourceFilePath, Encoding.UTF8);
					Logger.Log(String.Format("Examine payload: \"{0}...\"", payload.Substring(0, 160)));
					document = new XmlDocument();
					document.LoadXml(payload);
					// https://learn.microsoft.com/en-us/dotnet/api/system.xml.xmlnodelist?view=netframework-4.5
					elements = document.GetElementsByTagName("Relationship");
					Logger.Log(String.Format("examine {0} relationships", elements.Count));	
					targetPage = null;
					foreach (XmlNode node in elements) {
						attribute = node.Attributes["Id"];	
						if (attribute != null && attribute.Value == rId) {
							attribute = node.Attributes["Target"];
							targetPage = attribute != null ? attribute.Value : null;
							break;
						}
					}
					// NOTE: we do not realy need the @ID
					Logger.Log(String.Format("id={0} rIDd={1} Target={2}", id, rId, targetPage));
					if (targetPage == null)
						throw new Exception(String.Format("Failed to find target of name {0}", selectedName));			
					result = null;
					resourceFilename = String.Format(@"visio\pages\{0}", targetPage);
					tempDir = Path.Combine(Path.GetTempPath(), String.Format("page{0}_{1}", id, suffix));
					Directory.CreateDirectory(tempDir);
					try {
						// NOTE: whitespace sensitive
						arguments = string.Format("x \"{0}\" {1} -o\"{2}\"", Path.Combine(AppContext.BaseDirectory, sourceFilePath), resourceFilename, tempDir);
	
						processStartInfo = new ProcessStartInfo {
							FileName = filename,
							UseShellExecute = false,
							Arguments = arguments,
							WorkingDirectory = tempDir,
							CreateNoWindow = true,
							RedirectStandardOutput = true,
							RedirectStandardError = true
						};
	
						using (var process = Process.Start(processStartInfo)) {
							const int waitForExit = 10000;
							if (!process.WaitForExit(waitForExit)) {
								process.Kill();
								throw new Exception("7-Zip process timed out");
							}
	
							if (process.ExitCode != 0) {
								string error = process.StandardError.ReadToEnd();
								throw new Exception(String.Format("7-Zip failed with exit code {0}: {1}", process.ExitCode, error));
							}
						}
	
						// Read the extracted ""
						resourceFilePath = Path.Combine(tempDir, resourceFilename);
						if (!File.Exists(resourceFilePath))
							throw new FileNotFoundException(String.Format("file {0} not found after extraction: {1}\n{2} {3}", resourceFilename, resourceFilePath, processStartInfo.FileName, processStartInfo.Arguments));
						Logger.Log(String.Format("Loading page {0}", resourceFilePath));
						document = new XmlDocument();
						document.Load(resourceFilePath);
						result = document.DocumentElement.OuterXml.ToString(); //indented
					} finally {
						// Clean up temp directory
						try {
							Directory.Delete(tempDir, true);
						} catch { /* ignore */
						}
					}
				} finally {
					// Clean up temp directory
					try {
						Directory.Delete(tempDir, true);
					} catch { /* ignore */
					}
				}

			} finally {
				// Clean up temp directory
				try {
					Directory.Delete(tempDir, true);
				} catch { /* ignore */
				}
			}
			return result;
		}


	}
}
