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

namespace Utils {
	// NOTE: do not name "File"
	public class Page {
		// constant 'Utils.Page.filename' cannot be marked static
		private static string filename = (Environment.GetEnvironmentVariable("ProgramW6432") ?? Environment.SpecialFolder.ProgramFiles.ToString())
		                                 + @"\7-zip\7z.exe";
		public static XDocument dumpXML(string sourceFilePath, string page) {
			using (var archive = ZipFile.OpenRead(sourceFilePath)) {
				var entry = archive.GetEntry(page);

				if (entry == null)
					throw new FileNotFoundException(String.Format("Visio page XML not found: {0}", page));

				using (var stream = entry.Open()) {
					return XDocument.Load(stream);
				}
			}
		}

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
			string xpath = null;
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
