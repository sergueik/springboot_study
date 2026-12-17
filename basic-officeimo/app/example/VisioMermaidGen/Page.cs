using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.IO;
using System.IO.Compression;
using System.Linq;
using System.Text.RegularExpressions;
using System.Text;
using System.Xml;
using System.Xml.Linq;
using System.Xml.XPath;

namespace VisioMermaidGen {
	public class Page {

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


	}
}
