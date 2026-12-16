using System;
using System.Linq;

using System.Collections.Generic;

using System.Text;

using Model;
using Utils;
namespace Program {

	public class MermaidSerializer {

		public static string Serialize(Flowchart flowchart) {
			var stringBuilder = new StringBuilder();

			stringBuilder.AppendLine("flowchart TB");

			foreach (KeyValuePair<string,Model.Node> pair in flowchart.Nodes) {
				Node node = pair.Value;
				stringBuilder.AppendLine(
					MermaidNodeFormatter.Format(node));
			}

			stringBuilder.AppendLine();

			foreach (Edge edge in flowchart.Edges) {
				Node from = null;
				Node to = null;
				if ((flowchart.Nodes.TryGetValue(edge.ToNameU, out to)) &&
				     (flowchart.Nodes.TryGetValue(edge.FromNameU, out from)))
					stringBuilder.AppendLine(
						edge.Label == null ? String.Format("{0} --> {1}", MermaidNodeFormatter.GetMermaidId(from), MermaidNodeFormatter.GetMermaidId(to)) : String.Format("{0} -- \"{1}\" --> {2}", MermaidNodeFormatter.GetMermaidId(from), edge.Label, MermaidNodeFormatter.GetMermaidId(to))

					);
				else
					Logger.Log("Unknown \"from\" or \"to\" node: " + edge);
			}

			return stringBuilder.ToString();
		}
	}

	public static class MermaidNodeFormatter {
		public static string Format(Node node) {
			string id = GetMermaidId(node);
			string text = String.IsNullOrEmpty(node.Text)? String.IsNullOrEmpty(node.NameU)? id : node.NameU  : node.Text ;
			 
			text = text.Replace("\"", "#quot;");
			text = String.Format("\"{0}\"", text);
			string format = null;
			// see Add<Thing> methods in
			// https://github.com/EvotecIT/OfficeIMO/blob/master/Sources/OfficeIMO.Visio/VisioPage.Lengths.cs#L24
			// treat OfficeIMO's Add<Thing> methods as clues to the shape vocabulary of its underlying Visio object model
			switch (node.Kind) {
				case NodeKind.StartEnd:
					format = "{0}(({1}))";
					break;
				case NodeKind.Process:
					format = "{0}[[{1}]]";
					break;
				case NodeKind.Decision:
					format = "{0}{{{1}}}";
					break;
				case NodeKind.Data:
					format = "{0}[/{1}/]";
					break;
				case NodeKind.Document:
					// NOTE: the document symbol is one of the additional shapes introduced in 11.3.0 -
					// does not exist in original collection of mermaid shapes classic syntax
					format = "{0}@{ shape: doc, label: {1} }";
					break;
				case NodeKind.Database:
					format = "{0}[({1})]";
					format = "{0}@{ shape: cyl, label: {1} }";
					break;
				default:
					format = "{0}[{1}]";
					break;
			}
			return String.Format(format, id, text);
		}

		public static string GetMermaidId(Node node) {
		    return String.Format("S{0}", node.Id);
		}
	}
}


