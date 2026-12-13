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
			string text = node.Text ?? node.NameU;
			text = text.Replace("\"", "#quot;");
			text = String.Format("\"{0}\"", text);
			string format = null;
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


