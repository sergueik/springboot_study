using System;
using System.IO;
using System.Linq;

using System.Collections.Generic;
using System.Reflection;
using System.Diagnostics;

using System.Text;

using Model;

namespace Program {
	public class MermaidSerializer  {
		public static string Serialize(Flowchart flowchart) {
			var stringBuilder = new StringBuilder();

			stringBuilder.AppendLine("flowchart TB");

			foreach (KeyValuePair<string,Model.Node> pair in flowchart.Nodes) {
				Node node  = pair.Value;
				stringBuilder.AppendLine(
					MermaidNodeFormatter.Format(node));
			}

			stringBuilder.AppendLine();

			foreach (Edge edge in flowchart.Edges) {
				stringBuilder.AppendLine(
					edge.Label==null? String.Format("{0} --> {1}", edge.FromNameU, edge.ToNameU): String.Format("{0} -- \"{2}\" --> {1}", edge.FromNameU, edge.ToNameU, edge.Label )
				);
			}

			return stringBuilder.ToString();
		}
	}

	public static class MermaidNodeFormatter {
	    public static string Format(Node node) {
	        string id = "S" + node.Id;
	        // TODO: lookup
	        string text = String.Format("\"{0}\"", node.Text); /* MermaidEscaper.Esflowchartcape(node.Text); */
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
	        return String.Format( format,/* id */ node.NameU, text);
	    }
	}	
}


