using System;
using System.IO;
using System.Linq;

using System.Collections.Generic;
using System.Reflection;
using System.Diagnostics;
using System.Text;

using OfficeIMO.Visio;
using Utils;

namespace Model {
	public class Flowchart {
		public string PageName { get; set; }
		public List<Node> Nodes { get; set; }
		public List<Edge> Edges { get; set; }

		public Flowchart()
		{
			Nodes = new List<Node>();
			Edges = new List<Edge>();
		}
	}

	public class Node {
	
		public Node(string id, string masterNameU, string nameU, string text) {
			this.Id = id;
			this.MasterNameU = masterNameU;
			this.NameU = nameU;
			this.Text = text;
		}
	
		// use constructor chaining
		public Node(VisioShape shape)
			: this(shape.Id, shape.MasterNameU, shape.NameU, (shape.Text ?? "").Trim()){ }
		public string Id { get; set; }

		// Instance identity
		public string NameU { get; set; }

		// Semantic shape type
		public string MasterNameU { get; set; }

		// Display text
		public string Text { get; set; }
		/*
		 private static string GetMermaidShape(Node node)
{
    string id = "S" + node.Id;
    string text = EscapeMermaid(node.Text);

    switch (node.MasterNameU)
    {
        case "Start/End":
            return String.Format("{0}(({1}))", id, text);

        case "Decision":
            return String.Format("{0}{{{1}}}", id, text);

        case "Data":
            return String.Format("{0}[/{1}/]", id, text);

        case "Process":
            return String.Format("{0}[{1}]", id, text);

        default:
            throw new NotSupportedException(
                String.Format(
                    "Unsupported Visio master: \"{0}\" (shape: \"{1}\")",
                    node.MasterNameU,
                    node.NameU));
    }
}
		 */
	}

	public class Edge {
		// normalize
		public Edge(VisioConnector connector)
			: this(connector.Id, connector.From.NameU, connector.To.NameU,  connector.Label != null ? connector.Label.Trim() : null, connector.BeginArrow.HasValue ? connector.BeginArrow.Value.ToString() : "", connector.EndArrow.HasValue ? connector.EndArrow.Value.ToString() : "") {	}
		public Edge(string id, string fromNameU, string toNameU, string label, string beginArrow, string endArrow) {
			this.Id = id;
			this.FromNameU = fromNameU;
			this.ToNameU = toNameU;
			this.Label = label;
			this.BeginArrow = beginArrow;
			this.EndArrow = endArrow;
		}
		public string Id { get; set; }

		public string FromNameU { get; set; }
		public string ToNameU { get; set; }

		public string Label { get; set; }

		public string BeginArrow { get; set; }
		public string EndArrow { get; set; }
	}
}
