using System;
using System.IO;
using System.Linq;
using System.Web.Script.Serialization;
using System.Collections.Generic;
using System.Reflection;
using System.Diagnostics;
using System.Text;

using OfficeIMO.Visio;


namespace Model {
	public enum NodeKind {
	    Unknown,
	    Process,
	    Decision,
	    StartEnd,
	    Data,
	    Document,
	    Database
	}

	public class Flowchart {
	    public string PageName { get; set; }
	    public Dictionary<string, Node> Nodes { get; set; }
	    public List<Edge> Edges { get; set; }
	
	    public Flowchart() {
	        Nodes = new Dictionary<string, Node>();
	        Edges = new List<Edge>();
	    }
		public void AddNode(Node node) {
		    Nodes.Add(node.NameU, node);
		}	    
	}

	public class Node {
		private NodeKind kind;
		public Node(string id, string masterNameU, string nameU, string text) {
			this.Id = id;
			this.MasterNameU = masterNameU;
			this.NameU = nameU;
			this.Text = text;
		}
	
		// use constructor chaining
		public Node(VisioShape shape)
			: this(shape.Id, shape.MasterNameU, shape.NameU, (shape.Text ?? "").Trim()) {  }
		public string Id { get; set; }

		// Instance identity
		public string NameU { get; set; }

		// Semantic shape type
		public string MasterNameU { get; set; }

		// Display text
		public string Text { get; set; }
		public NodeKind Kind {
			get {
				switch (this.MasterNameU) {
						// Error CS0163: Control cannot fall through from one case label to another
					case "Start/End":
						kind = NodeKind.StartEnd;
						break;
					case "Decision":
						kind = NodeKind.Decision;
						break;

					case "Data":
						kind = NodeKind.Data;
						break;

					case "Process":           
						kind = NodeKind.Process;
						break;

					default:
						kind = NodeKind.Unknown;
 						break;

				}
				return kind;
			}
		}
	}

	public class Edge {
		// normalize
		public Edge(VisioConnector connector)
			: this(connector.Id, connector.From.NameU, connector.To.NameU, String.IsNullOrEmpty(connector.Label)? null: connector.Label.Trim(), connector.BeginArrow.HasValue ? connector.BeginArrow.Value.ToString() : "", connector.EndArrow.HasValue ? connector.EndArrow.Value.ToString() : "") {	}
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
		public override string ToString() { 
			var serializer = new JavaScriptSerializer();
			return serializer.Serialize(this);
		}
	}
	
}
