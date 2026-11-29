package dev.local.ai.core.models;

import dev.local.ai.core.connections.GoogleConnection;
import dev.local.ai.core.connections.ModelProviderConnection;
import dev.local.ai.core.connections.OllamaConnection;
import dev.local.ai.core.connections.OpenAIConnection;

public class ModelServicesFactory {

    public static AvailableModelsService forConnection(ModelProviderConnection connection) {
        if (connection == null) {
            throw new IllegalArgumentException("Connection cannot be null");
        }
		// patterns in switch statements are a preview feature and are disabled by
		// default in Java 17
		switch (connection.name()) {
		case "OllamaConnection ollamaConnection":
            return new OllamaModelService((OllamaConnection) connection);
		case "OpenAIConnection openAIConnection":
            return new OpenAIModelService((OpenAIConnection) connection);
		case "GoogleConnection googleConnection":
            return new GoogleGeminiModelService((GoogleConnection) connection);
		default:
            throw new IllegalArgumentException("Unsupported connection type: " + connection.getClass());
		}
       /*
        switch(connection){
            case OllamaConnection ollamaConnection:
                return new OllamaModelService(ollamaConnection);
            case OpenAIConnection openAIConnection:
                return new OpenAIModelService(openAIConnection);
            case GoogleConnection googleConnection:
                return new GoogleGeminiModelService(googleConnection);
            default:
                throw new IllegalArgumentException("Unsupported connection type: " + connection.getClass());
        }
        */
    }
}
