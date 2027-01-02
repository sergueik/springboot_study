package example;

/**
 * Copyright 2026 Serguei Kouzmine
 */
import java.io.File;
import java.lang.reflect.Type;
import java.nio.file.Files;
import java.nio.file.Paths;
import java.nio.file.WatchService;
import java.nio.file.WatchKey;
import java.nio.file.WatchEvent;
import java.io.IOException;
import java.nio.file.FileSystems;

import static java.nio.file.StandardWatchEventKinds.ENTRY_CREATE;
import static java.nio.file.StandardWatchEventKinds.ENTRY_MODIFY;
import static java.nio.file.StandardWatchEventKinds.ENTRY_DELETE;

import java.util.concurrent.Executors;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.TimeUnit;
import java.util.Arrays;
import java.util.Base64;
import java.util.HashMap;
import java.util.Map;
import java.util.regex.MatchResult;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.springframework.boot.CommandLineRunner;
import org.springframework.boot.SpringApplication;
import org.springframework.boot.autoconfigure.SpringBootApplication;

import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.lang.reflect.Type;
import java.nio.file.Files;
import java.nio.file.Paths;
import java.nio.file.WatchService;
import java.nio.file.WatchKey;
import java.nio.file.WatchEvent;
import java.io.IOException;
import java.nio.file.FileSystems;

import static java.nio.file.StandardWatchEventKinds.ENTRY_CREATE;
import static java.nio.file.StandardWatchEventKinds.ENTRY_MODIFY;
import static java.nio.file.StandardWatchEventKinds.ENTRY_DELETE;

import java.util.Arrays;
import java.util.Base64;
import java.util.HashMap;
import java.util.Map;
import java.util.regex.MatchResult;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.springframework.boot.CommandLineRunner;
import org.springframework.boot.SpringApplication;
import org.springframework.boot.autoconfigure.SpringBootApplication;
import org.springframework.stereotype.Component;

import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.concurrent.Executors;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.TimeUnit;

@SpringBootApplication
@Component
@SuppressWarnings("unused")
public class Application implements CommandLineRunner {
	private static final Logger logger = LoggerFactory.getLogger(Application.class);
	private static boolean debug = false;

	public static void main(String[] args) {
		SpringApplication.run(Application.class, args);
	}

	@Override
	public void run(String... args) throws IOException, InterruptedException {
		Map<String, String> cli = parseArgs(args);
		String dirname = "/tmp";
		long timeout = 30;

		if (cli.containsKey("debug")) {
			debug = true;
		}
		if (debug)
			System.err.println(cli.keySet());
		if (cli.containsKey("help")) {
			System.err.println(String.format("Usage: %s -dirname <dirname> -timeout <timeout>", "jar"));
			return;
		}
		if (cli.containsKey("dirname"))
			dirname = cli.get("dirname");
		if (cli.containsKey("timeout"))
			try {
				timeout = Long.parseLong(cli.get("timeout"));
			} catch (NumberFormatException e) {
				System.err.println("Invalid integer format");
				return;
			}
		if (dirname == null) {
			System.err.println("Missing required argument: dirname");
			return;
		}
		logger.info("Monitoring: {}", dirname);
		ScheduledExecutorService watchdog = Executors.newSingleThreadScheduledExecutor(r -> {
			Thread thread = new Thread(r, "timer");
			thread.setDaemon(true);
			return thread;
		});
		final long _timeout = timeout;
		WatchService watchService = FileSystems.getDefault().newWatchService();
		watchdog.schedule(() -> {
			logger.info("Timeout {} second reached! Exiting program.",_timeout);
			try {
				watchService.close();
				watchdog.shutdown();
			} catch (IOException e) {
				logger.debug("Ignore exception {}", e.toString());
				System.exit(0);				
			}
		}, timeout, TimeUnit.SECONDS);
		Paths.get(dirname).register(watchService, ENTRY_CREATE, ENTRY_MODIFY, ENTRY_DELETE);
		// monitor for for real-time file system events : directory entry created
		// modified deleted

		while (true) {
			WatchKey key = watchService.take();
			for (WatchEvent<?> event : key.pollEvents())
				logger.info("{} {}", event.kind(), event.context());
			key.reset();
		}

		// unreachable statement
		// return;
	}

	private static Map<String, String> parseArgs(String[] args) {
		if (Arrays.asList(args).contains("debug"))
			System.err.println("Processing: " + Arrays.asList(args));
		Map<String, String> map = new HashMap<>();
		for (int i = 0; i < args.length - 1; i++) {
			if (args[i].startsWith("-")) {
				map.put(args[i].substring(1), args[i + 1]);
				i++;
			}
		}
		return map;
	}

}
