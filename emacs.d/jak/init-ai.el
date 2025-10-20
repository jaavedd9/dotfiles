(use-package gptel
  :ensure t
  :config
  ;; Use environment variable for API key security
  (setq gptel-api-key (getenv "OPENAI_API_KEY")))

(provide 'init-ai)
