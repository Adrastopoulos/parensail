(ns parensail.provider.turns)

;;; One turn that reasons, speaks, and calls the tool, as each protocol sends it.

(def protocols [:openai-chat :openai-responses :anthropic-messages])

(def code "{\"code\":\"(+ 1 2)\"}")

(def tool-turn
  {:openai-chat
   [{:choices [{:delta {:role "assistant" :content nil :reasoning_content "Add "}}]}
    {:choices [{:delta {:reasoning_content "them." :reasoning_details [{:type "reasoning.encrypted" :data "sealed"}]}}]}
    {:choices [{:delta {:content "Checking."}}]}
    {:choices [{:delta {:tool_calls [{:index 0 :id "call_1" :type "function"
                                      :function {:name "repl" :arguments ""}
                                      :extra_content {:google {:thought_signature "sealed"}}}]}}]}
    {:choices [{:delta {:tool_calls [{:index 0 :function {:arguments (subs code 0 9)}}]}}]}
    {:choices [{:delta {:tool_calls [{:index 0 :function {:arguments (subs code 9)}}]}}]}
    {:choices [{:delta {} :finish_reason "tool_calls"}]}
    {:choices [] :usage {:total_tokens 9}}
    "[DONE]"]
   :openai-responses
   [{:type "response.created" :response {:status "in_progress" :error nil}}
    {:type "response.output_item.done" :output_index 0
     :item {:type "reasoning" :id "rs_1" :summary [] :encrypted_content "sealed"}}
    {:type "response.output_text.delta" :output_index 1 :delta "Checking."}
    {:type "response.output_item.done" :output_index 1
     :item {:type "message" :id "msg_1" :role "assistant" :status "completed" :phase "commentary"
            :content [{:type "output_text" :text "Checking." :annotations []}]}}
    {:type "response.function_call_arguments.delta" :output_index 2 :delta code}
    {:type "response.output_item.done" :output_index 2
     :item {:type "function_call" :id "fc_1" :call_id "call_1" :name "repl" :arguments code :status "completed"}}
    {:type "response.completed" :response {:status "completed" :error nil :output []}}]
   :anthropic-messages
   [{:type "message_start" :message {:role "assistant" :content []}}
    {:type "content_block_start" :index 0 :content_block {:type "thinking" :thinking "" :signature ""}}
    {:type "ping"}
    {:type "content_block_delta" :index 0 :delta {:type "thinking_delta" :thinking ""}}
    {:type "content_block_delta" :index 0 :delta {:type "signature_delta" :signature "sealed"}}
    {:type "content_block_stop" :index 0}
    {:type "content_block_start" :index 1 :content_block {:type "redacted_thinking" :data "sealed"}}
    {:type "content_block_start" :index 2 :content_block {:type "text" :text ""}}
    {:type "content_block_delta" :index 2 :delta {:type "text_delta" :text "Checking."}}
    {:type "content_block_start" :index 3 :content_block {:type "tool_use" :id "call_1" :name "repl" :input {}}}
    {:type "content_block_delta" :index 3 :delta {:type "input_json_delta" :partial_json ""}}
    {:type "content_block_delta" :index 3 :delta {:type "input_json_delta" :partial_json (subs code 0 9)}}
    {:type "content_block_delta" :index 3 :delta {:type "input_json_delta" :partial_json (subs code 9)}}
    {:type "message_delta" :delta {:stop_reason "tool_use"} :usage {:output_tokens 9}}
    {:type "message_stop"}]})

(def text-turn
  {:openai-chat
   [{:choices [{:delta {:content "It is "}}]}
    {:choices [{:delta {:content "3."} :finish_reason "stop"}]}
    "[DONE]"]
   :openai-responses
   [{:type "response.output_text.delta" :output_index 0 :delta "It is "}
    {:type "response.output_text.delta" :output_index 0 :delta "3."}
    {:type "response.output_item.done" :output_index 0
     :item {:type "message" :role "assistant" :content [{:type "output_text" :text "It is 3."}]}}
    {:type "response.completed" :response {:status "completed"}}]
   :anthropic-messages
   [{:type "content_block_start" :index 0 :content_block {:type "text" :text ""}}
    {:type "content_block_delta" :index 0 :delta {:type "text_delta" :text "It is "}}
    {:type "content_block_delta" :index 0 :delta {:type "text_delta" :text "3."}}
    {:type "message_delta" :delta {:stop_reason "end_turn"}}
    {:type "message_stop"}]})

(def prompt
  [{:role "system" :content "Be brief."} {:role "user" :content "Add 1 and 2."}])
