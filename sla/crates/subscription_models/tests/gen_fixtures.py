#!/usr/bin/env python3
"""Emit shared JSON fixtures for the subscription_models differential.

Writes subscription_models_fixtures.ml (OCaml, module Fixtures)
and subscription_models_fixtures.sla (fx_*() -> Str) with
byte-identical JSON texts on both sides.
"""
import pathlib

R1 = ('{"id":"gpt-5","name":"GPT 5","version":"2026-01-01",'
      '"model_picker_enabled":true,"is_chat_fallback":true,"auto":true,'
      '"supported_endpoints":["/responses","/chat/completions"],'
      '"capabilities":{"family":"gpt","limits":{"max_output_tokens":16384,'
      '"max_prompt_tokens":200000,"max_context_window_tokens":400000,'
      '"vision":{"supported_media_types":["image/png","application/pdf","text/plain"]}},'
      '"supports":{"tool_calls":true,"vision":true,"reasoning_effort":["low","high"],'
      '"adaptive_thinking":true,"max_thinking_budget":32000}},'
      '"billing":{"auto_discount":0.5,"token_prices":{"batch_size":1000,'
      '"default":{"input_price":2.5,"output_price":10,"cache_read_price":0.25,"cache_price":9}}}}')

R2 = ('{"id":"claude-x","name":"Claude X","version":"1","model_picker_enabled":false,'
      '"supported_endpoints":["/v1/messages"],'
      '"capabilities":{"family":"claude","limits":{"max_output_tokens":8192.9,'
      '"max_prompt_tokens":100000},"supports":{"tool_calls":false,"vision":true,'
      '"reasoning_effort":["medium"],"adaptive_thinking":true,"max_thinking_budget":10001}},'
      '"billing":{"token_prices":{"batch_size":3,'
      '"default":{"input_price":1,"output_price":2,"cache_price":0.1}}}}')

R3 = ('{"id":"grok-2","name":"Grok 2","version":"2","model_picker_enabled":true,'
      '"supported_endpoints":[],'
      '"capabilities":{"family":"grok","limits":{"max_output_tokens":4096,'
      '"max_prompt_tokens":50000},"supports":{"tool_calls":true,"max_thinking_budget":-5}}}')

R3B0 = R3.replace('"max_thinking_budget":-5', '"max_thinking_budget":0')

R4 = R1.replace('"billing":', '"policy":{"state":"disabled"},"billing":')

R5 = ('{"id":"m5","name":"M5","version":"1","model_picker_enabled":true,'
      '"capabilities":{"family":"f","limits":{"max_output_tokens":10,'
      '"max_prompt_tokens":20},"supports":{"vision":true}}}')

R6 = ('{"id":"m6","name":"M6","version":"1","model_picker_enabled":true,'
      '"capabilities":{"family":"f","limits":{"max_output_tokens":10,'
      '"max_prompt_tokens":"20"},"supports":{"tool_calls":true}}}')

R7 = ('{"id":"huge","name":"Huge","version":"1","model_picker_enabled":true,'
      '"capabilities":{"family":"f","limits":{"max_output_tokens":4611686018427387904,'
      '"max_prompt_tokens":1e30,"max_context_window_tokens":-4611686018427387904},'
      '"supports":{"tool_calls":true,"max_thinking_budget":5e18}},'
      '"billing":{"auto_discount":0,"token_prices":{"batch_size":0,'
      '"default":{"input_price":3,"output_price":4}}}}')

R8 = ('{"id":"gpt-5","name":"GPT 5 chat","version":"1","model_picker_enabled":true,'
      '"supported_endpoints":["/chat/completions",42,null,"/v1/messages"],'
      '"capabilities":{"family":"gpt","limits":{"max_output_tokens":100,'
      '"max_prompt_tokens":200},"supports":{"tool_calls":true}}}')

R9 = ('{"id":"first","id":"second","name":"Dup","name":"Dup2","version":"1",'
      '"model_picker_enabled":true,'
      '"capabilities":{"family":"f","limits":{"max_output_tokens":10,'
      '"max_prompt_tokens":20},"supports":{"tool_calls":true}}}')

R10 = ('{"id":"media-m","name":"Media","version":"1","model_picker_enabled":true,'
       '"supported_endpoints":["/chat/completions"],'
       '"capabilities":{"family":"f","limits":{"max_output_tokens":10,'
       '"max_prompt_tokens":20,"vision":{"supported_media_types":'
       '["image","image/","application/pdf"]}},"supports":{"tool_calls":true,"vision":false}}}')

R11 = ('{"id":"neg","name":"Neg","version":"1","model_picker_enabled":true,'
       '"capabilities":{"family":"f","limits":{"max_output_tokens":10,'
       '"max_prompt_tokens":20},"supports":{"tool_calls":true}},'
       '"billing":{"token_prices":{"batch_size":-5,'
       '"default":{"input_price":3,"output_price":4,"cache_price":1}}}}')

R12 = ('{"id":"m12","name":"M12","version":"1","model_picker_enabled":true,'
       '"capabilities":"nope"}')

R13 = ('{"id":"adapt-f","name":"AdaptF","version":"1","model_picker_enabled":true,'
       '"supported_endpoints":["/v1/messages"],'
       '"capabilities":{"family":"f","limits":{"max_output_tokens":10,'
       '"max_prompt_tokens":20},"supports":{"tool_calls":true,'
       '"reasoning_effort":["low"],"adaptive_thinking":false,"max_thinking_budget":100}}}')

MODELS_DATA = '{"data":[' + R1 + ',' + R4 + ',42,' + R3 + ']}'

TIERS1 = ('{"auto":{"tiers":['
          '{"id":"efficiency","type":"auto","status":{"enabled":true}},'
          '{"id":"balance","type":"auto","status":{"enabled":false}},'
          '{"id":"x","type":"other","status":{"enabled":true}},'
          '{"id":"y","type":"auto"},'
          '{"type":"auto","status":{"enabled":true}},'
          '{"id":"w","status":{"enabled":true}},'
          '{"id":"z","type":"auto","status":{"enabled":true}}]}}')
TIERS2 = '{"auto":5}'
TIERS3 = '{}'
TIERS4 = '{"auto":{"tiers":"no"}}'

DO1 = ('{"model_routers":[{"name":"zeta"},{"name":"alpha"},{"name":""},'
       '{"name":42},{},{"name":"alpha"},{"name":"Beta"},{"name":"a"}]}')
DO2 = '{"model_routers":"x"}'
DO3 = '{"model_routers":[null,"s",[]]}'

LITELLM_D1 = (
    '[{"model_name":"gpt-4o","litellm_params":{"model":"openai/gpt-4o"},'
    '"model_info":{"mode":"chat","max_input_tokens":128000,"max_output_tokens":16384,'
    '"supports_function_calling":true,"supports_vision":true,"supports_pdf_input":true,'
    '"supports_reasoning":false,"input_cost_per_token":0.0000025,"output_cost_per_token":0.00001}},'
    '{"model_name":"gpt-4o","litellm_params":{"model":"azure/gpt-4o"},'
    '"model_info":{"mode":"responses","max_input_tokens":100000.9,"max_output_tokens":8192,'
    '"supports_function_calling":true,"supports_vision":false,"supports_pdf_input":true,'
    '"supports_reasoning":true,"input_cost_per_token":9,"output_cost_per_token":9}},'
    '{"model_name":"claude-3","litellm_params":{"model":"anthropic/Claude-3-Opus"},'
    '"model_info":{"max_input_tokens":200000,"supports_function_calling":true,'
    '"supports_vision":true,"supports_pdf_input":false,"supports_reasoning":true,'
    '"input_cost_per_token":0.000015,"output_cost_per_token":0.000075,'
    '"cache_read_input_token_cost":0.0000015}},'
    '{"model_name":"embed","model_info":{"mode":"embedding"}},'
    '{"model_name":"","model_info":{}},'
    '{"model_info":{}},'
    '{"model_name":"nomode","model_info":"oops"},'
    '{"model_name":"mixed","model_info":{"mode":"chat"}},'
    '{"model_name":"mixed","model_info":{"mode":"completion"}},'
    '{"model_name":"claude-3","litellm_params":{"model":"bedrock/other"},'
    '"model_info":{"mode":"chat","max_input_tokens":50000,'
    '"supports_function_calling":false,"supports_vision":true,'
    '"supports_pdf_input":false,"supports_reasoning":true}}]')

LITELLM_INFO = '{"data":' + LITELLM_D1 + '}'

LISTED1 = ('{"data":[{"id":"m1","mode":"chat","max_input_tokens":1000,'
           '"max_output_tokens":100,"supports_vision":true},'
           '{"id":"m2","mode":"embedding"},{"id":""},'
           '{"id":"m1","mode":"responses","max_input_tokens":500},'
           '{"name":"x"},42,{"id":"claude-9"}]}')

PREV_SETTINGS = '{"baseURL":"old","keep":1,"temperature":0.5}'
PREV_BODY = '{"b":true}'
GOOGLE_SETTINGS = '{"thinkingSummaries":"off","x":1}'

PICKED1 = '{"session_token":"tok","expires_at":1700000000.5,"selected_model":{"id":"gpt-5"}}'
PICKED2 = '{"expires_at":1,"selected_model":{"id":"gpt-5"}}'
PICKED3 = '{"session_token":"tok","expires_at":"1","selected_model":{"id":"gpt-5"}}'
PICKED4 = '{"session_token":"tok","expires_at":1,"selected_model":"gpt-5"}'
PICKED5 = '{"session_token":"tok","expires_at":1,"selected_model":{}}'
PICKED6 = '{"session_token":"tok","expires_at":100,"selected_model":{"id":"gpt-5"}}'

RW_QUOTA_NUM = ('{"error":{"message":"quota","details":'
                '[{"@type":"type.googleapis.com/google.rpc.QuotaFailure",'
                '"violations":[{"quotaId":"PerMinute","quotaValue":0}]}]}}')
RW_QUOTA_STR = RW_QUOTA_NUM.replace('"quotaValue":0', '"quotaValue":"0"')
RW_QUOTA_BOOL = RW_QUOTA_NUM.replace('"quotaValue":0', '"quotaValue":true')
RW_MONTH = ('{"error":{"message":"quota","details":'
            '[{"@type":"google.rpc.QuotaFailure","violations":'
            '[{"quotaId":"Monthly","quotaValue":"100"}]},'
            '{"@type":"google.rpc.RetryInfo","retryDelay":"19104s"}]}}')
RW_RETRY = ('{"error":{"message":"slow","details":'
            '[{"@type":"google.rpc.RetryInfo","retryDelay":"10.2s"}]}}')
RW_RETRY2 = ('{"error":{"message":"slow","details":'
             '[{"@type":"google.rpc.RetryInfo"},'
             '{"@type":"google.rpc.RetryInfo","retryDelay":"45s"}]}}')
RW_SUFFIX = ('{"error":{"message":"m","details":'
             '[{"@type":"google.rpc.QuotaFailureX","violations":'
             '[{"quotaId":"PerMinute","quotaValue":"0"}]}]}}')
RW_RI_CI = ('{"error":{"message":"m","details":'
            '[{"@type":"GOOGLE.RPC.RETRYINFO","retryDelay":"30s"}]}}')
RW_PERDAY = ('{"error":{"details":'
             '[{"@type":"google.rpc.QuotaFailure","violations":'
             '[{"quotaId":"PerDay","quotaValue":"5"}]}]}}')
RW_MSG_RETRY = '{"error":{"message":"Please retry in 2m","details":[]}}'
RW_FORBIDDEN = '{"error":{"message":"forbidden","details":[]}}'
RW_PAY = '{"error":{"message":"pay up"}}'

GL1 = ('{"data":{"aiChatAvailableModels":{'
       '"selectableModels":[{"name":"GPT","ref":"gpt_5"},'
       '{"name":"Claude","ref":"claude/sonnet.4"}],'
       '"pinnedModel":{"name":"Pinned","ref":"pinned_ref"},'
       '"defaultModel":{"name":"Def","ref":"def_ref"}}}}')
GL2 = ('{"data":{"aiChatAvailableModels":{'
       '"selectableModels":[{"name":"GPT","ref":"gpt_5"}],'
       '"defaultModel":{"name":"Def","ref":"def_ref"}}}}')
GL3 = ('{"data":{"aiChatAvailableModels":{'
       '"selectableModels":[{"name":"GPT","ref":"gpt_5"}]}}}')
GL4 = ('{"data":{"aiChatAvailableModels":{'
       '"selectableModels":[],'
       '"defaultModel":{"name":"Def","ref":"def_ref"}}}}')
GL5 = ('{"data":{"aiChatAvailableModels":{'
       '"selectableModels":[{"name":"NoRef","ref":""},{"ref":"x"},'
       '{"name":"Ok","ref":"ok_ref"}],'
       '"pinnedModel":"str","defaultModel":{"name":"D","ref":""}}}}')
GL6 = ('{"data":{"aiChatAvailableModels":{'
       '"selectableModels":"nope",'
       '"defaultModel":{"name":"Def","ref":"def_ref"}}}}')
GL7 = '{"data":null}'
GL8 = '{"data":{"aiChatAvailableModels":null}}'
GL9 = '{"data":"x"}'

R14 = ('{"id":"nobudget","name":"NoBudget","version":"1","model_picker_enabled":true,'
       '"supported_endpoints":["/v1/messages"],'
       '"capabilities":{"family":"f","limits":{"max_output_tokens":10,'
       '"max_prompt_tokens":20},"supports":{"tool_calls":true,'
       '"reasoning_effort":["low"],"adaptive_thinking":false}}}')

R15 = ('{"id":"chatpdf","name":"ChatPdf","version":"1","model_picker_enabled":true,'
       '"supported_endpoints":["/chat/completions"],'
       '"capabilities":{"family":"f","limits":{"max_output_tokens":10,'
       '"max_prompt_tokens":20,"vision":{"supported_media_types":["application/pdf"]}},'
       '"supports":{"tool_calls":true,"vision":true}}}')

R16 = ('{"id":"batchstr","name":"BatchStr","version":"1","model_picker_enabled":true,'
       '"capabilities":{"family":"f","limits":{"max_output_tokens":10,'
       '"max_prompt_tokens":20},"supports":{"tool_calls":true}},'
       '"billing":{"token_prices":{"batch_size":"100","default":"x"}}}')

R17 = R1.replace('"billing":', '"policy":{"state":"enabled"},"billing":')

R18 = ('{"id":"nopicker","name":"NoPicker","version":"1",'
       '"capabilities":{"family":"f","limits":{"max_output_tokens":10,'
       '"max_prompt_tokens":20},"supports":{"tool_calls":true}}}')

R19 = ('{"id":"edge","name":"Edge","version":"1","model_picker_enabled":true,'
       '"capabilities":{"family":"f","limits":{"max_output_tokens":-5e18,'
       '"max_prompt_tokens":4611686018427387903},"supports":{"tool_calls":true}},'
       '"billing":{"token_prices":{"batch_size":8,'
       '"default":{"input_price":0.1,"output_price":0.2}}}}')

LITELLM_D2 = (
    '[{"model_name":"cachem","model_info":{"mode":"chat","max_input_tokens":100,'
    '"input_cost_per_token":0.000001,"output_cost_per_token":0.000002,'
    '"cache_creation_input_token_cost":0.000003}},'
    '{"model_name":"nocost","model_info":{"mode":"chat","input_cost_per_token":0.000001}},'
    '{"model_name":"nocost2","model_info":{"mode":"chat","output_cost_per_token":0.000001}}]')

DO4 = ('{"model_routers":[{"name":"z"},{"name":"\u00e9"},{"name":"aa"},'
       '{"name":"a\u00e9"}]}')

GL10 = ('{"data":{"aiChatAvailableModels":{'
        '"selectableModels":[{"name":"A","ref":"same_ref"},'
        '{"name":"B","ref":"same_ref"}],'
        '"defaultModel":{"name":"Def","ref":"same_ref"}}}}')

FIXTURES = [
    ("r1", R1), ("r2", R2), ("r3", R3), ("r3b0", R3B0), ("r4", R4),
    ("r5", R5), ("r6", R6), ("r7", R7), ("r8", R8), ("r9", R9),
    ("r10", R10), ("r11", R11), ("r12", R12), ("r13", R13),
    ("r14", R14), ("r15", R15), ("r16", R16), ("r17", R17),
    ("r18", R18), ("r19", R19),
    ("models_data", MODELS_DATA),
    ("tiers1", TIERS1), ("tiers2", TIERS2), ("tiers3", TIERS3),
    ("tiers4", TIERS4),
    ("do1", DO1), ("do2", DO2), ("do3", DO3), ("do4", DO4),
    ("litellm_d1", LITELLM_D1), ("litellm_d2", LITELLM_D2),
    ("litellm_info", LITELLM_INFO),
    ("listed1", LISTED1),
    ("prev_settings", PREV_SETTINGS), ("prev_body", PREV_BODY),
    ("google_settings", GOOGLE_SETTINGS),
    ("picked1", PICKED1), ("picked2", PICKED2), ("picked3", PICKED3),
    ("picked4", PICKED4), ("picked5", PICKED5), ("picked6", PICKED6),
    ("rw_quota_num", RW_QUOTA_NUM), ("rw_quota_str", RW_QUOTA_STR),
    ("rw_quota_bool", RW_QUOTA_BOOL), ("rw_month", RW_MONTH),
    ("rw_retry", RW_RETRY), ("rw_retry2", RW_RETRY2),
    ("rw_suffix", RW_SUFFIX), ("rw_ri_ci", RW_RI_CI),
    ("rw_perday", RW_PERDAY), ("rw_msg_retry", RW_MSG_RETRY),
    ("rw_forbidden", RW_FORBIDDEN), ("rw_pay", RW_PAY),
    ("gl1", GL1), ("gl2", GL2), ("gl3", GL3), ("gl4", GL4),
    ("gl5", GL5), ("gl6", GL6), ("gl7", GL7), ("gl8", GL8),
    ("gl9", GL9), ("gl10", GL10),
]

here = pathlib.Path(__file__).resolve().parent

ml = ["(* Generated by gen_fixtures.py: shared JSON fixtures. *)", ""]
for name, text in FIXTURES:
    assert "|}" not in text
    ml.append(f"let fx_{name} = {{|{text}|}}")
ml.append("")
(here / "subscription_models_fixtures.ml").write_text("\n".join(ml))

sla = ["// Generated by gen_fixtures.py: shared JSON fixtures.", ""]
for name, text in FIXTURES:
    esc = text.replace("\\", "\\\\").replace('"', '\\"')
    sla.append(f'fn fx_{name}() -> Str {{ return str_from_string("{esc}"); }}')
sla.append("")
(here / "subscription_models_fixtures.sla").write_text("\n".join(sla))

print(f"wrote {len(FIXTURES)} fixtures")
