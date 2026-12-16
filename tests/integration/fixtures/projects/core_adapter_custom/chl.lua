package("custom_adapter_test")

local my_adapter = target("custom_panic", "core-adapter")
my_adapter:match("adapter/*.chl")

local app = target("app", "executable")
app:match("main.chl")
app:core_adapter("custom_panic")
