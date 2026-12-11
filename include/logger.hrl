%% logging callbacks

-include_lib("kernel/include/logger.hrl").

-define(PRINT(Format, Args), io:format(Format, Args)).

-define(DEBUG(Format, Args), ?LOG_DEBUG(Format, Args)).

-define(INFO_MSG(Format, Args), ?LOG_INFO(Format, Args)).

-define(WARNING_MSG(Format, Args), ?LOG_WARNING(Format, Args)).

-define(ERROR_MSG(Format, Args), ?LOG_ERROR(Format, Args)).

-define(CRITICAL_MSG(Format, Args), ?LOG_CRITICAL(Format, Args)).
