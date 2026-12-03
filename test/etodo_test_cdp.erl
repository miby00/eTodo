-module(etodo_test_cdp).

%% Adapted from rmCMG/tests/rmcmg_test_cdp.erl; see rmcmg-browser-LICENSE.

-export([connect/2, close/1, command/3]).
-export([encode_frame/2, decode_frame/1, decode_response/2]).

-define(TIMEOUT_MS, 30000).
-define(MAX_FRAME_SIZE, 16777216).

connect(Port, Path) when is_integer(Port), Port > 0, is_binary(Path) ->
    case gen_tcp:connect({127, 0, 0, 1}, Port,
                         [binary, {packet, raw}, {active, false}], ?TIMEOUT_MS) of
        {ok, Socket} ->
            try websocket_handshake(Socket, Port, Path) of
                ok -> {ok, #{socket => Socket, id => 1, buffer => <<>>}}
            catch
                Class:Reason ->
                    gen_tcp:close(Socket),
                    {error, {websocket_handshake, Class, Reason}}
            end;
        Error -> Error
    end.

close(#{socket := Socket}) ->
    try gen_tcp:close(Socket)
    catch _:_ -> ok
    end,
    ok.

command(State = #{socket := Socket, id := Id}, Method, Params) ->
    Message = json:encode(#{id => Id, method => Method, params => Params}),
    case gen_tcp:send(Socket, encode_frame(iolist_to_binary(Message), 1)) of
        ok ->
            case receive_response(State, Id) of
                {ok, Response} -> {decode_response(Id, Response), State#{id := Id + 1}};
                {error, Reason} -> {{error, Reason}, State}
            end;
        {error, Reason} -> {{error, {websocket_send, Reason}}, State}
    end.

decode_response(Id, #{<<"id">> := Id, <<"error">> := Error}) ->
    {error, {cdp_error, Error}};
decode_response(Id, #{<<"id">> := Id, <<"result">> := Result}) ->
    {ok, Result};
decode_response(Id, Response) ->
    {error, {invalid_cdp_response, Id, Response}}.

websocket_handshake(Socket, Port, Path) ->
    Key = base64:encode(crypto:strong_rand_bytes(16)),
    Request = ["GET ", Path, " HTTP/1.1\r\n",
               "Host: 127.0.0.1:", integer_to_list(Port), "\r\n",
               "Upgrade: websocket\r\nConnection: Upgrade\r\n",
               "Sec-WebSocket-Version: 13\r\nSec-WebSocket-Key: ", Key, "\r\n",
               "Origin: http://127.0.0.1\r\n\r\n"],
    ok = gen_tcp:send(Socket, Request),
    Headers = receive_headers(Socket, <<>>),
    validate_handshake(Headers, Key).

receive_headers(Socket, Data) when byte_size(Data) =< 16384 ->
    case binary:match(Data, <<"\r\n\r\n">>) of
        {_, _} -> Data;
        nomatch ->
            case gen_tcp:recv(Socket, 1, ?TIMEOUT_MS) of
                {ok, Byte} -> receive_headers(Socket, <<Data/binary, Byte/binary>>);
                {error, Reason} -> error({handshake_receive, Reason})
            end
    end;
receive_headers(_Socket, _Data) ->
    error(handshake_headers_too_large).

validate_handshake(Headers, Key) ->
    [Status | HeaderLines] = binary:split(Headers, <<"\r\n">>, [global]),
    case binary:match(Status, <<" 101 ">>) of
        nomatch -> error({unexpected_websocket_status, Status});
        _ -> ok
    end,
    Expected = base64:encode(crypto:hash(sha, <<Key/binary,
        "258EAFA5-E914-47DA-95CA-C5AB0DC85B11">>)),
    HeaderMap = lists:foldl(fun parse_header/2, #{}, HeaderLines),
    Expected = maps:get(<<"sec-websocket-accept">>, HeaderMap, undefined),
    ok.

parse_header(Line, Acc) ->
    case binary:split(Line, <<":">>) of
        [Name, Value] ->
            maps:put(string:lowercase(string:trim(Name)), string:trim(Value), Acc);
        _ -> Acc
    end.

encode_frame(Payload, Opcode) when is_binary(Payload), Opcode >= 0, Opcode =< 15 ->
    Length = byte_size(Payload),
    Mask = crypto:strong_rand_bytes(4),
    LengthHeader = case Length of
        N when N < 126 -> <<1:1, N:7>>;
        N when N < 65536 -> <<1:1, 126:7, N:16/big>>;
        N -> <<1:1, 127:7, N:64/big>>
    end,
    Masked = mask_payload(Payload, Mask, 0, []),
    <<1:1, 0:3, Opcode:4, LengthHeader/bitstring, Mask/binary,
      (iolist_to_binary(lists:reverse(Masked)))/binary>>.

mask_payload(<<>>, _Mask, _Index, Acc) -> Acc;
mask_payload(<<Byte, Rest/binary>>, Mask, Index, Acc) ->
    MaskByte = binary:at(Mask, Index rem 4),
    mask_payload(Rest, Mask, Index + 1, [<<(Byte bxor MaskByte)>> | Acc]).

decode_frame(<<>>) -> {more, <<>>};
decode_frame(<<_Fin:1, Rsv:3, Opcode:4, Masked:1, LengthCode:7, Rest/binary>>)
        when Rsv =:= 0 ->
    case frame_length(LengthCode, Rest) of
        more -> {more, Rest};
        {ok, Length, AfterLength} when Length =< ?MAX_FRAME_SIZE ->
            decode_frame_payload(Opcode, Masked, Length, AfterLength);
        {ok, Length, _} -> {error, {frame_too_large, Length}}
    end;
decode_frame(<<_Fin:1, Rsv:3, _Opcode:4, _Masked:1, _LengthCode:7, _/binary>>) ->
    {error, {reserved_bits_set, Rsv}};
decode_frame(_Incomplete) ->
    {more, <<>>}.

frame_length(Length, Rest) when Length < 126 -> {ok, Length, Rest};
frame_length(126, <<Length:16/big, Rest/binary>>) -> {ok, Length, Rest};
frame_length(127, <<Length:64/big, Rest/binary>>) -> {ok, Length, Rest};
frame_length(126, _Rest) -> more;
frame_length(127, _Rest) -> more.

decode_frame_payload(Opcode, 0, Length, Rest) when byte_size(Rest) >= Length ->
    <<Payload:Length/binary, Extra/binary>> = Rest,
    {ok, Opcode, Payload, Extra};
decode_frame_payload(Opcode, 1, Length, <<Mask:4/binary, Rest/binary>>)
        when byte_size(Rest) >= Length ->
    <<Payload:Length/binary, Extra/binary>> = Rest,
    Unmasked = unmask_payload(Payload, Mask, 0, []),
    {ok, Opcode, iolist_to_binary(lists:reverse(Unmasked)), Extra};
decode_frame_payload(_Opcode, _Masked, _Length, _Rest) ->
    {more, <<>>}.

unmask_payload(<<>>, _Mask, _Index, Acc) -> Acc;
unmask_payload(<<Byte, Rest/binary>>, Mask, Index, Acc) ->
    MaskByte = binary:at(Mask, Index rem 4),
    unmask_payload(Rest, Mask, Index + 1, [<<(Byte bxor MaskByte)>> | Acc]).

receive_response(State, Id) ->
    case receive_message(State) of
        {ok, Message, Next} ->
            try json:decode(Message) of
                #{<<"id">> := Id} = Response -> {ok, Response};
                _EventOrOtherResponse -> receive_response(Next, Id)
            catch
                Class:Reason -> {error, {invalid_cdp_json, Class, Reason}}
            end;
        {error, Reason} -> {error, Reason}
    end.

receive_message(State = #{socket := Socket}) ->
    case receive_frame(State) of
        {ok, 1, Payload, Next} -> {ok, Payload, Next};
        {ok, 2, Payload, Next} -> {ok, Payload, Next};
        {ok, 9, Payload, Next} ->
            ok = gen_tcp:send(Socket, encode_frame(Payload, 10)),
            receive_message(Next);
        {ok, 10, _Payload, Next} -> receive_message(Next);
        {ok, 8, _Payload, _Next} -> {error, websocket_closed};
        {ok, Opcode, _Payload, _Next} -> {error, {unsupported_websocket_opcode, Opcode}};
        {error, Reason} -> {error, Reason}
    end.

receive_frame(State = #{socket := Socket, buffer := Buffer}) ->
    case decode_frame(Buffer) of
        {ok, Opcode, Payload, Rest} -> {ok, Opcode, Payload, State#{buffer := Rest}};
        {error, Reason} -> {error, Reason};
        {more, _} ->
            case gen_tcp:recv(Socket, 0, ?TIMEOUT_MS) of
                {ok, Data} -> receive_frame(State#{buffer := <<Buffer/binary, Data/binary>>});
                {error, Reason} -> {error, {websocket_receive, Reason}}
            end
    end.
