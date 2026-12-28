%%% This library is free software; you can redistribute it and/or
%%% modify it under the terms of the GNU Lesser General Public
%%% License as published by the Free Software Foundation; either
%%% version 2.1 of the License, or (at your option) any later version.
%%%
%%% This library is distributed in the hope that it will be useful,
%%% but WITHOUT ANY WARRANTY; without even the implied warranty of
%%% MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
%%% Lesser General Public License for more details.
%%%
%%% You should have received a copy of the GNU Lesser General Public
%%% License along with this library; if not, write to the Free Software
%%% Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston,
%%% MA  02110-1301  USA

%%% @doc Support for protobuf editions.
%%%
%%% In a file with `edition = "2023";' (or later) instead of a `syntax', the
%%% behaviour of a field is controlled by features. A feature gets its value
%%% from the field's options, else from the file's options, else from the
%%% defaults for the edition.
%%%
%%% The features are translated to what gpb already uses for proto2 and
%%% proto3, so that nothing past this point needs to know about features:
%%%
%%% <ul>
%%%   <li>`field_presence' determines the occurrence: `EXPLICIT' becomes
%%%       `optional', `IMPLICIT' becomes `defaulty' and `LEGACY_REQUIRED'
%%%       becomes `required'.</li>
%%%   <li>`repeated_field_encoding' determines the `packed' option.</li>
%%%   <li>`message_encoding = DELIMITED' changes the type of the field from
%%%       `{msg,Name}' to `{group,Name}'. The definition is still a
%%%       `{{msg,Name},Fields}' since the message can also be used on its own
%%%       or in fields that are length-prefixed.</li>
%%% </ul>
%%%
%%% Other features don't affect gpb: enums are always treated as open, just
%%% like for proto2 and proto3.
%%%
%%% See [https://protobuf.dev/editions/features/] for more info.
%%% @end
%%% @private
-module(gpb_editions).

-export([is_supported/1, supported/0]).
-export([edition_to_descr/1, edition_from_descr/1]).
-export([expand_feature_opts/1]).
-export([resolve_features_one_file/1]).
-export([apply_features_all_files/1]).

-include("../include/gpb.hrl").

%% Synthetic field option for carrying resolved features from the processing
%% of each file, until references have been resolved.
-define(features, '$features').

%% @doc Return the supported editions
-spec supported() -> [string()].
supported() ->
    [Edition || {Edition, _, _} <- editions()].

-spec is_supported(term()) -> boolean().
is_supported(Edition) ->
    lists:keymember(Edition, 1, editions()).

%% {Edition, Number in descriptor.proto, Symbol in descriptor.proto}
editions() ->
    [{"2023", 1000, 'EDITION_2023'},
     {"2024", 1001, 'EDITION_2024'}].

%% @doc Return the value for an edition in a FileDescriptorProto.
%% This is the integer, since the symbol might not be included in the version
%% of the descriptor.proto that gpb was built with.
-spec edition_to_descr(string()) -> integer().
edition_to_descr(Edition) ->
    {Edition, Num, _Sym} = lists:keyfind(Edition, 1, editions()),
    Num.

-spec edition_from_descr(atom() | integer()) -> {ok, string()} | error.
edition_from_descr(NumOrSym) ->
    case [E || {E, Num, Sym} <- editions(), NumOrSym == Num
                                                orelse NumOrSym == Sym] of
        [Edition] -> {ok, Edition};
        []        -> error
    end.

%% @doc Options for features can be specified either one by one, as in
%% `features.field_presence = IMPLICIT', or as an aggregate, as in
%% `features = { field_presence: IMPLICIT }'. Turn any aggregates into the
%% first form.
-spec expand_feature_opts([Opt]) -> [Opt] when
      Opt :: {atom() | list(), term()} | atom().
expand_feature_opts(Opts) ->
    lists:append(
      [case Opt of
           {features, {uninterpreted, Str}} ->
               [{[features, Name], Value} || {Name, Value} <- parse_aggr(Str)];
           _ ->
               [Opt]
       end
       || Opt <- Opts]).

parse_aggr(Str) ->
    Bin = unicode:characters_to_binary(Str),
    {ok, Tokens, _EndLine} = gpb_scan:binary(Bin),
    parse_aggr_2(Tokens, 0).

%% Pick {name: value} at the outermost level, skip over other things,
%% such as language specific features: {[pb.cpp]: {name: value}}
parse_aggr_2([{'{',_,_} | Rest], Depth) ->
    parse_aggr_2(Rest, Depth + 1);
parse_aggr_2([{'}',_,_} | Rest], Depth) ->
    parse_aggr_2(Rest, Depth - 1);
parse_aggr_2([{Name,_,_}, {':',_,_}, {Value,_,_} | Rest], 1)
  when is_binary(Name), is_binary(Value) ->
    [{binary_to_atom(Name, utf8), binary_to_atom(Value, utf8)}
     | parse_aggr_2(Rest, 1)];
parse_aggr_2([_ | Rest], Depth) ->
    parse_aggr_2(Rest, Depth);
parse_aggr_2([], _Depth) ->
    [].

%% @doc Resolve features for fields in one file.
%%
%% The definitions are expected to be flattened. References to other types
%% need not have been resolved. The occurrence is set for each field.
%% The remaining features need to know what the types refer to, see {@link
%% apply_features_all_files/1}.
%%
%% If the file does not use editions, the definitions are left as is.
-spec resolve_features_one_file(gpb_defs:defs()) ->
          {ok, gpb_defs:defs()} | {error, [Reason::term()]}.
resolve_features_one_file(Defs) ->
    case lists:keymember(edition, 1, Defs) of
        true  -> resolve_features_one_file_2(Defs);
        false -> {ok, Defs}
    end.

resolve_features_one_file_2(Defs) ->
    FileOpts = [{Name, Value} || {option, Name, Value} <- Defs],
    try override_features(default_features(), FileOpts) of
        FileFeatures ->
            {Defs1, Errors} =
                lists:mapfoldl(
                  fun(Def, Acc) -> resolve_def(Def, FileFeatures, Acc) end,
                  [],
                  Defs),
            if Errors == [] -> {ok, Defs1};
               Errors /= [] -> {error, lists:reverse(Errors)}
            end
    catch throw:{invalid_feature, Name, Value} ->
            {error, [{invalid_feature_value, file, Name, Value}]}
    end.

%% These are the same for all supported editions.
%% Included are only features that affect gpb.
default_features() ->
    #{field_presence          => 'EXPLICIT',
      repeated_field_encoding => 'PACKED',
      message_encoding        => 'LENGTH_PREFIXED'}.

feature_values(field_presence) ->
    ['EXPLICIT', 'IMPLICIT', 'LEGACY_REQUIRED'];
feature_values(repeated_field_encoding) ->
    ['PACKED', 'EXPANDED'];
feature_values(message_encoding) ->
    ['LENGTH_PREFIXED', 'DELIMITED'].

override_features(Features, Opts) ->
    lists:foldl(
      fun({[features, Name], Value}, Acc) when is_map_key(Name, Acc) ->
              case lists:member(Value, feature_values(Name)) of
                  true  -> Acc#{Name := Value};
                  false -> throw({invalid_feature, Name, Value})
              end;
         (_OtherOpt, Acc) ->
              Acc
      end,
      Features,
      expand_feature_opts(Opts)).

resolve_def({{msg, MsgName}, Fields}, Features, Errors) ->
    {Fields1, Errors1} = resolve_fields(Fields, msg, MsgName, Features, Errors),
    {{{msg, MsgName}, Fields1}, Errors1};
resolve_def({{extend, {eref2,_,Name,_}=Ref}, Fields}, Features, Errors) ->
    {Fields1, Errors1} = resolve_fields(Fields, extend, Name, Features, Errors),
    {{{extend, Ref}, Fields1}, Errors1};
resolve_def({{ext_origin, Ref}, {Root, Fields}}, Features, Errors) ->
    %% Same fields as in the corresponding extend: don't report errors twice.
    {eref2,_,Name,_} = Ref,
    {Fields1, _} = resolve_fields(Fields, extend, Name, Features, []),
    {{{ext_origin, Ref}, {Root, Fields1}}, Errors};
resolve_def({{group, GroupName}, _Fields}=Def, _Features, Errors) ->
    {Def, [{group_not_allowed_in_editions, GroupName} | Errors]};
resolve_def(OtherDef, _Features, Errors) ->
    {OtherDef, Errors}.

resolve_fields(Fields, Where, MsgName, Features, Errors) ->
    lists:mapfoldl(
      fun(#?gpb_field{}=Field, Acc) ->
              resolve_field(Field, Where, MsgName, Features, Acc);
         (#gpb_oneof{fields=OFields}=Oneof, Acc) ->
              {OFields1, Acc1} = resolve_fields(OFields, oneof, MsgName,
                                                Features, Acc),
              {Oneof#gpb_oneof{fields=OFields1}, Acc1}
      end,
      Errors,
      Fields).

resolve_field(#?gpb_field{name=FName, occurrence=Occurrence, opts=Opts}=Field,
              Where, MsgName, FileFeatures, Errors) ->
    try override_features(FileFeatures, Opts) of
        Features ->
            Field1 = Field#?gpb_field{opts=[{?features, Features} | Opts]},
            case resolve_occurrence(Occurrence, Where, Features) of
                {ok, Occurrence1} ->
                    {Field1#?gpb_field{occurrence=Occurrence1}, Errors};
                error ->
                    Reason = {editions_unallowed_occurrence,
                              MsgName, FName, Occurrence},
                    {Field1, [Reason | Errors]}
            end
    catch throw:{invalid_feature, Name, Value} ->
            Reason = {invalid_feature_value, {MsgName, FName}, Name, Value},
            {Field, [Reason | Errors]}
    end.

resolve_occurrence(repeated, _Where, _Features) ->
    {ok, repeated};
resolve_occurrence(optional, oneof, _Features) ->
    %% This is what the parser sets for all oneof fields
    {ok, optional};
resolve_occurrence(undefined, extend, _Features) ->
    %% Extensions always have presence, also with IMPLICIT for the file.
    {ok, optional};
resolve_occurrence(undefined, msg, #{field_presence := Presence}) ->
    case Presence of
        'EXPLICIT'        -> {ok, optional};
        'IMPLICIT'        -> {ok, defaulty};
        'LEGACY_REQUIRED' -> {ok, required}
    end;
resolve_occurrence(_Occurrence, _Where, _Features) ->
    error.

%% @doc Finalize the features for fields.
%%
%% This is for features where it is necessary to know whether a type refers to
%% a message or to an enum. All references are expected to have been resolved.
-spec apply_features_all_files(gpb_defs:defs()) -> gpb_defs:defs().
apply_features_all_files(Defs) ->
    case lists:keymember(edition, 1, Defs) of
        true  -> apply_features_all_files_2(Defs);
        false -> Defs
    end.

apply_features_all_files_2(Defs) ->
    %% With definitions from descriptors, map<_,_> fields are still repeated
    %% messages at this point. Both these and their values are always
    %% length-prefixed.
    MapEntries = sets:from_list(
                   [MsgName || {{msg_options, MsgName}, Opts} <- Defs,
                               lists:member({map_entry, true}, Opts)]),
    [case Def of
         {{msg, MsgName}, Fields} ->
             NonDelimited = case sets:is_element(MsgName, MapEntries) of
                                true  -> all;
                                false -> MapEntries
                            end,
             {{msg, MsgName}, apply_to_fields(Fields, NonDelimited)};
         {{ext_origin, MsgName}, {Root, Fields}} ->
             Fields1 = apply_to_fields(Fields, MapEntries),
             {{ext_origin, MsgName}, {Root, Fields1}};
         _ ->
             Def
     end
     || Def <- Defs].

%% NonDelimited is a set of messages that must not be delimited, or all.
apply_to_fields(Fields, NonDelimited) ->
    [case Field of
         #?gpb_field{} ->
             apply_to_field(Field, NonDelimited);
         #gpb_oneof{fields=OFields} ->
             Field#gpb_oneof{fields=apply_to_fields(OFields, NonDelimited)}
     end
     || Field <- Fields].

apply_to_field(#?gpb_field{opts=Opts}=Field, NonDelimited) ->
    case lists:keytake(?features, 1, Opts) of
        {value, {?features, Features}, Opts1} ->
            Field1 = Field#?gpb_field{opts=Opts1},
            apply_repeated_field_encoding(
              apply_message_encoding(
                apply_message_presence(Field1),
                NonDelimited, Features),
              Features);
        false ->
            %% The field is from a file that does not use editions
            Field
    end.

apply_message_presence(Field) ->
    %% Sub messages always have presence, also with IMPLICIT for the file.
    case Field of
        #?gpb_field{type={msg,_}, occurrence=defaulty} ->
            Field#?gpb_field{occurrence=optional};
        _ ->
            Field
    end.

apply_message_encoding(#?gpb_field{type={msg,MsgName}}=Field, NonDelimited,
                       #{message_encoding := 'DELIMITED'}) ->
    case NonDelimited == all
        orelse sets:is_element(MsgName, NonDelimited) of
        true  -> Field;
        false -> Field#?gpb_field{type={group,MsgName}}
    end;
apply_message_encoding(Field, _NonDelimited, _Features) ->
    Field.

apply_repeated_field_encoding(#?gpb_field{type=Type, occurrence=repeated,
                                          opts=Opts}=Field,
                              #{repeated_field_encoding := Encoding}) ->
    case gpb:is_type_packable(Type) andalso Encoding == 'PACKED' of
        true  -> Field#?gpb_field{opts=[{packed, true} | Opts]};
        false -> Field
    end;
apply_repeated_field_encoding(Field, _Features) ->
    Field.
