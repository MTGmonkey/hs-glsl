{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Language.GLSL
  ( Program
  , Expressions
  , Expression(..)
  , RequestedGLVersion
  , RequestedGLType(..)
  , ParameterQualifier(..)
  , LayoutQualifier(..)
  , Variables
  , VariableName
  , Variable(..)
  , GLSLType(..)
  , generateCheckedGLSL
  )
where

-- IMPORTS --

import Relude

-- CLASSES --

class GLSLExpression a where
  -- should display the token that the type represents
  toGLSLText :: a -> Text

instance GLSLExpression Program where
  toGLSLText expressions =
    foldr ((<>)) "}" $ map (toGLSLText) expressions

instance GLSLExpression Expression where
  toGLSLText
    (VersionDeclaration requestedGLVersion requestedGLType) =
      "#version " <>
      (toGLSLText requestedGLVersion) <>
      " " <>
      (toGLSLText requestedGLType) <>
      "\n"
  toGLSLText
    (VariableDeclaration
      (Just (Location location))
      parameterQualifier
      (Variable variableName glslType)) =
        "layout (location = " <>
        (toGLSLText location) <>
        ") " <>
        (toGLSLText parameterQualifier) <>
        " " <>
        (toGLSLText glslType) <>
        " " <>
        variableName <>
        ";\n"
  toGLSLText
    (VariableDeclaration
      Nothing
      parameterQualifier
      (Variable variableName glslType)) =
        (toGLSLText parameterQualifier) <>
        " " <>
        (toGLSLText glslType) <>
        " " <>
        variableName <>
        ";\n"
  toGLSLText
    MainStart =
      "void main()\n{\n"
  toGLSLText
    (VariableAssignment
      variable0
      variable1) =
        (toGLSLText variable0) <>
        " = " <>
        (toGLSLText variable1) <>
        ";\n"

instance GLSLExpression RequestedGLVersion where
  toGLSLText i = show i

instance GLSLExpression RequestedGLType where
  toGLSLText Core = "core"

instance GLSLExpression ParameterQualifier where
  toGLSLText In = "in"
  toGLSLText Out = "out"

instance GLSLExpression Variable where
  toGLSLText GL_POSITION = "gl_position"
  toGLSLText (Variable name _) = name

instance GLSLExpression GLSLType where
  toGLSLText (GLSLVec4 _) = "vec4"
  toGLSLText GLSLFloat = "float"

-- TYPES --

type Program = Expressions

-- version declaration

type RequestedGLVersion = Int
data RequestedGLType
  = Core
  deriving Show

-- variables

data ParameterQualifier
  = In
  | Out
  deriving (Eq, Show)

data LayoutQualifier
  = Location Int
  deriving Show

type Variables = [Variable]
type VariableName = Text

data Variable
  = Variable
      VariableName
      GLSLType
  | GL_POSITION
  deriving (Eq, Show)

data GLSLType
  = GLSLFloat
  | GLSLVec4 GLSLType
  deriving (Eq, Show)

-- expressions

type Expressions = [Expression]

data Expression
  = VersionDeclaration
      RequestedGLVersion
      RequestedGLType
  | VariableDeclaration
      (Maybe LayoutQualifier)
      ParameterQualifier
      Variable
  | MainStart
  | VariableAssignment
      Variable
      Variable
  deriving Show

-- errors

type Check = CheckSuccess -> CheckResult
type CheckResult = Either CheckFailure CheckSuccess
type CheckSuccess = (Program, [Warn])
type CheckFailure = (Error, [Warn])

type LineNumber = Int

data Error
  = ErrUnimplementedCheckProgram
  | ErrVariableDeclaredMultipleTimes Variables
  | ErrVariableOutputUnassigned Variables
  deriving Show

data Warn
  = WarnVariableAssignedMultipleTimes Variable Int
  | WarnVariableUnassigned Variable
  deriving Show

generateGLSL :: Program -> Text
generateGLSL = toGLSLText

generateCheckedGLSL :: Program -> Either CheckFailure (Text, [Warn])
generateCheckedGLSL program =
  case checkProgram (program, []) of
    Left (e, warnings) -> Left (e, warnings)
    Right (program, warnings) -> Right (toGLSLText program, warnings)

checkProgram :: Check
checkProgram program
  = checkVariableDeclaredMultipleTimes program
  >>= checkVariableOutputUnassigned
  >>= checkVariableAssignedMultipleTimes
  >>= checkVariableUnassigned

-- throws error if variable declared multiple times
checkVariableDeclaredMultipleTimes :: Check
checkVariableDeclaredMultipleTimes (program, warnings)
  = case [var | (var, ct) <- counts [v | VariableDeclaration _ _ v <- program]
              , ct > 1
              ] of
      [] -> Right (program, warnings)
      a -> Left (ErrVariableDeclaredMultipleTimes a, warnings)

-- throws error if `out` variable unassigned
checkVariableOutputUnassigned :: Check
checkVariableOutputUnassigned (program, warnings)
  = case
      [v | v <- [var | VariableDeclaration _ Out var <- program]
         , not $ elem v [var | VariableAssignment var _ <- program]
         ] of
      [] -> Right (program, warnings)
      a -> Left (ErrVariableOutputUnassigned a, warnings)

-- throws warning if variable assigned multiple times
checkVariableAssignedMultipleTimes :: Check
checkVariableAssignedMultipleTimes (program, warnings)
  = case [(var, ct) | (var, ct) <- counts [v | VariableAssignment v _ <- program]
              , ct > 1
              ] of
      [] -> Right (program, warnings)
      a -> Right
             (program
             , (map
                  (\(var, ct) -> WarnVariableAssignedMultipleTimes var ct)
                  a) ++ warnings
             )

-- throws warning if non-input variable unassigned
checkVariableUnassigned :: Check
checkVariableUnassigned (program, warnings)
  = case
      [WarnVariableUnassigned var | VariableDeclaration _ parameterQualifier var <- program
                                  , parameterQualifier /= In
                                  , not $ elem var [var | VariableAssignment var _ <- program]
      ] of
      [] -> Right (program, warnings)
      a -> Right (program, a ++ warnings)

-- utilities

counts :: (Eq a) => [a] -> [(a, Int)]
counts arr = counts' arr []

counts' :: (Eq a) => [a] -> [(a, Int)] -> [(a, Int)]
counts' [] cts = cts
counts' (x:xs) cts =
  counts'
    xs
    $ if [] == [0 | (a, _) <- cts
                  , a == x
                ]
      then
        (x, 1):cts
      else
        [(a, ct + 1) | (a, ct) <- cts
                     , a == x
        ] ++
        [t | t@(a, ct) <- cts
           , a /= x
        ]
