{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE OverloadedStrings #-}

module Types where

-- IMPORTS --

import Relude
import qualified Text.Show

-- TYPES --

type Program = Expressions

-- version declaration

type RequestedGLVersion = Int
data RequestedGLType
  = Core

instance Show RequestedGLType where
  show Core = "core"

-- variables

data ParameterQualifier
  = In
  | Out

instance Show ParameterQualifier where
  show In = "in"
  show Out = "out"

data LayoutQualifier
  = Location Int

type Variables = [Variable]
type VariableName = String

data Variable
  = Variable
      VariableName
      GLSLType
  | GL_POSITION

nameOf :: Variable -> String
nameOf GL_POSITION = "gl_position"
nameOf (Variable name _) = name

data GLSLType
  = GLSLFloat
  | GLSLVec4 GLSLType

instance Show GLSLType where
  show (GLSLVec4 _) = "vec4"
  show GLSLFloat = "float"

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

generateGLSL :: Program -> String
generateGLSL [] = "}"
generateGLSL (expression:expressions) =
  (++)
    (
    case expression of
      VersionDeclaration
        requestedGLVersion
        requestedGLType ->
          "#version " ++
          (show requestedGLVersion) ++
          " " ++
          (show requestedGLType) ++
          "\n"
      VariableDeclaration
        (Just layoutQualifier@(Location location))
        parameterQualifier
        (Variable variableName glslType) ->
          "layout (location = " ++
          (show location) ++
          ") " ++
          (show parameterQualifier) ++
          " " ++
          (show glslType) ++
          " " ++
          variableName ++
          ";\n"
      VariableDeclaration
        Nothing
        parameterQualifier
        (Variable variableName glslType) ->
          (show parameterQualifier) ++
          " " ++
          (show glslType) ++
          " " ++
          variableName ++
          ";\n"
      MainStart ->
        "void main()\n{\n"
      VariableAssignment
        variable0
        variable1 ->
          (nameOf variable0) ++
          " = " ++
          (nameOf variable1) ++
          ";\n"
    )
    $ generateGLSL expressions
